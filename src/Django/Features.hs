{-# LANGUAGE OverloadedStrings #-}
-- | What a Django project can do, judging by the libraries that it uses, and the
-- parts of it that no URL leads to.
module Django.Features (Part (..), databases, features, hosts, parts, supportEnd) where

import Data.Char (isDigit, isSpace)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeBaseName)

import Django.Site
import Django.Views (describe)
import Language.Python.Project
import Language.Python.Syntax
import Shown

-- | What the presence of a library tells about an application.
libraries :: [(Shown, Text)]
libraries =
    [ (phrase, prefix) | (phrase, prefixes) <- phrases, prefix <- T.words prefixes ]
  where
    phrases =
        [ ("serves a programming interface (REST)", "rest_framework ninja tastypie")
        , ("serves a programming interface (GraphQL)", "graphene graphene_django strawberry ariadne")
        , ("takes payments", "stripe djstripe braintree paypalrestsdk paypal mollie payments adyen")
        , ("sends e-mail", "django.core.mail anymail smtplib")
        , ("sends text messages or makes calls", "twilio vonage")
        , ("lets users sign in with other accounts", "allauth.socialaccount social_django social_core mozilla_django_oidc \
            \authlib django_auth_ldap djangosaml2")
        , ("has a second step for signing in", "django_otp two_factor fido2 webauthn pyotp allauth.mfa")
        , ("runs work in the background", "celery django_q huey rq django_rq dramatiq procrastinate django.tasks background_task")
        , ("pushes live updates to the browser", "channels")
        , ("has pages that editors manage (CMS)", "wagtail cms mezzanine")
        , ("works with maps and places", "django.contrib.gis geopy leaflet")
        , ("searches text", "haystack elasticsearch elasticsearch_dsl django_elasticsearch_dsl opensearchpy meilisearch \
            \whoosh tantivy django.contrib.postgres.search")
        , ("keeps files in cloud storage", "storages boto3 google.cloud.storage azure.storage")
        , ("processes images", "PIL imagekit easy_thumbnails sorl")
        , ("creates PDF files", "reportlab weasyprint xhtml2pdf fpdf")
        , ("reads or writes spreadsheets", "openpyxl xlsxwriter xlrd import_export")
        , ("analyzes data", "pandas numpy sklearn plotly matplotlib")
        , ("uses language models", "openai anthropic langchain langchain_core llama_index ollama transformers")
        , ("publishes feeds", "django.contrib.syndication feedgen")
        , ("reads feeds", "feedparser")
        , ("calls other servers", "requests httpx aiohttp urllib.request urllib3 pycurl http.client")
        , ("starts other programs", "subprocess")
        , ("reports errors to a service", "sentry_sdk raven rollbar bugsnag")
        , ("is translated or can be", "modeltranslation parler rosetta") ]

-- | What the application does, the libraries that tell so, and the files that use them.
features :: Site -> [(Shown, [Text], [FilePath])]
features site =
    [ (phrase, Set.toList (Set.fromList (map fst found)), Set.toList (Set.fromList (map snd found)))
    | phrase <- nubOrd (map fst libraries)
    , let found = [ (prefix, path) | (p, prefix) <- libraries, p == phrase, (name, path) <- imported, prefix `covers` name ]
    , not (null found) ]
  where
    prefix `covers` name = name == prefix || (prefix <> ".") `T.isPrefixOf` name
    imported = [(name, modulePath m) | m <- projectModules (project site), name <- writtenImports m]
        ++ [(name, modulePath m) | m <- take 1 (settingModules site), name <- externalApps site]

-- | The servers that addresses in the code name, as a browser would read them, and the
-- first file to do so. Nothing for one that is put together at run time.
hosts :: Site -> [(Maybe Text, FilePath)]
hosts site = Map.toList $ Map.fromListWith (\_ first -> first)
    [ (host, modulePath m) | m <- projectModules (project site), s <- everyStatement (moduleTree m), not (isDocumentation s)
    , e <- everyExpression (ownExpressions s), t <- literals e, host <- hostsIn t, maybe True (not . isExample) host ]
  where
    isDocumentation s = case statement s of { ExprStmt (Expr _ (Str _)) -> True; _ -> False }
    literals e = case shape e of
        Str t -> [t]
        Bytes t -> [t]
        Format pieces -> [T.concat [case piece of { Literal t -> t; Field {} -> computedPart } | piece <- pieces]]
        _ -> []
    computedPart = "\0"
    hostsIn t = [ if T.null host || T.any (`elem` ("\0%{" :: String)) host then Nothing else Just host
                | (before, after) <- zip pieces (drop 1 pieces)
                , any (`T.isSuffixOf` T.toLower (T.takeEnd 5 before)) ["http", "https", "ws", "wss", "ftp"]
                -- What precedes "@" is a user name, even if it looks like a server.
                , let host = T.dropWhileEnd (== '.') $ T.toLower $ withoutPort $ T.takeWhileEnd (/= '@') (T.takeWhile (\c -> not (isSpace c || c `elem` ("/?#\\\"'<>)," :: String))) after) ]
      where pieces = T.splitOn "://" t
    withoutPort host = let (name, port) = T.breakOnEnd ":" host in if not (T.null name) && T.all isDigit port then T.dropEnd 1 name else host
    isExample host = host `elem` names || any ((`T.isSuffixOf` host) . ("." <>)) names
      where names = ["example.com", "example.org", "example.net", "example"]

-- | The kinds of database in the settings.
databases :: Site -> [Text]
databases site = Set.toList $ Set.fromList
    [ T.takeWhileEnd (/= '.') t
    | m <- settingModules site, s <- everyStatement (moduleTree m), e <- everyExpression (ownExpressions s), Str t <- [shape e]
    , any (`T.isInfixOf` t) ["db.backends.", "gis.db.backends."] ]

-- | A part of the application that runs without a request to a URL.
data Part = Part { partKind :: !Shown, partName :: !Text, partNote :: !Shown, partPath :: !FilePath, partLine :: !Int }

parts :: Site -> [Part]
parts site = sortOn (\p -> (partKind p, partPath p, partLine p)) (concatMap ofModule (projectModules (project site)) ++ middleware)
  where
    ofModule m = commands m ++ concatMap (ofStatement m) (everyStatement (moduleTree m))
    commands m =
        [ Part "command" (T.pack name) (maybe "" quoted (listToMaybe help)) (modulePath m) (stmtLine s)
        | ["management", "commands", _] <- [drop (length path - 3) path], take 1 name /= "_"
        , s@(Stmt _ Class { className = "Command" }) <- classes m
        , let help = [t | v <- classValues "help" m s, Expr _ (Str t) <- everyExpression [v]] ]
      where
        path = splitDirectories (modulePath m)
        name = takeBaseName (modulePath m)
    ofStatement m s = case statement s of
        Function { functionName = n, decorators = ds } -> concat
            [ [Part "task" n "" (modulePath m) (stmtLine s) | (d, _) <- called, d `elem` taskDecorators]
            , [Part "signal" n (signalNote arguments) (modulePath m) (stmtLine s) | ("receiver", arguments) <- called] ]
          where called = [(lastName f, arguments) | (f, arguments) <- map call ds]
        _ -> []
      where
        call d = case shape d of { Call f arguments -> (f, arguments); _ -> (d, []) }
        lastName f = case shape f of { Attribute _ n -> n; _ -> T.intercalate "/" (map (lastPart . qualifiedName (project site)) (targets (project site) m f)) }
        signalNote arguments = commas (concat [map (describe site m) (listed v) | Positional v <- take 1 arguments])
            <> mconcat [" of " <> describe site m v | Named "sender" v <- arguments]
        listed v = case shape v of { Collection _ vs -> vs; _ -> [v] }
    taskDecorators = ["shared_task", "task", "periodic_task", "db_task", "db_periodic_task", "actor", "job"]
    middleware =
        [ Part "middleware" name "" (modulePath m') (stmtLine s)
        | (m, e) <- setting site "MIDDLEWARE", name <- nubOrd (stringsIn (project site) m e)
        , (m', s) <- concatMap (definitions (project site)) (locate (project site) m name) ]

-- | Until when a version of Django gets security fixes, and whether that is over. From
-- https://www.djangoproject.com/download/ as of January 2027.
supportEnd :: Text -> Maybe (Shown, Bool)
supportEnd version = lookup series (ended ++ current)
  where
    series = T.intercalate "." (take 2 (T.splitOn "." version))
    current = [(v, (end, False)) | (v, end) <- [("6.1", "December 2027"), ("6.0", "April 2027"), ("5.2", "April 2028")]]
    ended = [ (v, (end, True))
            | (v, end) <- [ ("5.1", "December 2025"), ("5.0", "April 2025"), ("4.2", "April 2026"), ("4.1", "December 2023")
                          , ("4.0", "April 2023"), ("3.2", "April 2024"), ("3.1", "December 2021"), ("3.0", "April 2021")
                          , ("2.2", "April 2022"), ("2.1", "December 2019"), ("2.0", "April 2019"), ("1.11", "April 2020")
                          , ("1.10", "December 2017"), ("1.9", "April 2017"), ("1.8", "April 2018") ] ]
