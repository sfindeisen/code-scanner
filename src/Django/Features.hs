{-# LANGUAGE OverloadedStrings #-}
-- | What a Django project can do, judging by the libraries that it uses, and the
-- parts of it that no URL leads to.
module Django.Features (Part (..), databases, features, hosts, parts, supportEnd) where

import Data.Char (isAlphaNum, isAscii)
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeBaseName)

import Django.Site
import Django.Views (describeExpression)
import Language.Python.Project
import Language.Python.Syntax

-- | What the presence of a library tells about an application.
libraries :: [(Text, Text)]
libraries =
    [ (phrase, prefix) | (phrase, prefixes) <- table, prefix <- T.words prefixes ]
  where
    table =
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
features :: Site -> [(Text, [Text], [FilePath])]
features site =
    [ (phrase, Set.toList (Set.fromList (map fst found)), Set.toList (Set.fromList (map snd found)))
    | phrase <- distinct (map fst libraries)
    , let found = [ (prefix, path) | (p, prefix) <- libraries, p == phrase, (name, path) <- imported, prefix `covers` name ]
    , not (null found) ]
  where
    distinct = foldr (\a rest -> a : filter (/= a) rest) []
    prefix `covers` name = name == prefix || (prefix <> ".") `T.isPrefixOf` name
    imported = [(name, modulePath m) | m <- codeModules (project site), name <- outsideImports site m]
        ++ [(name, modulePath m) | m <- take 1 (settingModules site), name <- externalApps site]

-- | The names that a module imports from outside the project, also within functions.
outsideImports :: Site -> PythonModule -> [Text]
outsideImports site m = Set.toList $ Set.fromList
    [ name | s <- everyStatement (moduleTree m), name <- names (statement s), isOutside name ]
  where
    names s = case s of
        Import found -> map fst found
        ImportFrom 0 parent found -> [parent <> "." <> n | (n, _) <- found]
        _ -> []
    isOutside name = case locate (project site) m name of { Just (Outside _) -> True; _ -> False }

-- | The servers that addresses in the code name, and the first file to do so.
hosts :: Site -> [(Text, FilePath)]
hosts site = Map.toList $ Map.fromListWith (\_ first -> first)
    [ (host, modulePath m) | m <- codeModules (project site), s <- everyStatement (moduleTree m), not (isDocumentation s)
    , e <- everyExpression (ownExpressions s), t <- literals e, host <- hostsIn t ]
  where
    isDocumentation s = case statement s of { ExprStmt (Expr _ (Str _)) -> True; _ -> False }
    literals e = case shape e of
        Str t -> [t]
        Format pieces -> [t | Literal t <- pieces]
        _ -> []
    hostsIn t = [ host | (before, after) <- zip pieces (drop 1 pieces)
                       , any (`T.isSuffixOf` before) ["http", "https", "ws", "wss"]
                       , let host = T.dropWhileEnd (== '.') (T.toLower (T.takeWhile isHostPart after))
                       , T.any (== '.') host, not (any (`T.isSuffixOf` host) ignored), not (T.all (`elem` ("0123456789." :: String)) host) ]
      where pieces = T.splitOn "://" t
    isHostPart c = isAscii c && (isAlphaNum c || c == '-' || c == '.')
    ignored = ["example.com", "example.org", "example.net", ".example", "www.w3.org", "docs.djangoproject.com"]

-- | The kinds of database in the settings.
databases :: Site -> [Text]
databases site = Set.toList $ Set.fromList
    [ T.takeWhileEnd (/= '.') t
    | m <- settingModules site, not (isDebugging m), s <- everyStatement (moduleTree m), e <- everyExpression (ownExpressions s), Str t <- [shape e]
    , any (`T.isInfixOf` t) ["db.backends.", "gis.db.backends."] ]

-- | A part of the application that runs without a request to a URL.
data Part = Part { partKind :: !Text, partName :: !Text, partNote :: !Text, partPath :: !FilePath, partLine :: !Int }

parts :: Site -> [Part]
parts site = sortOn (\p -> (partKind p, partPath p, partLine p)) (concatMap ofModule (codeModules (project site)) ++ middleware)
  where
    ofModule m = commands m ++ concatMap (ofStatement m) (moduleTree m)
    commands m =
        [ Part "command" (T.pack name) (fromMaybe "" (listToMaybe help)) (modulePath m) (stmtLine s)
        | ["management", "commands", _] <- [drop (length path - 3) path], take 1 name /= "_"
        , s <- topLevel m, Class { className = "Command" } <- [statement s]
        , let help = [T.unwords (T.words t) | v <- classValues "help" s, Expr _ (Str t) <- everyExpression [v]] ]
      where
        path = splitDirectories (modulePath m)
        name = takeBaseName (modulePath m)
    ofStatement m s = case statement s of
        Function { functionName = n, decorators = ds } -> concat
            [ [Part "task" n "" (modulePath m) (stmtLine s) | (d, _) <- named, d `elem` taskDecorators]
            , [Part "signal" n (signalNote arguments) (modulePath m) (stmtLine s) | ("receiver", arguments) <- named] ]
          where
            named = [(lastOf (describe f), arguments) | (f, arguments) <- map called ds]
            called d = case shape d of { Call f arguments -> (f, arguments); _ -> (d, []) }
            signalNote arguments = T.unwords $
                [T.intercalate ", " (concat [map describe (listed v) | Positional v <- take 1 arguments])]
                ++ concat [["of", lastOf (describe v)] | Named "sender" v <- arguments]
            listed v = case shape v of { Collection _ vs -> vs; _ -> [v] }
        _ -> []
      where describe = lastOf . describeExpression site m
    taskDecorators = ["shared_task", "task", "periodic_task", "db_task", "db_periodic_task", "actor", "job"]
    lastOf = T.takeWhileEnd (/= '.')
    middleware =
        [ Part "middleware" name "" (modulePath m') (stmtLine s)
        | (m, e) <- setting site "MIDDLEWARE", name <- stringsIn (project site) m e
        , Just (m', s) <- [locate (project site) m name >>= definitions (project site)] ]

-- | Until when a version of Django gets security fixes, and whether that is over. From
-- https://www.djangoproject.com/download/ as of January 2027.
supportEnd :: Text -> Maybe (Text, Bool)
supportEnd version = lookup series (ended ++ current)
  where
    series = T.intercalate "." (take 2 (T.splitOn "." version))
    current = [(v, (end, False)) | (v, end) <- [("6.1", "December 2027"), ("6.0", "April 2027"), ("5.2", "April 2028")]]
    ended = [ (v, (end, True))
            | (v, end) <- [ ("5.1", "December 2025"), ("5.0", "April 2025"), ("4.2", "April 2026"), ("4.1", "December 2023")
                          , ("4.0", "April 2023"), ("3.2", "April 2024"), ("3.1", "December 2021"), ("3.0", "April 2021")
                          , ("2.2", "April 2022"), ("2.1", "December 2019"), ("2.0", "April 2019"), ("1.11", "April 2020")
                          , ("1.10", "December 2017"), ("1.9", "April 2017"), ("1.8", "April 2018") ] ]
