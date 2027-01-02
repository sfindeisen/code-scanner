{-# LANGUAGE OverloadedStrings #-}
-- | What somebody who takes over a Django project should know first.
module Django.Remarks (Remark (..), remarks) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Django.Models hiding (Field)
import Django.Routes
import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax

data Remark = Remark { remarkText :: !Text, remarkPath :: !FilePath, remarkLine :: !Int }
    deriving (Eq, Ord, Show)

remarks :: Site -> [Model] -> [(Route, Facts)] -> [Remark]
remarks site models routes = concat [settingRemarks site, viewRemarks routes, concatMap (codeRemarks site) (codeModules (project site)), appRemarks site models]

settingRemarks :: Site -> [Remark]
settingRemarks site = concat
    [ found "SECRET_KEY" isText "the secret key is in the source code"
    , found "SECRET_KEY" (any isText . fallback) "the secret key has a default in the source code"
    , found "DEBUG" (isConstant "True") "debug mode is on"
    , found "DEBUG" (any (\v -> isConstant "True" v || isStr "True" v || isStr "true" v) . fallback) "debug mode is on by default"
    , found "ALLOWED_HOSTS" (any (isStr "*") . everyExpression . pure) "answers requests for any host name"
    , found "CORS_ALLOW_ALL_ORIGINS" (isConstant "True") "any web site may read its answers (CORS)"
    , found "CORS_ORIGIN_ALLOW_ALL" (isConstant "True") "any web site may read its answers (CORS)" ]
  where
    -- The value of a secret stays out of the report.
    found name holds message = [ Remark (message <> " (" <> name <> ")") (modulePath m) (exprLine e)
                               | (m, e) <- setting site name, not (isDebugging m), holds e ]
    -- The default in calls such as os.getenv(NAME, DEFAULT).
    fallback e = case shape e of
        Call _ arguments -> [v | Named "default" v <- arguments] ++ drop 1 [v | Positional v <- arguments]
        _ -> []
    isText e = case shape e of { Str t -> not (T.null t); _ -> False }
    isStr t e = case shape e of { Str t' -> t == t'; _ -> False }
    isConstant c e = case shape e of { Constant c' -> c == c'; _ -> False }

-- | Views in the project that change data although nothing seems to restrict who uses them.
viewRemarks :: [(Route, Facts)] -> [Remark]
viewRemarks routes = Map.elems $ Map.fromListWith (\_ first -> first)
    [ ((viewName v, message), Remark (message <> ": " <> viewName v <> " at " <> routePath route) (modulePath m) (stmtLine s))
    | (route, facts) <- routes, let v = routeView route, Just (m, s) <- [viewCode v]
    , message <- ["accepts changes without a visible login check" | isWriting facts, null (accessChecks facts), not (isOpen v)]
              ++ ["protection against forged requests is off" | isExempt facts, isWriting facts || null (httpMethods facts)] ]
  where
    -- Nobody can be signed in yet, or needs to be.
    isOpen v = any (`T.isInfixOf` T.toLower (viewName v)) ["login", "logout", "signup", "sign_up", "register"]

-- | SQL and HTML that are put together from strings.
codeRemarks :: Site -> PythonModule -> [Remark]
codeRemarks site m =
    [ Remark message (modulePath m) (exprLine e)
    | s <- everyStatement (moduleTree m), e <- everyExpression (ownExpressions s)
    , Call f (Positional v : _) <- [shape e], isBuilt v, message <- verdict f ]
  where
    verdict f = case shape f of
        Attribute _ n | n `elem` ["execute", "executemany", "raw"] -> ["SQL put together from strings: can users influence it?"]
        _ | describeExpression site m f == "django.utils.safestring.mark_safe" ->
            ["HTML put together from strings: can users influence it?"]
        _ -> []
    isBuilt v = case shape v of
        Format pieces -> or [True | Literal _ <- pieces] && or [True | Field {} <- pieces]
        Binary a "%" _ -> isLiteral a
        Binary a "+" b -> isLiteral a /= isLiteral b
        Call (Expr _ (Attribute a "format")) _ -> isLiteral a
        _ -> False
    isLiteral v = case shape v of
        Str _ -> True
        Binary a "+" b -> isLiteral a && isLiteral b
        _ -> False

appRemarks :: Site -> [Model] -> [Remark]
appRemarks site models =
    [ Remark ("models that Django does not use: the app " <> appLabel app <> " is not in INSTALLED_APPS") (modelPath model) (modelLine model)
    | any isInstalled (apps site), app <- apps site, not (isInstalled app)
    , model : _ <- [sortOn modelLine [m | m <- models, appOf site (modelPath m) == Just app, not (isAbstract m)]] ]
