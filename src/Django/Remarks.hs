{-# LANGUAGE OverloadedStrings #-}
-- | What somebody who takes over a Django project should know first, and what in it
-- keeps us from knowing more.
module Django.Remarks (Remark (..), remarks, uncertainties) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Django.Access
import Django.Facts
import Django.Models hiding (Field)
import Django.Routes
import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax
import Shown

data Remark = Remark { remarkText :: !Shown, remarkPath :: !FilePath, remarkLine :: !Int }

remarks :: Site -> [Model] -> [(Route, Facts)] -> [Remark]
remarks site models routes = concat
    [settingRemarks site, viewRemarks routes, concatMap (codeRemarks site) (projectModules (project site)), appRemarks site models]

settingRemarks :: Site -> [Remark]
settingRemarks site = concat
    [ found "SECRET_KEY" isText "the secret key is in the source code"
    , found "SECRET_KEY" (any isText . fallback) "the secret key has a default in the source code"
    , found "DEBUG" (isConstant "True") "debug mode is on"
    , found "DEBUG" (any (\v -> isConstant "True" v || isStr "True" v || isStr "true" v) . fallback) "debug mode is on by default"
    , found "ALLOWED_HOSTS" (any (isStr "*") . everyExpression . pure) "answers requests for any host name"
    , found "CORS_ALLOW_ALL_ORIGINS" (isConstant "True") "any web site may read its answers (CORS)"
    , found "CORS_ORIGIN_ALLOW_ALL" (isConstant "True") "any web site may read its answers (CORS)"
    , [ Remark ("signs users in with its own code: " <> named name) (modulePath m') (stmtLine s)
      | (m, e) <- backends, name <- nubOrd (stringsIn (project site) m e)
      , (m', s) <- concatMap (definitions (project site)) (locate (project site) m name) ] ]
  where
    -- The value of a secret stays out of the report.
    found name holds message = [ Remark (message <> " (" <> named name <> ")") (modulePath m) (exprLine e)
                               | (m, e) <- setting site name, holds e ]
    backends = setting site "AUTHENTICATION_BACKENDS"
        ++ [ (m, v) | (m, e) <- setting site "REST_FRAMEWORK", Dict entries <- [shape e]
           , (Just (Expr _ (Str "DEFAULT_AUTHENTICATION_CLASSES")), v) <- entries ]
    -- The default in calls such as os.getenv(NAME, DEFAULT).
    fallback e = case shape e of
        Call _ arguments -> [v | Named "default" v <- arguments] ++ drop 1 [v | Positional v <- arguments]
        _ -> []
    isText e = case shape e of { Str t -> not (T.null t); _ -> False }
    isStr t e = case shape e of { Str t' -> t == t'; _ -> False }
    isConstant c e = case shape e of { Constant c' -> c == c'; _ -> False }

-- | Views in the project that change data although no check is certain to restrict who
-- uses them. Those that rely on the same code of the project share a remark.
viewRemarks :: [(Route, Facts)] -> [Remark]
viewRemarks routes =
    [ Remark ("accepts changes without a login check: " <> viewName v <> " at " <> named path) (modulePath m) (stmtLine s)
    | (([], _, _), (path, v, m, s)) <- Map.toList open ]
    ++ [ Remark ((if n == 1 then viewName v <> " accepts" else number n <> " views, such as " <> viewName v <> ", accept")
            <> " changes, and it is not certain that a login check runs first: " <> commas (map named names)) (modulePath m) (stmtLine s)
       | (names, group@((_, v, m, s) : _)) <- Map.toList byClaims, let n = length (nubOrd [viewName v' | (_, v', _, _) <- group]) ]
    ++ [ Remark ("protection against forged requests is off: " <> viewName v <> " at " <> named path) (modulePath m) (stmtLine s)
       | (path, v, m, s) <- Map.elems (Map.fromListWith (\_ first -> first) [(key m s, x) | (facts, x@(_, _, m, s)) <- views, isExempt facts, mayChange facts]) ]
  where
    views = [(facts, (routePath route, v, m, s)) | (route, facts) <- routes, let v = routeView route, Alternative { code = InProject m s } <- alternatives v]
    open = Map.fromListWith (\_ first -> first)
        [((names, modulePath m, stmtLine s), x) | (facts, x@(_, _, m, s)) <- views, mayChange facts, Claimed names <- [access facts]]
    byClaims = Map.fromListWith (flip (++)) [(names, [x]) | ((names@(_ : _), _, _), x) <- Map.toList open]
    key m s = (modulePath m, stmtLine s)

-- | SQL and HTML that are put together from strings.
codeRemarks :: Site -> PythonModule -> [Remark]
codeRemarks site m =
    [ Remark message (modulePath m) (exprLine e)
    | s <- everyStatement (moduleTree m), e <- everyExpression (ownExpressions s)
    , Call f (Positional v : _) <- [shape e], isBuilt v, message <- verdict f ]
  where
    verdict f = case shape f of
        Attribute _ n | n `elem` ["execute", "executemany", "raw"] -> ["SQL put together from strings: can users influence it?"]
        _ | Outside "django.utils.safestring.mark_safe" `elem` targets (project site) m f ->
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
    [ Remark ("models that Django does not use: the app " <> named (appLabel app) <> " is not in INSTALLED_APPS") (modelPath model) (modelLine model)
    | any isInstalled (apps site), app <- apps site, not (isInstalled app), Just model <- [Map.lookup app firstModels] ]
  where firstModels = Map.fromListWith (\_ first -> first) [(app, m) | m <- sortOn modelLine models, not (isAbstract m), Just app <- [appOf site (modelPath m)]]

-- | Code that may make the description wrong or incomplete. Given the names of the
-- libraries that the project needs.
uncertainties :: Site -> Set.Set Text -> [Remark]
uncertainties site needed = concat
    [ [ Remark ("changes " <> named (qualifiedName p t) <> maybe "" (("." <>) . named) n <> " at run time" <> consequence patch)
            (patchPath patch) (patchLine patch)
      | patch@Patch { patchOf = t, patchName = n } <- patches p ]
    , [ Remark ("its own " <> named n <> " takes the place of the library") path 1
      | (n, path) <- topLevelNames p, n `elem` ["django", "rest_framework"] || n `Set.member` needed ]
    , [ Remark ("imports " <> named n <> ", for which there is no source file") (modulePath m) line
      | m <- projectModules p, (line, n) <- missingImports p m ]
    , [ Remark (named (className (statement s)) <> " may be a model, but its ancestors are not clear") (modulePath m) (stmtLine s)
      | (m, s) <- possibleModels site ]
    , [ Remark ("uses " <> named n <> " in a way that is not followed") (modulePath m) line
      | (m, names) <- watched, (line, n) <- unfollowed m names ] ]
  where
    p = project site
    consequence patch = case patchOf patch of
        _ | isTampering patch -> ", so no login check is certain"
        Outside "sys" -> ", so imports may lead elsewhere"
        _ -> ""
    watched = [(m, ["urlpatterns"]) | m <- projectModules p, "urlpatterns" `Map.member` scope m]
        ++ [(m, ["ROOT_URLCONF", "INSTALLED_APPS", "MIDDLEWARE", "REST_FRAMEWORK", "AUTHENTICATION_BACKENDS"]) | m <- settingModules site]

-- | The lines on which a module uses one of its lists other than by defining it.
unfollowed :: PythonModule -> [Text] -> [(Int, Text)]
unfollowed m names = nubOrd
    [ (line, n) | s@(Stmt line _) <- everyStatement (moduleTree m), not (isDefinition (statement s))
    , Expr _ (Name n) <- everyExpression (ownExpressions s), n `elem` names ]
  where
    isDefinition s = case s of
        Assign ts _ -> all isPlain ts
        AnnotatedAssign t _ _ -> isPlain t
        AugmentedAssign t _ _ -> isPlain t
        ExprStmt (Expr _ (Call (Expr _ (Attribute t method)) _)) -> isPlain t && method `elem` ["append", "extend", "insert", "update"]
        If {} -> True           -- only looks at it
        _ -> False
    isPlain t = case shape t of { Name _ -> True; Subscript (Expr _ (Name _)) _ -> True; _ -> False }
