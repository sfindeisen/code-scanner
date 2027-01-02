{-# LANGUAGE OverloadedStrings #-}
-- | The URLs of a Django project, from the root configuration down.
module Django.Routes (Route (..), routesOf, simplifyRegex) where

import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeFileName)

import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax

data Route = Route
    { routePath :: !Text
    , routeView :: View
    , routeName :: Maybe Text
    }

-- | The lists around an entry. One that includes itself, as in
-- "urlpatterns = [path(PREFIX, include(urlpatterns))]", means its former value.
type Enclosing = Set Target

routesOf :: Site -> [Route]
routesOf site = concatMap (moduleRoutes site Set.empty "/") (if null configured then conventional else configured)
  where
    configured = take 1
        [ m | root <- stringSetting site "ROOT_URLCONF", settings <- take 1 (settingModules site)
            , Just t <- [locate (project site) settings root], Just m <- [located (project site) t] ]
    -- An app that is made for other projects has no root.
    conventional = [m | m <- codeModules (project site), takeFileName (modulePath m) == "urls.py"]

moduleRoutes :: Site -> Enclosing -> Text -> PythonModule -> [Route]
moduleRoutes site around prefix m = listRoutes site around prefix m (Expr 0 (Name "urlpatterns"))

listRoutes :: Site -> Enclosing -> Text -> PythonModule -> Expr -> [Route]
listRoutes site around prefix m list = case target (project site) m list of
    Just t@(Object _ _) | t `Set.member` around -> []
                        | otherwise -> entriesWithin (Set.insert t around)
    _ -> entriesWithin around
  where entriesWithin around' = concat [entryRoutes site around' prefix m' e | (m', e) <- elements (project site) m list]

entryRoutes :: Site -> Enclosing -> Text -> PythonModule -> Expr -> [Route]
entryRoutes site around prefix m e = case shape e of
    Call f arguments -> case (calledName site m f, [v | Positional v <- arguments]) of
        ("path", route : view : rest) -> entry arguments (patternText site m route) view rest
        ("re_path", route : view : rest) -> entry arguments (simplifyRegex (patternText site m route)) view rest
        ("url", route : view : rest) -> entry arguments (simplifyRegex (patternText site m route)) view rest
        ("i18n_patterns", items) -> concatMap (listRoutes site around (prefix <> "<language>/") m . asList) items
        ("format_suffix_patterns", items) -> concatMap (listRoutes site around prefix m) (take 1 items)
        -- Files, in development only.
        ("static", _) -> []
        ("staticfiles_urlpatterns", _) -> []
        (name, _) -> [Route prefix (computed name) Nothing]
    Attribute router "urls" -> routerRoutes site prefix m router
    _ -> [Route prefix (computed (describeExpression site m e)) Nothing]
  where
    asList v = case shape v of { Call _ _ -> v { shape = Collection List [v] }; _ -> v }
    entry arguments route view rest = included site around (prefix <> route) m view $
        listToMaybe ([n | Named "name" (Expr _ (Str n)) <- arguments] ++ [n | Expr _ (Str n) <- drop 1 rest])

-- | The routes of a view, or of what is included in its place.
included :: Site -> Enclosing -> Text -> PythonModule -> Expr -> Maybe Text -> [Route]
included site around prefix m view name = case shape view of
    Call f (Positional what : _) | calledName site m f == "include" -> includeRoutes what
    Attribute router "urls" -> routerRoutes site prefix m router
    Collection Tuple (patterns : _) -> includeRoutes patterns
    _ -> [Route prefix (viewOf site m view) name]
  where
    includeRoutes what = case shape what of
        Str dotted | Just m' <- locate (project site) m dotted >>= located (project site) -> moduleRoutes site around prefix m'
                   | otherwise -> [Route prefix (computed ("all of " <> dotted)) Nothing]
        Collection Tuple (patterns : _) -> includeRoutes patterns
        Attribute router "urls" -> routerRoutes site prefix m router
        Collection List _ -> listRoutes site around prefix m what
        Call _ _ -> [Route prefix (computed (describeExpression site m what)) Nothing]
        _ -> case target (project site) m what of
            Just (ModuleAt p) | Just m' <- located (project site) (ModuleAt p) -> moduleRoutes site around prefix m'
            Just t@(Object _ _) | Just _ <- located (project site) t -> listRoutes site around prefix m what
            _ -> [Route prefix (computed ("all of " <> describeExpression site m what)) Nothing]

-- | The routes of the Django admin or of a router of Django REST framework.
routerRoutes :: Site -> Text -> PythonModule -> Expr -> [Route]
routerRoutes site prefix m router = case target (project site) m router of
    Just (Outside "django.contrib.admin.site") -> [admin]
    Just t@(Object p n)
        | registered@(_ : _) <- registrations t -> registered
        | Just m' <- located (project site) t, any (isAdmin m') (valuesOf m' n) -> [admin]
        | otherwise -> [Route prefix (computed ("router " <> dottedName (project site) p <> "." <> n)) Nothing]
    _ -> [Route prefix (computed ("router " <> describeExpression site m router)) Nothing]
  where
    admin = Route prefix (computed "the Django admin") Nothing
    isAdmin m' v = case shape v of
        Call c _ -> "AdminSite" `T.isSuffixOf` calledName site m' c
        _ -> False
    registrations t =
        [ Route (prefix <> withSlash (simplifyRegex (patternText site m' route))) (viewOf site m' view) Nothing
        | m' <- codeModules (project site), Stmt _ (ExprStmt (Expr _ (Call (Expr _ (Attribute r "register")) arguments))) <- topLevel m'
        , target (project site) m' r == Just t
        , route <- take 1 ([v | Named "prefix" v <- arguments] ++ [v | Positional v <- arguments])
        , view <- take 1 ([v | Named "viewset" v <- arguments] ++ drop 1 [v | Positional v <- arguments]) ]
    withSlash t = if T.null t || "/" `T.isSuffixOf` t then t else t <> "/"

-- | The text of a URL pattern. Parts that are not constant appear in braces.
patternText :: Site -> PythonModule -> Expr -> Text
patternText site = go (8 :: Int)
  where
    go depth m e = case shape e of
        Str t -> t
        Format pieces -> T.concat [case piece of { Literal t -> t; Field v _ _ -> go (depth - 1) m v } | piece <- pieces]
        Binary a "+" b -> go depth m a <> go depth m b
        Call _ [Positional v] | Str t <- shape v -> t       -- a translatable pattern
        _ | depth > 0, Just t@(Object _ n) <- target (project site) m e, Just m' <- located (project site) t
          , v@(Expr _ (Str _)) : _ <- valuesOf m' n -> go (depth - 1) m' v
        _ -> let name = describeExpression site m e
             in "{" <> fromMaybe name (T.stripPrefix "django.conf.settings." name) <> "}"

-- | Reduce a regular expression to a readable path: "^a/(?P<pk>\d+)/$" is "a/<pk>/".
simplifyRegex :: Text -> Text
simplifyRegex t = case T.uncons t of
    Nothing -> ""
    Just ('(', rest) -> case T.stripPrefix "?" rest of
        Nothing -> "<value>" <> simplifyRegex (afterGroup rest)
        Just named | Just inner <- T.stripPrefix "P<" named, (name, _) <- T.span isNamePart inner ->
            "<" <> name <> ">" <> simplifyRegex (afterGroup inner)
        Just other -> let (inner, after) = splitGroup (T.drop 1 (T.dropWhile (/= ':') other))
                      in simplifyRegex inner <> simplifyRegex after
    Just ('\\', rest) | Just (c, after) <- T.uncons rest -> if c `elem` ['A', 'Z', 'b', 'z'] then simplifyRegex after
                                                             else T.cons c (simplifyRegex after)
    Just (c, rest) | c `elem` ['^', '$', '?'] -> simplifyRegex rest
                   | otherwise -> T.cons c (simplifyRegex rest)
  where
    isNamePart c = isAlphaNum c || c == '_'
    afterGroup = snd . splitGroup

-- | Split after the parenthesis that closes a group, given what follows the opening one.
splitGroup :: Text -> (Text, Text)
splitGroup = go (1 :: Int) ""
  where
    go depth before t = case T.uncons t of
        Nothing -> (before, "")
        Just ('\\', rest) -> go depth (before <> "\\" <> T.take 1 rest) (T.drop 1 rest)
        Just ('(', rest) -> go (depth + 1) (before <> "(") rest
        Just (')', rest) | depth == 1 -> (before, rest)
                         | otherwise -> go (depth - 1) (before <> ")") rest
        Just (c, rest) -> go depth (T.snoc before c) rest

-- | A view that is known by a description only.
computed :: Text -> View
computed name = View { viewName = "(" <> name <> ")", viewCode = Nothing, viewWrappers = [], viewActions = [] }

-- | The last part of the name of what is called, as defined, whatever it is called here.
calledName :: Site -> PythonModule -> Expr -> Text
calledName site m f = T.takeWhileEnd (/= '.') (fromMaybe "" (qualifiedName (project site) <$> target (project site) m f))
