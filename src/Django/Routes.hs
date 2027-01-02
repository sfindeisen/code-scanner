{-# LANGUAGE OverloadedStrings #-}
-- | The URLs of a Django project, from the root configuration down.
module Django.Routes (Route (..), routesOf, simplifyRegex) where

import Data.Char (isAlphaNum)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeFileName)

import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax
import Shown

data Route = Route { routePath :: !Text, routeView :: View }

-- | What surrounds an entry: the URL so far, and the lists that contain it. A list that
-- includes itself, as in "urlpatterns = [path(PREFIX, include(urlpatterns))]", means its
-- former value.
data Around = Around { prefix :: !Text, lists :: Set Target }

-- | The views registered with each router, with the module that does so.
type Registered = Map Target [(PythonModule, [Argument])]

-- | The routes in an order close to that of the code. Every entry and every inclusion
-- yields at least one, so that nothing is left out silently. A few lines can include each
-- other an astronomical number of times: take no more than you need.
routesOf :: Site -> [Route]
routesOf site = concatMap ofRoot roots ++ concat [moduleRoutes site registered (Around "/" Set.empty) m | null roots, m <- conventional]
  where
    roots = nubOrdOn fst
        [ (t, e) | (m, e) <- setting site "ROOT_URLCONF"
        , t <- case shape e of { Str name -> locate (project site) m name; _ -> [Unknown] } ]
    ofRoot (t, e) = case t of
        ModuleAt p | Just m <- moduleAt (project site) p -> moduleRoutes site registered (Around "/" Set.empty) m
        _ -> [Route "/" (computed ("ROOT_URLCONF: " <> case shape e of { Str name -> named name; _ -> "computed" }))]
    -- An app that is made for other projects has no root.
    conventional = [m | m <- projectModules (project site), takeFileName (modulePath m) == "urls.py"]
    registered = Map.fromListWith (flip (++))
        [ (t, [(m, arguments)])
        | m <- projectModules (project site), s <- everyStatement (moduleTree m)
        , Expr _ (Call (Expr _ (Attribute router "register")) arguments) <- everyExpression (ownExpressions s)
        , t@(Object _ _) <- targets (project site) m router ]

moduleRoutes :: Site -> Registered -> Around -> PythonModule -> [Route]
moduleRoutes site registered around m = listRoutes site registered around m (Expr 0 (Name "urlpatterns"))

listRoutes :: Site -> Registered -> Around -> PythonModule -> Expr -> [Route]
listRoutes site registered around m list
    | any (`Set.member` lists around) names = []
    | null found = [Route (prefix around) (computed "nothing")]
    | otherwise = found
  where
    names = [t | t@(Object _ _) <- targets (project site) m list]
    found = concat [entryRoutes site registered around { lists = foldr Set.insert (lists around) names } m' e | (m', e) <- elements (project site) m list]

entryRoutes :: Site -> Registered -> Around -> PythonModule -> Expr -> [Route]
entryRoutes site registered around m e = case shape e of
    Call f arguments -> case (calledName site m f, arguments) of
        (name, _) | name `elem` ["django.urls.path", "django.urls.conf.path"] -> entry id arguments
                  | name `elem` ["django.urls.re_path", "django.urls.conf.re_path", "django.conf.urls.url"] -> entry simplifyRegex arguments
        ("django.conf.urls.i18n.i18n_patterns", _) ->
            concat [listRoutes site registered (below "<language>/") m (v { shape = Collection List [v] }) | Positional v <- arguments]
        ("rest_framework.urlpatterns.format_suffix_patterns", Positional v : _) -> listRoutes site registered around m v
        _ -> [asWritten]
    Attribute router "urls" -> routerRoutes site registered around m router
    _ -> [asWritten]
  where
    asWritten = Route (prefix around) (computed (describe site m e))
    below route = around { prefix = T.take 1000 (prefix around <> route) }
    entry simplify arguments = case (argument "route" 0, argument "view" 1) of
        ([route], [view]) -> included site registered (below (simplify (patternText site m route))) m view
        _ -> [asWritten]
      where argument name i = [v | Named n v <- arguments, n == name] ++ take 1 (drop i [v | Positional v <- arguments])

-- | The routes of a view, or of what is included in its place.
included :: Site -> Registered -> Around -> PythonModule -> Expr -> [Route]
included site registered around m view = case shape view of
    Call f (Positional what : _) | calledName site m f `elem` ["django.urls.include", "django.urls.conf.include", "django.conf.urls.include"] -> includeRoutes what
    Attribute router "urls" -> routerRoutes site registered around m router
    Collection Tuple (patterns : _) -> includeRoutes patterns
    _ -> [Route (prefix around) (viewOf site m view)]
  where
    includeRoutes what = case shape what of
        Str dotted -> concatMap (ofTarget (named dotted)) (locate (project site) m dotted)
        Collection Tuple (patterns : _) -> includeRoutes patterns
        Attribute router "urls" -> routerRoutes site registered around m router
        Name _ -> concatMap (named' what) (targets (project site) m what)
        Attribute _ _ -> concatMap (named' what) (targets (project site) m what)
        _ -> listRoutes site registered around m what
    named' what t = case t of
        Object _ _ -> listRoutes site registered around m what
        _ -> ofTarget (describe site m what) t
    ofTarget name t = case t of
        ModuleAt p | Just m' <- moduleAt (project site) p -> moduleRoutes site registered around m'
        _ -> [Route (prefix around) (computed ("all of " <> name))]

-- | The routes of the Django admin or of a router of Django REST framework.
routerRoutes :: Site -> Registered -> Around -> PythonModule -> Expr -> [Route]
routerRoutes site registered around m router = concatMap ofTarget (targets (project site) m router)
  where
    ofTarget t = case t of
        Outside "django.contrib.admin.site" -> [only "the Django admin"]
        Object _ _ | any (`elem` admins) (origins t) -> [only (if isPlain then "the Django admin" else "the admin site " <> describe site m router)]
                   | found@(_ : _) <- Map.findWithDefault [] t registered -> concatMap ofRegistration found ++ [own | not isPlain]
          where isPlain = all (`elem` admins ++ routers) (origins t) && [() | (_, Value _) <- bindingsOf (project site) t] == [()]
        _ -> [own]
    only name = Route (prefix around) (computed name)
    own = only ("whatever " <> describe site m router <> " adds")
    -- The classes that make the object: one of a library itself, or one of the project and its ancestors.
    origins t = concat [concatMap ofClass (targets (project site) m' c) | (m', Value (Expr _ (Call c _))) <- bindingsOf (project site) t]
    ofClass c = case c of
        Outside n -> [n]
        _ -> "" : [n | (m', s) <- definitions (project site) c, Library n <- ancestors (project site) m' s]
    routers = ["rest_framework.routers.DefaultRouter", "rest_framework.routers.SimpleRouter"]
    admins = ["django.contrib.admin.AdminSite", "django.contrib.admin.sites.AdminSite"]
    ofRegistration (m', arguments) = case ( [v | Named "prefix" v <- arguments] ++ [v | Positional v <- arguments]
                                          , [v | Named "viewset" v <- arguments] ++ drop 1 [v | Positional v <- arguments] ) of
        (route : _, view : _) -> [Route (T.take 1000 (prefix around <> withSlash (simplifyRegex (patternText site m' route)))) (viewOf site m' view)]
        _ -> [own]
    withSlash t = if T.null t || "/" `T.isSuffixOf` t then t else t <> "/"

-- | The text of a URL pattern. Parts that are not certain appear in braces.
patternText :: Site -> PythonModule -> Expr -> Text
patternText site start whole = T.take 1000 (T.concat (take 1000 (go (1000 :: Int) [Right (start, whole)])))
  where
    go _ [] = []
    go steps (Left t : rest) = t : go steps rest
    go steps (Right (m, e) : rest)
        | steps <= 0 = ["..."]
        | otherwise = case shape e of
            Str t -> T.take 1000 t : go (steps - 1) rest
            Format pieces -> go (steps - 1) ([case piece of { Literal t -> Left (T.take 1000 t); Field v _ _ -> Right (m, v) } | piece <- pieces] ++ rest)
            Binary a "+" b -> go (steps - 1) (Right (m, a) : Right (m, b) : rest)
            Call f [Positional v] | "gettext_lazy" `T.isSuffixOf` calledName site m f -> go (steps - 1) (Right (m, v) : rest)
            _ | [t] <- targets (project site) m e, [(m', Value v)] <- bindingsOf (project site) t -> go (steps - 1) (Right (m', v) : rest)
              | otherwise -> "{" <> name m e <> "}" : go (steps - 1) rest
    name m e = case targets (project site) m e of
        [Outside n] | Just setting' <- T.stripPrefix "django.conf.settings." n -> setting'
        [t] | t /= Unknown -> lastPart (qualifiedName (project site) t)
        _ -> case shape e of { Name n -> n; Attribute _ n -> n; _ -> "computed" }

-- | Reduce a regular expression to a readable path: "^a/(?P<pk>\d+)/$" is "a/<pk>/".
simplifyRegex :: Text -> Text
simplifyRegex t = case T.uncons t of
    Nothing -> ""
    Just ('(', rest) -> case T.stripPrefix "?" rest of
        Nothing -> "<value>" <> simplifyRegex (afterGroup rest)
        Just group | Just inner <- T.stripPrefix "P<" group, (name, _) <- T.span isNamePart inner ->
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
