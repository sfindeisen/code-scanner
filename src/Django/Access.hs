{-# LANGUAGE OverloadedStrings #-}
-- | Who may use a view.
--
-- The name of a check proves nothing: anybody can write a "login_required" that lets
-- everybody in. So a view only counts as restricted if a check of Django or of Django REST
-- framework is certain to run before any code of the project. Whenever that is in doubt,
-- the names are returned as claims for the reader to look into.
module Django.Access (Access (..), accessOf, isTampering, looksLikeCheck) where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax

data Access
    = Proven Text           -- ^ by this check
    | Claimed [Text]        -- ^ nothing certain, but code with such names is involved
    deriving (Eq, Show)

-- | What one decorator or base class does to the proof.
data Verdict
    = Checks Text           -- ^ rejects strangers
    | Passes                -- ^ of no importance for it
    | Doubt Text            -- ^ code that could do anything
    | Ends                  -- ^ where the library calls the view: what follows comes too late

-- | The first verdict that matters decides.
decide :: [Verdict] -> Access
decide verdicts = case dropWhile isPassing verdicts of
    Checks name : _ -> Proven name
    rest -> Claimed $ nubOrd $ case (rest, [n | Checks n <- rest]) of
        -- The reader should know what stands before the check.
        (Doubt n : _, checks@(_ : _)) -> n : checks ++ doubts rest
        (_, checks) -> checks ++ doubts rest
  where
    isPassing v = case v of { Passes -> True; _ -> False }
    doubts rest = filter looksLikeCheck [n | Doubt n <- rest]

-- | Whether a name suggests a check.
looksLikeCheck :: Text -> Bool
looksLikeCheck name = any (`T.isInfixOf` T.toLower (lastPart name))
    ["login", "permission", "auth", "staff", "superuser", "passes", "admin", "token", "access", "dispatch"]

-- | Whether a patch may change who counts as logged in or whether a check runs.
isTampering :: Patch -> Bool
isTampering patch = maybe False isCritical (patchName patch) || case patchOf patch of
    Outside "django.conf.settings" -> maybe True (\n -> any (`T.isPrefixOf` n) ["AUTH", "INSTALLED", "LOGIN", "MIDDLEWARE", "REST", "ROOT", "SESSION"]) (patchName patch)
    Outside d -> any ((d <> ".") `isIn`) ["builtins", "functools"] || (d <> ".") `isIn` "django" && not (any ((d <> ".") `isIn`) ["django.contrib.admin", "django.db"])
        || (d <> ".") `isIn` "rest_framework" && not ((d <> ".") `isIn` "rest_framework.authtoken")
    Unknown -> True
    _ -> False

-- | Whether a dotted name leads into a package.
isIn :: Text -> Text -> Bool
name `isIn` package = (package <> ".") `T.isPrefixOf` name

accessOf :: Site -> Alternative -> Access
accessOf site view
    | any isTampering (patches (project site)) = Claimed [n | Proven n <- [found]]
    | otherwise = found
  where
    found = decide (map (uncurry (judge site)) (wrappers view) ++ case code view of
        InProject m s | Function {} <- statement s -> ofFunction site m s
                      | otherwise -> ofClass site (options view) m s
        FromLibrary n -> [ofLibraryClass n]
        NotFollowed -> [])

-- | The verdict on a decorator.
judge :: Site -> PythonModule -> Expr -> Verdict
judge site m d = case shape d of
    Call f arguments -> verdict f (calledName site m f) arguments
    _ -> verdict d (calledName site m d) []
  where
    verdict f name arguments
        | name `elem` ["django.contrib.auth.decorators.login_required", "django.contrib.admin.views.decorators.staff_member_required"]
        , null [() | Positional _ <- arguments] = Checks (lastPart name)
        | name == "django.contrib.auth.decorators.permission_required", Positional v : _ <- arguments, isPermission v = Checks (lastPart name)
        | name `elem` map ("django.contrib.auth.decorators." <>) ["login_required", "permission_required", "user_passes_test"] = Doubt name
        | name `isIn` "django" || name `isIn` "rest_framework" = Passes
        | otherwise = Doubt (if T.null name then T.intercalate "/" (map (qualifiedName (project site)) (targets (project site) m f)) else name)

-- | Whether a value demands at least one permission. Everybody has all of none.
isPermission :: Expr -> Bool
isPermission v = case shape v of
    Str t -> not (T.null t)
    Collection _ vs -> not (null vs) && all isPermission vs
    _ -> False

ofFunction :: Site -> PythonModule -> Stmt -> [Verdict]
ofFunction site m s = case break isInterface (decorators (statement s)) of
    (outer, _ : inner) -> map (judge site m) outer ++ case break isPermissions inner of
        (between, d : _) | not (any isDoubt (map (judge site m) between)), Call _ [Positional v] <- shape d -> [ofPermissions site m v]
                         | otherwise -> [Doubt "permission_classes"]
        (_, []) -> [ofDefaultPermissions site] ++ map (judge site m) inner
    (ds, []) -> map (judge site m) ds
  where
    isInterface d = case shape d of { Call f _ -> calledName site m f == "rest_framework.decorators.api_view"; _ -> False }
    isPermissions d = case shape d of { Call f _ -> lastPart (calledName site m f) == "permission_classes"; _ -> False }

isDoubt :: Verdict -> Bool
isDoubt v = case v of { Doubt _ -> True; _ -> False }

-- | The verdicts on a class and its ancestors, in the order in which they get a request.
ofClass :: Site -> [Argument] -> PythonModule -> Stmt -> [Verdict]
ofClass site arguments m s = [Doubt ("as_view(" <> n <> ")") | Named n _ <- arguments, n `elem` configuration]
    -- These take part in making the class, so they come before everything in it.
    ++ [Doubt "metaclass" | Own m' s' <- family, Named "metaclass" e <- bases (statement s'), T.null (calledName site m' e)]
    ++ [Doubt n | Own m' s' <- family, n <- ["__init_subclass__", "__new__"], n `Map.member` classBindings m' s']
    ++ concatMap ofAncestor family
  where
    family = Own m s : ancestors (project site) m s
    configuration = ["permission_classes", "permission_required", "dispatch"]
    ofAncestor ancestor = case ancestor of
        Own m' s' -> concatMap (ofDecorator m') (classDecorators (statement s')) ++ ofBody m' s'
            ++ [Doubt (className (statement s')) | isPatched m' s']
        Library n
            | n == "django.contrib.auth.mixins.PermissionRequiredMixin" -> [if demandsPermission then Checks (lastPart n) else Doubt n]
            | n `isIn` "rest_framework", not ("Mixin" `T.isSuffixOf` n) -> [ofInterface site family, Ends]
            | otherwise -> [ofLibraryClass n]
        Hidden -> [Doubt "?"]
    ofDecorator m' d = case shape d of
        Call f (Positional v : rest) | calledName site m' f == "django.utils.decorators.method_decorator" ->
            if or [True | Named "name" (Expr _ (Str "dispatch")) <- rest] then map (judge site m') (listed v) else []
        _ -> case judge site m' d of
            Doubt n | T.any (== '.') n, n == calledName site m' (called d) -> [Passes]      -- another library
            v -> [v]
    called d = case shape d of { Call f _ -> f; _ -> d }
    listed v = case shape v of { Collection _ vs -> vs; _ -> [v] }
    -- Methods that run before the check or in its place.
    ofBody m' s' = concat
        [ case found of
            [Definition f@(Stmt _ Function {})] | n == "dispatch" ->
                concat [map (judge site m') (listed v) | Call g [Positional v] <- map shape (decorators (statement f))
                                                       , calledName site m' g == "django.utils.decorators.method_decorator"] ++ [doubt]
            _ -> [doubt]
        | (n, found) <- Map.toList (classBindings m' s'), n `elem` gates, let doubt = Doubt n ]
    gates = [ "dispatch", "as_view", "setup", "handle_no_permission", "has_permission", "get_permission_required"
            , "__getattribute__", "__getattr__" ]
    isPatched m' s' = or [True | Patch { patchOf = Object p n } <- patches (project site), p == modulePath m', n == className (statement s')]
    demandsPermission = case concat [take 1 [found] | Own m' s' <- family, Just found <- [Map.lookup "permission_required" (classBindings m' s')]] of
        [Value v] : _ -> isPermission v
        _ -> False

ofLibraryClass :: Text -> Verdict
ofLibraryClass n
    | n == "django.contrib.auth.mixins.LoginRequiredMixin" = Checks (lastPart n)
    | n `elem` ["django.contrib.auth.views.PasswordChangeView", "django.contrib.auth.views.PasswordChangeDoneView"] = Checks (lastPart n)
    | n == "django.contrib.auth.mixins.UserPassesTestMixin" = Doubt n
    | n `isIn` "django" || n `isIn` "rest_framework" = if "Mixin" `T.isSuffixOf` n then Passes else Ends
    | otherwise = Doubt n

-- * Django REST framework

-- | The verdict on a class of a programming interface, which asks its permission_classes.
ofInterface :: Site -> [Ancestor] -> Verdict
ofInterface site family
    | n : _ <- [n | (m, s) <- own, n <- Map.keys (classBindings m s), n `elem` gates] = Doubt n
    | v : _ <- filter (not . isCheck) perMethod = case v of { Passes -> Doubt "permission_classes"; _ -> v }
    | otherwise = case [found | (m, s) <- own, Just found <- [(,) m <$> Map.lookup "permission_classes" (classBindings m s)]] of
        (m, [Value v]) : _ -> ofPermissions site m v
        _ : _ -> Doubt "permission_classes"
        [] | n : _ <- [n | Library n <- family, not (n `isIn` "rest_framework"), not (n `isIn` "django")] -> Doubt n
           | otherwise -> ofDefaultPermissions site
  where
    own = [(m, s) | Own m s <- family]
    gates = ["get_permissions", "check_permissions", "initial", "initialize_request", "dispatch", "as_view", "permission_denied"]
    isCheck v = case v of { Checks _ -> True; _ -> False }
    -- As in @action(permission_classes=[AllowAny]).
    perMethod = [ ofPermissions site m v | (m, s) <- own, Stmt _ Function { decorators = ds } <- classBody (statement s)
                , Expr _ (Call _ arguments) <- ds, Named "permission_classes" v <- arguments ]

-- | The verdict on a list of permissions, of which each must agree. It must be written out.
ofPermissions :: Site -> PythonModule -> Expr -> Verdict
ofPermissions site m v = case shape v of
    Collection _ items -> ofNames [if T.null n then "?" else n | i <- items, let n = nameOf i]
    _ -> Doubt "permission_classes"
  where
    nameOf i = case shape i of
        Str t -> t
        _ -> case calledName site m i of
            "" -> T.intercalate "/" (map (qualifiedName (project site)) (targets (project site) m i))
            n -> n

ofNames :: [Text] -> Verdict
ofNames names
    | n : _ <- filter (`elem` strict) names = Checks (lastPart n)
    | n : _ <- filter (/= "rest_framework.permissions.AllowAny") names = Doubt n
    | otherwise = Passes
  where
    strict = map ("rest_framework.permissions." <>)
        [ "IsAuthenticated", "IsAdminUser", "DjangoModelPermissions", "DjangoObjectPermissions"
        -- These two let everybody read.
        , "IsAuthenticatedOrReadOnly", "DjangoModelPermissionsOrAnonReadOnly" ]

-- | The permissions in the settings, in which all modules with settings must agree.
ofDefaultPermissions :: Site -> Verdict
ofDefaultPermissions site = case concatMap verdicts (settingModules site) of
    [] -> Passes
    found | v : _ <- filter isPassing found -> v
          | v : _ <- filter isDoubt found -> v
          | otherwise -> head found
  where
    isPassing v = case v of { Passes -> True; _ -> False }
    verdicts m = concatMap (ofBinding m) (Map.findWithDefault [] "REST_FRAMEWORK" (scope m))
    ofBinding m b = case b of
        Value (Expr _ (Dict entries)) -> case permissionsIn entries of
            [] | all isText (map fst entries) -> [Passes]
            [v] | all isText (map fst entries) -> [ofPermissions site m v]
            _ -> [Doubt "REST_FRAMEWORK"]
        Added (Expr _ (Dict entries)) | all isText (map fst entries) -> map (ofPermissions site m) (permissionsIn entries)
        _ -> [Doubt "REST_FRAMEWORK"]
    permissionsIn entries = [v | (Just (Expr _ (Str "DEFAULT_PERMISSION_CLASSES")), v) <- entries]
    isText key = case shape <$> key of { Just (Str _) -> True; _ -> False }
