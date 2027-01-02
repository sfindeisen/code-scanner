{-# LANGUAGE OverloadedStrings #-}
-- | What can be told about a view: which requests it takes, who may send them and
-- whether it changes anything.
module Django.Facts (Facts (..), Methods (..), factsOf) where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Django.Access
import Django.Site
import Django.Views
import Language.Python.Project
import Language.Python.Syntax

data Facts = Facts
    { httpMethods :: Methods
    , access :: Access
    , isExempt :: Bool              -- ^ from the protection against forged requests
    , mayChange :: Bool             -- ^ whether it takes requests that change data, or has code that does
    }

-- | The HTTP methods that the code mentions, and whether it may take others.
data Methods = Methods { mentioned :: [Text], isOpen :: Bool }
    deriving (Eq, Show)

-- | The facts that hold whichever of the alternatives runs.
factsOf :: Site -> View -> Facts
factsOf site view = Facts
    { httpMethods = Methods (filter (`elem` concatMap mentioned methods) knownMethods) (any isOpen methods)
    , access = case (found, [() | Claimed _ <- found]) of
        (Proven n : _, []) -> Proven n
        _ -> Claimed (nubOrd (concat [ns | Claimed ns <- found] ++ [n | Proven n <- found] ++ concatMap asksForUser used))
    , isExempt = any (exempts site) (alternatives view)
    , mayChange = any (any (/= "GET") . mentioned) methods || any changesData used
    }
  where
    methods = map (methodsOf site) (alternatives view)
    found = map (accessOf site) (alternatives view)
    used = map (usesOf site) (alternatives view)

knownMethods :: [Text]
knownMethods = ["GET", "POST", "PUT", "PATCH", "DELETE"]

exempts :: Site -> Alternative -> Bool
exempts site view = or [isExemption m d | (m, d) <- wrappers view ++ own]
  where
    own = case code view of
        InProject m s -> case statement s of
            Function { decorators = ds } -> map ((,) m) ds
            _ -> [(m', v) | (m', s') <- family site m s, d <- onClass s', v <- applied d]
        _ -> []
    onClass s = classDecorators (statement s) ++ concat [decorators f | Stmt _ f@Function {} <- classBody (statement s)]
    applied d = case shape d of { Call _ (Positional v : _) -> [v]; _ -> [d] }
    isExemption m d = or ["django.views.decorators.csrf.csrf_exempt" == qualifiedName (project site) t | t <- targets (project site) m d]

-- | A class and its ancestors in the project.
family :: Site -> PythonModule -> Stmt -> [(PythonModule, Stmt)]
family site m s = (m, s) : [(m', s') | Own m' s' <- ancestors (project site) m s]

-- * HTTP methods

methodsOf :: Site -> Alternative -> Methods
methodsOf site view = case code view of
    _ | actions@(_ : _) <- [k | Positional (Expr _ (Dict entries)) <- options view, (k, _) <- entries] ->
        let constant = [T.toUpper t | Just (Expr _ (Str t)) <- actions]
        in Methods constant (length constant < length actions)
    FromLibrary n -> maybe (Methods [] True) (`Methods` False) (methodsOfClass n)
    InProject m s -> case statement s of
        Function { decorators = ds, functionBody = body } -> ofFunction m ds body
        Class {} -> ofClass m s
        _ -> Methods [] True
    NotFollowed -> Methods [] True
  where
    -- Only Django itself is known to refuse the other methods.
    ofFunction m ds body = case concatMap (restriction m) ds of
        allowed : _ | all (isLibrary m) (map snd (wrappers view) ++ ds) -> Methods allowed False
                    | otherwise -> Methods allowed True
        [] -> Methods (expected body) True
    restriction m d = case shape d of
        Call f (Positional v : _) | calledName site m f `elem` ["django.views.decorators.http.require_http_methods", "rest_framework.decorators.api_view"]
                                  , Just names <- constants v -> [map T.toUpper names]
        _ -> case calledName site m d of
            "django.views.decorators.http.require_POST" -> [["POST"]]
            "django.views.decorators.http.require_GET" -> [["GET"]]
            "django.views.decorators.http.require_safe" -> [["GET"]]
            _ -> []
    isLibrary m d = not (T.null (calledName site m (case shape d of { Call f _ -> f; _ -> d })))
    expected body = ["GET" | mentionsAny] ++ compared ++ ["POST" | readsForm]
      where
        used = everyExpression (concatMap ownExpressions (everyStatement body))
        compared = [t | e <- used, Compare (Expr _ (Attribute _ "method")) others <- [shape e]
                      , (_, v) <- others, Expr _ (Str t) <- everyExpression [v], t `elem` knownMethods]
        readsForm = or [True | e <- used, Attribute (Expr _ (Name "request")) n <- [shape e], n `elem` ["POST", "FILES"]]
        mentionsAny = readsForm || not (null compared)
    ofClass m s
        | values : _ <- [vs | (m', c) <- own, let vs = classValues "http_method_names" m' c, not (null vs)] = case mapM constants values of
            Just names -> Methods (map T.toUpper (concat names)) overrides
            Nothing -> Methods (handled ++ concat known) True
        | otherwise = Methods (handled ++ concat known) (overrides || null known || any isNothing' (map methodsOfClass libraries))
      where
        own = family site m s
        bound = Set.unions [Map.keysSet (classBindings m' c) | (m', c) <- own]
        lineage = ancestors (project site) m s
        libraries = [n | Library n <- lineage]
        known = [ms | Just ms <- map methodsOfClass libraries]
        isNothing' = maybe True (const False)
        handled = [T.toUpper n | n <- Set.toList bound, T.toUpper n `elem` knownMethods]
            ++ concat [ms | any ("ViewSet" `T.isSuffixOf`) libraries, (n, ms) <- actionMethods, n `Set.member` bound]
        overrides = or [True | Hidden <- lineage] || or [True | (m', c) <- own, Named "metaclass" e <- bases (statement c), T.null (calledName site m' e)]
            || any (`Set.member` bound) ["dispatch", "http_method_not_allowed", "as_view", "__getattr__", "__getattribute__"]
    actionMethods =
        [ ("list", ["GET"]), ("retrieve", ["GET"]), ("create", ["POST"]), ("update", ["PUT"])
        , ("partial_update", ["PATCH"]), ("destroy", ["DELETE"]) ]
    constants v = case shape v of
        Collection _ items -> concat <$> mapM constants items
        Str t -> Just [t]
        _ -> Nothing

-- | The HTTP methods that a class of Django or of Django REST framework handles itself.
methodsOfClass :: Text -> Maybe [Text]
methodsOfClass name
    | isOfFramework = Just (Map.findWithDefault [] (lastPart name) table)
    | otherwise = Nothing
  where
    isOfFramework = any (`T.isPrefixOf` name) ["django.views.", "django.contrib.auth.", "rest_framework."]
    table = Map.fromList [(c, T.words methods) | (methods, names) <- handlers, c <- T.words names]
    handlers =
        [ ("GET", "TemplateView RedirectView ListView DetailView ArchiveIndexView YearArchiveView MonthArchiveView \
            \DayArchiveView DateDetailView ListModelMixin RetrieveModelMixin ListAPIView RetrieveAPIView ReadOnlyModelViewSet")
        , ("GET POST", "FormView CreateView UpdateView DeleteView LoginView PasswordChangeView PasswordResetView \
            \PasswordResetConfirmView ListCreateAPIView")
        , ("POST", "LogoutView CreateModelMixin CreateAPIView")
        , ("PUT PATCH", "UpdateModelMixin UpdateAPIView")
        , ("DELETE", "DestroyModelMixin DestroyAPIView")
        , ("GET PUT PATCH", "RetrieveUpdateAPIView")
        , ("GET DELETE", "RetrieveDestroyAPIView")
        , ("GET PUT PATCH DELETE", "RetrieveUpdateDestroyAPIView")
        , ("GET POST PUT PATCH DELETE", "ModelViewSet") ] :: [(Text, Text)]

-- * What the code does

-- | What suggests a check of who sends the request, and whether data may change.
data Uses = Uses { asksForUser :: [Text], changesData :: Bool }

-- | What a view and the functions of the project that it calls do.
usesOf :: Site -> Alternative -> Uses
usesOf site view = case code view of
    InProject m s ->
        let reached = called Set.empty (if isClass s then family site m s else [(m, s)])
            found = concatMap (expressions . snd) reached
            checks = [ name | (m', Stmt _ Function { decorators = ds }) <- drop 1 reached, d <- ds
                     , name <- map (qualifiedName (project site)) (targets (project site) m' (case shape d of { Call f _ -> f; _ -> d })), looksLikeCheck name ]
        in Uses (nubOrd checks ++ ["request.user" | any isUser found]) (any isChange found)
    _ -> Uses [] False
  where
    isClass s = case statement s of { Class {} -> True; _ -> False }
    expressions s = everyExpression (concatMap ownExpressions (everyStatement [s]))
    -- Each function once, and no more than a view can reasonably need.
    called seen queue = case queue of
        (m, s) : rest | Set.size seen < 200 -> (m, s) : called (Set.union seen (Set.fromList (map fst new))) (rest ++ concatMap snd new)
          where new = Map.toList $ Map.fromList
                    [ (t, fs) | Expr _ (Call f _) <- expressions s, t@(Object _ _) <- targets (project site) m f, t `Set.notMember` seen
                              , let fs = [d | d@(_, Stmt _ Function {}) <- definitions (project site) t], not (null fs) ]
        _ -> queue
    isUser e = case shape e of
        Attribute (Expr _ inner) "user" -> isRequest inner
        Attribute _ n -> n `elem` ["is_authenticated", "is_anonymous", "is_staff", "is_superuser", "has_perm", "has_perms"]
        _ -> False
    isRequest inner = case inner of
        Name "request" -> True
        Attribute (Expr _ (Name "self")) "request" -> True
        _ -> False
    isChange e = case shape e of
        -- Dictionaries have an update, too, but other arguments.
        Call (Expr _ (Attribute _ "update")) arguments -> not (null arguments) && null [() | Positional _ <- arguments]
        Call (Expr _ (Attribute _ n)) _ -> n `elem`
            [ "save", "delete", "create", "bulk_create", "bulk_update", "get_or_create", "update_or_create", "execute"
            , "executemany", "asave", "adelete", "acreate", "aupdate", "abulk_create", "abulk_update", "aget_or_create", "aupdate_or_create" ]
        _ -> False
