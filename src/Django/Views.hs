{-# LANGUAGE OverloadedStrings #-}
-- | What can be told about a view: who may use it, and for what.
module Django.Views (Facts (..), View (..), describeExpression, factsOf, isWriting, viewOf) where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Django.Site
import Language.Python.Project
import Language.Python.Syntax

data View = View
    { viewName :: !Text
    , viewCode :: Maybe (PythonModule, Stmt)    -- ^ its class or function, if it is in the project
    , viewWrappers :: [Text]                    -- ^ decorators applied in the URL configuration
    , viewActions :: [Text]                     -- ^ HTTP methods that it assigns to actions of a view set
    }

-- | Read the second argument of path().
viewOf :: Site -> PythonModule -> Expr -> View
viewOf site m e = case shape e of
    Call (Expr _ (Attribute c "as_view")) arguments ->
        (named c) { viewActions = [T.toUpper a | Positional (Expr _ (Dict entries)) <- arguments, (Just (Expr _ (Str a)), _) <- entries] }
    Call wrapper [Positional inner] -> wrapped wrapper inner
    Str dotted | Just t <- locate (project site) m dotted -> fromTarget t
    _ -> named e
  where
    named v = maybe (View (describeExpression site m v) Nothing [] []) fromTarget (target (project site) m v)
    fromTarget t = View (qualifiedName (project site) t) (definitions (project site) t) [] []
    wrapped wrapper inner = view { viewWrappers = wrapperName : viewWrappers view }
      where
        view = viewOf site m inner
        wrapperName = describeExpression site m (case shape wrapper of { Call f _ -> f; _ -> wrapper })

-- | A short text for an expression: the name that it refers to or calls.
describeExpression :: Site -> PythonModule -> Expr -> Text
describeExpression site m e = case shape e of
    Call f _ -> describeExpression site m f <> "(...)"
    Attribute v n | Nothing <- found -> describeExpression site m v <> "." <> n
    Lambda _ _ -> "lambda"
    _ -> fromMaybe "..." found
  where found = qualifiedName (project site) <$> target (project site) m e

data Facts = Facts
    { httpMethods :: [Text]         -- ^ in a fixed order; none if the code does not tell
    , accessChecks :: [Text]        -- ^ the decorators, base classes and attributes that restrict access
    , isExempt :: Bool              -- ^ from the protection against forged requests
    }

isWriting :: Facts -> Bool
isWriting = any (`elem` ["POST", "PUT", "PATCH", "DELETE"]) . httpMethods

factsOf :: Site -> View -> Facts
factsOf site view = case viewCode view of
    Nothing -> Facts (inOrder (viewActions view ++ methodsOfClass (viewName view))) (filter isCheck (viewWrappers view)) exemptByUrl
    Just (m, s) -> Facts
        { httpMethods = inOrder (if null (viewActions view) then methodsOf site m s else viewActions view)
        , accessChecks = nub (map lastOf (filter isCheck (viewWrappers view)) ++ checksOf site m s)
        , isExempt = exemptByUrl || "csrf_exempt" `elem` map fst (decoratorsOf site m s)
        }
  where
    exemptByUrl = "csrf_exempt" `elem` map lastOf (viewWrappers view)
    inOrder found = filter (`elem` found) knownMethods

knownMethods :: [Text]
knownMethods = ["GET", "POST", "PUT", "PATCH", "DELETE"]

lastOf :: Text -> Text
lastOf = T.takeWhileEnd (/= '.')

-- | The names and arguments of decorators, also of those that method_decorator applies.
decoratorsOf :: Site -> PythonModule -> Stmt -> [(Text, [Expr])]
decoratorsOf site m s = case statement s of
    Function { decorators = ds } -> concatMap applied ds
    Class { classDecorators = ds, classBody = body } ->
        concatMap applied ds ++ concat [concatMap applied (decorators f) | Stmt _ f@Function {} <- body, functionName f == "dispatch"]
    _ -> []
  where
    applied d = case shape d of
        Call f arguments
            | nameOf f == "method_decorator" -> concat [concatMap applied (listed v) | Positional v <- take 1 arguments]
            | otherwise -> [(nameOf f, map argumentValue arguments)]
        _ -> [(nameOf d, [])]
    nameOf = lastOf . describeExpression site m
    listed v = case shape v of { Collection _ vs -> vs; _ -> [v] }

-- * HTTP methods

methodsOf :: Site -> PythonModule -> Stmt -> [Text]
methodsOf site m s = case statement s of
    Function { functionBody = body } -> case concatMap fromDecorator (decoratorsOf site m s) of
        [] -> let used = everyExpression (concatMap ownExpressions (everyStatement body))
                  compared = [t | e <- used, Compare (Expr _ (Attribute _ "method")) others <- [shape e]
                                , (_, v) <- others, Expr _ (Str t) <- everyExpression [v], t `elem` knownMethods]
                  readsForm = or [True | e <- used, Attribute (Expr _ (Name "request")) n <- [shape e], n `elem` ["POST", "FILES"]]
              in if null compared && not readsForm then [] else "GET" : compared ++ ["POST" | readsForm]
        found -> found
    Class {} -> case concat [listed v | (_, c) <- family, v <- take 1 (classValues "http_method_names" c)] of
        [] -> concat [handlers c | (_, c) <- family] ++ concat [methodsOfClass c | Left c <- ancestors (project site) m s]
        allowed -> map T.toUpper allowed
    _ -> []
  where
    family = (m, s) : [found | Right found <- ancestors (project site) m s]
    fromDecorator (name, arguments) = case name of
        "require_POST" -> ["POST"]
        "require_GET" -> ["GET"]
        "require_safe" -> ["GET"]
        "require_http_methods" -> concatMap listed (take 1 arguments)
        "api_view" -> concatMap listed (take 1 arguments)
        _ -> []
    listed v = [t | Expr _ (Str t) <- everyExpression [v]]
    isViewSet = or [True | Left c <- ancestors (project site) m s, "ViewSet" `T.isSuffixOf` c]
    handlers c = concat
        [ if T.toUpper n `elem` knownMethods then [T.toUpper n] else if isViewSet then actionMethods n else []
        | Class { classBody = body } <- [statement c], Stmt _ Function { functionName = n } <- body ]
    actionMethods n = Map.findWithDefault [] n $ Map.fromList
        [ ("list", ["GET"]), ("retrieve", ["GET"]), ("create", ["POST"]), ("update", ["PUT"])
        , ("partial_update", ["PATCH"]), ("destroy", ["DELETE"]) ]

-- | The HTTP methods that classes of Django and of Django REST framework handle.
methodsOfClass :: Text -> [Text]
methodsOfClass name = Map.findWithDefault [] (lastOf name) $ Map.fromList
    [ (c, T.words methods) | (methods, classes) <- table, c <- T.words classes ]
  where
    table =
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

-- * Access

-- | Whether a decorator or a base class restricts access, judging by its name.
isCheck :: Text -> Bool
isCheck name = any (`T.isInfixOf` T.toLower (lastOf name))
    ["login", "permission", "auth", "staff", "superuser", "user_passes", "userpasses", "admin", "token", "access"]
    && not (any (`T.isInfixOf` T.toLower name) ["exempt", "notrequired", "not_required", "anonymous"])

-- | What restricts access to a view. Code that looks at who sends the request counts
-- as "request.user", because it usually does so for this purpose.
checksOf :: Site -> PythonModule -> Stmt -> [Text]
checksOf site m s = nub $ concat
    [ [name | (m', s') <- family, (name, _) <- decoratorsOf site m' s', isCheck name, name /= "permission_classes"]
    , [name | Left c <- lineage, let name = lastOf c, isCheck name && isMixin name || name == "PasswordChangeView"]
    , [className (statement s') | (_, s') <- drop 1 family, let name = className (statement s'), isCheck name, isMixin name]
    , permissions
    , nub [if n `elem` userChecks then "request.user" else n | n <- mentioned, n `elem` userChecks || isCheck n] ]
  where
    lineage = ancestors (project site) m s
    family = (m, s) : [found | Right found <- lineage]
    isMixin name = any (`T.isSuffixOf` name) ["Mixin", "Required"]
    permissions = filter (/= "AllowAny") $ case concat own of
        [] | isRest -> concat [restNames v | (_, v) <- setting site "REST_FRAMEWORK"]
        found -> map lastOf found
    own = take 1 [ found | (m', s') <- family
                 , let found = [ describeExpression site m' v
                               | list <- classValues "permission_classes" s' ++ concat [vs | ("permission_classes", vs) <- decoratorsOf site m' s']
                               , (_, v) <- elements (project site) m' list ], not (null found) ]
    isRest = or [True | Left c <- lineage, "rest_framework" `T.isPrefixOf` c] || "api_view" `elem` map fst (decoratorsOf site m s)
    restNames v = [ lastOf t | Dict entries <- [shape v], (Just (Expr _ (Str "DEFAULT_PERMISSION_CLASSES")), names) <- entries
                             , Expr _ (Str t) <- everyExpression [names] ]
    userChecks = ["is_authenticated", "is_anonymous", "is_staff", "is_superuser", "has_perm", "has_perms", "user"]
    -- The attributes of a user, and decorators of the functions that the view calls.
    mentioned = mentions (3 :: Int) Set.empty [(m', bodyOf s') | (m', s') <- family]
    bodyOf s' = case statement s' of
        Function { functionBody = body } -> body
        Class { classBody = body } -> body
        _ -> []
    -- The attributes used in some code and in the functions of the project that it calls.
    mentions depth seen code = concatMap (attributes . snd) code ++
        if depth == 0 || null called then []
        else concat [map fst (decoratorsOf site m' f) | (_, (m', f)) <- called]
            ++ mentions (depth - 1) (Set.union seen (Set.fromList (map fst called))) [(m', bodyOf f) | (_, (m', f)) <- called]
      where
        expressions = everyExpression . concatMap ownExpressions . everyStatement
        attributes body = [ n | Expr _ (Attribute (Expr _ inner) n) <- expressions body
                          , n `elem` userChecks, n /= "user" || isRequest inner ]
        called = Map.toList $ Map.fromList
                 [ (t, (m'', f))
                 | (m', body) <- code, Expr _ (Call g _) <- expressions body
                 , Just t <- [target (project site) m' g], t `Set.notMember` seen
                 , Just (m'', f@(Stmt _ Function {})) <- [definitions (project site) t] ]
    isRequest inner = case inner of
        Name "request" -> True
        Attribute (Expr _ (Name "self")) "request" -> True
        _ -> False
