{-# LANGUAGE OverloadedStrings #-}
-- | The models of a Django project and how they relate.
module Django.Models
    ( Field (..), Model (..), Relation (..), importance, isAbstract, modelsOf ) where

import Data.List (nubBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Django.Site
import Language.Python.Project
import Language.Python.Syntax hiding (Field)

data Model = Model
    { modelApp :: !Text
    , modelName :: !Text
    , modelPath :: !FilePath
    , modelLine :: !Int
    , modelTraits :: [Text]         -- ^ abstract, proxy or unmanaged
    , modelParents :: [Text]        -- ^ the models that it extends, except for Django's own base
    , modelFields :: [Field]        -- ^ including those of abstract parents in the project
    , modelDoc :: Maybe Text
    } deriving (Eq, Show)

data Field = Field { fieldName :: !Text, fieldType :: !Text, fieldRelation :: Maybe Relation }
    deriving (Eq, Show)

data Relation = Relation { relationKind :: !Text, relatedModel :: !Text, onDelete :: Maybe Text }
    deriving (Eq, Show)

isAbstract :: Model -> Bool
isAbstract = elem "abstract" . modelTraits

modelsOf :: Site -> [Model]
modelsOf site = sortOn (\m -> (modelApp m, modelPath m, modelLine m))
    [ makeModel site m s | m <- codeModules (project site), s <- topLevel m, isModel site m s ]

isModel :: Site -> PythonModule -> Stmt -> Bool
isModel site m s = any (either isModelClass (const False)) (ancestors (project site) m s)

-- | Whether a class outside the project is a model. By convention, models are in a
-- module called "models", next to some helpers.
isModelClass :: Text -> Bool
isModelClass name
    | "django.db.models" `T.isPrefixOf` name = name `elem` ["django.db.models.Model", "django.db.models.base.Model"]
    | name `elem` ["django.contrib.auth.base_user.AbstractBaseUser", "django.contrib.gis.db.models.Model"] = True
    | "django.forms." `T.isPrefixOf` name = False
    | otherwise = "models" `elem` drop 1 (reverse parts)
        && ("Abstract" `T.isPrefixOf` own || not (any (`T.isSuffixOf` own) ["Manager", "QuerySet", "Mixin", "Choices", "Field", "Form"]))
  where
    parts = T.splitOn "." name
    own = last parts

makeModel :: Site -> PythonModule -> Stmt -> Model
makeModel site m s = Model
    { modelApp = app
    , modelName = name
    , modelPath = modulePath m
    , modelLine = stmtLine s
    , modelTraits = [trait | (option, value, trait) <- traits, meta option == Just value]
    , modelParents = mapMaybe parent (baseExpressions s)
    , modelFields = nubBy (\a b -> fieldName a == fieldName b) allFields
    , modelDoc = documentation s
    }
  where
    app = labelAt site (modulePath m)
    name = className (statement s)
    allFields = concat [fieldsOf site owner m' s' | (m', s') <- (m, s) : abstractParents]
    owner = app <> "." <> name
    abstractParents = [(m', s') | Right (m', s') <- ancestors (project site) m s, metaOption "abstract" s' == Just "True"]
    meta option = metaOption option s
    traits = [("abstract", "True", "abstract"), ("proxy", "True", "proxy"), ("managed", "False", "unmanaged")]
    parent e = do
        t <- target (project site) m e
        case t of
            Outside o | isModelClass o, o /= "django.db.models.Model" -> Just (shortName o)
            Object p n | Just (m', s') <- definitions (project site) t, isModel site m' s' -> Just (labelAt site p <> "." <> n)
            _ -> Nothing

-- | The label of the app around a file, or its package if there is none.
labelAt :: Site -> FilePath -> Text
labelAt site path = maybe (dottedName (project site) path) appLabel (appOf site path)

baseExpressions :: Stmt -> [Expr]
baseExpressions s = case statement s of
    Class { bases = arguments } -> [e | Positional e <- arguments]
    _ -> []

-- | A True or False in the inner class Meta of a model. It is not inherited.
metaOption :: Text -> Stmt -> Maybe Text
metaOption option s = listToMaybe
    [ value | Class { classBody = body } <- [statement s], inner <- body
    , Class { className = "Meta" } <- [statement inner], Expr _ (Constant value) <- classValues option inner ]

fieldsOf :: Site -> Text -> PythonModule -> Stmt -> [Field]
fieldsOf site owner m s = mapMaybe field
    [ (n, v) | Class { classBody = body } <- [statement s], part <- body, (n, v) <- assignedIn (statement part) ]
  where
    assignedIn part = case part of
        Assign [Expr _ (Name n)] v -> [(n, v)]
        AnnotatedAssign (Expr _ (Name n)) _ (Just v) -> [(n, v)]
        _ -> []
    field (n, Expr _ (Call constructor arguments)) = do
        t <- target (project site) m constructor
        let own = lastOf (qualifiedName (project site) t)
            inherited = case definitions (project site) t of
                Just (m', s') -> map (lastOf . either id (className . statement . snd)) (ancestors (project site) m' s')
                Nothing -> []
        if any isFieldName (own : inherited)
            then Just (Field n own (relation (own : inherited) arguments)) else Nothing
    field _ = Nothing
    relation names arguments = do
        kindOf <- listToMaybe (mapMaybe relationOf names)
        let other = listToMaybe ([e | Named "to" e <- arguments] ++ [e | Positional e <- take 1 arguments])
            deletion = listToMaybe ([lastOf n | Named "on_delete" e <- arguments, Just n <- [nameOf e]]
                ++ [lastOf n | Positional e <- take 1 (drop 1 arguments), Just n <- [nameOf e]])
        Just (Relation kindOf (maybe "?" (reference site owner m) other) (if kindOf == "many-to-many" then Nothing else deletion))
    nameOf e = qualifiedName (project site) <$> target (project site) m e

lastOf :: Text -> Text
lastOf = T.takeWhileEnd (/= '.')

isFieldName :: Text -> Bool
isFieldName n = "Field" `T.isSuffixOf` n || isJust (relationOf n)

relationOf :: Text -> Maybe Text
relationOf n = lookup n
    [ ("ForeignKey", "many-to-one"), ("TreeForeignKey", "many-to-one"), ("ParentalKey", "many-to-one")
    , ("OneToOneField", "one-to-one"), ("ManyToManyField", "many-to-many")
    , ("ParentalManyToManyField", "many-to-many"), ("TreeManyToManyField", "many-to-many") ]

-- | The name of the model that the first argument of a relation stands for.
reference :: Site -> Text -> PythonModule -> Expr -> Text
reference site owner m e = case shape e of
    Str "self" -> owner
    Str s | T.any (== '.') s -> s
          | otherwise -> T.takeWhile (/= '.') owner <> "." <> s
    Attribute _ "AUTH_USER_MODEL" -> user
    Call f _ | Just t <- target (project site) m f, lastOf (qualifiedName (project site) t) == "get_user_model" -> user
    _ -> case target (project site) m e of
        Just t@(Object p n)
            | isJust (definitions (project site) t) -> labelAt site p <> "." <> n
            | Just m' <- located (project site) t, [v] <- valuesOf m' n, not (isName v) -> reference site owner m' v
        Just (Outside n) -> shortName n
        _ -> "?"
  where
    user = fromMaybe "auth.User" (listToMaybe (stringSetting site "AUTH_USER_MODEL"))
    isName v = case shape v of { Name _ -> True; Attribute _ _ -> True; _ -> False }

-- | A model outside the project by app and name, as in "auth.User".
shortName :: Text -> Text
shortName name = case T.stripPrefix "django.contrib." name of
    Just rest -> T.intercalate "." (filter (`notElem` ["models", "base_user"]) (T.splitOn "." rest))
    Nothing -> T.intercalate "." (filter (/= "models") (T.splitOn "." name))

-- | How much of the application depends on each model: how many other models refer to
-- it, and how many modules import it. Sorted, the most important first; a relation
-- says more than an import.
importance :: Site -> [Model] -> [(Model, Int, Int)]
importance site models = sortOn (\(m, relations, uses) -> Down (relations * 10 + uses, modelName m))
    [ (m, count key referrers, count (modelPath m, modelName m) importers)
    | m <- models, not (isAbstract m), let key = T.toLower (modelApp m <> "." <> modelName m) ]
  where
    count :: Ord k => k -> Map k Int -> Int
    count = Map.findWithDefault 0
    tally keys = Map.fromListWith (+) [(k, 1) | k <- keys]
    referrers = tally
        [ other | m <- models, not (isAbstract m), let own = T.toLower (modelApp m <> "." <> modelName m)
        , other <- Set.toList (Set.fromList [T.toLower (relatedModel r) | Field _ _ (Just r) <- modelFields m]), other /= own ]
    importers = tally
        [ (p, n) | m <- codeModules (project site), Object p n <- Set.toList (Set.fromList (importedNames (project site) m)), p /= modulePath m ]

-- | The first paragraph of a docstring.
documentation :: Stmt -> Maybe Text
documentation s = case body of
    Stmt _ (ExprStmt (Expr _ (Str t))) : _ | words' <- firstParagraph t, not (T.null words') -> Just words'
    _ -> Nothing
  where
    body = case statement s of
        Class { classBody = b } -> b
        Function { functionBody = b } -> b
        _ -> []
    firstParagraph = T.unwords . T.words . fst . T.breakOn "\n\n" . T.strip . T.unlines . map T.stripEnd . T.lines
