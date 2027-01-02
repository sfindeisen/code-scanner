{-# LANGUAGE OverloadedStrings #-}
-- | The models of a Django project and how they relate.
module Django.Models
    ( Field (..), Model (..), Relation (..), importance, isAbstract, modelsOf, possibleModels ) where

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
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

-- | A relation to a model. Several ones if the code does not tell which.
data Relation = Relation { relationKind :: !Text, relatedModels :: [Text], onDelete :: Maybe Text }
    deriving (Eq, Show)

isAbstract :: Model -> Bool
isAbstract = elem "abstract" . modelTraits

modelsOf :: Site -> [Model]
modelsOf site = sortOn (\m -> (modelApp m, modelPath m, modelLine m))
    [ makeModel site m s | m <- projectModules (project site), s <- classes m, isModel site m s ]

-- | Classes with the fields of a model that may be one, but have ancestors that are not clear.
possibleModels :: Site -> [(PythonModule, Stmt)]
possibleModels site =
    [ (m, s) | m <- projectModules (project site), s <- classes m, not (isModel site m s), or [True | Hidden <- ancestors (project site) m s]
    , or [True | found <- Map.elems (classBindings m s), Value (Expr _ (Call f _)) <- found, "django.db.models." `T.isPrefixOf` calledName site m f] ]

isModel :: Site -> PythonModule -> Stmt -> Bool
isModel site m s = or [isModelClass n | Library n <- ancestors (project site) m s]

-- | Whether a class outside the project is a model. By convention, models are in a
-- module called "models", next to some helpers.
isModelClass :: Text -> Bool
isModelClass name
    | name `elem` [ "django.db.models.Model", "django.db.models.base.Model", "django.contrib.gis.db.models.Model"
                  , "django.contrib.auth.base_user.AbstractBaseUser" ] = True
    | "django.db.models" `T.isPrefixOf` name = False
    | "django.forms." `T.isPrefixOf` name = False
    | otherwise = take 1 (drop 1 (reverse parts)) == ["models"]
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
    , modelParents = nubOrd (concatMap parent (baseExpressions s))
    , modelFields = nubOrdOn fieldName allFields
    , modelDoc = documentation s
    }
  where
    app = labelAt site (modulePath m)
    name = className (statement s)
    allFields = concat [fieldsOf site owner m' s' | (m', s') <- (m, s) : abstractParents]
    owner = app <> "." <> name
    abstractParents = [(m', s') | Own m' s' <- ancestors (project site) m s, metaOption "abstract" m' s' == Just "True"]
    meta option = metaOption option m s
    traits = [("abstract", "True", "abstract"), ("proxy", "True", "proxy"), ("managed", "False", "unmanaged")]
    parent e = concat
        [ case t of
            Outside o | isModelClass o, o /= "django.db.models.Model" -> [shortName o]
            Object p n | any (uncurry (isModel site)) (definitions (project site) t) -> [labelAt site p <> "." <> n]
            _ -> []
        | t <- targets (project site) m e ]

-- | The label of the app around a file, or its package if there is none.
labelAt :: Site -> FilePath -> Text
labelAt site path = maybe (dottedName (project site) path) appLabel (appOf site path)

baseExpressions :: Stmt -> [Expr]
baseExpressions s = case statement s of
    Class { bases = arguments } -> [e | Positional e <- arguments]
    _ -> []

-- | A True or False in the inner class Meta of a model. It is not inherited.
metaOption :: Text -> PythonModule -> Stmt -> Maybe Text
metaOption option m s = listToMaybe
    [ value | Class { classBody = body } <- [statement s], inner <- body
    , Class { className = "Meta" } <- [statement inner], Expr _ (Constant value) <- classValues option m inner ]

fieldsOf :: Site -> Text -> PythonModule -> Stmt -> [Field]
fieldsOf site owner m s = mapMaybe field
    [ (n, v) | Class { classBody = body } <- [statement s], part <- body, (n, v) <- assignedIn (statement part) ]
  where
    assignedIn part = case part of
        Assign [Expr _ (Name n)] v -> [(n, v)]
        AnnotatedAssign (Expr _ (Name n)) _ (Just v) -> [(n, v)]
        _ -> []
    field (n, Expr _ (Call constructor arguments)) = listToMaybe
        [ Field n (lastPart (qualifiedName (project site) t)) (relation kinds arguments)
        | t <- targets (project site) m constructor
        , let kinds = lastPart (qualifiedName (project site) t) : concat
                [map nameOfClass (ancestors (project site) m' s') | (m', s') <- definitions (project site) t]
        , any isFieldName kinds ]
    field _ = Nothing
    nameOfClass c = case c of
        Library n -> lastPart n
        Own _ s' -> className (statement s')
        Hidden -> ""
    relation kinds arguments = do
        kindOf <- listToMaybe (mapMaybe relationOf kinds)
        let other = listToMaybe ([e | Named "to" e <- arguments] ++ [e | Positional e <- take 1 arguments])
            deletion = listToMaybe ([e | Named "on_delete" e <- arguments] ++ [e | Positional e <- take 1 (drop 1 arguments)])
        Just $ Relation kindOf (maybe ["?"] (nubOrd . references site owner m) other) $
            if kindOf == "many-to-many" then Nothing else T.intercalate "/" . map (lastPart . qualifiedName (project site)) . targets (project site) m <$> deletion

isFieldName :: Text -> Bool
isFieldName n = "Field" `T.isSuffixOf` n || isJust (relationOf n)

relationOf :: Text -> Maybe Text
relationOf n = lookup n
    [ ("ForeignKey", "many-to-one"), ("TreeForeignKey", "many-to-one"), ("ParentalKey", "many-to-one")
    , ("OneToOneField", "one-to-one"), ("ManyToManyField", "many-to-many")
    , ("ParentalManyToManyField", "many-to-many"), ("TreeManyToManyField", "many-to-many") ]

-- | The names of the models that the first argument of a relation may stand for.
references :: Site -> Text -> PythonModule -> Expr -> [Text]
references site owner = go (5 :: Int)
  where
    go steps m e = case shape e of
        Str "self" -> [owner]
        Str s | T.any (== '.') s -> [s]
              | otherwise -> [T.takeWhile (/= '.') owner <> "." <> s]
        Attribute _ "AUTH_USER_MODEL" -> user
        Call f _ | calledName site m f == "django.contrib.auth.get_user_model" -> user
        _ -> concatMap (ofTarget steps) (targets (project site) m e)
    ofTarget steps t = case t of
        Outside n -> [shortName n]
        Object p n -> concat
            [ case b of
                Definition _ -> [labelAt site p <> "." <> n]
                Value v | steps > 0 -> go (steps - 1) m' v
                _ -> ["?"]
            | (m', b) <- bindingsOf (project site) t ]
        _ -> ["?"]
    user = case stringSetting site "AUTH_USER_MODEL" of { [] -> ["auth.User"]; names -> nubOrd names }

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
        , other <- nubOrd [T.toLower r | Field _ _ (Just relation) <- modelFields m, r <- relatedModels relation], other /= own ]
    importers = tally [(p, n) | m <- projectModules (project site), Object p n <- importedNames (project site) m, p /= modulePath m]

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
