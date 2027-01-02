{-# LANGUAGE OverloadedStrings #-}
-- | Connects the modules of a Python project: follows names through assignments and
-- imports to where they are defined.
--
-- Unlike the rules for malice, this trusts the code to be straightforward. Where a
-- name has several meanings, such as in the branches of an "if", the first one wins.
module Language.Python.Project
    ( Project, PythonModule (..), Target (..)
    , ancestors, definitions, dottedName, elements, importedNames, isTest, locate
    , located, makeProject, packageDirectory, projectModules, qualifiedName, starModules
    , target, valuesOf
    ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (dropExtension, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))

import Language.Python.Syntax

data PythonModule = PythonModule
    { modulePath :: !FilePath
    , moduleTree :: Module
    , topLevel :: [Stmt]                -- ^ what runs on import, outside of functions and classes
    , scope :: Map Text Binding
    , assigned :: Map Text [Expr]       -- ^ also what is added to a list with += or append
    , stars :: [Reference]              -- ^ modules imported with "*"
    }

data Binding = Definition Stmt | Imported Reference | Value

-- | A dotted name, relative to a directory or to where Python looks for modules.
data Reference = Absolute [Text] | Relative FilePath [Text]

-- | What a name refers to.
data Target
    = Object !FilePath !Text            -- ^ something at the top level of a module
    | ModuleAt !FilePath
    | Directory !FilePath               -- ^ a package without an __init__.py
    | Outside !Text                     -- ^ a dotted name that is not in the project
    deriving (Eq, Ord, Show)

data Project = Project
    { modules :: Map FilePath PythonModule
    , directories :: Set FilePath       -- ^ those with modules in or below them
    , roots :: [FilePath]               -- ^ where absolute imports may start, the likeliest first
    }

makeProject :: [(FilePath, Module)] -> Project
makeProject trees = Project
    { modules = found
    , directories = known
    , roots = sortOn (\d -> (not (has d "manage.py"), length (splitDirectories d), d)) (filter isRoot (Set.toList known))
    }
  where
    found = Map.fromList [(name, makeModule name tree) | (name, tree) <- trees]
    known = Set.fromList (concatMap (enclosing . fst) trees)
    packages = Set.fromList [takeDirectory name | (name, _) <- trees, takeFileName name == "__init__.py"]
    withPackages = Set.map takeDirectory packages
    has d name = (d `inside` name) `Map.member` found
    isRoot d = not (d `Set.member` packages) && (d == "." || has d "manage.py" || d `Set.member` withPackages)

-- | The directories that contain a file, the innermost first. The outermost is ".".
enclosing :: FilePath -> [FilePath]
enclosing name = case takeDirectory name of
    "." -> ["."]
    d -> d : enclosing d

inside :: FilePath -> FilePath -> FilePath
inside "." name = name
inside d name = d </> name

makeModule :: FilePath -> Module -> PythonModule
makeModule name tree = PythonModule
    { modulePath = name
    , moduleTree = tree
    , topLevel = statements
    , scope = Map.fromListWith preferred (concatMap bound statements)
    , assigned = Map.fromListWith (flip (++)) [(n, [v]) | s <- statements, (n, v) <- assignment s]
    , stars = [reference level parent | Stmt _ (ImportFrom level parent [("*", _)]) <- statements]
    }
  where
    statements = closure onImport tree
    onImport s = case statement s of
        Function {} -> []
        Class {} -> []
        _ -> nestedStatements s
    -- The earlier one of two, but a default value never hides what it stands in for.
    preferred later Value = later
    preferred _ earlier = earlier
    bound s = case statement s of
        Function { functionName = n } -> [(n, Definition s)]
        Class { className = n } -> [(n, Definition s)]
        Import names -> [ (fromMaybe first as, Imported (Absolute (maybe [first] (const parts) as)))
                        | (full, as) <- names, let { parts = T.splitOn "." full; first = head parts } ]
        ImportFrom level parent names ->
            [ (fromMaybe n as, Imported (reference level (if T.null parent then n else parent <> "." <> n)))
            | (n, as) <- names, n /= "*" ]
        _ -> [(n, Value) | (n, _) <- assignment s]
    reference level dotted
        | level == 0 = Absolute parts
        | otherwise = Relative (fromMaybe "." (listToMaybe (drop (level - 1) (enclosing name)))) parts
      where parts = filter (not . T.null) (T.splitOn "." dotted)

-- | What a statement assigns to names or adds to lists.
assignment :: Stmt -> [(Text, Expr)]
assignment s = case statement s of
    Assign targets v -> [(n, v) | Expr _ (Name n) <- targets]
    AnnotatedAssign (Expr _ (Name n)) _ (Just v) -> [(n, v)]
    AugmentedAssign (Expr _ (Name n)) _ v -> [(n, v)]
    ExprStmt (Expr _ (Call (Expr _ (Attribute (Expr _ (Name n)) method)) arguments))
        | method == "append", [Positional v] <- arguments -> [(n, v { shape = Collection List [v] })]
        | method == "extend", [Positional v] <- arguments -> [(n, v)]
        | method == "insert", [_, Positional v] <- arguments -> [(n, v { shape = Collection List [v] })]
    _ -> []

projectModules :: Project -> [PythonModule]
projectModules = Map.elems . modules

-- | Whether a file belongs to the tests.
isTest :: FilePath -> Bool
isTest name = any (`elem` ["test", "tests", "testing"]) (splitDirectories name)
    || any (`T.isPrefixOf` file) ["test_", "tests.", "test.", "conftest."] || "_test.py" `T.isSuffixOf` file
    || "_tests.py" `T.isSuffixOf` file
  where file = T.pack (takeFileName name)

-- * Following names

-- | Steps after which a chain of imports counts as a circle.
maxSteps :: Int
maxSteps = 30

-- | What an expression refers to, if it is a name or an attribute. A name that the
-- module does not define counts as one from outside, such as a built-in function.
target :: Project -> PythonModule -> Expr -> Maybe Target
target = targetWithin maxSteps

targetWithin :: Int -> Project -> PythonModule -> Expr -> Maybe Target
targetWithin steps project m e = case shape e of
    Name n -> case inScope steps project m n of
        Nothing | n `Map.notMember` scope m -> Just (Outside n)
        found -> found
    Attribute v n -> targetWithin steps project m v >>= attributeWithin steps project n
    _ -> Nothing

-- | What a name in the scope of a module refers to.
inScope :: Int -> Project -> PythonModule -> Text -> Maybe Target
inScope steps project m n
    | steps <= 0 = Nothing
    | otherwise = case Map.lookup n (scope m) of
        Just (Definition _) -> Just here
        Just (Imported reference) -> dereference (steps - 1) project (modulePath m) reference
        Just Value -> Just $ fromMaybe here $ case Map.lookup n (assigned m) of
            Just [v] | isReference v -> targetWithin (steps - 1) project m v
            _ -> Nothing
        Nothing -> listToMaybe [other | other <- throughStars, n `Map.member` scope other]
            >>= \other -> inScope (steps - 1) project other n
  where
    here = Object (modulePath m) n
    throughStars = closureOnce (\other -> [found | ModuleAt p <- starModules project other, Just found <- [Map.lookup p (modules project)]]) [m]
    isReference v = case shape v of
        Name other -> other /= n
        Attribute inner _ -> isReference inner
        _ -> False

-- | Modules and everything reachable from them, each once: star imports may be circular.
closureOnce :: (PythonModule -> [PythonModule]) -> [PythonModule] -> [PythonModule]
closureOnce next = go Set.empty
  where
    go _ [] = []
    go seen (m : rest)
        | modulePath m `Set.member` seen = go seen rest
        | otherwise = m : go (Set.insert (modulePath m) seen) (next m ++ rest)

attributeWithin :: Int -> Project -> Text -> Target -> Maybe Target
attributeWithin steps project n from = case from of
    Outside "" -> Just (fromMaybe (Outside n) (findModule project "." (Absolute [n])))
    Outside d -> Just (Outside (d <> "." <> n))
    Directory d -> child project d n
    Object _ _ -> Nothing
    ModuleAt p -> case Map.lookup p (modules project) >>= \m -> inScope steps project m n of
        Just found -> Just found
        Nothing | takeFileName p == "__init__.py" -> child project (takeDirectory p) n
                | otherwise -> Nothing

-- | A module or package directly below a directory, in the order in which Python looks.
child :: Project -> FilePath -> Text -> Maybe Target
child project d n
    | ModuleAt _ <- package = Just package
    | file `Map.member` modules project = Just (ModuleAt file)
    | directory `Set.member` directories project = Just package
    | otherwise = Nothing
  where
    package = packageAt project directory
    directory = d `inside` T.unpack n
    file = directory <.> "py"

-- | Find a module by its name, seen from a file of the project.
findModule :: Project -> FilePath -> Reference -> Maybe Target
findModule project from reference = case reference of
    Relative d parts -> descend d parts
    Absolute parts -> listToMaybe (mapMaybe (`descend` parts) near)
  where
    near = sortOn (\d -> Down (d `elem` enclosing from)) (roots project)
    descend = foldl (\found n -> found >>= below n) . Just . packageAt project
    below n found = case found of
        Directory d -> child project d n
        ModuleAt p | takeFileName p == "__init__.py" -> child project (takeDirectory p) n
        _ -> Nothing

-- | A directory, or the module that stands for it.
packageAt :: Project -> FilePath -> Target
packageAt project d = if package `Map.member` modules project then ModuleAt package else Directory d
  where package = d `inside` "__init__.py"

-- | Follow an imported name.
dereference :: Int -> Project -> FilePath -> Reference -> Maybe Target
dereference steps project from reference
    | steps <= 0 = Nothing
    | otherwise = case reference of
        Relative d parts -> follow (packageAt project d) parts
        -- From the longest prefix that is a module on, an attribute wins over a module of
        -- the same name, as it does in Python.
        Absolute parts -> case [ (found, drop n parts) | n <- [max 1 (length parts - 1), length parts - 2 .. 1]
                                                       , Just found <- [findModule project from (Absolute (take n parts))] ] of
            (Directory d, rest) : _ | Nothing <- follow (Directory d) rest -> outside parts
            (found, rest) : _ -> follow found rest
            [] -> outside parts
  where
    outside = Just . Outside . T.intercalate "."
    follow = foldl (\found n -> found >>= attributeWithin (steps - 1) project n) . Just

-- | What a dotted name in a string refers to, such as "shop.views.index".
locate :: Project -> PythonModule -> Text -> Maybe Target
locate project m name = dereference maxSteps project (modulePath m) (Absolute (T.splitOn "." name))

-- | The directory of a package, given its dotted name.
packageDirectory :: Project -> PythonModule -> Text -> Maybe FilePath
packageDirectory project m name = case locate project m name of
    Just (Directory d) -> Just d
    Just (ModuleAt p) | takeFileName p == "__init__.py" -> Just (takeDirectory p)
    _ -> Nothing

-- * What names stand for

-- | The module of a target within the project.
located :: Project -> Target -> Maybe PythonModule
located project t = case t of
    Object p _ -> Map.lookup p (modules project)
    ModuleAt p -> Map.lookup p (modules project)
    _ -> Nothing

-- | The class or function that a target refers to.
definitions :: Project -> Target -> Maybe (PythonModule, Stmt)
definitions project t = case t of
    Object _ n -> do
        m <- located project t
        Definition s <- Map.lookup n (scope m)
        Just (m, s)
    _ -> Nothing

-- | All values that a module assigns to a name or adds to it.
valuesOf :: PythonModule -> Text -> [Expr]
valuesOf m n = Map.findWithDefault [] n (assigned m)

-- | The items of a list that may be put together from others, with their modules.
elements :: Project -> PythonModule -> Expr -> [(PythonModule, Expr)]
elements project = go Set.empty
  where
    go seen m e = case shape e of
        Collection _ items -> concatMap (item seen m) items
        Binary a "+" b -> go seen m a ++ go seen m b
        Conditional _ a b -> go seen m a ++ go seen m b
        Call (Expr _ (Name n)) [Positional v] | n `elem` ["list", "tuple", "sorted"] -> go seen m v
        _ | Just t@(Object _ n) <- target project m e, Just m' <- located project t, values@(_ : _) <- valuesOf m' n ->
            -- Within its own value, a name stands for what it contained before.
            if t `Set.member` seen then [] else concatMap (go (Set.insert t seen) m') values
        _ -> [(m, e)]
    item seen m e = case shape e of
        Starred v -> go seen m v
        _ -> [(m, e)]

-- | The classes from which a class inherits, directly or not: those in the project, and
-- the names of the others.
ancestors :: Project -> PythonModule -> Stmt -> [Either Text (PythonModule, Stmt)]
ancestors project = go Set.empty
  where
    go seen m s = case statement s of
        Class { bases = arguments } -> concat
            [ maybe [Left (qualifiedName project t)] (\(m', s') -> Right (m', s') : go (Set.insert t seen) m' s')
                (definitions project t)
            | Positional e <- arguments, Just t <- [target project m (withoutIndex e)], t `Set.notMember` seen ]
        _ -> []
    withoutIndex e = case shape e of { Subscript v _ -> v; _ -> e }

-- | What a module imports.
importedNames :: Project -> PythonModule -> [Target]
importedNames project m = starModules project m
    ++ mapMaybe (dereference maxSteps project (modulePath m)) [r | Imported r <- Map.elems (scope m)]

-- | The modules of the project from which a module imports everything.
starModules :: Project -> PythonModule -> [Target]
starModules project m = mapMaybe (findModule project (modulePath m)) (stars m)

-- | The name of a module as its own package sees it.
dottedName :: Project -> FilePath -> Text
dottedName project name = T.intercalate "." (map T.pack (drop depth parts))
  where
    parts = filter (/= ".") $ splitDirectories $
        if takeFileName name == "__init__.py" then takeDirectory name else dropExtension name
    depth = length (takeWhile (/= ".") (concatMap splitDirectories (take 1 above)))
    -- The innermost directory that is not a package itself.
    above = filter (not . isPackage) (enclosing name)
    isPackage d = isJust (Map.lookup (d `inside` "__init__.py") (modules project))

qualifiedName :: Project -> Target -> Text
qualifiedName project t = case t of
    Object p n -> dottedName project p <> "." <> n
    ModuleAt p -> dottedName project p
    Directory d -> T.intercalate "." (map T.pack (splitDirectories d))
    Outside n -> n
