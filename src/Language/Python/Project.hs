{-# LANGUAGE OverloadedStrings #-}
-- | Connects the modules of a Python project: follows names through assignments and
-- imports to where they are defined.
--
-- The code is not trusted. A name keeps every meaning that any statement may give it,
-- whether or not that statement looks as if it ran, and whatever cannot be followed is
-- 'Unknown'. So a name has a certain meaning only if it has no other one.
module Language.Python.Project
    ( Ancestor (..), Binding (..), Patch (..), Project, PythonModule (..), Target (..)
    , ancestors, bindingsOf, classBindings, classes, definitions, dottedName, elements, enclosing
    , importedNames, inside, isCritical, locate, makeProject, missingImports, moduleAt, packageDirectory, patches
    , projectModules, qualifiedName, starModules, targets, topLevelNames
    , unusedTests, valuesOf, writtenImports
    ) where

import Control.Monad.Trans.State.Strict
import Data.Char (isAlphaNum)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (dropExtension, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))

import Language.Python.Syntax

data PythonModule = PythonModule
    { modulePath :: !FilePath
    , moduleTree :: Module
    , scope :: Map Text [Binding]
    , stars :: [Reference]              -- ^ modules imported with "*"
    }

-- | What a statement does to a name.
data Binding
    = Definition Stmt                   -- ^ a function or a class
    | Imported Reference
    | Value Expr
    | Added Expr                        -- ^ added to a list or dictionary, as with += or append
    | Unclear                           -- ^ bound in a way that we do not follow

-- | A dotted name, relative to a directory or to where Python looks for modules.
data Reference = Absolute [Text] | Relative FilePath [Text]

-- | What a name may refer to.
data Target
    = Object !FilePath !Text            -- ^ something at the top level of a module
    | ModuleAt !FilePath
    | Directory !FilePath               -- ^ a package without an __init__.py
    | Outside !Text                     -- ^ a dotted name that is not in the project
    | Unknown
    deriving (Eq, Ord, Show)

data Project = Project
    { modules :: Map FilePath PythonModule
    , directories :: Set FilePath       -- ^ those with modules in or below them
    , starts :: Map Text [FilePath]     -- ^ where absolute imports of a name may start
    , starred :: Map FilePath [FilePath]-- ^ the modules whose names a module has by star imports
    , meanings :: Memory
    , patches :: [Patch]
    , unusedTests :: [FilePath]         -- ^ modules that look like tests and that no other module uses
    }

-- | Code that changes a module or class from outside of it, so that reading the latter
-- does not tell what it does. No name: which part of it is not clear.
data Patch = Patch { patchPath :: !FilePath, patchLine :: !Int, patchOf :: !Target, patchName :: Maybe Text }

type Key = (FilePath, Text)

makeProject :: [(FilePath, Module)] -> Project
makeProject trees = final { unusedTests = unused, patches = found }
  where
    plain = connect (Map.fromList [(name, makeModule name tree) | (name, tree) <- trees])
    unused = findUnusedTests plain
    found = findPatches plain { unusedTests = unused }
    final = connect (foldr blur (modules plain) found)
    -- Whatever a patched module says about the name may be wrong.
    blur patch = case patch of
        Patch { patchOf = ModuleAt p, patchName = Just n } -> Map.adjust (\m -> m { scope = Map.insertWith (flip (++)) n [Unclear] (scope m) }) p
        Patch { patchOf = ModuleAt p, patchName = Nothing } -> Map.adjust (\m -> m { scope = Map.map (++ [Unclear]) (scope m) }) p
        _ -> id

connect :: Map FilePath PythonModule -> Project
connect found = project { meanings = execState (mapM_ (meaningOf project) keys) Map.empty }
  where
    project = Project { modules = found, directories = known, starts = beginnings, starred = starMap
                      , meanings = Map.empty, patches = [], unusedTests = [] }
    keys = [(p, n) | (p, m) <- Map.toList found, n <- Map.keys (scope m)]
    known = Set.fromList (concatMap enclosing (Map.keys found))
    packages = Set.fromList [takeDirectory name | name <- Map.keys found, takeFileName name == "__init__.py"]
    withPackages = Set.map takeDirectory packages
    isRoot d = not (d `Set.member` packages)
        && (d == "." || (d `inside` "manage.py") `Map.member` found || d `Set.member` withPackages)
    beginnings = Map.map nubOrd $ Map.fromListWith (++) $
        [(T.pack (dropExtension (takeFileName p)), [d]) | p <- Map.keys found, let d = takeDirectory p, isRoot d]
        ++ [(T.pack (takeFileName p), [d]) | p <- Set.toList known, p /= ".", let d = takeDirectory p, isRoot d]
    starMap = Map.mapWithKey (\p _ -> drop 1 (reachable (\q -> Map.findWithDefault [] q starsOf) [p])) starsOf
    starsOf = Map.map (\m -> [p | r <- stars m, ModuleAt p <- findModule project (modulePath m) r]) (Map.filter (not . null . stars) found)

-- | Items and everything reachable from them, each once.
reachable :: Ord a => (a -> [a]) -> [a] -> [a]
reachable next = go Set.empty
  where
    go _ [] = []
    go seen (a : rest)
        | a `Set.member` seen = go seen rest
        | otherwise = a : go (Set.insert a seen) (next a ++ rest)

-- | The directories that contain a file, the innermost first. The outermost is ".".
enclosing :: FilePath -> [FilePath]
enclosing name = case takeDirectory name of
    "." -> ["."]
    d -> d : enclosing d

inside :: FilePath -> FilePath -> FilePath
inside "." name = name
inside d name = d </> name

-- * What modules and classes bind

makeModule :: FilePath -> Module -> PythonModule
makeModule name tree = PythonModule
    { modulePath = name
    , moduleTree = tree
    , scope = collect name tree
    , stars = [reference name level parent | Stmt _ (ImportFrom level parent [("*", _)]) <- everyStatement tree]
    }

-- | The names that a block binds, whatever their conditions, in the order of the code.
collect :: FilePath -> [Stmt] -> Map Text [Binding]
collect name block = Map.fromListWith (flip (++)) (map (fmap pure) (concatMap bound statements ++ concatMap global (everyStatement block)))
  where
    statements = closure onExecution block
    onExecution s = case statement s of
        Function {} -> []
        Class {} -> []
        _ -> nestedStatements s
    bound s = walrus s ++ case statement s of
        Function { functionName = n } -> [(n, Definition s)]
        Class { className = n } -> [(n, Definition s)]
        Import names -> [ (fromMaybe first as, Imported (Absolute (maybe [first] (const parts) as)))
                        | (full, as) <- names, let { parts = T.splitOn "." full; first = head parts } ]
        ImportFrom level parent names ->
            [ (fromMaybe n as, Imported (reference name level (if T.null parent then n else parent <> "." <> n)))
            | (n, as) <- names, n /= "*" ]
        Assign ts v -> concatMap (`assign` v) ts
        AnnotatedAssign t _ (Just v) -> assign t v
        AugmentedAssign (Expr _ (Name n)) _ v -> [(n, Added v)]
        AugmentedAssign t _ _ -> unclear t
        ExprStmt (Expr _ (Call (Expr _ (Attribute (Expr _ (Name n)) method)) arguments)) -> case (method, arguments) of
            ("append", [Positional v]) -> [(n, Added (listOf v))]
            ("insert", [_, Positional v]) -> [(n, Added (listOf v))]
            ("extend", [Positional v]) -> [(n, Added v)]
            ("update", [Positional v]) -> [(n, Added v)]
            _ -> []
        For _ t _ _ _ -> unclear t
        With _ items _ -> concatMap unclear (mapMaybe snd items)
        Try _ handlers _ _ -> [(n, Unclear) | Handler _ _ (Just n) _ <- handlers]
        Match _ cases -> [(n, Unclear) | Case p _ _ <- cases, n <- captured p]
        Delete ts -> concatMap unclear ts
        TypeAlias n _ v -> [(n, Value v)]
        _ -> []
    walrus s = [(n, Value v) | Expr _ (Walrus n v) <- everyExpression (ownExpressions s)]
    assign t v = case (shape t, shape v) of
        (Name n, _) -> [(n, Value v)]
        (Collection _ ts, Collection _ vs) | length ts == length vs, not (any isStarred (ts ++ vs)) -> concat (zipWith assign ts vs)
        (Subscript (Expr _ (Name n)) key, _) -> [(n, Added v { shape = Dict [(Just key, v)] })]
        _ -> unclear t
    unclear t = case shape t of
        Name n -> [(n, Unclear)]
        Collection _ ts -> concatMap unclear ts
        Starred t' -> unclear t'
        Subscript t' _ -> unclear t'
        _ -> []
    listOf v = v { shape = Collection List [v] }
    isStarred e = case shape e of { Starred _ -> True; _ -> False }
    -- A function can bind names of its module.
    global s = case statement s of
        Function { functionBody = body }
            | names@(_ : _) <- concat [ns | Stmt _ (Declare "global" ns) <- everyStatement body] -> [(n, Unclear) | n <- names]
        _ -> []

captured :: Pattern -> [Text]
captured p = case p of
    PatternValue _ -> []
    PatternSequence ps -> concatMap captured ps
    PatternMapping entries rest -> concatMap (captured . snd) entries ++ maybeToList rest
    PatternClass _ ps named -> concatMap captured (ps ++ map snd named)
    PatternStar n -> maybeToList n
    PatternAs q n -> maybe [] captured q ++ maybeToList n
    PatternOr ps -> concatMap captured ps

reference :: FilePath -> Int -> Text -> Reference
reference from level dotted
    | level == 0 = Absolute parts
    | otherwise = Relative (fromMaybe "." (listToMaybe (drop (level - 1) (enclosing from)))) parts
  where parts = filter (not . T.null) (T.splitOn "." dotted)

-- | What the body of a class binds.
classBindings :: PythonModule -> Stmt -> Map Text [Binding]
classBindings m s = case statement s of
    Class { classBody = body } -> collect (modulePath m) body
    _ -> Map.empty

-- | The modules of the application, without tests that it does not use.
projectModules :: Project -> [PythonModule]
projectModules project = Map.elems (Map.withoutKeys (modules project) (Set.fromList (unusedTests project)))

moduleAt :: Project -> FilePath -> Maybe PythonModule
moduleAt project p = Map.lookup p (modules project)

-- | The names at which absolute imports from the project start.
topLevelNames :: Project -> [(Text, FilePath)]
topLevelNames project = [(n, d `inside` T.unpack n) | (n, d : _) <- Map.toList (starts project)]

-- | The modules whose names a module has by star imports, directly or not.
starModules :: Project -> PythonModule -> [PythonModule]
starModules project m = mapMaybe (moduleAt project) (Map.findWithDefault [] (modulePath m) (starred project))

-- | The classes of a module, wherever they are defined.
classes :: PythonModule -> [Stmt]
classes m = [s | s@(Stmt _ Class {}) <- everyStatement (moduleTree m)]

-- * Following names

type Memory = Map Key (Maybe (Set Target))

-- | Everything that an expression may refer to: names, attributes and choices between
-- them. A name that nothing defines counts as one from outside, such as a built-in
-- function. The result is never empty.
targets :: Project -> PythonModule -> Expr -> [Target]
targets project m e = Set.toList (evalState (ofExpression project m e) (meanings project))

ofExpression :: Project -> PythonModule -> Expr -> State Memory (Set Target)
ofExpression project m e = case shape e of
    Name n -> nameIn project m n >>= \found -> pure (if Set.null found then Set.singleton (Outside n) else found)
    Attribute v n -> ofExpression project m v >>= stepInto project n
    Conditional _ a b -> bounded . Set.unions <$> mapM (ofExpression project m) [a, b]
    Boolean _ vs -> bounded . Set.unions <$> mapM (ofExpression project m) vs
    _ -> pure (Set.singleton Unknown)

-- | The meanings of a name that a module binds itself or by star imports. Empty if it
-- does neither.
nameIn :: Project -> PythonModule -> Text -> State Memory (Set Target)
nameIn project m n = bounded . Set.unions <$> mapM (meaningOf project)
    ([(modulePath m, n) | n `Map.member` scope m] ++ [(modulePath other, n) | other <- starModules project m, other `exports` n])

-- | Whether "from MODULE import *" gets a name that the module binds.
exports :: PythonModule -> Text -> Bool
exports m n = n `Map.member` scope m && case Map.lookup "__all__" (scope m) of
    Just [Value v] | Collection _ items <- shape v, Just names <- mapM constant items -> n `elem` names
    Just _ -> True
    Nothing -> not ("_" `T.isPrefixOf` n)
  where constant e = case shape e of { Str t -> Just t; _ -> Nothing }

-- | The meanings of a name that a module binds itself. Circles are unknown.
meaningOf :: Project -> Key -> State Memory (Set Target)
meaningOf project key@(p, n) = gets (Map.lookup key) >>= \known -> case known of
    Just (Just found) -> pure found
    Just Nothing -> pure (Set.singleton Unknown)
    Nothing -> do
        modify (Map.insert key Nothing)
        found <- bounded . Set.unions <$> mapM meaning (maybe [] (\m -> Map.findWithDefault [] n (scope m)) (moduleAt project p))
        let complete = if Set.null found then Set.singleton (Object p n) else found
        modify (Map.insert key (Just complete))
        pure complete
  where
    meaning binding = case binding of
        Definition _ -> pure here
        -- What does not lead any further stands for itself.
        Value v | Just m <- moduleAt project p, isReference v -> Set.map (\t -> if t == Unknown then Object p n else t) <$> ofExpression project m v
                | otherwise -> pure here
        Added _ -> pure Set.empty
        Imported r -> dereference project p r
        Unclear -> pure (Set.singleton Unknown)
    here = Set.singleton (Object p n)
    isReference v = case shape v of
        Name _ -> True
        Attribute inner _ -> isReference inner
        Conditional _ a b -> isReference a || isReference b
        Boolean _ vs -> any isReference vs
        _ -> False

-- | More meanings than this are none.
bounded :: Set Target -> Set Target
bounded found = if Set.size found > 12 then Set.singleton Unknown else found

stepInto :: Project -> Text -> Set Target -> State Memory (Set Target)
stepInto project n found = bounded . Set.unions <$> mapM step (Set.toList found)
  where
    step from = case from of
        Outside d -> pure (Set.singleton (Outside (d <> "." <> n)))
        Directory d -> pure (orUnknown (child project d n))
        -- An attribute wins over a module of the same name, as it does in Python.
        ModuleAt p | Just m <- moduleAt project p -> nameIn project m n >>= \attribute -> pure $
            if not (Set.null attribute) then attribute
            else orUnknown (if takeFileName p == "__init__.py" then child project (takeDirectory p) n else Nothing)
        _ -> pure (Set.singleton Unknown)
    orUnknown = Set.singleton . fromMaybe Unknown

-- | Follow an imported name: the last part of it may be anything in the module that the
-- others lead to.
dereference :: Project -> FilePath -> Reference -> State Memory (Set Target)
dereference project from r = case r of
    Relative d parts -> follow d parts
    Absolute parts -> case beginningsOf project from parts of
        [] -> pure outside
        ds -> bounded . Set.unions <$> mapM start ds
      where
        outside = Set.singleton (Outside (T.intercalate "." parts))
        start d = follow d parts >>= \found -> pure $
            -- A library wins over a directory of the same name without an __init__.py.
            if found == Set.singleton Unknown && isOnlyDirectory d then outside else found
        isOnlyDirectory d = case child project d (T.concat (take 1 parts)) of { Just (Directory _) -> True; _ -> False }
  where
    follow d parts = case findModule project from (Relative d (take (length parts - 1) parts)) of
        [] -> foldl (\found n -> found >>= stepInto project n) (pure (Set.singleton (packageAt project d))) parts
        found -> foldl (\known n -> known >>= stepInto project n) (pure (Set.fromList found)) (drop (length parts - 1) parts)

-- | The directories in which Python may find an absolute name: those around the importing
-- file, or else any.
beginningsOf :: Project -> FilePath -> [Text] -> [FilePath]
beginningsOf project from parts = if null near then found else near
  where
    found = Map.findWithDefault [] (T.concat (take 1 parts)) (starts project)
    near = filter (`elem` enclosing from) found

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

-- | A directory, or the module that stands for it.
packageAt :: Project -> FilePath -> Target
packageAt project d = if package `Map.member` modules project then ModuleAt package else Directory d
  where package = d `inside` "__init__.py"

-- | The modules that a name may stand for, as in "from NAME import *".
findModule :: Project -> FilePath -> Reference -> [Target]
findModule project from r = case r of
    Relative d parts -> descend parts d
    Absolute parts -> concatMap (descend parts) (beginningsOf project from parts)
  where
    descend parts d = maybeToList (foldl (\found n -> found >>= below n) (Just (packageAt project d)) parts)
    below n found = case found of
        Directory d -> child project d n
        ModuleAt p | takeFileName p == "__init__.py" -> child project (takeDirectory p) n
        _ -> Nothing

-- | What a dotted name in a string refers to, such as "shop.views.index".
locate :: Project -> PythonModule -> Text -> [Target]
locate project m name = Set.toList (evalState (dereference project (modulePath m) (Absolute (T.splitOn "." name))) (meanings project))

-- | The directory of a package, given its dotted name.
packageDirectory :: Project -> PythonModule -> Text -> Maybe FilePath
packageDirectory project m name = case locate project m name of
    [Directory d] -> Just d
    [ModuleAt p] | takeFileName p == "__init__.py" -> Just (takeDirectory p)
    _ -> Nothing

-- * What names stand for

-- | All that is known about an object in the project, with its module.
bindingsOf :: Project -> Target -> [(PythonModule, Binding)]
bindingsOf project t = case t of
    Object p n -> [(m, b) | Just m <- [moduleAt project p], b <- Map.findWithDefault [] n (scope m)]
    _ -> []

-- | The classes and functions that a target refers to.
definitions :: Project -> Target -> [(PythonModule, Stmt)]
definitions project t = [(m, s) | (m, Definition s) <- bindingsOf project t]

-- | All values that are assigned to an object or added to it.
valuesOf :: [Binding] -> [Expr]
valuesOf found = concat [case b of { Value v -> [v]; Added v -> [v]; _ -> [] } | b <- found]

-- | The items of a list that may be put together from others, with their modules. What
-- cannot be followed is an item as it is written.
--
-- A few lines can describe a list of any size, so the same holds for what is left after
-- many steps.
elements :: Project -> PythonModule -> Expr -> [(PythonModule, Expr)]
elements project start whole = go (5000 :: Int) [Right (Set.empty, start, whole)]
  where
    -- Either an item or a list, with the lists around the latter.
    go _ [] = []
    go steps (Left item : rest) = item : go steps rest
    go steps (Right list@(_, m, e) : rest)
        | steps <= 0 = (m, e) : go steps rest
        | otherwise = go (steps - 1) (parts list ++ rest)
    parts (around, m, e) = case shape e of
        Collection _ items -> [case shape i of { Starred v -> inner v; _ -> Left (m, i) } | i <- items]
        Dict entries -> [Left (m, v) | (_, v) <- entries]
        Binary a "+" b -> [inner a, inner b]
        Conditional _ a b -> [inner a, inner b]
        Boolean _ vs -> map inner vs
        Call (Expr _ (Name n)) [Positional v] | n `elem` ["list", "tuple", "sorted"] -> [inner v]
        _ -> concatMap ofTarget (targets project m e)
      where
        inner v = Right (around, m, v)
        ofTarget t
            -- Within its own value, a name stands for what it contained before.
            | t `Set.member` around = []
            | found@(_ : _) <- bindingsOf project t = map (ofBinding t) found
            | otherwise = [Left (m, e)]
        ofBinding t found = case found of
            (m', Value v) -> Right (Set.insert t around, m', v)
            (m', Added v) -> Right (Set.insert t around, m', v)
            _ -> Left (m, e)

data Ancestor
    = Library !Text                     -- ^ a class from outside the project
    | Own PythonModule Stmt
    | Hidden                            -- ^ something that we cannot tell

-- | The classes from which a class inherits, directly or not, each once and roughly in
-- the order in which Python looks for a method. No honest class has hundreds of them.
ancestors :: Project -> PythonModule -> Stmt -> [Ancestor]
ancestors project m s = go Set.empty (basesOf m s)
  where
    go _ [] = []
    go seen (t : rest)
        | Set.size seen > 300 = [Hidden]
        | t /= Unknown && t `Set.member` seen = go seen rest
        | otherwise = case t of
            Outside n -> Library n : go seen' rest
            _ | found@(_ : _) <- bindingsOf project t -> own found
            _ -> Hidden : go seen' rest
      where
        seen' = Set.insert t seen
        own found = case [(m', s') | (m', Definition s'@(Stmt _ Class {})) <- found] of
            [(m', s')] | length found == 1 -> Own m' s' : go seen' (basesOf m' s' ++ rest)
            several -> Hidden : map (uncurry Own) several ++ go seen' (concatMap (uncurry basesOf) several ++ rest)
    basesOf m' s' = case statement s' of
        Class { bases = arguments } -> concatMap (ofArgument m') arguments
        _ -> []
    ofArgument m' argument = case argument of
        Positional e -> certain (targets project m' (withoutIndex e))
        Named _ _ -> []
        Unpacked _ -> [Unknown]
    certain ts = [Unknown | length ts > 1] ++ ts
    withoutIndex e = case shape e of { Subscript v _ -> v; _ -> e }

-- * Imports

-- | Every import in a module, also within functions, with its line.
references :: PythonModule -> [(Int, Reference)]
references m = concat [map ((,) line) (found s) | Stmt line s <- everyStatement (moduleTree m)]
  where
    found s = case s of
        Import names -> [Absolute (T.splitOn "." n) | (n, _) <- names]
        ImportFrom level parent names ->
            [ reference (modulePath m) level (T.intercalate "." (filter (not . T.null) [parent, if n == "*" then "" else n]))
            | (n, _) <- names ]
        _ -> []

-- | What a module imports.
importedNames :: Project -> PythonModule -> [Target]
importedNames project m = nubOrd (concat [Set.toList (evalState (dereference project (modulePath m) r) (meanings project)) | (_, r) <- references m])

-- | The absolute names that a module imports, as they are written.
writtenImports :: PythonModule -> [Text]
writtenImports m = nubOrd [T.intercalate "." parts | (_, Absolute parts) <- references m]

-- | The modules on the way to a name.
modulesTowards :: Project -> FilePath -> Reference -> [FilePath]
modulesTowards project from r = nubOrd $ case r of
    Relative d parts -> along parts d
    Absolute parts -> concatMap (along parts) (beginningsOf project from parts)
  where along parts d = concat [[p | ModuleAt p <- findModule project from (Relative d (take n parts))] | n <- [0 .. length parts]]

-- | Imports from the project that lead to no source file, with their lines: the module may
-- be missing, compiled or made at run time.
missingImports :: Project -> PythonModule -> [(Int, Text)]
missingImports project m = nubOrd
    [ (line, T.pack (if null dots then "" else dots) <> T.intercalate "." parts)
    | Stmt line s <- everyStatement (moduleTree m), (dots, r, parts) <- modulesIn s, isOurs r, null (findModule project (modulePath m) r) ]
  where
    modulesIn s = case s of
        Import names -> [("", Absolute parts, parts) | (n, _) <- names, let parts = T.splitOn "." n]
        ImportFrom level parent _ | not (T.null parent) -> [(replicate level '.', reference (modulePath m) level parent, T.splitOn "." parent)]
        _ -> []
    isOurs r = case r of
        Relative _ _ -> True
        Absolute parts -> or [True | d <- beginningsOf project (modulePath m) parts, Just (ModuleAt _) <- [child project d (T.concat (take 1 parts))]]

-- * Code that is not what it seems

-- | Whether a file belongs to the tests, judging by its name.
looksLikeTest :: FilePath -> Bool
looksLikeTest name = any (`elem` ["test", "tests", "testing"]) (splitDirectories name)
    || any (`T.isPrefixOf` file) ["test_", "tests.", "test.", "conftest."]
    || any (`T.isSuffixOf` file) ["_test.py", "_tests.py"]
  where file = T.pack (takeFileName name)

-- | Anybody can call a file a test. It is one only if nothing else imports it or names it
-- in a string, as in include("shop.urls").
findUnusedTests :: Project -> [FilePath]
findUnusedTests project = filter (`Set.notMember` used) (filter looksLikeTest paths)
  where
    paths = Map.keys (modules project)
    used = Set.fromList (reachable next (filter (not . looksLikeTest) paths))
    next p = case moduleAt project p of
        Nothing -> []
        Just m -> concatMap (modulesTowards project p) (map snd (references m) ++ inStrings m)
    inStrings m = [ Absolute (T.splitOn "." t) | s <- everyStatement (moduleTree m), Expr _ (Str t) <- everyExpression (ownExpressions s)
                  , T.any (== '.') t, T.compareLength t 200 == LT, T.all (\c -> isAlphaNum c || c == '_' || c == '.') t ]

findPatches :: Project -> [Patch]
findPatches project =
    [ Patch (modulePath m) line t n
    | m <- projectModules project, s@(Stmt line _) <- everyStatement (moduleTree m), (base, n, value) <- changes m s
    , t <- if isGlobals base then [ModuleAt (modulePath m)] else if isGlobal m base then targets project m base else [Unknown | not (isSelf base)]
    , isPatch t n value ]
  where
    -- A module or an object, the name in it, if that is constant, and its new value.
    changes m s = calls m s ++ case statement s of
        Assign ts v -> concatMap (changed (Just v)) ts
        AugmentedAssign t _ _ -> changed Nothing t
        AnnotatedAssign t _ v -> changed v t
        Delete ts -> concatMap (changed Nothing) ts
        _ -> []
    changed v t = case shape t of
        Subscript (Expr _ (Call f [])) key | isGlobals f -> [(f, constant key, v)]
        Attribute base n -> [(base, Just n, v)]
        Subscript (Expr _ (Attribute base "__dict__")) _ -> [(base, Nothing, v)]
        Subscript (Expr _ (Attribute base n)) _ -> [(base, Just n, v)]
        Collection _ ts -> concatMap (changed Nothing) ts
        _ -> []
    calls m s = concat [ofCall m f arguments | Expr _ (Call f arguments) <- everyExpression (ownExpressions s)]
    ofCall m f arguments = case (shape f, arguments) of
        (Attribute (Expr _ (Call g [])) "update", _) | isGlobals g -> [(g, Nothing, Nothing)]
        (Attribute (Expr _ (Attribute base n)) method, _) | method `elem` mutators, n /= "objects" -> [(base, Just n, Nothing)]
        (Attribute base "add_to_class", Positional k : _) -> [(base, constant k, Nothing)]
        (_, Positional base : Positional k : _) | targets project m f `elem` [[Outside "setattr"], [Outside "delattr"]] -> [(base, constant k, Nothing)]
        _ -> []
    mutators = ["append", "extend", "insert", "remove", "pop", "clear", "update"] :: [Text]
    constant k = case shape k of { Str n -> Just n; _ -> Nothing }
    isGlobals f = case shape f of { Name n -> n `elem` ["globals", "vars", "locals"]; _ -> False }
    -- Not a local variable or a parameter.
    isGlobal m base = case shape base of
        Name n -> n `Map.member` scope m
        Attribute inner _ -> isGlobal m inner
        _ -> False
    isPatch t n value = case t of
        ModuleAt _ -> True
        Outside d -> not (isText value) && (d, n) /= ("os", Just "environ")
        Object _ _ -> or [True | (_, Stmt _ Class {}) <- definitions project t]
            || maybe True (\n' -> "__" `T.isPrefixOf` n' || isCritical n') n && or [True | (_, Stmt _ Function {}) <- definitions project t]
            || maybe False isCritical n
        _ -> maybe False isCritical n
    isSelf base = case shape base of { Name n -> n `elem` ["self", "cls"]; _ -> False }
    isText value = case shape <$> value of { Just (Str _) -> True; _ -> False }

-- | The names of parts that decide who may do what. Changing one is suspicious, whatever
-- the object is that has it.
isCritical :: Text -> Bool
isCritical n = n `elem`
    [ "login_required", "permission_required", "staff_member_required", "user_passes_test", "is_authenticated", "LoginRequiredMixin"
    , "PermissionRequiredMixin", "IsAuthenticated", "csrf_exempt", "__code__", "__wrapped__" ]

-- * Names

-- | The name of a module as its own package sees it.
dottedName :: Project -> FilePath -> Text
dottedName project name = T.intercalate "." (map T.pack (drop depth parts))
  where
    parts = filter (/= ".") $ splitDirectories $
        if takeFileName name == "__init__.py" then takeDirectory name else dropExtension name
    depth = length (takeWhile (/= ".") (concatMap splitDirectories (take 1 above)))
    -- The innermost directory that is not a package itself.
    above = filter (not . isPackage) (enclosing name)
    isPackage d = isJust (moduleAt project (d `inside` "__init__.py"))

qualifiedName :: Project -> Target -> Text
qualifiedName project t = case t of
    Object p n -> dottedName project p <> "." <> n
    ModuleAt p -> dottedName project p
    Directory d -> T.intercalate "." (map T.pack (splitDirectories d))
    Outside n -> n
    Unknown -> "?"
