{-# LANGUAGE OverloadedStrings #-}
-- | Finds which known functions an expression may refer to.
--
-- Scopes are ignored and every binding of a name is kept: guessing which one
-- applies would let dead code such as "exec = print" hide a call.
module Language.Python.Names (Effect (..), Names, bindings, effects, resolve) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Language.Python.StandardNames (isBuiltin)
import Language.Python.Syntax

-- | What calling a function does.
data Effect = Execute | ImportModule | Process | Network | Decode | Native | Unpickle
    deriving (Eq, Ord, Show)

-- | Dotted names with their effect. A name covers everything below it.
functions :: Map Text Effect
functions = Map.fromList [(name, effect) | (effect, names) <- table, name <- T.words names]
  where
    table =
        [ (Execute, "exec eval compile types.FunctionType types.CodeType \
            \code.InteractiveInterpreter code.InteractiveConsole runpy")
        , (ImportModule, "__import__ importlib.import_module importlib.util.spec_from_file_location")
        , (Process, "os.system os.popen os.execl os.execle os.execlp os.execlpe os.execv os.execve \
            \os.execvp os.execvpe os.spawnl os.spawnle os.spawnlp os.spawnlpe os.spawnv os.spawnve \
            \os.spawnvp os.spawnvpe os.posix_spawn os.posix_spawnp posix subprocess \
            \_posixsubprocess pty asyncio.create_subprocess_exec asyncio.create_subprocess_shell \
            \pexpect")
        , (Network, "socket urllib.request http.client requests httpx aiohttp urllib3.request \
            \urllib3.PoolManager urllib3.ProxyManager urllib3.HTTPConnectionPool \
            \urllib3.HTTPSConnectionPool pycurl ftplib smtplib telnetlib paramiko websocket \
            \websockets asyncio.open_connection")
        , (Decode, "base64 binascii codecs.decode bytes.fromhex bytearray.fromhex zlib gzip bz2 lzma \
            \marshal chr cryptography Crypto Cryptodome nacl")
        , (Native, "ctypes cffi")
        , (Unpickle, "pickle.load pickle.loads pickle.Unpickler _pickle dill cloudpickle.load \
            \cloudpickle.loads joblib.load torch.load shelve yaml.load yaml.unsafe_load") ]

-- | Names without an effect that lead to one.
stepping :: Set Text
stepping = Set.fromList $ ["builtins", "getattr", "isinstance"]
    ++ concatMap (drop 1 . prefixes) (Map.keys functions)

-- | A dotted name and its prefixes, the longest first.
prefixes :: Text -> [Text]
prefixes name = name : case T.breakOnEnd "." name of
    ("", _) -> []
    (parent, _) -> prefixes (T.init parent)

-- | Reduce a dotted name to the one that covers it in the table, if there is any.
-- This leaves finitely many names, so the search for bindings ends.
known :: Text -> Maybe Text
known name
    | Just covering <- listToMaybe (filter (`Map.member` functions) (prefixes bare)) = Just covering
    | bare `Set.member` stepping = Just bare
    | otherwise = Nothing
  where bare = fromMaybe name (T.stripPrefix "builtins." name)

data Names = Names { aliases :: Map Text (Set Text), starModules :: [Text] }

-- | Collect the names that a module binds by imports and assignments.
bindings :: [Stmt] -> Names
bindings statements = settle imported (Map.keys (aliases imported))
  where
    imported = foldl bind (Names Map.empty (concatMap starImports statements)) (concatMap imports statements)
    bind names (name, target) = snd (add name (Set.singleton target) names)

    assignments = [(target, value) | Stmt _ (Assign targets value) <- statements
                                   , Expr _ (Name target) <- targets]
    dependents = Map.fromListWith (++)
        [(name, [assignment]) | assignment@(_, value) <- assignments, name <- basis value]
    builtinNames = Set.toList (Set.fromList (filter isBuiltin (Map.keys dependents)))
    starred = if null (starModules imported) then [] else Map.keys dependents

    -- Repeat until no assignment binds anything new.
    settle names changed = go names (builtinNames ++ "__builtins__" : starred ++ changed)
    go names [] = names
    go names (name : pending) =
        let (names', new) = foldl assign (names, []) (Map.findWithDefault [] name dependents)
        in go names' (new ++ pending)
    assign (names, new) (target, value) = case add target (resolve names value) names of
        (True, names') -> (names', target : new)
        (False, _) -> (names, new)

add :: Text -> Set Text -> Names -> (Bool, Names)
add name targets names
    | targets `Set.isSubsetOf` before = (False, names)
    | otherwise = (True, names { aliases = Map.insert name (Set.union targets before) (aliases names) })
  where before = Map.findWithDefault Set.empty name (aliases names)

imports :: Stmt -> [(Text, Text)]
imports s = mapMaybe (traverse known) $ case statement s of
    Import names -> concat
        [ maybe [(first, first)] (\alias -> [(alias, name)]) as
        | (name, as) <- names, let first = T.takeWhile (/= '.') name ]
    ImportFrom 0 parent names -> concat
        [ if name == "*" then [(child, full) | full <- Map.keys functions, Just child <- [childOf parent full]]
          else [(fromMaybe name as, parent <> "." <> name)]
        | (name, as) <- names ]
    _ -> []
  where
    childOf parent full = case T.breakOnEnd "." full of
        (before, child) | before == parent <> "." -> Just child
        _ -> Nothing

-- | Modules of which everything has an effect, imported with "*".
starImports :: Stmt -> [Text]
starImports s = case statement s of
    ImportFrom 0 parent [("*", _)] | any (`Map.member` functions) (prefixes parent) -> [parent]
    _ -> []

-- | The names that the resolution of an expression looks up.
basis :: Expr -> [Text]
basis e = case shape e of
    Name name -> [name]
    Attribute value _ -> basis value
    Call function (Positional first : _) -> basis function ++ basis first
    _ -> []

-- | The known names that an expression may stand for.
resolve :: Names -> Expr -> Set Text
resolve names e = case shape e of
    Name name
        | name == "__builtins__" -> Set.insert "builtins" bound
        | isBuiltin name -> Set.union (reduced [name]) bound
        | Set.null bound -> reduced [parent <> "." <> name | parent <- starModules names]
        | otherwise -> bound
      where bound = Map.findWithDefault Set.empty name (aliases names)
    Attribute value attribute -> member value attribute
    Call function (Positional first : others)
        | any (`Set.member` called) ["__import__", "importlib.import_module"], Str name <- shape first ->
            reduced [name]
        | "getattr" `Set.member` called, Positional (Expr _ (Str attribute)) : _ <- others ->
            member first attribute
      where called = resolve names function
    _ -> Set.empty
  where
    reduced = Set.fromList . mapMaybe known
    member value attribute = reduced [name <> "." <> attribute | name <- Set.toList (resolve names value)]

effects :: Names -> Expr -> Set Effect
effects names e = Set.fromList (mapMaybe (`Map.lookup` functions) (Set.toList (resolve names e)))
