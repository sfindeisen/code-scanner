{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | Compares our Python parser with Python's own, which "python3 -m ast" exposes.
--
-- Both read every .py file below the given directories; the trees, line numbers
-- included, must be the same. Files that Python rejects are skipped, since there
-- is no tree to compare with. Our trees are translated to Python's terms.
module Main (main) where

import Control.Monad (filterM)
import qualified Data.ByteString as B
import Data.Char (chr, digitToInt, isAscii, isHexDigit, isSpace, ord)
import Data.List (intercalate, isSuffixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import System.Directory
import System.Environment (getArgs)
import System.Exit
import System.FilePath ((</>))
import System.IO
import System.Process

import File
import Language.Python.Parser
import Language.Python.Syntax
import Parallel

main :: IO ()
main = do
    hSetEncoding stdout utf8
    files <- getArgs >>= fmap concat . mapM pythonFiles
    results <- inParallel compareFile files
    let compared = catMaybes results
        different = [(name, problem) | (name, Just (Just problem)) <- zip files results]
    mapM_ (\(name, problem) -> putStrLn (name ++ ": " ++ problem)) different
    putStrLn $ intercalate ", "
        [ show (length compared) ++ " files compared", show (length different) ++ " different"
        , show (length files - length compared) ++ " skipped" ]
    if null different && not (null compared) then exitSuccess else exitFailure

pythonFiles :: FilePath -> IO [FilePath]
pythonFiles directory = do
    names <- map (directory </>) . sort <$> listDirectory directory
    own <- filterM (fmap not . pathIsSymbolicLink) names
    directories <- filterM doesDirectoryExist own
    files <- filterM doesFileExist (filter (".py" `isSuffixOf`) own)
    (files ++) . concat <$> mapM pythonFiles directories

-- | Nothing if there is no tree to compare with, or the difference if there is one.
compareFile :: FilePath -> IO (Maybe (Maybe String))
compareFile name = do
    file <- (\bytes -> makeFile name bytes False) <$> B.readFile name
    theirs <- pythonTree name
    let source = fromMaybe (text file) (T.stripPrefix "\xfeff" (text file))
    pure $ case theirs of
        Just tree | isUtf8 file -> Just $ case parseModule source of
            Left e -> Just ("we fail at line " ++ show (errorLine e) ++ ": " ++ errorMessage e)
            Right ours -> difference (node "Module" [("body", block ours)]) tree
        _ -> Nothing

-- | Python's tree. "-I" keeps it from importing modules of the current directory.
pythonTree :: FilePath -> IO (Maybe Tree)
pythonTree name = withCreateProcess command $ \_ out _ process -> do
    output <- maybe (pure "") B.hGetContents out
    code <- waitForProcess process
    pure (if code == ExitSuccess then Just (fst (readTree (T.decodeUtf8 output))) else Nothing)
  where
    command = (proc "python3" ["-I", "-X", "utf8", "-W", "ignore", "-m", "ast", "-a", "-i", "0", name])
        { std_out = CreatePipe, std_err = NoStream }

-- * Trees in Python's terms

data Tree
    = Node Text (Maybe Int) (Map Text Tree)     -- ^ class, line, fields that are not empty
    | List' [Tree]
    | Text' Text
    | Bytes' Text
    | Atom Text                                 -- ^ None, a flag or a number
    | Anything                                  -- ^ only in our trees

-- | Where our tree, given first, differs from Python's.
difference :: Tree -> Tree -> Maybe String
difference ours theirs = case (ours, theirs) of
    (Anything, _) -> Nothing
    (Node a line fields, Node b line' fields')
        | a /= b -> Just (T.unpack a ++ " instead of " ++ T.unpack b ++ on line')
        | isJust line, line /= line' -> Just (T.unpack a ++ on line ++ " instead of" ++ on line')
        | Map.keys fields /= Map.keys fields' -> Just (T.unpack a ++ on line' ++ " has other fields")
        | otherwise -> firstOf [ (\d -> T.unpack a ++ on line' ++ "." ++ T.unpack key ++ ": " ++ d) <$> found
                               | (key, found) <- Map.toList (Map.intersectionWith difference fields fields') ]
    (List' as, List' bs)
        | length as /= length bs -> Just (show (length as) ++ " items instead of " ++ show (length bs))
        | otherwise -> firstOf (zipWith difference as bs)
    (Text' a, Text' b) | T.length a == T.length b, and (zipWith same (T.unpack a) (T.unpack b)) -> Nothing
    (Bytes' a, Bytes' b) | a == b -> Nothing
    (Atom a, Atom b) | a == b -> Nothing
    _ -> Just (brief ours ++ " instead of " ++ brief theirs)
  where
    firstOf found = case catMaybes found of { d : _ -> Just d; [] -> Nothing }
    -- We have U+FFFD for surrogates and for characters given by name.
    same a b = a == b || a == '\xfffd'
    on = maybe "" (\n -> " at line " ++ show n)
    brief = \case
        Node a _ _ -> T.unpack a
        List' _ -> "a list"
        Text' t -> show (T.take 60 t)
        Bytes' t -> "bytes " ++ show (T.take 60 t)
        Atom t -> T.unpack t
        Anything -> "anything"

-- | Read the notation of Python's ast.dump.
readTree :: Text -> (Tree, Text)
readTree t = case T.uncons input of
    Just ('[', rest) -> readItems [] rest
    Just (q, rest) | q `elem` ['\'', '"'] -> let (s, after) = readString q rest in (Text' s, after)
    Just ('b', rest) | Just (q, rest') <- T.uncons rest, q `elem` ['\'', '"'] ->
        let (s, after) = readString q rest' in (Bytes' s, after)
    _ | Just rest <- T.stripPrefix "(" afterWord -> readFields word Nothing Map.empty rest
      | otherwise -> (Atom word, afterWord)
  where
    input = T.dropWhile isSpace t
    (word, afterWord) = T.break (`elem` ("(),]\n" :: String)) input

readItems :: [Tree] -> Text -> (Tree, Text)
readItems found t = case T.uncons (T.dropWhile isSeparator t) of
    Just (']', rest) -> (List' (reverse found), rest)
    _ -> let (item, rest) = readTree (T.dropWhile isSeparator t) in readItems (item : found) rest

readFields :: Text -> Maybe Int -> Map Text Tree -> Text -> (Tree, Text)
readFields name line fields t = case T.uncons input of
    Just (')', rest) -> (Node (if name == "TryStar" then "Try" else name) line fields, rest)
    _ -> let (key, afterKey) = T.breakOn "=" input
             (item, rest) = readTree (T.drop 1 afterKey)
         in case item of
            Atom n | key == "lineno" -> readFields name (Just (read (T.unpack n))) fields rest
            _ | isOmitted key item -> readFields name line fields rest
              | otherwise -> readFields name line (Map.insert key (simplified key item) fields) rest
  where
    input = T.dropWhile isSeparator t
    isConstant = name `elem` ["Constant", "MatchSingleton"]
    isOmitted key item = key `elem`
            [ "ctx", "kind", "simple", "type_comment", "type_ignores", "col_offset", "end_lineno"
            , "end_col_offset" ]
        || case item of
            List' [] -> True
            Atom "None" -> not (isConstant && key == "value")
            _ -> False
    simplified "value" (Atom a) | isConstant, a `notElem` ["None", "True", "False", "Ellipsis"] = number
    simplified _ item = item

isSeparator :: Char -> Bool
isSeparator c = c == ',' || isSpace c

number :: Tree
number = Atom "a number"

-- | Read a string in Python's notation after its opening quote.
readString :: Char -> Text -> (Text, Text)
readString quote t = let (parts, rest) = go t in (T.concat parts, rest)
  where
    go r = case T.uncons rest of
        Just ('\\', escaped) ->
            let (c, after) = unescape escaped
                (parts, end) = go after
            in (plain : T.singleton c : parts, end)
        _ -> ([plain], T.drop 1 rest)
      where (plain, rest) = T.break (\c -> c == quote || c == '\\') r
    unescape r = case T.uncons r of
        Just ('x', after) -> hexadecimal 2 after
        Just ('u', after) -> hexadecimal 4 after
        Just ('U', after) -> hexadecimal 8 after
        Just (c, after) -> (fromMaybe c (lookup c [('n', '\n'), ('r', '\r'), ('t', '\t')]), after)
        Nothing -> ('\\', r)
    hexadecimal size r =
        (chr (T.foldl' (\n c -> n * 16 + digitToInt c) 0 digits), T.drop size r)
      where digits = T.takeWhile isHexDigit (T.take size r)

-- * Translation of our trees

-- | A node without a line, for lack of one in our tree; empty fields are left out.
node :: Text -> [(Text, Maybe Tree)] -> Tree
node name fields = Node name Nothing (Map.fromList (mapMaybe sequence fields))

list :: (a -> Tree) -> [a] -> Maybe Tree
list _ [] = Nothing
list f items = Just (List' (map f items))

-- | Python normalizes names, but we do not; the scanner reports names that matter.
name' :: Text -> Tree
name' t = if T.all isAscii t then Text' t else Anything

given :: Tree -> Maybe Tree
given = Just

expr :: Expr -> Tree
expr (Expr line e) = at line $ case e of
    Name n -> node "Name" [("id", given (name' n))]
    Constant c -> node "Constant" [("value", given (Atom (if c == "..." then "Ellipsis" else c)))]
    Number _ -> node "Constant" [("value", given number)]
    Str t -> node "Constant" [("value", given (Text' t))]
    Bytes t -> node "Constant" [("value", given (Bytes' t))]
    Format ps -> node "JoinedStr" [("values", list piece ps)]
    Attribute v n -> node "Attribute" [value v, ("attr", given (name' n))]
    Subscript v i -> node "Subscript" [value v, ("slice", given (expr i))]
    Slice a b c -> node "Slice" [("lower", expr <$> a), ("upper", expr <$> b), ("step", expr <$> c)]
    Call f as -> node "Call" (("func", given (expr f)) : arguments "args" as)
    Collection c vs -> node (T.pack (show c)) [("elts", list expr vs)]
    Dict es -> node "Dict"
        [("keys", list (maybe (Atom "None") expr . fst) es), ("values", list (expr . snd) es)]
    Comprehension c v cs -> node (T.pack (show c) <> "Comp") [("elt", given (expr v)), clauses cs]
    Generator v cs -> node "GeneratorExp" [("elt", given (expr v)), clauses cs]
    DictComprehension k v cs -> node "DictComp" [("key", given (expr k)), value v, clauses cs]
    Lambda ps b -> node "Lambda" [("args", given (parameterNode ps)), ("body", given (expr b))]
    Unary o v -> node "UnaryOp" [("op", given (operator unaryOperators o)), ("operand", given (expr v))]
    Binary a o b -> node "BinOp" [("left", given (expr a)), binaryOp o, ("right", given (expr b))]
    Boolean o vs -> node "BoolOp" [("op", given (node (T.toTitle o) [])), ("values", list expr vs)]
    Compare a os -> node "Compare"
        [ ("left", given (expr a)), ("ops", list (operator comparisons . fst) os)
        , ("comparators", list (expr . snd) os) ]
    Conditional t a b -> node "IfExp" [test t, ("body", given (expr a)), ("orelse", given (expr b))]
    Walrus n v -> node "NamedExpr" [("target", given (nameNode n)), value v]
    Starred v -> node "Starred" [value v]
    Await v -> node "Await" [value v]
    Yield v -> node "Yield" [("value", expr <$> v)]
    YieldFrom v -> node "YieldFrom" [value v]
  where clauses cs = ("generators", list clause cs)

at :: Int -> Tree -> Tree
at line (Node name _ fields) = Node name (Just line) fields
at _ tree = tree

value, test :: Expr -> (Text, Maybe Tree)
value v = ("value", given (expr v))
test v = ("test", given (expr v))

nameNode :: Text -> Tree
nameNode n = node "Name" [("id", given (name' n))]

piece :: Piece -> Tree
piece (Literal t) = node "Constant" [("value", given (Text' t))]
piece (Field v conversion spec) = node "FormattedValue"
    [ value v, ("conversion", given (Atom (maybe "-1" (T.pack . show . ord) conversion)))
    , ("format_spec", (\ps -> node "JoinedStr" [("values", list piece ps)]) <$> spec) ]

clause :: Clause -> Tree
clause (Clause isAsynchronous target source conditions) = node "comprehension"
    [ ("target", given (expr target)), ("iter", given (expr source)), ("ifs", list expr conditions)
    , ("is_async", given (Atom (if isAsynchronous then "1" else "0"))) ]

arguments :: Text -> [Argument] -> [(Text, Maybe Tree)]
arguments positional as =
    [ (positional, list expr [v | Positional v <- as])
    , ("keywords", list id (mapMaybe named as)) ]
  where
    named = \case
        Named n v -> Just (node "keyword" [("arg", given (name' n)), value v])
        Unpacked v -> Just (node "keyword" [value v])
        Positional _ -> Nothing

parameterNode :: [Parameter] -> Tree
parameterNode ps = node "arguments"
    [ ("posonlyargs", list arg (ofKind PositionalOnly)), ("args", list arg (ofKind Regular))
    , ("vararg", single Variadic), ("kwonlyargs", list arg keywordOnly)
    , ("kw_defaults", list (maybe (Atom "None") expr . defaultValue) keywordOnly)
    , ("kwarg", single VariadicKeyword)
    , ("defaults", list expr (mapMaybe defaultValue (ofKind PositionalOnly ++ ofKind Regular))) ]
  where
    ofKind k = filter ((== k) . kind) ps
    keywordOnly = ofKind KeywordOnly
    single k = case ofKind k of { p : _ -> Just (arg p); [] -> Nothing }
    arg p = node "arg" [("arg", given (name' (parameterName p))), ("annotation", expr <$> annotation p)]

operator :: Map Text Text -> Text -> Tree
operator names o = node (Map.findWithDefault o o names) []

binaryOp :: Text -> (Text, Maybe Tree)
binaryOp o = ("op", given (operator binaryOperators o))

unaryOperators, binaryOperators, comparisons :: Map Text Text
unaryOperators = Map.fromList [("+", "UAdd"), ("-", "USub"), ("~", "Invert"), ("not", "Not")]
binaryOperators = Map.fromList
    [ ("+", "Add"), ("-", "Sub"), ("*", "Mult"), ("/", "Div"), ("//", "FloorDiv"), ("%", "Mod")
    , ("@", "MatMult"), ("**", "Pow"), ("<<", "LShift"), (">>", "RShift"), ("|", "BitOr")
    , ("&", "BitAnd"), ("^", "BitXor") ]
comparisons = Map.fromList
    [ ("==", "Eq"), ("!=", "NotEq"), ("<", "Lt"), ("<=", "LtE"), (">", "Gt"), (">=", "GtE")
    , ("is", "Is"), ("is not", "IsNot"), ("in", "In"), ("not in", "NotIn") ]

block :: [Stmt] -> Maybe Tree
block = list stmt

stmt :: Stmt -> Tree
stmt (Stmt line s) = at line $ case s of
    Function a ds n ts ps r b -> node (asynchronous a "FunctionDef")
        [ ("name", given (name' n)), ("args", given (parameterNode ps)), ("body", block b), decorated ds
        , ("returns", expr <$> r), typeParams ts ]
    Class ds n ts as b -> node "ClassDef"
        ([("name", given (name' n)), ("body", block b), decorated ds, typeParams ts] ++ arguments "bases" as)
    Return v -> node "Return" [("value", expr <$> v)]
    Delete vs -> node "Delete" [("targets", list expr vs)]
    Assign ts v -> node "Assign" [("targets", list expr ts), value v]
    AugmentedAssign t o v -> node "AugAssign" [target t, binaryOp o, value v]
    AnnotatedAssign t a v -> node "AnnAssign" [target t, ("annotation", given (expr a)), ("value", expr <$> v)]
    TypeAlias n ts v -> node "TypeAlias" [("name", given (nameNode n)), typeParams ts, value v]
    For a t v b e -> node (asynchronous a "For")
        [target t, ("iter", given (expr v)), ("body", block b), orElse e]
    While t b e -> node "While" [test t, ("body", block b), orElse e]
    If t b e -> node "If" [test t, ("body", block b), orElse e]
    With a is b -> node (asynchronous a "With") [("items", list item is), ("body", block b)]
    Match v cs -> node "Match" [("subject", given (expr v)), ("cases", list oneCase cs)]
    Raise a b -> node "Raise" [("exc", expr <$> a), ("cause", expr <$> b)]
    Try b hs e f -> node "Try"
        [("body", block b), ("handlers", list handler hs), orElse e, ("finalbody", block f)]
    Assert t m -> node "Assert" [test t, ("msg", expr <$> m)]
    Import ns -> node "Import" [("names", list alias ns)]
    ImportFrom level n ns -> node "ImportFrom"
        [ ("module", if T.null n then Nothing else given (name' n)), ("names", list alias ns)
        , ("level", given (Atom (T.pack (show level)))) ]
    Declare w ns -> node (T.toTitle w) [("names", list name' ns)]
    ExprStmt v -> node "Expr" [value v]
    Keyword w -> node (T.toTitle w) []
  where
    asynchronous isAsynchronous name = if isAsynchronous then "Async" <> name else name
    decorated ds = ("decorator_list", list expr ds)
    typeParams ts = ("type_params", list typeParameter ts)
    target t = ("target", given (expr t))
    orElse e = ("orelse", block e)
    item (v, t) = node "withitem" [("context_expr", given (expr v)), ("optional_vars", expr <$> t)]
    alias (n, a) = node "alias" [("name", given (name' n)), ("asname", name' <$> a)]
    handler (Handler l t n b) = at l $
        node "ExceptHandler" [("type", expr <$> t), ("name", name' <$> n), ("body", block b)]
    oneCase (Case p g b) = node "match_case"
        [("pattern", given (casePattern p)), ("guard", expr <$> g), ("body", block b)]

typeParameter :: TypeParameter -> Tree
typeParameter (TypeParameter stars n bound standard) = node which
    [("name", given (name' n)), ("bound", expr <$> bound), ("default_value", expr <$> standard)]
  where which = Map.findWithDefault "TypeVar" stars (Map.fromList [("*", "TypeVarTuple"), ("**", "ParamSpec")])

casePattern :: Pattern -> Tree
casePattern = \case
    PatternValue v@(Expr _ (Constant c)) | c /= "..." -> node "MatchSingleton" [("value", constant (expr v))]
    PatternValue v -> node "MatchValue" [value v]
    PatternSequence ps -> node "MatchSequence" [("patterns", list casePattern ps)]
    PatternMapping es r -> node "MatchMapping"
        [("keys", list (expr . fst) es), ("patterns", list (casePattern . snd) es), ("rest", name' <$> r)]
    PatternClass c ps ns -> node "MatchClass"
        [ ("cls", given (expr c)), ("patterns", list casePattern ps), ("kwd_attrs", list (name' . fst) ns)
        , ("kwd_patterns", list (casePattern . snd) ns) ]
    PatternStar n -> node "MatchStar" [("name", name' <$> n)]
    PatternAs p n -> node "MatchAs" [("pattern", casePattern <$> p), ("name", name' <$> n)]
    PatternOr ps -> node "MatchOr" [("patterns", list casePattern ps)]
  where
    constant (Node _ _ fields) = Map.lookup "value" fields
    constant _ = Nothing
