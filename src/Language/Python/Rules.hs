{-# LANGUAGE OverloadedStrings #-}
-- | Rules for Python code, found by parsing it. The code never runs.
module Language.Python.Rules (checkFile, checkSnippet) where

import Data.Array (Array, bounds, inRange, listArray, (!))
import qualified Data.ByteString.Char8 as B
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isAsciiUpper, isDigit, isPrint, isSpace)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import Embedded
import File
import Json
import Language.Python.Commands
import Language.Python.Names
import Language.Python.Origins
import Language.Python.Parser
import Language.Python.Syntax
import ProjectRules (isInstallScript)
import Report
import TextRules (contentFindings)

checkFile :: File -> ([Finding], [Snippet])
checkFile file
    | suffix name == ".ipynb" = checkNotebook name (text file)
    | not (isText file && (suffix name `elem` [".py", ".pyw"] || hasPythonShebang)) = ([], [])
    | not isUsual = only (finding MEDIUM "hidden-text" name
        "unusual encoding: Python may read other code than you see") { excerpt = encoding }
    | isUnicode && not (isUtf8 file) = only (notParsed name "it is not valid UTF-8")
    | otherwise = checkSource name source
  where
    name = filePath file
    encoding = declaredEncoding (text file)
    isUnicode = "utf-8" `T.isPrefixOf` encoding || encoding `elem` ["utf8", "ascii", "us-ascii"]
    -- Single-byte encodings that extend ASCII. Which other characters they contain
    -- does not matter here, so all are read as the first of them.
    isUsual = isUnicode || encoding `elem` ["latin1", "latin-1"]
        || any (`T.isPrefixOf` encoding) ["iso-8859-", "iso8859-", "cp125", "windows-125"]
    source = fromMaybe t (T.stripPrefix "\xfeff" t)
      where t = if isUnicode then text file else normalizeNewlines (T.decodeLatin1 (content file))
    hasPythonShebang = "#!" `B.isPrefixOf` content file
        && "python" `B.isInfixOf` B.take 200 (B.takeWhile (/= '\n') (content file))

-- | The encoding that a comment in the first two lines declares, or UTF-8.
declaredEncoding :: Text -> Text
declaredEncoding t = fromMaybe "utf-8" $
    firstOf (declaration first : [declaration second | isBlankOrComment first])
  where
    (first, rest) = T.break (== '\n') t
    second = T.takeWhile (/= '\n') (T.drop 1 rest)
    firstOf = listToMaybe . catMaybes
    isBlankOrComment l = T.take 1 (T.stripStart l) `elem` ["", "#"]
    declaration l = case T.uncons (T.stripStart l) of
        Just ('#', comment) -> firstOf (map declared (drop 1 (T.splitOn "coding" comment)))
        _ -> Nothing
    declared r = case T.uncons r of
        Just (c, value) | c `elem` [':', '='], not (T.null encoding) ->
            Just (T.toLower (T.replace "_" "-" encoding))
          where encoding = T.takeWhile isEncodingPart (T.dropWhile isSpace value)
        _ -> Nothing
    isEncodingPart c = isAlphaNum c || c `elem` ['-', '_', '.']

notParsed :: FilePath -> String -> Finding
notParsed name reason = finding MEDIUM "not-scanned" name ("cannot be parsed as Python: " ++ reason)

only :: Finding -> ([Finding], [Snippet])
only f = ([f], [])

checkNotebook :: FilePath -> Text -> ([Finding], [Snippet])
checkNotebook name t = maybe (only (finding MEDIUM "not-scanned" name "invalid notebook")) mconcat $ do
    Object notebook <- parseJson t
    Array cells <- Map.lookup "cells" notebook
    traverse checkCell (zip [1 :: Int ..] cells)
  where
    checkCell (number, Object cell) = do
        Text which <- Map.lookup "cell_type" cell
        if which /= "code" then Just mempty else do
            code <- Map.lookup "source" cell >>= joined
            -- "%%" starts a cell in another language: the text rules cover it.
            Just (if "%%" `T.isPrefixOf` code then mempty else
                checkSource (name ++ "[" ++ show number ++ "]") (withoutCommands (normalizeNewlines code)))
    checkCell _ = Nothing
    joined (Text code) = Just code
    joined (Array parts) = T.concat <$> traverse joined parts
    joined _ = Nothing
    withoutCommands = T.intercalate "\n" . map withoutCommand . T.splitOn "\n"
    withoutCommand l
        | T.take 1 rest `elem` ["%", "!"] = blanks <> "pass #" <> T.tail rest
        | otherwise = l
      where (blanks, rest) = T.span (`elem` [' ', '\t']) l

-- | Check source whose only line break is "\n".
checkSource :: FilePath -> Text -> ([Finding], [Snippet])
checkSource name source = case parseModule source of
    Left e -> only (notParsed name (errorMessage e)) { line = Just (errorLine e) }
    Right tree -> checkModule name (quoteLine source) (timedExpressions tree) tree

-- | Check a program within other code, which no module imports.
checkSnippet :: FilePath -> Text -> ([Finding], [Snippet])
checkSnippet name source = case parseModule source of
    Left e -> only (notParsed name (errorMessage e))
    Right tree -> checkModule name (quoteLine source) [(False, e) | (_, e) <- timedExpressions tree] tree

quoteLine :: Text -> Int -> Text
quoteLine source = \at -> if inRange (bounds quoted) at then T.copy (T.take 1000 (quoted ! at)) else ""
  where
    found = T.splitOn "\n" source
    quoted = listArray (1, length found) found :: Array Int Text

checkModule :: FilePath -> (Int -> Text) -> [(Bool, Expr)] -> Module -> ([Finding], [Snippet])
checkModule name quote timed tree = (found, commands)
  where
    found = [ Finding s r name m (Just (exprLine e)) (quote (exprLine e))
            | (isImmediate, e) <- timed, (s, r, m) <- checkExpression context isImmediate e ]
        ++ concat [checkLiteral name (exprLine e) isBytes t | (_, e) <- timed, (isBytes, t) <- literals e]
    commands = [ Snippet Shell name (exprLine e) command
               | (_, e) <- timed, Call function arguments <- [shape e], Process `Set.member` effects known function
               , command <- shellCommands assigned arguments ]
    statements = everyStatement tree
    known = bindings statements
    assigned = constants statements
    context = Context known (carriers known tree) (isInstallScript name)

-- | All expressions of a module, and whether they are evaluated on mere import.
timedExpressions :: [Stmt] -> [(Bool, Expr)]
timedExpressions tree = closure within (concatMap outermost (closure nested [(True, s) | s <- tree]))
  where
    outermost (now, s) = map ((,) (now && not (isGuard s))) (ownExpressions s)
    nested (now, s) = case statement s of
        Function { functionBody = body } -> map ((,) False) body
        If _ body orElse | isGuard s -> map ((,) False) body ++ map ((,) now) orElse
        _ -> map ((,) now) (nestedStatements s)
    within (now, e) = case shape e of
        Lambda _ _ -> map ((,) False) (subexpressions e)
        _ -> map ((,) now) (subexpressions e)
    isGuard s = case statement s of { If test _ _ -> isMainGuard test; _ -> False }

isMainGuard :: Expr -> Bool
isMainGuard e = case shape e of
    Compare (Expr _ (Name "__name__")) (("==", _) : _) -> True
    _ -> False

-- | What names stand for, what data they carry, and whether this is an install script.
data Context = Context Names Origins Bool

type Verdict = (Severity, String, String)

checkExpression :: Context -> Bool -> Expr -> [Verdict]
checkExpression context@(Context known _ _) isImmediate e = case shape e of
    Call function arguments -> checkCall context isImmediate function arguments
    Attribute value "__dict__" | mayBeSystemModule known value -> [obfuscation]
    Name name | T.any isDisguised name ->
        [(MEDIUM, "obfuscation", "name in characters that Python reads as other letters")]
    _ -> []

obfuscation :: Verdict
obfuscation = (MEDIUM, "obfuscation", "hides which system function it uses")

-- | Modules whose functions are looked up by a computed name only to hide which.
mayBeSystemModule :: Names -> Expr -> Bool
mayBeSystemModule known e = not (Set.disjoint (resolve known e) systemModules)

systemModules :: Set Text
systemModules = Set.fromList ["builtins", "os", "posix", "subprocess"]

-- | A function passed as an argument counts as called: Thread(target=os.system).
checkCall :: Context -> Bool -> Expr -> [Argument] -> [Verdict]
checkCall (Context known carrying isInstalling) isImmediate function arguments = concat
    [ [(HIGH, "hidden-code", "runs decoded data") | Decode `Set.member` origin]
    , [(HIGH, "hidden-code", "runs downloaded data") | Network `Set.member` origin]
    , [(MEDIUM, "dynamic-code", "runs code built at run time") | does Execute, Set.null origin]
    , take 1 $ concat
        [ [(HIGH, "install-script", "uses the network during installation") | isInstalling, does Network]
        , [(MEDIUM, "install-script", "starts other programs during installation") | isInstalling, does Process]
        , [ (MEDIUM, "import-time", "starts programs or uses the network on mere import")
          | isImmediate, does Process || does Network ] ]
    , [(LOW, r, m) | (effect, r, m) <- capabilities, does effect]
    , [obfuscation | looksUpAttribute] ]
  where
    called = resolve known function
    values = map argumentValue arguments
    found = Set.unions (effects known function
        : if "isinstance" `Set.member` called then [] else map (effects known) values)
    does = (`Set.member` found)
    origin = if any does [Execute, ImportModule, Process]
        then Set.unions (map (origins known carrying) values) else Set.empty
    looksUpAttribute = "getattr" `Set.member` called && case arguments of
        Positional value : Positional attribute : _ -> not (isStr attribute) && mayBeSystemModule known value
        _ -> False
    isStr e = case shape e of { Str _ -> True; _ -> False }

capabilities :: [(Effect, String, String)]
capabilities =
    [ (ImportModule, "import", "imports a module chosen at run time")
    , (Process, "process", "starts other programs")
    , (Network, "network", "uses the network")
    , (Native, "native", "calls native code")
    , (Unpickle, "unpickle", "loads data that may run code") ]

-- | Characters of names that Python reads as ASCII letters, digits or underscores
-- (NFKC normalization): superscripts, ligatures, full-width and mathematical letters.
isDisguised :: Char -> Bool
isDisguised c = c > '\x7f' && any (\(from, to) -> from <= c && c <= to)
    [ ('\xaa', '\xaa'), ('\xba', '\xba'), ('\x132', '\x133'), ('\x13f', '\x140'), ('\x149', '\x149')
    , ('\x17f', '\x17f'), ('\x1c4', '\x1cc'), ('\x1f1', '\x1f3'), ('\x2b0', '\x2b8'), ('\x2e1', '\x2e3')
    , ('\x1d2c', '\x1d65'), ('\x1d9c', '\x1dbb'), ('\x1e9a', '\x1e9a'), ('\x2071', '\x209c')
    , ('\x2102', '\x2149'), ('\x2160', '\x217f'), ('\x2c7c', '\x2c7d'), ('\xa7f2', '\xa7f4')
    , ('\xfb00', '\xfb06'), ('\xfe33', '\xfe34'), ('\xfe4d', '\xfe4f'), ('\xff10', '\xff5a')
    , ('\x107a5', '\x107a5'), ('\x1d400', '\x1d6a3'), ('\x1d7ce', '\x1d7ff'), ('\x1fbf0', '\x1fbf9') ]

-- | The texts of literals, including those within f-strings, and whether they are bytes.
literals :: Expr -> [(Bool, Text)]
literals e = case shape e of
    Str t -> [(False, t)]
    Bytes t -> [(True, t)]
    Format pieces -> map ((,) False) (inPieces pieces)
    _ -> []
  where
    inPieces = concatMap $ \piece -> case piece of
        Literal t -> [t]
        Field _ _ spec -> maybe [] inPieces spec

checkLiteral :: FilePath -> Int -> Bool -> Text -> [Finding]
checkLiteral name at isBytes t =
    [f { line = Just at } | f <- contentFindings name (normalizeNewlines t)]
    ++ [ Finding MEDIUM "encoded-data" name "long encoded data" (Just at) (T.copy (T.take 200 t))
       | isEncoded isBytes t ]

isEncoded :: Bool -> Text -> Bool
isEncoded isBytes t
    | T.compareLength t minLength == LT = False
    | isBytes && T.any (not . isAscii) t && T.any (not . isPrint) t = True
    | otherwise = any (\run -> T.compareLength run minLength /= LT) (T.split (not . isCode) unwrapped)
  where
    minLength = 1000
    minWrapped = 40     -- shorter lines are words, not wrapped base64
    pieces = T.words t
    unwrapped
        | all (\p -> T.compareLength p minWrapped /= LT) (take (length pieces - 1) pieces) = T.concat pieces
        | otherwise = t
    isCode c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ['_', '+', '/', '=', '\\', '-']
