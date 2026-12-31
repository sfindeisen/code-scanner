{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | What the words of a script may expand to.
--
-- Scripts keep program names, options and paths in variables, and hostile ones build
-- them from pieces. A variable may have the value of any of its assignments, wherever
-- they are. What is unknown becomes a symbol: a name between two null characters, so
-- that the unknown parts of two words can be compared.
module Language.Shell.Values
    ( -- * Statements
      Scope, functionNames, scoped
      -- * Values
    , Values, longValues, valuesOf, variableIn
      -- * Expansion
    , choices, fields, isKnown, literal, printedBy, replaceSymbols, symbolName, textOf
    ) where

import Data.Char (isDigit, isSpace, toLower, toUpper)
import Data.List (intersperse)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as T
import Data.Text.Unsafe (lengthWord8)

import Language.Shell.Parser (decoded)
import Language.Shell.Syntax

-- | The name of the function around a statement, or "" outside of functions.
type Scope = Text

-- | The values of variables, the variables that belong to one function only, and how
-- long a text may get that is made of several.
data Values = Values { known :: Map Text [Value], localNames :: Set Text, maxLength :: !Int }

-- | A value in double quotes, and one without: there, the shell splits it at blanks.
data Value = Value { whole :: Text, divided :: Text }

-- * Statements

-- | All statements, also those within words, each with its scope.
scoped :: [Statement] -> [(Scope, Statement)]
scoped script = go "" script []
  where
    go scope ss rest = foldr (\s -> (:) (scope, s) . within scope s) rest ss
    within scope s = go (inner scope s) (nestedStatements s ++ concatMap inWord (ownWords s))
    inner scope s = case command s of { Function name _ -> name; _ -> scope }
    inWord (Word' ps) = concatMap inPart ps
    inPart = \case
        Output ss -> ss
        ProcessFile _ ss -> ss
        p -> concatMap inPart (partsOf p)

functionNames :: [(Scope, Statement)] -> Set Text
functionNames statements = Set.fromList [name | (_, Statement { command = Function name _ }) <- statements]

-- * Assignments

data Assigned = Assigned { isAddition :: Bool, assignedIn :: Scope, assignedValue :: [Part] }

valuesOf :: [(Scope, Statement)] -> Values
valuesOf statements = iterate next start !! rounds
  where
    -- Values refer to each other, in circles too. A few rounds are enough in practice.
    rounds = 4 :: Int
    start = Values Map.empty locals longest
    next v = v { known = Map.mapWithKey (valuesFrom v) assigned }
    locals = Set.fromList
        [ qualified scope name | (scope, Statement { command = Simple _ (w : ws) }) <- statements, scope /= ""
        , Just c <- [literal w], c `elem` ["local", "declare", "typeset"], (name, _) <- map declared ws ]
    assigned = Map.fromListWith (++) $ reverse
        [ (variableIn start scope name, [Assigned isAdded origin ps])
        | (origin, s) <- statements, (scope, name, isAdded, ps) <- assignments origin (command s) ]
    functions = functionNames statements

    assignments scope = \case
        Simple found ws ->
            [(scope, name, isAdded, ps) | Assignment name _ isAdded (Word' ps) <- found]
            ++ case ws of
                w : arguments | Just c <- literal w -> if c `Set.member` functions
                    then (c, "@", False, [Elements arguments])
                        : [(c, T.pack (show i), False, ps) | (i, Word' ps) <- zip [1 :: Int .. 9] arguments]
                    else [ (scope, name, False, ps) | c `elem` declaring, (name, Just ps) <- map declared arguments]
                _ -> []
        For name ws _ -> [(scope, name, False, ps) | Word' ps <- ws]
        _ -> []
    declaring = ["local", "declare", "typeset", "export", "readonly"]
    declared (Word' ps) = case ps of
        Plain p : rest | (name, value) <- T.breakOn "=" p ->
            (name, if T.null value then Nothing else Just (Plain (T.drop 1 value) : rest))
        _ -> ("", Nothing)

-- | The key of a variable: its name, with the function if it is local to that.
variableIn :: Values -> Scope -> Text -> Text
variableIn v scope name
    | T.all isDigit name && name /= "0" || name `elem` ["@", "*"] = qualified scope (if name == "*" then "@" else name)
    | qualified scope name `Set.member` localNames v = qualified scope name
    | otherwise = name

qualified :: Scope -> Text -> Text
qualified scope name = scope <> ":" <> name

valuesFrom :: Values -> Text -> [Assigned] -> [Value]
valuesFrom v name found = [Value t (T.map (\c -> if isSpace c then separator else c) t) | t <- take limit actual]
  where
    -- An empty value is often only the first of several, and never used. One that
    -- contains the variable itself is of no use without another.
    actual = case filter (\t -> not (T.null t || symbol name `T.isInfixOf` t)) (bases ++ grown) of
        [] -> take 1 (bases ++ grown)
        found' -> found'
    bases = take 100 (concatMap value (filter (not . isAddition) found))
    -- All additions follow the first value, in their order.
    grown = [ joined v (start : map (T.concat . take 1 . value) additions)
            | additions@(_ : _) <- [take 1000 (filter isAddition found)], start <- take 1 (bases ++ [""]) ]
    -- A long text is used by name, as it may be used often.
    value a = map (\t -> if lengthWord8 t > longest then symbol name else t)
        (evaluate v (assignedIn a) True (assignedValue a))

-- * Expansion

-- | Characters that mark what the shell treats specially: they end a symbol, divide
-- fields, and stand for the unquoted characters of a brace expansion.
symbolEnd, separator, openBrace, comma, closeBrace :: Char
symbolEnd = '\0'
separator = '\1'
openBrace = '\2'
comma = '\3'
closeBrace = '\4'

-- | How many alternatives and how long a value to consider at most.
limit, longest :: Int
limit = 8
longest = 4000

symbol :: Text -> Text
symbol name = T.concat [T.singleton symbolEnd, name, T.singleton symbolEnd]

isKnown :: Text -> Bool
isKnown = T.all (/= symbolEnd)

-- | The variable that a text stands for as a whole, or "" for the output of a command.
symbolName :: Text -> Maybe Text
symbolName t = case T.split (== symbolEnd) t of
    ["", name, ""] -> Just (if T.take 1 name `elem` ["@", "<"] then "" else name)
    _ -> Nothing

-- | Put something else in the place of each symbol.
replaceSymbols :: Text -> Text -> Text
replaceSymbols replacement = T.concat . zipWith ($) (cycle [id, const replacement]) . T.split (== symbolEnd)

-- | The lists of fields that a word may expand to.
fields :: Values -> Scope -> Word' -> [[Text]]
fields v scope (Word' ps) = map divide (evaluate v scope False ps)
  where
    divide t = case filter (not . T.null) (concatMap (T.split (== separator)) (braces t)) of
        [] | any isQuote ps -> [""]
        found -> found
    isQuote = \case { Quoted _ -> True; DoubleQuoted _ -> True; _ -> False }

-- | The text of a word that is not split, such as a here-document. It is used only
-- once, so it may be long.
textOf :: Values -> Scope -> Word' -> Text
textOf v scope (Word' ps) = if usual == symbol "long" then text v { known = Map.empty, maxLength = maxBound } else usual
  where
    usual = text v { maxLength = 100000 }
    text v' = T.concat (take 1 (evaluate v' scope True ps))

-- | The values that are too long to stand in the place of their variable.
longValues :: Values -> [(Scope, Statement)] -> Map Text [Text]
longValues v statements = Map.fromListWith (++)
    [ (variableIn v scope name, [t]) | (scope, Statement { command = Simple found _ }) <- statements
    , Assignment name _ _ w <- found, Just t <- [literal w], lengthWord8 t > longest ]

-- | The combinations of one alternative from each list. The first list varies fastest.
choices :: [[a]] -> [[a]]
choices = take limit . map reverse . sequence . reverse

evaluate :: Values -> Scope -> Bool -> [Part] -> [Text]
evaluate v scope isQuoted ps = map (joined v) (choices (map (evaluatePart v scope isQuoted) ps))

joined :: Values -> [Text] -> Text
joined v ts
    | drop 1 (filter (not . T.null) ts) /= [], sum (map lengthWord8 ts) > maxLength v = symbol "long"
    | otherwise = T.concat ts

evaluatePart :: Values -> Scope -> Bool -> Part -> [Text]
evaluatePart v scope isQuoted = \case
    Plain t | isQuoted -> [clean t]
            | otherwise -> [T.map mark (clean t)]
    Quoted t -> [clean t]
    DoubleQuoted ps -> evaluate v scope True ps
    Variable name o argument -> take limit (evaluateVariable v scope isQuoted name o argument)
    Output ss -> case ss of
        [Statement _ _ (Simple [] ws) []] | Just found <- traverse printedBy (commands ws) -> found
        _ -> [symbol ("@" <> place ss)]
    ProcessFile _ ss -> [symbol ("<" <> place ss)]
    Calculation _ -> [symbol "="]
    Elements ws -> [joined v (intersperse (T.singleton separator) (concat (concatMap (take 1 . fields v scope) ws)))]
  where
    clean = T.filter (> closeBrace)
    mark = \case { '{' -> openBrace; ',' -> comma; '}' -> closeBrace; c -> c }
    place ss = T.pack (show (map statementLine (take 1 ss)))
    commands ws = map concat (choices (map (fields v scope) ws))

-- | What "echo" or "printf" would print, if it is easy to tell.
printedBy :: [Text] -> Maybe Text
printedBy = \case
    "echo" : arguments ->
        let (options, rest) = span (`elem` ["-n", "-e", "-ne", "-en"]) arguments
        in Just ((if any (T.any (== 'e')) options then decoded else id) (T.unwords rest))
    "printf" : format : arguments
        | T.all (/= '%') format -> Just (decoded format)
        | T.replace "\\n" "" format `elem` ["%s", "%b"] -> Just (T.concat arguments)
    _ -> Nothing

evaluateVariable :: Values -> Scope -> Bool -> Text -> Text -> [Part] -> [Text]
evaluateVariable v scope isQuoted name o argument
    | o == "" = if null argument then ownOrSymbol else concatMap element own `orElse` unknown
    | o `elem` [":-", "-", ":=", "="] = (own ++ arguments) `orElse` unknown
    | o `elem` [":+", "+"] = arguments
    | o == "!" = concat [concatMap pick (stored v scope n) | n <- own] `orElse` unknown
    | otherwise = [fromMaybe (head unknown) (if isKnown t then changed t a else Nothing) | t <- own, a <- arguments]
        `orElse` unknown
  where
    own = concatMap pick (stored v scope name)
    ownOrSymbol = own `orElse` unknown
    arguments = evaluate v scope isQuoted argument
    unknown = [symbol (variableIn v scope name)]
    pick value = [if isQuoted then whole value else divided value]
    element t = case [T.decimal a | a <- arguments] of
        [Right (n, "")] -> take 1 (drop n (T.split (== separator) t))
        _ | arguments `elem` [["@"], ["*"]] -> [t]
          | otherwise -> T.split (== separator) t
    changed t a = case T.unpack o of
        ":" -> substring t a
        '#' : _ -> guarded a (fromMaybe t (T.stripPrefix a t))
        '%' : _ -> guarded a (fromMaybe t (T.stripSuffix a t))
        "/" -> replaced a (\from to -> let (before, rest) = T.breakOn from t in
            if T.null rest then t else T.concat [before, to, T.drop (T.length from) rest])
        "//" -> replaced a (\from to -> T.replace from to t)
        "^^" -> Just (T.map toUpper t)
        ",," -> Just (T.map toLower t)
        _ -> Nothing
    -- Patterns with special characters are not supported.
    guarded a result = if T.any (`elem` ("*?[@(" :: String)) a then Nothing else Just result
    replaced a f = case T.breakOn "/" a of
        ("", _) -> Nothing
        (from, to) -> guarded from (f from (T.drop 1 to))

orElse :: [a] -> [a] -> [a]
found `orElse` others = if null found then others else found

stored :: Values -> Scope -> Text -> [Value]
stored v scope name = fromMaybe (maybeToList (lookup name defaults)) (Map.lookup (variableIn v scope name) (known v))
  where defaults = [("HOME", Value "~" "~"), ("IFS", Value " " (T.singleton separator))]

substring :: Text -> Text -> Maybe Text
substring t range = do
    let (from, size) = T.breakOn ":" range
    start <- number from
    let rest = T.drop (if start < 0 then T.length t + start else start) t
    if T.null size then Just rest else (`T.take` rest) <$> number (T.drop 1 size)
  where number r = case T.signed T.decimal (T.strip r) of { Right (n, "") -> Just n; _ -> Nothing }

-- | The words that a brace expansion makes of one word.
braces :: Text -> [Text]
braces t
    | T.all (/= openBrace) t || T.count (T.singleton openBrace) t > 50 = [restore t]
    | otherwise = map restore (go t)
  where
    restore = T.map (\c -> fromMaybe c (lookup c [(openBrace, '{'), (comma, ','), (closeBrace, '}')]))
    go r = case T.break (== openBrace) r of
        (plain, rest)
            | T.null rest -> [plain]
            | Just (options, end) <- group (0 :: Int) "" [] (T.drop 1 rest) ->
                take 64 [T.concat [plain, o', e] | o <- options, o' <- go o, e <- go end]
            | otherwise -> map (T.snoc plain '{' <>) (go (T.drop 1 rest))
    -- The options, which are in reverse order in the meantime, and what follows them.
    group depth current found r = case T.uncons end of
        Nothing -> Nothing
        Just (c, next)
            | c == openBrace -> group (depth + 1) (T.snoc before c) found next
            | c == comma, depth == 0 -> group depth "" (before : found) next
            | c == closeBrace, depth == 0 -> if null found then Nothing else Just (reverse (before : found), next)
            | c == closeBrace -> group (depth - 1) (T.snoc before c) found next
            | otherwise -> group depth (T.snoc before c) found next
      where
        (start, end) = T.break (`elem` [openBrace, comma, closeBrace]) r
        before = current <> start

-- | The text of a word that contains no expansion.
literal :: Word' -> Maybe Text
literal (Word' ps) = T.concat <$> traverse text ps
  where
    text = \case
        Plain t -> Just t
        Quoted t -> Just t
        DoubleQuoted inner -> literal (Word' inner)
        _ -> Nothing
