{-# LANGUAGE OverloadedStrings #-}
-- | Splits Python 3 source into tokens.
module Language.Python.Lexer (Token (..), Lexeme (..), Fragment (..), tokenize) where

import Data.Bits (shiftL, (.|.))
import Data.Char
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Internal as T (Text (Text))

data Token = Token { tokenLine :: !Int, lexeme :: !Lexeme }

data Lexeme
    = Word !Text                -- ^ name or keyword
    | Digits !Text
    | Symbol !Text
    | StringLiteral !Text
    | BytesLiteral !Text
    | FormatLiteral [Fragment]
    | Newline
    | Indent
    | Dedent
    | End
    | Invalid String            -- ^ always the last token
    deriving Eq

-- | Part of an f-string; the tokens of a field end with 'End'.
data Fragment = Plain !Text | Replacement [Token] (Maybe Char) (Maybe [Fragment])

instance Eq Fragment where
    Plain a == Plain b = a == b
    _ == _ = False

type Failable = Either (Int, String)

-- | What remains to be read, and the number of its first line.
data Input = Input !Int !Text

-- CPython has the same limits.
maxBrackets, maxIndentation :: Int
maxBrackets = 200
maxIndentation = 100

-- | Tokenize source whose only line break is "\n". The last token is 'End' or 'Invalid'.
tokenize :: Text -> [Token]
tokenize source = startLine [0] (Input 1 source)

-- | Handle indentation. The stack of open blocks' columns has the innermost first.
startLine :: [Int] -> Input -> [Token]
startLine blocks (Input line text)
    | T.null rest = Token line <$> (Dedent <$ init blocks) ++ [End]
    | T.head rest == '\n' = startLine blocks (Input (line + 1) (T.tail rest))
    | T.head rest == '#' = startLine blocks (Input line (T.dropWhile (/= '\n') rest))
    | column > head blocks =
        if length blocks >= maxIndentation then [invalid line "too many indentation levels"]
        else Token line Indent : inLine 0 (column : blocks) input
    | otherwise = case span (> column) blocks of
        (closed, open@(current : _)) | current == column ->
            (Token line Dedent <$ closed) ++ inLine 0 open input
        _ -> [invalid line "inconsistent indentation"]
  where
    (blank, rest) = T.span isBlank text
    column = T.foldl' advance 0 blank
    input = Input line rest
    advance _ '\f' = 0
    advance n '\t' = (n `div` 8 + 1) * 8
    advance n _ = n + 1

-- | Read tokens up to the end of the logical line, given the number of open brackets.
inLine :: Int -> [Int] -> Input -> [Token]
inLine brackets blocks (Input line text) = case T.uncons rest of
    Nothing
        | brackets > 0 -> [invalid line "unclosed bracket"]
        | otherwise -> Token line Newline : startLine blocks (Input line rest)
    Just ('\n', after)
        | brackets > 0 -> inLine brackets blocks (Input (line + 1) after)
        | otherwise -> Token line Newline : startLine blocks (Input (line + 1) after)
    Just ('#', after) -> inLine brackets blocks (Input line (T.dropWhile (/= '\n') after))
    Just ('\\', after) | Just next <- T.stripPrefix "\n" after ->
        inLine brackets blocks (Input (line + 1) next)
    _ -> case oneToken (Input line rest) of
        Left (at, message) -> [invalid at message]
        Right (token, next) -> case nesting token brackets of
            depth | depth > maxBrackets -> [invalid line "too many nested brackets"]
                  | otherwise -> Token line token : inLine depth blocks next
  where
    rest = T.dropWhile isBlank text

invalid :: Int -> String -> Token
invalid line = Token line . Invalid

nesting :: Lexeme -> Int -> Int
nesting (Symbol s) brackets
    | s `elem` ["(", "[", "{"] = brackets + 1
    | s `elem` [")", "]", "}"] = max 0 (brackets - 1)
nesting _ brackets = brackets

isBlank :: Char -> Bool
isBlank c = c == ' ' || c == '\t' || c == '\f'

-- | Read one token; the input starts with neither a blank nor a line break.
oneToken :: Input -> Failable (Lexeme, Input)
oneToken input@(Input line text)
    | isNameStart c =
        let (word, rest) = T.span isNamePart text
        in case T.uncons rest of
            Just (q, _) | isQuote q, isStringPrefix word -> stringLiteral (T.toLower word) (Input line rest)
            _ -> Right (Word word, Input line rest)
    | isDigit c || c == '.' && startsWithDigit (T.tail text) =
        let rest = afterNumber text in Right (Digits (between text rest), Input line rest)
    | isQuote c = stringLiteral "" input
    | otherwise = case [s | n <- [3, 2, 1], let s = T.take n text, s `elem` symbols n] of
        s : _ -> Right (Symbol s, Input line (T.drop (T.length s) text))
        [] -> Left (line, "unexpected character " ++ show c)
  where
    c = T.head text

symbols :: Int -> [Text]
symbols 3 = ["**=", "//=", ">>=", "<<=", "..."]
symbols 2 = ["==", "!=", "<=", ">=", "->", ":=", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "@="
            , "**", "//", "<<", ">>"]
symbols _ = ["(", ")", "[", "]", "{", "}", ",", ":", ".", "=", ";", "+", "-", "*", "/", "%", "&", "|"
            , "^", "~", "<", ">", "@"]

isQuote :: Char -> Bool
isQuote c = c == '"' || c == '\''

isNameStart, isNamePart :: Char -> Bool
isNameStart c
    | isAscii c = isAsciiLower c || isAsciiUpper c || c == '_'
    | otherwise = isLetter c || generalCategory c == LetterNumber
isNamePart c
    | isAscii c = isAsciiLower c || isAsciiUpper c || c == '_' || isDigit c
    | otherwise = isNameStart c || c == '\xb7' || generalCategory c
        `elem` [NonSpacingMark, SpacingCombiningMark, DecimalNumber, ConnectorPunctuation]

startsWithDigit :: Text -> Bool
startsWithDigit = maybe False (isDigit . fst) . T.uncons

-- | Drop a number from the front of the text.
afterNumber :: Text -> Text
afterNumber text
    | T.toLower (T.take 2 text) `elem` ["0x", "0o", "0b"] = T.dropWhile isBased (T.drop 2 text)
    | otherwise = imaginary (exponent' (fraction (digits text)))
  where
    isBased c = isHexDigit c && (T.toLower (T.take 2 text) == "0x" || isDigit c) || c == '_'
    digits = T.dropWhile (\c -> isDigit c || c == '_')
    fraction t = maybe t digits (T.stripPrefix "." t)
    exponent' t = case T.uncons t of
        Just (e, rest) | e `elem` ['e', 'E'] ->
            let unsigned = if T.take 1 rest `elem` ["+", "-"] then T.tail rest else rest
            in if startsWithDigit unsigned then digits unsigned else t
        _ -> t
    imaginary t = if T.take 1 t `elem` ["j", "J"] then T.tail t else t

-- | The start of a text up to one of its suffixes.
between :: Text -> Text -> Text
between (T.Text array start _) (T.Text _ end _) = T.Text array start (end - start)

isStringPrefix :: Text -> Bool
isStringPrefix word = T.length word <= 2
    && T.toLower word `elem` ["r", "u", "b", "br", "rb", "f", "fr", "rf", "t", "tr", "rt"]

-- | Read a string from its opening quote on, given its prefix.
stringLiteral :: Text -> Input -> Failable (Lexeme, Input)
stringLiteral prefix (Input line text)
    | T.any (`elem` ['f', 't']) prefix = do
        (fragments, rest) <- formatFragments isRaw quote opened
        pure (FormatLiteral fragments, rest)
    | otherwise = do
        (body, rest) <- stringBody quote opened
        value <- if isRaw then Right body else unescape line isBytes body
        pure ((if isBytes then BytesLiteral else StringLiteral) value, rest)
  where
    isRaw = T.any (== 'r') prefix
    isBytes = T.any (== 'b') prefix
    quote = if T.take 3 text == tripled then tripled else T.take 1 text
    tripled = T.replicate 3 (T.take 1 text)
    opened = Input line (T.drop (T.length quote) text)

-- | Split at the closing quote, skipping escaped characters.
stringBody :: Text -> Input -> Failable (Text, Input)
stringBody quote (Input line text) = go line text
  where
    go at t = case T.uncons rest of
        Just ('\\', escaped) | Just (c, after) <- T.uncons escaped ->
            go (if c == '\n' then at + 1 else at) after
        Just ('\n', after) | T.length quote == 3 -> go (at + 1) after
        Just (_, after)
            | Just end <- T.stripPrefix quote rest -> Right (between text rest, Input at end)
            | isQuote (T.head rest) -> go at after
        _ -> Left (line, "unterminated string")
      where rest = T.dropWhile (\c -> c /= '\\' && c /= '\n' && c /= T.head quote) t

-- | Read an f-string's literal text and fields, up to and including the closing quote.
formatFragments :: Bool -> Text -> Input -> Failable ([Fragment], Input)
formatFragments isRaw quote = go
  where
    go input@(Input line _) = do
        (literal, Input at t) <- formatText isRaw quote input
        plain <- if isRaw then Right literal else unescape line False literal
        (fragments, end) <- case T.stripPrefix quote t of
            Just after -> Right ([], Input at after)
            Nothing | T.take 2 t `elem` ["{{", "}}"] -> do
                (more, end) <- go (Input at (T.drop 2 t))
                pure (Plain (T.take 1 t) : more, end)
            Nothing | T.take 1 t == "{" -> do
                (field, after) <- formatField isRaw quote (Input at (T.tail t))
                (more, end) <- go after
                pure (field ++ more, end)
            Nothing -> Left (at, "unterminated or malformed f-string")
        pure (Plain plain : fragments, end)

-- | Read literal text up to a brace, the closing quote or a line break that is not allowed.
formatText :: Bool -> Text -> Input -> Failable (Text, Input)
formatText isRaw quote (Input line text) = go line text
  where
    go at t = case T.uncons rest of
        Just ('\\', escaped) -> case T.uncons escaped of
            Just ('N', name) | not isRaw, T.take 1 name == "{" ->
                go at (T.drop 1 (T.dropWhile (\c -> c /= '}' && c /= '\n') name))
            Just (c, after) | c `notElem` ['{', '}'] -> go (if c == '\n' then at + 1 else at) after
            _ -> go at escaped
        Just ('\n', after) | T.length quote == 3 -> go (at + 1) after
        Just (c, after) | isQuote c, not (quote `T.isPrefixOf` rest) -> go at after
        _ -> Right (between text rest, Input at rest)
      where rest = T.dropWhile (\c -> c `notElem` ['\\', '\n', '{', '}', T.head quote]) t

-- | Read a field after its opening brace. "{x=}" also yields its own source as text.
formatField :: Bool -> Text -> Input -> Failable ([Fragment], Input)
formatField isRaw quote opened = do
    (tokens, code, end@(Input at t)) <- fieldTokens opened
    let (source, Input line afterSource) = case T.stripPrefix "=" t of
            Just rest -> let (space, next) = skipSpace (Input at rest)
                         in ([Plain (code <> "=" <> space)], next)
            Nothing -> ([], end)
    (conversion, afterConversion) <- case T.stripPrefix "!" afterSource of
        Just rest | Just (c, after) <- T.uncons (T.stripStart rest), c `elem` ['r', 's', 'a'] ->
            Right (Just c, T.stripStart after)
                  | otherwise -> Left (line, "invalid conversion in f-string")
        Nothing -> Right (Nothing, afterSource)
    (spec, Input final closing) <- case T.stripPrefix ":" afterConversion of
        Just rest -> do
            (fragments, after) <- formatSpec isRaw quote (Input line rest)
            pure (Just fragments, after)
        Nothing -> Right (Nothing, Input line afterConversion)
    let isImplied = not (null source) && isNothing spec && isNothing conversion
        field = Replacement tokens (if isImplied then Just 'r' else conversion) spec
    case T.stripPrefix "}" closing of
        Just rest -> Right (source ++ [field], Input final rest)
        Nothing -> Left (final, "malformed field in f-string")

-- | Skip white space, which is returned, and comments, which are not.
skipSpace :: Input -> (Text, Input)
skipSpace (Input line text)
    | T.take 1 rest == "#" = (space <> more, next)
    | otherwise = (space, Input newLine rest)
  where
    (space, rest) = T.span isSpace text
    newLine = line + T.count "\n" space
    (more, next) = skipSpace (Input newLine (T.dropWhile (/= '\n') rest))

-- | Read a field's tokens and its source without comments, up to the "}", "!", ":"
-- or "=" that ends its expression.
fieldTokens :: Input -> Failable ([Token], Text, Input)
fieldTokens opened@(Input _ source) = go 0 source opened
  where
    -- The source from "from" on has not been interrupted by a comment yet.
    go brackets from (Input line text) = case T.uncons rest of
        Nothing -> Left (line, "unterminated f-string")
        Just ('\n', after) -> go brackets from (Input (line + 1) after)
        Just ('#', after) -> do
            let next = T.dropWhile (/= '\n') after
            (tokens, code, end) <- go brackets next (Input line next)
            pure (tokens, between from rest <> code, end)
        Just ('\\', after) | Just next <- T.stripPrefix "\n" after ->
            go brackets from (Input (line + 1) next)
        Just (c, after)
            | brackets == 0, c `elem` ['}', ':'] || c `elem` ['!', '='] && T.take 1 after /= "=" ->
                Right ([Token line End], between from rest, Input line rest)
            | brackets > maxBrackets -> Left (line, "too many nested brackets")
        _ -> do
            (token, next) <- oneToken (Input line rest)
            (tokens, code, end) <- go (nesting token brackets) from next
            pure (Token line token : tokens, code, end)
      where rest = T.dropWhile isBlank text

-- | Read a format specification, up to but not including the closing brace.
formatSpec :: Bool -> Text -> Input -> Failable ([Fragment], Input)
formatSpec isRaw quote input@(Input line _) = do
    (literal, Input at t) <- formatText isRaw quote input
    plain <- if isRaw then Right literal else unescape line False literal
    (fragments, end) <- case T.uncons t of
        Just ('{', after) -> do
            (field, rest) <- formatField isRaw quote (Input at after)
            (more, end) <- formatSpec isRaw quote rest
            pure (field ++ more, end)
        _ -> Right ([], Input at t)
    pure (Plain plain : fragments, end)

-- | Replace escape sequences. Characters given by name (\N{...}) become U+FFFD.
unescape :: Int -> Bool -> Text -> Failable Text
unescape line isBytes text
    | T.any (== '\\') text = T.concat <$> go text
    | otherwise = Right text
  where
    go t = case T.uncons rest of
        Nothing -> Right [plain]
        Just (_, escaped) -> do
            (value, after) <- escape escaped
            ([plain, value] ++) <$> go after
      where (plain, rest) = T.break (== '\\') t

    escape t = case T.uncons t of
        Just ('\n', after) -> Right ("", after)
        Just (c, after)
            | Just value <- lookup c simpleEscapes -> Right (T.singleton value, after)
            | isOctDigit c ->
                let digits = T.takeWhile isOctDigit (T.take 3 t)
                    value = number 3 digits
                in Right (T.singleton (chr (if isBytes then value `mod` 256 else value))
                         , T.drop (T.length digits) t)
            | c == 'x' -> hexadecimal 2 after
            | c == 'u', not isBytes -> hexadecimal 4 after
            | c == 'U', not isBytes -> hexadecimal 8 after
            | c == 'N', not isBytes -> Right ("\xfffd", T.drop 1 (T.dropWhile (/= '}') after))
        _ -> Right ("\\", t)

    hexadecimal size t
        | T.length digits == size, value <= ord maxBound = Right (T.singleton (chr value), T.drop size t)
        | otherwise = Left (line, "malformed escape sequence")
      where
        digits = T.takeWhile isHexDigit (T.take size t)
        value = number 4 digits

    number bits = T.foldl' (\n c -> n `shiftL` bits .|. digitToInt c) 0

simpleEscapes :: [(Char, Char)]
simpleEscapes =
    [ ('\\', '\\'), ('\'', '\''), ('"', '"'), ('a', '\a'), ('b', '\b'), ('f', '\f'), ('n', '\n')
    , ('r', '\r'), ('t', '\t'), ('v', '\v') ]
