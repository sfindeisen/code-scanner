{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | A parser for shell scripts: POSIX sh with the extensions of bash.
--
-- Where words, comments and here-documents end depends on the grammar around them,
-- so there is no separate lexer. The parser may accept what bash rejects. What bash
-- accepts must get the same meaning, or code could hide in the difference;
-- test/Oracle.hs checks this.
module Language.Shell.Parser (SyntaxError (..), decoded, parseScript) where

import Control.Monad
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Unsafe (lengthWord8, takeWord8)

import Language.Shell.Syntax

data SyntaxError = SyntaxError { errorLine :: !Int, errorMessage :: String }
    deriving (Eq, Show)

-- | What is left to read, and the here-documents: those to be read after the current
-- line, the last one first, and the parts of those already read, by number.
data State = State
    { remaining :: !Text
    , currentLine :: !Int
    , awaited :: [Awaited]
    , documentsRead :: !(IntMap [Part])
    , documentCount :: !Int
    }

data Awaited = Awaited { number :: !Int, delimiter :: !Text, isIndented :: !Bool, isLiteral :: !Bool }

-- | The nesting depth, and all here-documents of the script. The latter are the
-- result of the parse itself, so nothing that directs it may look at them.
data Environment = Environment { depth :: !Int, allDocuments :: IntMap [Part] }

newtype Parser a = Parser { runParser :: Environment -> State -> Either SyntaxError (a, State) }

instance Functor Parser where
    fmap = liftM

instance Applicative Parser where
    pure a = Parser $ \_ s -> Right (a, s)
    (<*>) = ap

instance Monad Parser where
    p >>= f = Parser $ \environment s -> case runParser p environment s of
        Left e -> Left e
        Right (a, s') -> runParser (f a) environment s'

-- | Parse a script whose only line break is "\n". The shell runs a script line by line
-- as it reads it, so what precedes a syntax error counts; it is returned with the error.
parseScript :: Text -> ([Statement], Maybe SyntaxError)
parseScript source = (found, problem)
  where
    (found, problem, documents) = go (State source 1 [] IntMap.empty 0)
    environment = Environment 0 documents
    go s = case runParser topLevel environment s of
        Left e -> ([], Just e, documentsRead s)
        Right (Nothing, s') -> ([], Nothing, documentsRead s')
        Right (Just new, s') -> let (others, e, final) = go s' in (new : others, e, final)

topLevel :: Parser (Maybe Statement)
topLevel = do
    newlines
    t <- look
    if T.null t then pure Nothing else if endsStatements t then unexpected else Just <$> terminated

-- * Primitives

look :: Parser Text
look = Parser $ \_ s -> Right (remaining s, s)

here :: Parser Int
here = Parser $ \_ s -> Right (currentLine s, s)

-- | Go on at a later place of the text, given what lies between.
skip :: Text -> Text -> Parser ()
skip passed rest = Parser $ \_ s ->
    Right ((), s { remaining = rest, currentLine = currentLine s + T.count "\n" passed })

-- | What precedes the end of a text. Takes no time, however long the text is.
upTo :: Text -> Text -> Text
t `upTo` end = takeWord8 (lengthWord8 t - lengthWord8 end) t

advance :: Int -> Parser ()
advance n = look >>= uncurry skip . T.splitAt n

failure :: String -> Parser a
failure message = Parser $ \_ s -> Left (SyntaxError (currentLine s) message)

unexpected :: Parser a
unexpected = look >>= \t -> failure $
    if T.null t then "unexpected end" else "unexpected " ++ show (T.unpack (T.take 1 t))

-- | Enter a nested construct. The limit keeps hostile code from exhausting memory.
nested :: Parser a -> Parser a
nested p = Parser $ \environment s ->
    if depth environment > 200 then Left (SyntaxError (currentLine s) "too deeply nested")
    else runParser p environment { depth = depth environment + 1 } s

accept :: Text -> Parser Bool
accept wanted = look >>= \t -> case T.stripPrefix wanted t of
    Just rest -> True <$ skip wanted rest
    Nothing -> pure False

expect :: Text -> Parser ()
expect wanted = accept wanted >>= \found -> unless found $
    look >>= \t -> failure ("expected " ++ T.unpack wanted ++ if T.null t then ", not the end" else "")

-- | Apply a parser to a text of its own, which starts on the given line.
within :: Int -> Text -> Parser a -> Parser a
within line text p = Parser $ \environment s ->
    case runParser p environment s { remaining = text, currentLine = line, awaited = [] } of
        Left e -> Left e
        Right (a, s') -> Right
            (a, s' { remaining = remaining s, currentLine = currentLine s, awaited = awaited s })

-- * White space

-- | Skip blanks, continued lines and a comment.
blanks :: Parser ()
blanks = do
    t <- look
    let (passed, rest) = T.span isBlank t
    unless (T.null passed) (skip passed rest)
    case T.uncons rest of
        Just ('#', _) -> uncurry skip (T.break (== '\n') rest)
        Just ('\\', next) | T.take 1 next == "\n" -> advance 2 >> blanks
        _ -> pure ()

isBlank :: Char -> Bool
isBlank c = c == ' ' || c == '\t'

newlines :: Parser ()
newlines = blanks >> look >>= \t -> when (T.take 1 t == "\n") (lineBreak >> newlines)

-- | A line break outside of quotes, which here-documents follow.
lineBreak :: Parser ()
lineBreak = do
    advance 1
    expected <- Parser $ \_ s -> Right (reverse (awaited s), s { awaited = [] })
    mapM_ readDocument expected

-- * Here-documents

readDocument :: Awaited -> Parser ()
readDocument wanted = do
    line <- here
    t <- look
    let (body, rest) = splitDocument wanted t
    skip (t `upTo` rest) rest
    parts <- if isLiteral wanted then pure [Quoted body] else within line body (parts' documentContext)
    Parser $ \_ s -> Right ((), s { documentsRead = IntMap.insert (number wanted) parts (documentsRead s) })

-- | The lines before the one with the delimiter, and what follows that one.
splitDocument :: Awaited -> Text -> (Text, Text)
splitDocument wanted = go False []
  where
    go isJoined found t
        | T.null t = (T.concat (reverse found), t)
        | not isJoined, stripped == delimiter wanted = (T.concat (reverse found), T.drop 1 rest)
        | otherwise = go isContinued (T.take 1 rest : stripped : found) (T.drop 1 rest)
      where
        (line, rest) = T.break (== '\n') t
        stripped = if isIndented wanted then T.dropWhile (== '\t') line else line
        isContinued = not (isLiteral wanted) && odd (T.length (T.takeWhileEnd (== '\\') line))

-- * Statements

-- | Statements up to something that cannot start one: the end, a closing
-- parenthesis, the end of a case branch or a word that ends a construct.
statements :: Parser [Statement]
statements = do
    newlines
    t <- look
    if endsStatements t then pure [] else (:) <$> terminated <*> statements

endsStatements :: Text -> Bool
endsStatements t = case T.uncons t of
    Nothing -> True
    Just (')', _) -> True
    Just (';', next) -> T.take 1 next `elem` [";", "&"]
    _ -> isJust (find (`startsWord` t) ["then", "do", "done", "fi", "elif", "else", "esac", "}"])

-- | Whether a text starts with a given unquoted word.
startsWord :: Text -> Text -> Bool
startsWord w t = case T.stripPrefix w t of
    Just rest -> maybe True (isMeta . fst) (T.uncons rest)
    Nothing -> False

-- | Characters that end an unquoted word.
isMeta :: Char -> Bool
isMeta c = isBlank c || c `elem` ['\n', ';', '&', '|', '(', ')', '<', '>']

-- | A chain of pipelines and what ends it.
terminated :: Parser Statement
terminated = do
    statement <- chain
    blanks
    t <- look
    case T.uncons t of
        Just ('&', _) -> statement { isBackground = True } <$ advance 1
        Just (';', next) | T.take 1 next `notElem` [";", "&"] -> statement <$ advance 1
        Just ('\n', _) -> statement <$ lineBreak
        _ | endsStatements t -> pure statement
          | otherwise -> unexpected

chain :: Parser Statement
chain = do
    line <- here
    first <- pipeline
    let others = blanks >> look >>= \t -> case T.take 2 t of
            o | o `elem` ["&&", "||"] -> do
                advance 2 >> newlines
                next <- pipeline
                ((o, next) :) <$> others
            _ -> pure []
    found <- others
    pure (if null found then first else plainStatement line (Chain first found))

plainStatement :: Int -> Command -> Statement
plainStatement line c = Statement line False c []

pipeline :: Parser Statement
pipeline = do
    line <- here
    t <- look
    case find (`startsWord` t) ["!", "time", "coproc"] of
        Just "coproc" -> do
            advance 6 >> blanks
            skipName
            plainStatement line . Modified "coproc" <$> anyCommand
        Just w -> do
            advance (T.length w) >> blanks
            when (w == "time") (accept "-p" >> blanks)
            next <- look
            if endsStatements next || T.take 1 next `elem` [";", "\n"]
                then pure (plainStatement line (Simple [] [Word' [Plain w]]))
                else plainStatement line . Modified w <$> nested pipeline
        Nothing -> do
            found <- anyCommand >>= piped
            pure $ case found of
                [single] -> single
                _ -> plainStatement line (Pipeline found)
  where
    piped first = blanks >> look >>= \t ->
        if T.take 1 t /= "|" || T.take 2 t == "||" then pure [first] else do
            isBoth <- advance 1 >> accept "&"
            newlines
            next <- anyCommand
            ((if isBoth then withErrors first else first) :) <$> piped next
    -- "a |& b" is short for "a 2>&1 | b".
    withErrors s = s { redirects = redirects s ++ [Redirect "2" ">&" (Word' [Plain "1"]) Nothing] }
    -- The name of a coprocess can only precede a compound command.
    skipName = look >>= \t ->
        let (name, rest) = T.span isNamePart t
        in when (not (T.null name) && any (`T.isPrefixOf` T.dropWhile isBlank rest) ["{", "("]
                && not (isReserved name)) (skip name rest >> blanks)
    isReserved = (`elem` ["if", "while", "until", "for", "case", "select", "function"])

anyCommand :: Parser Statement
anyCommand = nested $ do
    line <- here
    t <- look
    let compound p = Statement line False <$> p <*> trailingRedirects
        after w p = advance (T.length w) >> compound p
        reserved = [(w, p) | (w, p) <- constructs, w `startsWord` t]
    case reserved of
        (w, p) : _ -> after w p
        [] | "((" `T.isPrefixOf` t, closesTwice (T.drop 2 t) -> after "((" (Arithmetic <$> arithmetic)
           | "(" `T.isPrefixOf` t -> after "(" (Subshell <$> statements <* expect ")")
           | Just (name, rest) <- definition t -> do
                skip (t `upTo` rest) rest
                plainStatement line <$> functionNamed name
           | otherwise -> simpleCommand line

constructs :: [(Text, Parser Command)]
constructs =
    [ ("{", Group <$> statements <* keyword "}")
    , ("if", ifCommand)
    , ("while", While <$> statements <*> loopBody)
    , ("until", While <$> statements <*> loopBody)
    , ("for", forCommand)
    , ("select", forCommand)
    , ("case", caseCommand)
    , ("function", do
        blanks
        name <- look >>= \t -> let (name, rest) = T.break isMeta t in name <$ skip name rest
        blanks
        hasParentheses <- accept "("
        when hasParentheses (blanks >> expect ")")
        functionNamed name)
    , ("[[", Test <$> conditions) ]

-- | A word that only ends a construct, after the statements in it.
keyword :: Text -> Parser ()
keyword w = look >>= \t ->
    if w `startsWord` t then advance (T.length w)
    else failure ("expected " ++ T.unpack w ++ if T.null t then ", not the end" else "")

-- | A function's name, and what follows "name ()".
definition :: Text -> Maybe (Text, Text)
definition t = do
    let (name, rest) = T.break (\c -> isMeta c || c `elem` ['\'', '"', '\\', '$', '`']) t
    afterOpen <- T.stripPrefix "(" (T.dropWhile isBlank rest)
    afterClose <- T.stripPrefix ")" (T.dropWhile isBlank afterOpen)
    guard (not (T.null name) && not ("=" `T.isSuffixOf` name))
    pure (name, afterClose)

functionNamed :: Text -> Parser Command
functionNamed name = newlines >> Function name <$> anyCommand

ifCommand :: Parser Command
ifCommand = do
    first <- branch
    others <- alternatives
    otherwise' <- look >>= \t ->
        if "else" `startsWord` t then keyword "else" >> statements else pure []
    keyword "fi"
    pure (If (first : others) otherwise')
  where
    branch = (,) <$> statements <* keyword "then" <*> statements
    alternatives = look >>= \t ->
        if "elif" `startsWord` t then (:) <$> (keyword "elif" >> branch) <*> alternatives else pure []

loopBody :: Parser [Statement]
loopBody = look >>= \t ->
    if "{" `startsWord` t then keyword "{" >> statements <* keyword "}"
    else keyword "do" >> statements <* keyword "done"

forCommand :: Parser Command
forCommand = do
    blanks
    isArithmetic <- accept "(("
    if isArithmetic then ForArithmetic <$> arithmetic <* separator <*> loopBody else do
        name <- look >>= \t -> let (name, rest) = T.break isMeta t in name <$ skip name rest
        newlines
        hasList <- look >>= \t -> if "in" `startsWord` t then True <$ advance 2 else pure False
        For name <$> (if hasList then wordList else pure arguments) <* separator <*> loopBody
  where
    separator = blanks >> accept ";" >> newlines
    arguments = [Word' [DoubleQuoted [Variable "@" "" []]]]

wordList :: Parser [Word']
wordList = blanks >> word >>= maybe (pure []) (\w -> (w :) <$> wordList)

caseCommand :: Parser Command
caseCommand = do
    blanks
    subject <- requiredWord
    newlines >> keyword "in"
    Case subject <$> branches
  where
    branches = newlines >> look >>= \t -> if "esac" `startsWord` t then [] <$ advance 4 else do
        _ <- accept "(" >> blanks
        found <- patterns
        body <- statements
        end <- or <$> mapM accept' [";;&", ";;", ";&"]
        if end then ((found, body) :) <$> branches else [(found, body)] <$ keyword "esac"
    patterns = do
        first <- requiredWord
        blanks
        more <- accept "|"
        if more then blanks >> (first :) <$> patterns else [first] <$ expect ")"
    -- At most one of the endings can match, as none is left after it.
    accept' ending = look >>= \t -> if T.take 1 t == ";" then accept ending else pure False

conditions :: Parser [Word']
conditions = newlines >> look >>= \t -> if "]]" `startsWord` t then [] <$ advance 2 else do
    first <- condition t
    (first :) <$> (if first == Word' [Plain "=~"] then blanks >> (:) <$> pattern' <*> conditions else conditions)
  where
    condition t
        | T.take 2 t `elem` ["&&", "||"] = Word' [Plain (T.take 2 t)] <$ advance 2
        | T.take 1 t `elem` ["(", ")", "<", ">"], T.take 2 t `notElem` ["<(", ">("] =
            Word' [Plain (T.take 1 t)] <$ advance 1
        | otherwise = requiredWord
    pattern' = Word' <$> parts' regularExpressionContext

trailingRedirects :: Parser [Redirect]
trailingRedirects = blanks >> redirect >>= maybe (pure []) (\r -> (r :) <$> trailingRedirects)

-- * Simple commands

simpleCommand :: Int -> Parser Statement
simpleCommand line = go [] [] []
  where
    -- What has been found so far is in reverse order.
    go assignments ws found = blanks >> redirect >>= \case
        Just r -> go assignments ws (r : found)
        Nothing -> look >>= \t -> case assignmentAhead t of
            Just start | null ws -> assignment start >>= \a -> go (a : assignments) ws found
                       | isArray start -> assignment start >>= \a -> go assignments (asWord a : ws) found
            _ -> word >>= \case
                Just w -> go assignments (w : ws) found
                Nothing | null assignments, null ws, null found -> unexpected
                        | otherwise -> pure $ Statement line False
                            (Simple (reverse assignments) (reverse ws)) (reverse found)
    -- "declare x=(...)"
    isArray (_, _, rest) = T.take 1 rest == "("
    asWord (Assignment name _ isAppended (Word' value)) =
        Word' (Plain (name <> if isAppended then "+=" else "=") : value)

-- | Name and subscript of an assignment, and what follows the "=".
assignmentAhead :: Text -> Maybe (Text, Maybe Text, Text)
assignmentAhead t = do
    let (name, rest) = T.span isNamePart t
    guard (isName name)
    let subscript = do
            -- The limit keeps a script full of open brackets from taking forever.
            inside <- T.take 500 <$> T.stripPrefix "[" rest
            end <- closing '[' ']' inside
            Just (inside `upTo` end)
        afterSubscript = T.drop (maybe 0 ((+ 2) . T.length) subscript) rest
    value <- msum (map (`T.stripPrefix` afterSubscript) ["=", "+="])
    pure (name, subscript, value)

assignment :: (Text, Maybe Text, Text) -> Parser Assignment
assignment (name, subscript, value) = do
    line <- here
    t <- look
    inside <- maybe (pure []) (\s -> within line s (parts' (bracketContext '[' ']'))) subscript
    let start = t `upTo` value
    skip start value
    isElements <- accept "("
    Assignment name inside ("+=" `T.isSuffixOf` start) . Word' <$>
        (if isElements then (: []) . Elements <$> elements else parts' wordContext)
  where
    elements = newlines >> accept ")" >>= \done -> if done then pure [] else (:) <$> requiredWord <*> elements

isNamePart :: Char -> Bool
isNamePart c = isAscii c && (isAlphaNum c || c == '_')

isName :: Text -> Bool
isName name = not (T.null name) && T.all isNamePart name && not (isDigit (T.head name))

redirect :: Parser (Maybe Redirect)
redirect = look >>= \t ->
    let (descriptor, rest) = splitDescriptor t
        isProcess = T.null descriptor && T.take 2 rest `elem` ["<(", ">("]
    in case find (`T.isPrefixOf` rest) operators of
        Just o | not isProcess, not ("&" `T.isPrefixOf` o) || T.null descriptor -> do
            advance (T.length descriptor + T.length o) >> blanks
            Just <$> (if o `elem` ["<<", "<<-"] then hereDocument descriptor o
                else (\target -> Redirect descriptor o target Nothing) <$> requiredWord)
        _ -> pure Nothing
  where
    operators = ["<<<", "<<-", "<<", "<&", "<>", "<", ">>", ">&", ">|", ">", "&>>", "&>"]
    -- Digits or "{name}" directly before the operator.
    splitDescriptor t
        | isOperator afterDigits = (digits, afterDigits)
        | Just inside <- T.stripPrefix "{" t, (name, end) <- T.span isNamePart inside, isName name
        , Just rest <- T.stripPrefix "}" end, isOperator rest = (name, rest)
        | otherwise = ("", t)
      where (digits, afterDigits) = T.span isDigit t
    isOperator r = T.take 1 r `elem` ["<", ">"]

hereDocument :: Text -> Text -> Parser Redirect
hereDocument descriptor o = do
    before <- look
    Word' delimiterParts <- requiredWord
    after <- look
    let isLiteral' = not (null [() | p <- delimiterParts, isQuoting p])
        source = before `upTo` after
        end = if isLiteral' then T.concat (map unquoted delimiterParts) else source
    Parser $ \environment s ->
        let n = documentCount s
            body = Word' (IntMap.findWithDefault [] n (allDocuments environment))
        in Right ( Redirect descriptor o (Word' delimiterParts) (Just body)
                 , s { documentCount = n + 1, awaited = Awaited n end (o == "<<-") isLiteral' : awaited s } )
  where
    isQuoting = \case { Quoted _ -> True; DoubleQuoted _ -> True; _ -> False }
    unquoted = \case
        Plain t -> t
        Quoted t -> t
        DoubleQuoted ps -> T.concat (map unquoted ps)
        _ -> ""

-- * Words

requiredWord :: Parser Word'
requiredWord = word >>= maybe unexpected pure

word :: Parser (Maybe Word')
word = look >>= \t -> case T.uncons t of
    Just (c, next) | not (isMeta c) || c `elem` ['<', '>'] && T.take 1 next == "(" ->
        Just . Word' <$> parts' wordContext
    _ -> pure Nothing

-- | How to read the parts of a word in a certain place.
data Context = Context
    { ends :: Char -> Bool
    , quotes :: [Char]                  -- ^ the quotation marks that have a meaning
    , escapes :: Char -> Bool           -- ^ what a backslash quotes; it is literal before others
    , brackets :: Maybe (Char, Char)    -- ^ a kind that nests
    , isWord :: Bool                    -- ^ with extended patterns and process substitution
    }

wordContext, documentContext, doubleContext, regularExpressionContext :: Context
wordContext = Context isMeta ['\'', '"'] (const True) Nothing True
documentContext = Context (const False) [] (`elem` ['$', '`', '\\', '\n']) Nothing False
doubleContext = Context (== '"') [] (`elem` ['$', '`', '"', '\\', '\n']) Nothing False
regularExpressionContext = (bracketContext '(' ')') { ends = \c -> isBlank c || c `elem` ['\n', ')'] }

bracketContext :: Char -> Char -> Context
bracketContext open close = Context (== close) ['\'', '"'] (const True) (Just (open, close)) False

parts' :: Context -> Parser [Part]
parts' context = look >>= \t -> case T.uncons t of
    Nothing -> pure []
    Just (c, next)
        | c == '\\' -> case T.uncons next of
            Just ('\n', _) | escapes context '\n' -> advance 2 >> parts' context
            Just (e, _) | escapes context e -> Quoted (T.singleton e) <$ advance 2 `andThen` parts' context
            _ -> Plain "\\" <$ advance 1 `andThen` parts' context
        | c == '\'', c `elem` quotes context -> do
            text <- advance 1 >> upToQuote (T.break (== '\''))
            Quoted text `followedBy` parts' context
        | c == '"', c `elem` quotes context -> doubleQuoted `andThen` parts' context
        | c == '$' -> dollar context `andThen` parts' context
        | c == '`' -> backquoted context `andThen` parts' context
        | isWord context, c `elem` ['<', '>'], T.take 1 next == "(" ->
            (ProcessFile c <$> (advance 2 >> nested statements <* expect ")")) `andThen` parts' context
        | Just (open, close) <- brackets context, c == open -> do
            advance 1
            inside <- nested (parts' context { ends = (== close) })
            expect (T.singleton close)
            enclosed (T.singleton open) inside (T.singleton close) <$> parts' context
        | ends context c -> pure []
        | otherwise -> do
            let (run, rest) = T.break isSpecial t
            skip run rest
            if isWord context && T.take 1 rest == "(" && T.last run `elem` ['?', '*', '+', '@', '!']
                then do
                    inside <- advance 1 >> nested (parts' (bracketContext '(' ')'))
                    expect ")"
                    enclosed (run <> "(") inside ")" <$> parts' context
                else Plain run `followedBy` parts' context
  where
    isSpecial c = c `elem` ['\\', '$', '`'] || c `elem` quotes context || ends context c
        || maybe False ((== c) . fst) (brackets context)
    enclosed open inside close rest = Plain open : inside ++ Plain close : rest
    infixr 2 `andThen`
    p `andThen` q = (:) <$> p <*> q
    p `followedBy` q = (p :) <$> q

-- | Read the text before a closing quotation mark, which is dropped.
upToQuote :: (Text -> (Text, Text)) -> Parser Text
upToQuote split = do
    (text, rest) <- split <$> look
    when (T.null rest) (failure "unterminated string")
    text <$ skip text (T.drop 1 rest)

doubleQuoted :: Parser Part
doubleQuoted = DoubleQuoted <$> (advance 1 >> nested (parts' doubleContext) <* closeQuote)
  where closeQuote = accept "\"" >>= \found -> unless found (failure "unterminated string")

-- | "`...`", in which a backslash quotes only a few characters, and continues a line
-- even within single quotes.
backquoted :: Context -> Parser Part
backquoted context = do
    advance 1
    line <- here
    source <- upToQuote (splitUnescaped '`')
    Output <$> nested (within line (unescaped source) (statements <* endOfText))
  where
    unescaped = T.concat . pieces
    pieces t = case T.breakOn "\\" t of
        (plain, rest)
            | T.null rest -> [plain]
            | otherwise -> let (escape, others) = T.splitAt 2 rest in plain : meaning escape : pieces others
    meaning escape
        | escape == "\\\n" = ""
        | T.drop 1 escape `elem` special = T.drop 1 escape
        | otherwise = escape
    special = ["`", "$", "\\"] ++ ["\"" | ends context '"']

endOfText :: Parser ()
endOfText = look >>= \t -> unless (T.null t) unexpected

splitUnescaped :: Char -> Text -> (Text, Text)
splitUnescaped end t = T.splitAt (go 0 t) t
  where
    go n r = let (plain, rest) = T.break (\c -> c == end || c == '\\') r
                 m = n + T.length plain
             in if T.take 1 rest == "\\" then go (m + 2) (T.drop 2 rest) else m

-- | What starts with a dollar sign.
dollar :: Context -> Parser Part
dollar context = look >>= \t -> let next = T.drop 1 t in case T.uncons next of
    Just ('(', inside)
        | "(" `T.isPrefixOf` inside, closesTwice (T.drop 1 inside) ->
            advance 3 >> (\(Word' ps) -> Calculation ps) <$> nested arithmetic
        | otherwise -> Output <$> (advance 2 >> nested statements <* expect ")")
    Just ('{', _) -> advance 2 >> nested (variable context)
    Just ('[', _) -> Calculation <$> (advance 2 >> nested (parts' (bracketContext '[' ']')) <* expect "]")
    Just ('\'', _) | '\'' `elem` quotes context ->
        -- A null character ends the string.
        Quoted . T.takeWhile (/= '\NUL') . decoded <$> (advance 2 >> upToQuote (splitUnescaped '\''))
    Just ('"', _) | '"' `elem` quotes context -> advance 1 >> doubleQuoted
    Just (c, _)
        | isNamePart c, not (isDigit c) ->
            let (name, rest) = T.span isNamePart next in Variable name "" [] <$ skip name rest
        | isDigit c || c `elem` ['@', '*', '#', '?', '-', '$', '!'] ->
            Variable (T.singleton c) "" [] <$ advance 2
    _ -> Plain "$" <$ advance 1

-- | A parameter expansion, after "${".
variable :: Context -> Parser Part
variable context = look >>= \t -> case T.uncons t of
    -- A command substitution without a subshell, new in bash 5.3.
    Just (c, _) | c `elem` [' ', '\t', '\n', '|'] -> Output <$> (advance 1 >> statements <* keyword "}")
    _ -> do
        let (sigil, afterSigil) = case T.uncons t of
                Just (c, rest) | c `elem` ['#', '!'], startsParameter rest -> (T.singleton c, rest)
                _ -> ("", t)
            (name, afterName) = parameterName afterSigil
        skip (sigil <> name) afterName
        hasSubscript <- accept "["
        subscript <- if hasSubscript then parts' (bracketContext '[' ']') <* expect "]" else pure []
        o <- fromMaybe "" . (\r -> find (`T.isPrefixOf` r) variableOperators) <$> look
        advance (T.length o)
        argument <- parts' (argumentContext o)
        expect "}"
        pure (Variable name (sigil <> o) (subscript ++ argument))
  where
    startsParameter r = case T.uncons r of
        Just (c, rest) -> isNamePart c || c `elem` ['@', '*']
            || c `elem` ['#', '?', '-', '$', '!'] && T.take 1 rest == "}"
        Nothing -> False
    parameterName r = case T.uncons r of
        Just (c, _) | isDigit c -> T.span isDigit r
                    | isNamePart c -> T.span isNamePart r
                    | c `elem` ['@', '*', '#', '?', '-', '$', '!'] -> T.splitAt 1 r
        _ -> ("", r)
    isQuoted = null (quotes context)
    argumentContext o
        | isQuoted = Context (== '}') (single ++ ['"'])
            (`elem` single ++ ['$', '`', '"', '\\', '\n', '}']) Nothing False
        | otherwise = Context (== '}') ['\'', '"'] (const True) Nothing False
      -- In double quotes, single quotes have a meaning only in patterns.
      where single = ['\'' | T.take 1 o `elem` ["#", "%", "/", "^", ","]]

variableOperators :: [Text]
variableOperators =
    [ ":-", ":+", ":=", ":?", "##", "%%", "//", "/#", "/%", "^^", ",,", "-", "+", "=", "?", "#", "%"
    , "/", "^", ",", "@", ":", "~~", "~" ]

-- | An arithmetic expression, after "((".
arithmetic :: Parser Word'
arithmetic = Word' <$> parts' (bracketContext '(' ')') <* expect "))"

-- | Whether the parenthesis that ends the text is a double one. If not, "((" does not
-- start an arithmetic expression but two subshells. So does a very long one, as the
-- limit keeps a script full of open parentheses from taking forever.
closesTwice :: Text -> Bool
closesTwice = maybe False ("))" `T.isPrefixOf`) . closing '(' ')' . T.take 10000

-- | Find the bracket that closes one opened before the text.
closing :: Char -> Char -> Text -> Maybe Text
closing open close = go (0 :: Int)
  where
    go n t = let rest = T.dropWhile (\c -> c /= open && c /= close && c `notElem` ['\\', '\'', '"']) t
             in case T.uncons rest of
        Nothing -> Nothing
        Just (c, next)
            | c == '\\' -> go n (T.drop 1 next)
            | c == '\'' -> go n (T.drop 1 (T.dropWhile (/= '\'') next))
            | c == '"' -> go n (T.drop 1 (snd (splitUnescaped '"' next)))
            | c == open -> go (n + 1) next
            | n == 0 -> Just rest
            | otherwise -> go (n - 1) next

-- | Replace the escape sequences of "$'...'". Some of them stand for bytes.
decoded :: Text -> Text
decoded = T.decodeUtf8With lenientDecode . B.concat . pieces
  where
    pieces t = case T.breakOn "\\" t of
        (plain, rest) | T.null rest -> [T.encodeUtf8 plain]
                      | otherwise -> let (c, end) = escape (T.drop 1 rest) in T.encodeUtf8 plain : c : pieces end
    escape r = case T.uncons r of
        Just (c, next)
            | Just value <- lookup c simple -> (character value, next)
            | c == 'x' -> numeric byte 4 2 isHexDigit next
            | c == 'u' -> numeric codePoint 4 4 isHexDigit next
            | c == 'U' -> numeric codePoint 4 8 isHexDigit next
            | c == 'c' -> (T.encodeUtf8 (T.map (\d -> chr (ord d `mod` 32)) (T.take 1 next)), T.drop 1 next)
            | isOctDigit c -> numeric byte 3 3 isOctDigit r
            | otherwise -> (T.encodeUtf8 (T.pack ['\\', c]), next)
        Nothing -> ("\\", r)
    numeric :: (Int -> ByteString) -> Int -> Int -> (Char -> Bool) -> Text -> (ByteString, Text)
    numeric meaning bits size accepts r =
        let digits = T.takeWhile accepts (T.take size r)
        in (meaning (T.foldl' (\n d -> n `shiftL` bits .|. digitToInt d) 0 digits), T.drop (T.length digits) r)
    byte = B.singleton . fromIntegral
    codePoint n = if n <= ord maxBound then character (chr n) else ""
    character = T.encodeUtf8 . T.singleton
    simple = [ ('a', '\a'), ('b', '\b'), ('e', '\ESC'), ('E', '\ESC'), ('f', '\f'), ('n', '\n'), ('r', '\r')
             , ('t', '\t'), ('v', '\v'), ('\\', '\\'), ('\'', '\''), ('"', '"'), ('?', '?') ]
