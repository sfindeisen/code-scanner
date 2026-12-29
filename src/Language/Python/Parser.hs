{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | A recursive-descent parser for Python 3.
--
-- It accepts some programs that Python rejects, such as assignments to literals:
-- they cannot run, so nothing is lost by analyzing them. Programs that Python
-- accepts must get the same tree as in Python, or code could hide in the
-- difference; test/Oracle.hs checks this.
module Language.Python.Parser (SyntaxError (..), parseModule) where

import Control.Monad
import qualified Data.Map.Strict as Map
import Data.Maybe
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Language.Python.Lexer
import Language.Python.Syntax

data SyntaxError = SyntaxError { errorLine :: !Int, errorMessage :: String }
    deriving (Eq, Show)

-- | A parser gets the nesting depth and the tokens to read.
newtype Parser a = Parser { runParser :: Int -> [Token] -> Either SyntaxError (a, [Token]) }

instance Functor Parser where
    fmap = liftM

instance Applicative Parser where
    pure a = Parser $ \_ tokens -> Right (a, tokens)
    (<*>) = ap

instance Monad Parser where
    p >>= f = Parser $ \depth tokens -> case runParser p depth tokens of
        Left e -> Left e
        Right (a, rest) -> runParser (f a) depth rest

-- | Parse source whose only line break is "\n".
parseModule :: Text -> Either SyntaxError Module
parseModule source = fst <$> runParser (statementsUntil End) 0 (tokenize source)

-- * Primitives

peek :: Parser Lexeme
peek = Parser $ \_ tokens -> Right (lexeme (head tokens), tokens)

-- | The token after the next one.
peekSecond :: Parser Lexeme
peekSecond = Parser $ \_ tokens -> Right (maybe End lexeme (listToMaybe (drop 1 tokens)), tokens)

currentLine :: Parser Int
currentLine = Parser $ \_ tokens -> Right (tokenLine (head tokens), tokens)

-- | Go to the next token. The last one, End or Invalid, stays.
advance :: Parser ()
advance = Parser $ \_ tokens -> Right ((), if null (tail tokens) then tokens else tail tokens)

failure :: String -> Parser a
failure expected = Parser $ \_ tokens -> Left $ case head tokens of
    Token line (Invalid message) -> SyntaxError line message
    Token line _ -> SyntaxError line ("expected " ++ expected)

-- | Tell whether a parser would succeed here. Only for headers, which do not nest:
-- reading a nested construct twice at each level takes exponential time.
succeeds :: Parser a -> Parser Bool
succeeds p = Parser $ \depth tokens ->
    Right (either (const False) (const True) (runParser p depth tokens), tokens)

-- | Enter a nested construct. The limit keeps hostile code from exhausting memory.
nested :: Parser a -> Parser a
nested p = Parser $ \depth tokens ->
    if depth > 1000 then Left (SyntaxError (tokenLine (head tokens)) "too deeply nested")
    else runParser p (depth + 1) tokens

accept :: Lexeme -> Parser Bool
accept wanted = peek >>= \found -> if found == wanted then True <$ advance else pure False

expect :: Lexeme -> Parser ()
expect wanted = accept wanted >>= \found -> unless found (failure (describe wanted))
  where
    describe (Symbol s) = T.unpack s
    describe (Word w) = T.unpack w
    describe End = "end"
    describe Indent = "an indented block"
    describe _ = "the end of the line"

symbol, keyword :: Text -> Parser ()
symbol = expect . Symbol
keyword = expect . Word

hasSymbol, hasKeyword :: Text -> Parser Bool
hasSymbol = accept . Symbol
hasKeyword = accept . Word

-- | Run a parser if the given token comes next, which is consumed.
after :: Lexeme -> Parser a -> Parser (Maybe a)
after token p = accept token >>= \found -> if found then Just <$> p else pure Nothing

identifier :: Parser Text
identifier = peek >>= \case
    Word w | not (isReserved w) -> w <$ advance
    _ -> failure "a name"

isReserved :: Text -> Bool
isReserved = (`Set.member` reserved)

reserved :: Set.Set Text
reserved = Set.fromList $ T.words
    "False None True and as assert async await break class continue def del elif else except \
    \finally for from global if import in is lambda nonlocal not or pass raise return try while \
    \with yield"

-- | Items separated by commas, with an optional trailing one, up to a closing token.
commaSeparated :: (Lexeme -> Bool) -> Parser a -> Parser ([a], Bool)
commaSeparated isEnd item = peek >>= \next -> if isEnd next then pure ([], False) else go
  where
    go = do
        first <- item
        hasComma <- hasSymbol ","
        if not hasComma then pure ([first], False) else peek >>= \next ->
            if isEnd next then pure ([first], True) else do
                (others, trailing) <- go
                pure (first : others, trailing)

listUntil :: Text -> Parser a -> Parser [a]
listUntil close item = fst <$> commaSeparated (== Symbol close) item <* symbol close

-- * Statements

statementsUntil :: Lexeme -> Parser [Stmt]
statementsUntil end = accept end >>= \done ->
    if done then pure [] else (++) <$> statements <*> statementsUntil end

-- | One compound statement, or the simple statements of a line.
statements :: Parser [Stmt]
statements = do
    line <- currentLine
    next <- peek
    second <- peekSecond
    let compound p = nested (advance *> ((: []) . Stmt line <$> p))
    case next of
        Word "if" -> compound ifStatement
        Word "while" -> compound (While <$> namedExpression <*> block <*> elseBlock)
        Word "for" -> compound (forStatement False)
        Word "try" -> compound tryStatement
        Word "with" -> compound (withStatement False)
        Word "def" -> compound (function False [])
        Word "class" -> compound (classStatement [])
        Word "async" -> compound asyncStatement
        Symbol "@" -> nested ((: []) <$> decorated)
        Word "match" | startsSubject second -> succeeds matchHeader >>= \isMatch ->
            if isMatch then nested ((: []) . Stmt line <$> matchStatement) else simpleStatements
        _ -> simpleStatements
  where
    startsSubject (Symbol s) = s `elem` ["(", "[", "{", "-", "*", "~", "...", "+"]
    startsSubject (Word w) = not (isReserved w) || w `elem` ["None", "True", "False", "not", "lambda", "await"]
    startsSubject l = l `notElem` [Newline, End]

simpleStatements :: Parser [Stmt]
simpleStatements = do
    first <- Stmt <$> currentLine <*> simpleStatement
    more <- hasSymbol ";"
    done <- accept Newline
    if done then pure [first] else
        if more then (first :) <$> simpleStatements else failure "the end of the line"

block :: Parser [Stmt]
block = symbol ":" *> body
  where
    body = accept Newline >>= \isBlock ->
        if isBlock then expect Indent *> statementsUntil Dedent else simpleStatements

elseBlock :: Parser [Stmt]
elseBlock = fromMaybe [] <$> after (Word "else") block

ifStatement :: Parser Statement
ifStatement = If <$> namedExpression <*> block <*> rest
  where
    rest = do
        line <- currentLine
        elif <- after (Word "elif") ifStatement
        maybe elseBlock (pure . (: []) . Stmt line) elif

forStatement, withStatement :: Bool -> Parser Statement
forStatement isAsynchronous =
    For isAsynchronous <$> targets <* keyword "in" <*> expressions <*> block <*> elseBlock

withStatement isAsynchronous = do
    isBracketed <- succeeds (bracketed <* symbol ":")
    With isAsynchronous <$> (if isBracketed then bracketed else plain) <*> block
  where
    bracketed = symbol "(" *> listUntil ")" item
    plain = fst <$> commaSeparated (== Symbol ":") item
    item = (,) <$> expression <*> after (Word "as") target

asyncStatement :: Parser Statement
asyncStatement = peek >>= \case
    Word "def" -> advance *> function True []
    Word "for" -> advance *> forStatement True
    Word "with" -> advance *> withStatement True
    _ -> failure "def, for or with"

decorated :: Parser Stmt
decorated = do
    found <- some' (symbol "@" *> namedExpression <* expect Newline)
    line <- currentLine
    Stmt line <$> (peek >>= \case
        Word "def" -> advance *> function False found
        Word "class" -> advance *> classStatement found
        Word "async" -> advance *> keyword "def" *> function True found
        _ -> failure "a function or class")
  where
    some' p = p >>= \first -> peek >>= \next ->
        if next == Symbol "@" then (first :) <$> some' p else pure [first]

function :: Bool -> [Expr] -> Parser Statement
function isAsynchronous found = Function isAsynchronous found
    <$> identifier <*> typeParameterList <* symbol "("
    <*> parameterList True ")" <* symbol ")"
    <*> after (Symbol "->") expressions <*> block

classStatement :: [Expr] -> Parser Statement
classStatement found = Class found
    <$> identifier <*> typeParameterList
    <*> (fromMaybe [] <$> after (Symbol "(") arguments) <*> block

typeParameterList :: Parser [TypeParameter]
typeParameterList = fromMaybe [] <$> after (Symbol "[") (listUntil "]" parameter)
  where
    parameter = TypeParameter <$> stars <*> identifier <*> after (Symbol ":") expression
        <*> after (Symbol "=") (starred expression)
    stars = peek >>= \case
        Symbol s | s `elem` ["*", "**"] -> s <$ advance
        _ -> pure ""

-- | Parameters of a function or a lambda, which has no annotations.
parameterList :: Bool -> Text -> Parser [Parameter]
parameterList isAnnotated close = go Regular []
  where
    -- The parameters found so far are in reverse order.
    go regular found = peek >>= \case
        Symbol s | s == close -> pure (reverse found)
        Symbol "/" -> advance *> comma *> go regular [p { kind = PositionalOnly } | p <- found]
        Symbol "**" -> advance *> next regular VariadicKeyword found
        Symbol "*" -> advance *> peek >>= \case
            Symbol "," -> advance *> go KeywordOnly found
            _ -> next KeywordOnly Variadic found
        _ -> next regular regular found
    next regular which found = do
        first <- Parameter which <$> identifier
            <*> (if isAnnotated then after (Symbol ":") (starred expression) else pure Nothing)
            <*> after (Symbol "=") expression
        comma
        go regular (first : found)
    comma = hasSymbol "," >>= \found -> unless found $ peek >>= \next' ->
        unless (next' == Symbol close) (failure ("a comma or " ++ T.unpack close))

tryStatement :: Parser Statement
tryStatement = Try <$> block <*> handlers <*> elseBlock
    <*> (fromMaybe [] <$> after (Word "finally") block)
  where
    handlers = do
        line <- currentLine
        handler <- after (Word "except") $ do
            _ <- hasSymbol "*"
            caught <- peek >>= \next ->
                if next == Symbol ":" then pure Nothing else Just <$> expressionList expression
            Handler line caught <$> after (Word "as") identifier <*> block
        maybe (pure []) (\first -> (first :) <$> handlers) handler

simpleStatement :: Parser Statement
simpleStatement = do
    next <- peek
    second <- peekSecond
    case next of
        Word "import" -> advance *> (Import <$> aliases dottedName)
        Word "from" -> advance *> importFrom
        Word "return" -> advance *> (Return <$> optionalExpressions)
        Word "raise" -> advance *> (peek >>= \case
            l | endsStatement l -> pure (Raise Nothing Nothing)
            _ -> Raise . Just <$> expression <*> after (Word "from") expression)
        Word "assert" -> advance *> (Assert <$> expression <*> after (Symbol ",") expression)
        Word "del" -> advance *> (Delete . fst <$> commaSeparated endsStatement target)
        Word w | w `elem` ["pass", "break", "continue"] -> Keyword w <$ advance
               | w `elem` ["global", "nonlocal"] ->
                    advance *> (Declare w . fst <$> commaSeparated endsStatement identifier)
        Word "type" | Word w <- second, not (isReserved w) ->
            advance *> (TypeAlias <$> identifier <*> typeParameterList <* symbol "=" <*> expression)
        _ -> expressionStatement

endsStatement :: Lexeme -> Bool
endsStatement l = l `elem` [Newline, Symbol ";", End]

optionalExpressions :: Parser (Maybe Expr)
optionalExpressions = peek >>= \next ->
    if endsStatement next || next `elem` map Symbol [")", "]", "}", "="] then pure Nothing
    else Just <$> expressions

dottedName :: Parser Text
dottedName = do
    first <- identifier
    others <- after (Symbol ".") dottedName
    pure (maybe first ((first <> ".") <>) others)

aliases :: Parser Text -> Parser [(Text, Maybe Text)]
aliases name = fst <$> commaSeparated (`elem` [Newline, Symbol ";", Symbol ")"]) alias
  where alias = (,) <$> name <*> after (Word "as") identifier

importFrom :: Parser Statement
importFrom = do
    level <- dots
    name <- peek >>= \next -> if next == Word "import" then pure "" else dottedName
    keyword "import"
    ImportFrom level name <$> (peek >>= \case
        Symbol "*" -> [("*", Nothing)] <$ advance
        Symbol "(" -> advance *> aliases identifier <* symbol ")"
        _ -> aliases identifier)
  where
    dots = peek >>= \case
        Symbol "." -> advance *> ((+ 1) <$> dots)
        Symbol "..." -> advance *> ((+ 3) <$> dots)
        _ -> pure 0

expressionStatement :: Parser Statement
expressionStatement = do
    first <- assigned
    peek >>= \case
        Symbol ":" -> advance *> (AnnotatedAssign first <$> expression <*> after (Symbol "=") assigned)
        Symbol "=" -> advance *> assignment [first]
        Symbol s | Just operator <- T.stripSuffix "=" s
                 , operator == "**" || operator `Map.member` precedences ->
            advance *> (AugmentedAssign first operator <$> assigned)
        _ -> pure (ExprStmt first)
  where
    assigned = peek >>= \next -> if next == Word "yield" then yieldExpression else expressions
    assignment before = do
        value <- assigned
        more <- hasSymbol "="
        if more then assignment (value : before) else pure (Assign (reverse before) value)

-- * Pattern matching

matchHeader :: Parser Expr
matchHeader = keyword "match" *> expressions <* symbol ":" <* expect Newline <* expect Indent
    <* (peek >>= \next -> unless (next == Word "case") (failure "case"))

matchStatement :: Parser Statement
matchStatement = Match <$> matchHeader <*> cases
  where
    cases = accept Dedent >>= \done -> if done then pure [] else (:) <$> oneCase <*> cases
    oneCase = keyword "case" *>
        (Case <$> openPattern <*> after (Word "if") namedExpression <*> block)

-- | A pattern in which a sequence needs no brackets.
openPattern :: Parser Pattern
openPattern = commaSeparated (`elem` [Symbol ":", Word "if"]) casePattern >>= \case
    ([single], False) | not (isStar single) -> pure single
    (several, _) -> pure (PatternSequence several)

isStar :: Pattern -> Bool
isStar (PatternStar _) = True
isStar _ = False

casePattern :: Parser Pattern
casePattern = nested $ hasSymbol "*" >>= \star ->
    if star then PatternStar <$> captured else do
        first <- closedPattern
        others <- alternatives
        let pattern' = if null others then first else PatternOr (first : others)
        after (Word "as") identifier >>= \case
            Nothing -> pure pattern'
            name -> pure (PatternAs (Just pattern') name)
  where
    alternatives = hasSymbol "|" >>= \more ->
        if more then (:) <$> closedPattern <*> alternatives else pure []

captured :: Parser (Maybe Text)
captured = (\name -> if name == "_" then Nothing else Just name) <$> identifier

closedPattern :: Parser Pattern
closedPattern = do
    next <- peek
    second <- peekSecond
    case next of
        Symbol "(" -> advance *> (commaSeparated (== Symbol ")") casePattern <* symbol ")") >>= \case
            ([single], False) | not (isStar single) -> pure single
            (several, _) -> pure (PatternSequence several)
        Symbol "[" -> advance *> (PatternSequence <$> listUntil "]" casePattern)
        Symbol "{" -> advance *> mapping []
        Word w | not (isReserved w), second `notElem` [Symbol ".", Symbol "("] ->
            PatternAs Nothing <$> captured
        Word w | not (isReserved w) -> do
            value <- located (Name w <$ advance) >>= attributes
            isClass <- hasSymbol "("
            if isClass then classPattern value else pure (PatternValue value)
        _ -> PatternValue <$> binary 4
  where
    attributes value = after (Symbol ".") identifier >>= \case
        Just name -> attributes (Expr (exprLine value) (Attribute value name))
        Nothing -> pure value
    mapping found = peek >>= \case
        Symbol "}" -> PatternMapping (reverse found) Nothing <$ advance
        Symbol "**" -> do
            rest <- advance *> captured
            _ <- hasSymbol ","
            PatternMapping (reverse found) rest <$ symbol "}"
        _ -> do
            entry <- (,) <$> binary 4 <* symbol ":" <*> casePattern
            more <- hasSymbol ","
            if more then mapping (entry : found)
            else PatternMapping (reverse (entry : found)) Nothing <$ symbol "}"
    classPattern value = do
        found <- listUntil ")" $ peekSecond >>= \case
            Symbol "=" -> Right <$> ((,) <$> identifier <* symbol "=" <*> casePattern)
            _ -> Left <$> casePattern
        pure (PatternClass value [p | Left p <- found] [p | Right p <- found])

-- * Expressions

located :: Parser Shape -> Parser Expr
located p = Expr <$> currentLine <*> p

-- | One expression, or several without parentheses as a tuple.
expressions :: Parser Expr
expressions = expressionList (starred namedExpression)

expressionList :: Parser Expr -> Parser Expr
expressionList = tupleOf (not . startsExpression)

tupleOf :: (Lexeme -> Bool) -> Parser Expr -> Parser Expr
tupleOf isEnd item = do
    line <- currentLine
    commaSeparated isEnd item >>= \case
        ([], _) -> failure "an expression"
        ([single], False) -> pure single
        (several, _) -> pure (Expr line (Collection Tuple several))

startsExpression :: Lexeme -> Bool
startsExpression = \case
    Word w -> not (isReserved w)
        || w `elem` ["None", "True", "False", "not", "lambda", "await", "yield"]
    Symbol s -> s `elem` ["(", "[", "{", "-", "+", "~", "...", "*", "**"]
    l -> l `notElem` [Newline, Indent, Dedent, End]

starred :: Parser Expr -> Parser Expr
starred p = peek >>= \next ->
    if next == Symbol "*" then located (advance *> (Starred <$> binary 0)) else p

namedExpression :: Parser Expr
namedExpression = do
    next <- peek
    second <- peekSecond
    case next of
        Word w | second == Symbol ":=" -> located (Walrus w <$> (advance *> advance *> expression))
        _ -> expression

expression :: Parser Expr
expression = nested $ do
    line <- currentLine
    isLambda <- hasKeyword "lambda"
    if isLambda
        then Expr line <$> (Lambda <$> parameterList False ":" <* symbol ":" <*> expression)
        else do
            value <- disjunction
            isConditional <- hasKeyword "if"
            if not isConditional then pure value else do
                test <- disjunction
                keyword "else"
                Expr line . Conditional test value <$> expression

yieldExpression :: Parser Expr
yieldExpression = located $ keyword "yield" *> (hasKeyword "from" >>= \isFrom ->
    if isFrom then YieldFrom <$> expression else Yield <$> optionalExpressions)

disjunction, conjunction, negation, comparison :: Parser Expr
disjunction = boolean "or" conjunction
conjunction = boolean "and" negation

negation = nested $ do
    line <- currentLine
    isNegated <- hasKeyword "not"
    if isNegated then Expr line . Unary "not" <$> negation else comparison

boolean :: Text -> Parser Expr -> Parser Expr
boolean operator operand = do
    line <- currentLine
    first <- operand
    others <- many' (after (Word operator) operand)
    pure (if null others then first else Expr line (Boolean operator (first : others)))

many' :: Parser (Maybe a) -> Parser [a]
many' p = p >>= maybe (pure []) (\a -> (a :) <$> many' p)

comparison = do
    line <- currentLine
    first <- binary 0
    others <- many' (operator >>= traverse (\o -> (,) o <$> binary 0))
    pure (if null others then first else Expr line (Compare first others))
  where
    operator = peek >>= \case
        Symbol s | s `elem` ["==", "!=", "<", "<=", ">", ">="] -> Just s <$ advance
        Word "in" -> Just "in" <$ advance
        Word "is" -> advance *> hasKeyword "not" >>= \isNot -> pure (Just (if isNot then "is not" else "is"))
        Word "not" -> advance *> keyword "in" *> pure (Just "not in")
        _ -> pure Nothing

-- | Left-associative operators and their precedence. "**" is not one of them.
precedences :: Map.Map Text Int
precedences = Map.fromList $ concat $ zipWith (\level names -> [(name, level) | name <- names]) [0 ..]
    [["|"], ["^"], ["&"], ["<<", ">>"], ["+", "-"], ["*", "/", "//", "%", "@"]]

-- | An operation whose operators have at least the given precedence.
binary :: Int -> Parser Expr
binary lowest = do
    line <- currentLine
    let continue left = peek >>= \case
            Symbol s | Just level <- Map.lookup s precedences, level >= lowest -> do
                advance
                right <- binary (level + 1)
                continue (Expr line (Binary left s right))
            _ -> pure left
    unary >>= continue

unary, power :: Parser Expr
unary = peek >>= \case
    Symbol s | s `elem` ["-", "+", "~"] -> nested (located (advance *> (Unary s <$> unary)))
    _ -> power

power = do
    line <- currentLine
    isAwait <- hasKeyword "await"
    base <- if isAwait then Expr line . Await <$> primary else primary
    after (Symbol "**") (nested unary) >>= \case
        Just index -> pure (Expr line (Binary base "**" index))
        Nothing -> pure base

primary :: Parser Expr
primary = do
    line <- currentLine
    -- Each link of a chain is resolved from its start, so its length is limited.
    let trailers :: Int -> Expr -> Parser Expr
        trailers count value = peek >>= \case
            _ | count > 1000 -> failure "a shorter chain of attributes, calls or subscripts"
            Symbol "." -> advance *> (Attribute value <$> identifier) >>= next
            Symbol "(" -> do
                open <- currentLine
                advance *> (Call value <$> argumentsFrom open) >>= next
            Symbol "[" -> advance *> (Subscript value <$> subscript <* symbol "]") >>= next
            _ -> pure value
          where next = trailers (count + 1) . Expr line
    atom >>= trailers 0

subscript :: Parser Expr
subscript = do
    index <- tupleOf (== Symbol "]") item
    pure $ case shape index of
        Starred _ -> Expr (exprLine index) (Collection Tuple [index])
        _ -> index
  where
    item = do
        line <- currentLine
        lower <- bound
        isSlice <- hasSymbol ":"
        if isSlice
            then Expr line <$> (Slice lower <$> bound <*> (join <$> after (Symbol ":") bound))
            else maybe (failure "an index") pure lower
    bound = peek >>= \next ->
        if next `elem` map Symbol [":", ",", "]"] then pure Nothing
        else Just <$> starred namedExpression

arguments :: Parser [Argument]
arguments = currentLine >>= argumentsFrom

-- | The arguments of a call, after the opening parenthesis on the given line.
argumentsFrom :: Int -> Parser [Argument]
argumentsFrom open = listUntil ")" $ do
    next <- peek
    second <- peekSecond
    case next of
        Symbol "**" -> advance *> (Unpacked <$> expression)
        Symbol "*" -> Positional <$> located (advance *> (Starred <$> expression))
        Word w | second == Symbol "=" -> advance *> advance *> (Named w <$> expression)
        _ -> do
            value <- namedExpression
            found <- clauses
            pure (Positional (if null found then value else Expr open (Generator value found)))

clauses :: Parser [Clause]
clauses = do
    next <- peek
    second <- peekSecond
    let isAsynchronous = next == Word "async" && second == Word "for"
    when isAsynchronous advance
    isClause <- hasKeyword "for"
    if not isClause then pure [] else do
        clause <- Clause isAsynchronous <$> targets <* keyword "in" <*> disjunction
            <*> many' (after (Word "if") disjunction)
        (clause :) <$> clauses

-- | Assignment targets, where "in" is not an operator.
targets, target :: Parser Expr
targets = expressionList target
target = starred (binary 0)

atom :: Parser Expr
atom = do
    line <- currentLine
    let single = fmap (Expr line)
    peek >>= \case
        Word w | w `elem` ["None", "True", "False"] -> Expr line (Constant w) <$ advance
               | not (isReserved w) -> Expr line (Name w) <$ advance
        Symbol "..." -> Expr line (Constant "...") <$ advance
        Digits d -> Expr line (Number d) <$ advance
        Symbol "(" -> advance *> parenthesized line
        Symbol "[" -> advance *> single (collection List "]")
        Symbol "{" -> advance *> single braces
        l | isString l -> single strings
        _ -> failure "an expression"

-- | What follows a parenthesis opened on the given line.
parenthesized :: Int -> Parser Expr
parenthesized line = (peek >>= \case
    Word "yield" -> yieldExpression
    _ -> elements ")" (starred namedExpression) >>= \case
        ([single], False) -> clauses >>= \found ->
            pure (if null found then single else Expr line (Generator single found))
        (several, _) -> pure (Expr line (Collection Tuple several))) <* symbol ")"

-- | Items up to a closing token or the clauses of a comprehension.
elements :: Text -> Parser a -> Parser ([a], Bool)
elements close = commaSeparated (`elem` [Symbol close, Word "for", Word "async"])

collection :: Collection -> Text -> Parser Shape
collection which close = do
    (found, _) <- elements close (starred namedExpression)
    generated <- clauses
    symbol close
    pure $ case found of
        [single] | not (null generated) -> Comprehension which single generated
        _ -> Collection which found

-- | A dictionary or set, after the opening brace.
braces :: Parser Shape
braces = do
    (found, _) <- elements "}" entry
    generated <- clauses
    symbol "}"
    case (found, generated) of
        ([Right (Just key, value)], _ : _) -> pure (DictComprehension key value generated)
        ([Left element], _ : _) -> pure (Comprehension Set element generated)
        (Left _ : _, _) -> pure (Collection Set [element | Left element <- found])
        _ -> pure (Dict [pair | Right pair <- found])
  where
    entry = hasSymbol "**" >>= \isUnpacked ->
        if isUnpacked then Right . (,) Nothing <$> binary 0 else do
            first <- starred namedExpression
            maybe (Left first) (Right . (,) (Just first)) <$> after (Symbol ":") expression

-- * Strings

isString :: Lexeme -> Bool
isString = \case
    StringLiteral _ -> True
    BytesLiteral _ -> True
    FormatLiteral _ -> True
    _ -> False

-- | Adjacent literals, which form a single one.
strings :: Parser Shape
strings = do
    found <- many' $ peek >>= \l -> if isString l then Just l <$ advance else pure Nothing
    pieces <- concat <$> traverse toPieces found
    let isFormat = or [True | FormatLiteral _ <- found]
        text = T.concat [t | Literal t <- pieces]
    pure $ case found of
        BytesLiteral _ : _ -> Bytes text
        _ | isFormat -> Format (joinLiterals pieces)
          | otherwise -> Str text
  where
    toPieces = \case
        StringLiteral t -> pure [Literal t]
        BytesLiteral t -> pure [Literal t]
        FormatLiteral fragments -> traverse toPiece fragments
        _ -> pure []

toPiece :: Fragment -> Parser Piece
toPiece (Plain t) = pure (Literal t)
toPiece (Replacement tokens conversion spec) =
    Field <$> field <*> pure conversion <*> traverse (fmap joinLiterals . traverse toPiece) spec
  where
    field = Parser $ \depth rest ->
        (\(found, _) -> (found, rest)) <$> runParser (nested (value <* expect End)) depth tokens
    value = peek >>= \next -> if next == Word "yield" then yieldExpression else expressions

joinLiterals :: [Piece] -> [Piece]
joinLiterals (Literal a : Literal b : rest) = joinLiterals (Literal (a <> b) : rest)
joinLiterals (Literal "" : rest) = joinLiterals rest
joinLiterals (piece : rest) = piece : joinLiterals rest
joinLiterals [] = []
