-- | The syntax tree of a Python 3 module, up to Python 3.14.
module Language.Python.Syntax
    ( Argument (..), Case (..), Clause (..), Collection (..), Expr (..), Handler (..), Kind (..)
    , Module, Parameter (..), Pattern (..), Piece (..), Shape (..), Statement (..), Stmt (..)
    , TypeParameter (..)
      -- * Traversal
    , argumentValue, clausesOf, everyExpression, everyStatement, nestedStatements
    , closure, ownExpressions, subexpressions
    ) where

import Data.Maybe (catMaybes, maybeToList)
import Data.Text (Text)

type Module = [Stmt]

data Stmt = Stmt { stmtLine :: !Int, statement :: Statement }

data Statement
    = Function { isAsync :: !Bool, decorators :: [Expr], functionName :: !Text
               , typeParameters :: [TypeParameter], parameters :: [Parameter]
               , returns :: Maybe Expr, functionBody :: [Stmt] }
    | Class { classDecorators :: [Expr], className :: !Text, classTypeParameters :: [TypeParameter]
            , bases :: [Argument], classBody :: [Stmt] }
    | Return (Maybe Expr)
    | Delete [Expr]
    | Assign [Expr] Expr
    | AugmentedAssign Expr !Text Expr
    | AnnotatedAssign Expr Expr (Maybe Expr)
    | TypeAlias !Text [TypeParameter] Expr
    | For !Bool Expr Expr [Stmt] [Stmt]
    | While Expr [Stmt] [Stmt]
    | If Expr [Stmt] [Stmt]
    | With !Bool [(Expr, Maybe Expr)] [Stmt]
    | Match Expr [Case]
    | Raise (Maybe Expr) (Maybe Expr)
    | Try [Stmt] [Handler] [Stmt] [Stmt]
    | Assert Expr (Maybe Expr)
    | Import [(Text, Maybe Text)]
    | ImportFrom !Int !Text [(Text, Maybe Text)]    -- ^ the number of leading dots comes first
    | Declare !Text [Text]                          -- ^ global or nonlocal
    | ExprStmt Expr
    | Keyword !Text                                 -- ^ pass, break or continue

data Handler = Handler !Int (Maybe Expr) (Maybe Text) [Stmt]

data Case = Case Pattern (Maybe Expr) [Stmt]

data Pattern
    = PatternValue Expr
    | PatternSequence [Pattern]
    | PatternMapping [(Expr, Pattern)] (Maybe Text)
    | PatternClass Expr [Pattern] [(Text, Pattern)]
    | PatternStar (Maybe Text)
    | PatternAs (Maybe Pattern) (Maybe Text)        -- ^ both Nothing: the wildcard
    | PatternOr [Pattern]

data TypeParameter = TypeParameter !Text !Text (Maybe Expr) (Maybe Expr)
    -- ^ stars, name, bound, default

data Kind = PositionalOnly | Regular | Variadic | KeywordOnly | VariadicKeyword
    deriving (Eq, Show)

data Parameter = Parameter
    { kind :: !Kind, parameterName :: !Text, annotation :: Maybe Expr, defaultValue :: Maybe Expr }

data Expr = Expr { exprLine :: !Int, shape :: Shape }

data Shape
    = Name !Text
    | Constant !Text                    -- ^ True, False, None or ...
    | Number !Text                      -- ^ as written
    | Str !Text
    | Bytes !Text                       -- ^ one character per byte
    | Format [Piece]                    -- ^ f-string or t-string
    | Attribute Expr !Text
    | Subscript Expr Expr
    | Slice (Maybe Expr) (Maybe Expr) (Maybe Expr)
    | Call Expr [Argument]
    | Collection !Collection [Expr]
    | Dict [(Maybe Expr, Expr)]         -- ^ no key: **value
    | Comprehension !Collection Expr [Clause]
    | DictComprehension Expr Expr [Clause]
    | Generator Expr [Clause]
    | Lambda [Parameter] Expr
    | Unary !Text Expr
    | Binary Expr !Text Expr
    | Boolean !Text [Expr]
    | Compare Expr [(Text, Expr)]
    | Conditional Expr Expr Expr        -- ^ test, then, else
    | Walrus !Text Expr
    | Starred Expr
    | Await Expr
    | Yield (Maybe Expr)
    | YieldFrom Expr

data Collection = List | Tuple | Set
    deriving (Eq, Show)

data Argument = Positional Expr | Named !Text Expr | Unpacked Expr

data Clause = Clause !Bool Expr Expr [Expr]    -- ^ async, target, source, conditions

data Piece = Literal !Text | Field Expr (Maybe Char) (Maybe [Piece])

-- | Statements and all statements in their blocks.
everyStatement :: [Stmt] -> [Stmt]
everyStatement = closure nestedStatements

-- | Items and everything reachable from them, in time linear in their number even
-- if they are nested deeply, as in "1+1+1+...".
closure :: (a -> [a]) -> [a] -> [a]
closure inside items = foldr visit [] items
  where visit item rest = item : foldr visit rest (inside item)

nestedStatements :: Stmt -> [Stmt]
nestedStatements s = case statement s of
    Function { functionBody = body } -> body
    Class { classBody = body } -> body
    For _ _ _ body orElse -> body ++ orElse
    While _ body orElse -> body ++ orElse
    If _ body orElse -> body ++ orElse
    With _ _ body -> body
    Match _ cases -> concat [body | Case _ _ body <- cases]
    Try body handlers orElse finally -> body ++ concat [b | Handler _ _ _ b <- handlers] ++ orElse ++ finally
    _ -> []

-- | The outermost expressions of a statement, without those of the statements in it.
ownExpressions :: Stmt -> [Expr]
ownExpressions s = case statement s of
    Function { decorators = ds, typeParameters = ts, parameters = ps, returns = r } ->
        ds ++ concatMap ofTypeParameter ts ++ concatMap ofParameter ps ++ maybeToList r
    Class ds _ ts arguments _ -> ds ++ concatMap ofTypeParameter ts ++ map argumentValue arguments
    Return v -> maybeToList v
    Delete vs -> vs
    Assign targets v -> targets ++ [v]
    AugmentedAssign target _ v -> [target, v]
    AnnotatedAssign target a v -> target : a : maybeToList v
    TypeAlias _ ts v -> concatMap ofTypeParameter ts ++ [v]
    For _ target source _ _ -> [target, source]
    While test _ _ -> [test]
    If test _ _ -> [test]
    With _ items _ -> concat [v : maybeToList target | (v, target) <- items]
    Match subject cases -> subject : concat [ofPattern p ++ maybeToList guard | Case p guard _ <- cases]
    Raise a b -> catMaybes [a, b]
    Try _ handlers _ _ -> catMaybes [caught | Handler _ caught _ _ <- handlers]
    Assert test reason -> test : maybeToList reason
    ExprStmt v -> [v]
    Import _ -> []
    ImportFrom {} -> []
    Declare _ _ -> []
    Keyword _ -> []
  where
    ofTypeParameter (TypeParameter _ _ bound value) = catMaybes [bound, value]

ofParameter :: Parameter -> [Expr]
ofParameter p = catMaybes [annotation p, defaultValue p]

ofPattern :: Pattern -> [Expr]
ofPattern p = case p of
    PatternValue v -> [v]
    PatternSequence ps -> concatMap ofPattern ps
    PatternMapping entries _ -> concat [key : ofPattern q | (key, q) <- entries]
    PatternClass c ps named -> c : concatMap ofPattern (ps ++ map snd named)
    PatternStar _ -> []
    PatternAs q _ -> maybe [] ofPattern q
    PatternOr ps -> concatMap ofPattern ps

-- | Expressions and everything in them.
everyExpression :: [Expr] -> [Expr]
everyExpression = closure subexpressions

subexpressions :: Expr -> [Expr]
subexpressions e = case shape e of
    Format pieces -> concatMap ofPiece pieces
    Attribute v _ -> [v]
    Subscript v index -> [v, index]
    Slice a b c -> catMaybes [a, b, c]
    Call f arguments -> f : map argumentValue arguments
    Collection _ vs -> vs
    Dict entries -> concat [maybeToList key ++ [v] | (key, v) <- entries]
    Comprehension _ v clauses -> v : concatMap ofClause clauses
    DictComprehension key v clauses -> key : v : concatMap ofClause clauses
    Generator v clauses -> v : concatMap ofClause clauses
    Lambda ps v -> concatMap ofParameter ps ++ [v]
    Unary _ v -> [v]
    Binary a _ b -> [a, b]
    Boolean _ vs -> vs
    Compare v others -> v : map snd others
    Conditional test a b -> [test, a, b]
    Walrus _ v -> [v]
    Starred v -> [v]
    Await v -> [v]
    Yield v -> maybeToList v
    YieldFrom v -> [v]
    Name _ -> []
    Constant _ -> []
    Number _ -> []
    Str _ -> []
    Bytes _ -> []
  where
    ofClause (Clause _ target source conditions) = target : source : conditions
    ofPiece (Literal _) = []
    ofPiece (Field v _ spec) = v : maybe [] (concatMap ofPiece) spec

clausesOf :: Expr -> [Clause]
clausesOf e = case shape e of
    Comprehension _ _ clauses -> clauses
    DictComprehension _ _ clauses -> clauses
    Generator _ clauses -> clauses
    _ -> []

argumentValue :: Argument -> Expr
argumentValue a = case a of
    Positional v -> v
    Named _ v -> v
    Unpacked v -> v
