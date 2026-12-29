{-# LANGUAGE OverloadedStrings #-}
-- | Prints the syntax tree of each Python file named on standard input, one line
-- per file, in the notation of oracle.py.
module Main (main) where

import Data.Char (isAscii, isPrint, ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Numeric (showHex)
import System.IO

import Python.Parser
import Python.Syntax

main :: IO ()
main = do
    mapM_ (\h -> hSetEncoding h utf8) [stdin, stdout]
    names <- lines <$> getContents
    mapM_ dump names
  where
    dump name = do
        source <- withFile name ReadMode $ \h -> do
            hSetEncoding h utf8_bom
            hSetNewlineMode h noNewlineTranslation
            T.hGetContents h
        putStrLn $ case parseModule (normalize source) of
            Left e -> "error " ++ show (errorLine e) ++ " " ++ errorMessage e
            Right tree -> list stmt tree ""
    normalize = T.replace "\r" "\n" . T.replace "\r\n" "\n"

node :: String -> [ShowS] -> ShowS
node name fields = showChar '(' . showString name . foldr field id fields . showChar ')'
  where field f rest = showChar ' ' . f . rest

list :: (a -> ShowS) -> [a] -> ShowS
list f items = showChar '[' . foldr (\a k -> f a . showChar ' ' . k) id items . showChar ']'

optional :: (a -> ShowS) -> Maybe a -> ShowS
optional = maybe (showChar '-')

text :: Text -> ShowS
text t = showChar '"' . flip (T.foldr escape) t . showChar '"'
  where
    escape c rest
        | isAscii c && isPrint c && c `notElem` ['"', '\\'] = c : rest
        | otherwise = '\\' : showHex (ord c) (';' : rest)

flag :: Bool -> ShowS
flag b = showChar (if b then '1' else '0')

expr :: Expr -> ShowS
expr (Expr line e) = case e of
    Name n -> at "Name" [text n]
    Constant c -> at "Constant" [text c]
    Number _ -> at "Number" []
    Str t -> at "Str" [text t]
    Bytes t -> at "Bytes" [text t]
    Format ps -> at "Format" [list piece ps]
    Attribute v n -> at "Attribute" [expr v, text n]
    Subscript v i -> at "Subscript" [expr v, expr i]
    Slice a b c -> at "Slice" (map (optional expr) [a, b, c])
    Call f as -> at "Call" [expr f, list argument as]
    Collection c es -> at (show c) [list expr es]
    Dict es -> at "Dict" [list (\(k, v) -> node "" [optional expr k, expr v]) es]
    Comprehension c v cs -> at (show c ++ "Comp") [expr v, list clause cs]
    DictComprehension k v cs -> at "DictComp" [expr k, expr v, list clause cs]
    Generator v cs -> at "Generator" [expr v, list clause cs]
    Lambda ps b -> at "Lambda" [list parameter ps, expr b]
    Unary o v -> at "Unary" [text o, expr v]
    Binary a o b -> at "Binary" [expr a, text o, expr b]
    Boolean o es -> at "Boolean" [text o, list expr es]
    Compare a os -> at "Compare" [expr a, list (\(o, b) -> node "" [text o, expr b]) os]
    Conditional t a b -> at "Conditional" [expr t, expr a, expr b]
    Walrus n v -> at "Walrus" [text n, expr v]
    Starred v -> at "Starred" [expr v]
    Await v -> at "Await" [expr v]
    Yield v -> at "Yield" [optional expr v]
    YieldFrom v -> at "YieldFrom" [expr v]
  where at name fields = node name (shows line : fields)

piece :: Piece -> ShowS
piece (Literal t) = text t
piece (Field v c s) = node "Field" [expr v, optional showChar c, optional (list piece) s]

argument :: Argument -> ShowS
argument (Positional v) = expr v
argument (Named n v) = node "Named" [text n, expr v]
argument (Unpacked v) = node "Unpacked" [expr v]

clause :: Clause -> ShowS
clause (Clause a t s cs) = node "Clause" [flag a, expr t, expr s, list expr cs]

parameter :: Parameter -> ShowS
parameter (Parameter k n a d) = node (show k) [text n, optional expr a, optional expr d]

typeParameter :: TypeParameter -> ShowS
typeParameter (TypeParameter s n b d) = node "TypeParameter" [text s, text n, optional expr b, optional expr d]

alias :: (Text, Maybe Text) -> ShowS
alias (n, a) = node "" [text n, optional text a]

block :: [Stmt] -> ShowS
block = list stmt

stmt :: Stmt -> ShowS
stmt (Stmt line s) = case s of
    Function a ds n ts ps r b -> at "Function"
        [flag a, list expr ds, text n, list typeParameter ts, list parameter ps, optional expr r, block b]
    Class ds n ts as b -> at "Class" [list expr ds, text n, list typeParameter ts, list argument as, block b]
    Return v -> at "Return" [optional expr v]
    Delete vs -> at "Delete" [list expr vs]
    Assign ts v -> at "Assign" [list expr ts, expr v]
    AugmentedAssign t o v -> at "AugmentedAssign" [expr t, text o, expr v]
    AnnotatedAssign t a v -> at "AnnotatedAssign" [expr t, expr a, optional expr v]
    TypeAlias n ts v -> at "TypeAlias" [text n, list typeParameter ts, expr v]
    For a t v b e -> at "For" [flag a, expr t, expr v, block b, block e]
    While t b e -> at "While" [expr t, block b, block e]
    If t b e -> at "If" [expr t, block b, block e]
    With a is b -> at "With" [flag a, list (\(v, t) -> node "" [expr v, optional expr t]) is, block b]
    Match v cs -> at "Match" [expr v, list (\(Case p g b) -> node "" [pattern' p, optional expr g, block b]) cs]
    Raise a b -> at "Raise" [optional expr a, optional expr b]
    Try b hs e f -> at "Try" [block b, list handler hs, block e, block f]
    Assert t m -> at "Assert" [expr t, optional expr m]
    Import ns -> at "Import" [list alias ns]
    ImportFrom l n ns -> at "ImportFrom" [shows l, text n, list alias ns]
    Declare w ns -> at "Declare" [text w, list text ns]
    ExprStmt v -> at "Expr" [expr v]
    Keyword w -> at "Keyword" [text w]
  where
    at name fields = node name (shows line : fields)
    handler (Handler l t n b) = node "Handler" [shows l, optional expr t, optional text n, block b]

pattern' :: Pattern -> ShowS
pattern' p = case p of
    PatternValue v -> node "Value" [expr v]
    PatternSequence ps -> node "Sequence" [list pattern' ps]
    PatternMapping es r -> node "Mapping" [list (\(k, v) -> node "" [expr k, pattern' v]) es, optional text r]
    PatternClass c ps ns -> node "ClassOf"
        [expr c, list pattern' ps, list (\(n, v) -> node "" [text n, pattern' v]) ns]
    PatternStar n -> node "Star" [optional text n]
    PatternAs q n -> node "As" [optional pattern' q, optional text n]
    PatternOr ps -> node "Or" [list pattern' ps]
