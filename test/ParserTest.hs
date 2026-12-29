{-# LANGUAGE OverloadedStrings #-}
-- | What Oracle.hs cannot test: source that Python rejects, and hostile nesting.
module ParserTest (parserChecks) where

import Data.Text (Text)
import qualified Data.Text as T

import Check
import Language.Python.Parser
import Language.Python.Syntax

parserChecks :: [Check]
parserChecks = group "parser" $
    [ equal ("rejects " ++ show code) (Just (at, message)) (problem code)
    | (code, at, message) <-
        [ ("print 'Python 2'", 1, "expected the end of the line")
        , ("x = 1\ny = (2", 2, "unclosed bracket")
        , ("x = 'a\n'", 1, "unterminated string")
        , ("x = '''a\n\n", 1, "unterminated string")
        , ("if x:\npass", 2, "expected an indented block")
        , ("if x:\n    a\n  b", 3, "inconsistent indentation")
        , ("x = 1 $ 2", 1, "unexpected character '$'")
        , ("x = '\\xg0'", 1, "malformed escape sequence")
        , ("f'{x'", 1, "unterminated string")
        , ("class", 1, "expected a name") ] ]
    ++ [ equal ("accepts " ++ T.unpack (T.take 30 code) ++ "...") Nothing (problem code)
       | code <-
            -- Reading these twice at each level would take forever.
            [ "x = " <> T.replicate 150 "{" <> T.replicate 150 "}"
            , "x = " <> T.replicate 150 "{" <> "1" <> T.replicate 150 ":1}"
            , T.concat [T.replicate n " " <> "with (a, b) as c:\n" | n <- [0 .. 90]]
                <> T.replicate 91 " " <> "d"
            , T.concat [ T.replicate (2 * n) " " <> "match (a):\n" <> T.replicate (2 * n + 1) " " <> "case b:\n"
                       | n <- [0 .. 45] ] <> T.replicate 92 " " <> "c"
            , "x = " <> T.intercalate "+" (replicate 100000 "1")
            , "" ] ]
    ++ [ check ("limits " ++ T.unpack (T.take 30 code) ++ "...") (pure (problem code /= Nothing))
       | code <-
            [ T.replicate 100000 "(", "x = " <> T.replicate 100000 "-" <> "1"
            , "x = " <> T.replicate 100000 "lambda: " <> "1", "x" <> T.replicate 100000 ".a"
            , "x = " <> T.replicate 1000 "f'{" ] ]
    ++
    [ equal "reads soft keywords as names" ["match", "case", "type"]
        [ name | Right tree <- [parseModule "match(x)\ncase = 1\ntype[x]"]
               , Expr _ (Name name) <- everyExpression (concatMap ownExpressions tree), name /= "x" ]
    , equal "leaves comments out of the source that f\"{x=}\" shows" ["1 \n + 2 \n = \n "]
        [ t | Right tree <- [parseModule "f\"\"\"{1 # a\n + 2 # b\n = # c\n }\"\"\""]
            , Expr _ (Format (Literal t : _)) <- concatMap ownExpressions tree ]
    , equal "counts lines within strings and brackets" [1, 4, 6]
        [stmtLine s | Right tree <- [parseModule "'''a\nb\n'''\n(x,\ny)\nz"], s <- tree] ]

problem :: Text -> Maybe (Int, String)
problem code = case parseModule code of
    Left (SyntaxError at message) -> Just (at, message)
    Right tree -> length (everyExpression (concatMap ownExpressions (everyStatement tree))) `seq` Nothing
