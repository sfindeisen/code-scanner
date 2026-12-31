{-# LANGUAGE OverloadedStrings #-}
-- | What Oracle.hs cannot test: scripts that bash rejects, and hostile ones.
module ShellParserTest (shellParserChecks) where

import Data.Text (Text)
import qualified Data.Text as T

import Check
import Language.Shell.Parser
import Language.Shell.Syntax

shellParserChecks :: [Check]
shellParserChecks = group "shell parser" $
    [ equal ("rejects " ++ show code) (length before, Just (SyntaxError at message)) (length found, problem)
    | (code, before, at, message) <-
        [ ("echo 'a\n", [], 1, "unterminated string")
        , ("a\nb; )\nc", ["a", "b"], 2, "unexpected \")\"")
        , ("a\nif b; then\nc\n", ["a"], 4, "expected fi, not the end")
        , ("a | | b", [], 1, "unexpected \"|\"")
        , ("echo $(a", [], 1, "expected ), not the end")
        , ("echo ${a", [], 1, "expected }, not the end")
        , ("case a in b) c", [], 1, "expected esac, not the end")
        , ("}", [], 1, "unexpected \"}\"") ] :: [(Text, [Text], Int, String)]
    , let (found, problem) = parseScript code ]
    ++ [ equal ("accepts " ++ T.unpack (T.take 30 code) ++ "...") Nothing (snd (parseScript code))
       | code <-
            [ "", "# only a comment", "cat <<A\nnever ended\n"
            -- Scanning ahead or gathering text at each step would take forever.
            , T.replicate 100000 "a[ ", T.replicate 100000 "a[", "echo `" <> T.replicate 200000 "\\\\" <> "`"
            , "cat " <> T.concat ["<<E" <> T.pack (show n) <> " " | n <- [1 .. 20000 :: Int]] <> "\n"
            , T.concat ["x=1 cat <<E\n$x\nE\n" | _ <- [1 .. 20000 :: Int]] ] ]
    ++ [ equal ("limits " ++ T.unpack (T.take 30 code) ++ "...") (Just "too deeply nested")
            (errorMessage <$> snd (parseScript code))
       | code <- map (T.replicate 100000) ["(", "((", "$(", "$((", "{ ", "if ", "! ", "${a:-", "<(", "\"$("] ]
    ++ [ equal "counts lines" [1, 4, 8]
            (map statementLine (fst (parseScript "a 'x\n\ny'\ncat <<E \\\n b\n$x\nE\nc"))) ]
