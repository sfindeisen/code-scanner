{-# LANGUAGE OverloadedStrings #-}
module ReportTest (reportChecks) where

import qualified Data.Text as T

import Check
import Report

reportChecks :: [Check]
reportChecks = group "report"
    [ equal "untrusted text cannot control the terminal"
        ["HIGH    a\\x1b[2J\\n\\u202e.py:1  [rule] message", "        > \\x1b]0;x\\x07'\"\\x7f"]
        (render [example { path = "a\x1b[2J\n\x202e.py", excerpt = "\x1b]0;x\x07'\"\x7f\r" }])
    , equal "the most severe comes last" ["LOW", "MEDIUM", "HIGH"]
        (map (takeWhile (/= ' ')) (render [example { severity = s } | s <- [HIGH, LOW, MEDIUM]]))
    , equal "repeats share a line"
        ["HIGH    a.py:1,2,3,4,5,6,7,8,9,10 (+2 more)  [rule] message"]
        (render [example { line = Just n } | n <- [12, 11 .. 1]])
    , equal "the excerpt shows what spaces push off-screen" ["        > x = 1; evil()"]
        (drop 1 (render [example { excerpt = "  x = 1;" <> T.replicate 500 " " <> "evil()" }])) ]
  where
    example = (finding HIGH "rule" "a.py" "message") { line = Just 1 }
