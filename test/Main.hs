module Main (main) where

import Check
import ParserTest
import ReportTest
import TextRulesTest

main :: IO ()
main = runChecks (concat [parserChecks, reportChecks, textChecks])
