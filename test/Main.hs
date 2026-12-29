module Main (main) where

import Check
import ParserTest
import ProjectRulesTest
import ReportTest
import TextRulesTest

main :: IO ()
main = runChecks (concat [parserChecks, reportChecks, textChecks, projectChecks])
