module Main (main) where

import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)

import Check
import ParserTest
import ProjectRulesTest
import PythonRulesTest
import ReportTest
import ScanTest
import TextRulesTest

main :: IO ()
main = do
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    examples <- exampleChecks
    runChecks $ concat
        [parserChecks, reportChecks, textChecks, projectChecks, pythonChecks, scanChecks, examples]
