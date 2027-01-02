module Main (main) where

import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)

import Check
import DjangoTest
import LanguagesTest
import ParserTest
import ProjectRulesTest
import PythonProjectTest
import PythonRulesTest
import ReadmeTest
import ReportTest
import RequirementsTest
import ScanTest
import ShellParserTest
import ShellRulesTest
import ShownTest
import TextRulesTest

main :: IO ()
main = do
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    examples <- exampleChecks
    runChecks $ concat
        [ parserChecks, shellParserChecks, reportChecks, textChecks, projectChecks, pythonChecks, shellChecks
        , languagesChecks, scanChecks, examples
        , pythonProjectChecks, modelChecks, routeChecks, accessChecks, readmeChecks, requirementsChecks, shownChecks ]
