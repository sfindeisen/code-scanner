module Main (main) where

import Check
import ParserTest

main :: IO ()
main = runChecks (concat [parserChecks])
