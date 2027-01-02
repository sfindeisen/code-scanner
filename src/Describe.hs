{-# LANGUAGE OverloadedStrings #-}
-- | Reads a project and describes what it is, without running any of it.
module Describe (describe) where

import Control.Exception (evaluate)
import Control.Monad (join)
import Control.DeepSeq (force)
import Data.Char (toLower)
import Data.Either (partitionEithers)
import Data.List (isInfixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import System.FilePath (joinPath, splitDirectories, takeDirectory, takeFileName)
import System.Timeout (timeout)

import Django.Description
import File
import Language.Python.Parser
import Language.Python.Project
import Language.Python.Requirements
import Language.Python.Source
import Language.Python.Syntax (Module)
import Parallel
import Report
import Scan
import Shown
import Walk

-- | Describe the project in a directory, or tell why not. Throws an IOException if the
-- directory itself cannot be read.
--
-- Whoever wrote the project may want it to look harmless, so the description comes with
-- the result of the scan and with everything that was left out.
describe :: FilePath -> IO (Either String [String])
describe directory = do
    (root, unread, names) <- walk directory
    let isPython name = suffix name == ".py"
        -- Libraries that the project brings along, if it does.
        bundled name = [joinPath (before ++ ["site-packages"]) | let (before, rest) = break (== "site-packages") (splitDirectories (takeDirectory name)), not (null rest)]
        isRelevant name = isPython name || isRequirementsFile name || "readme" `isInfixOf` map toLower (takeFileName name)
        leftOut = Map.fromListWith (+) [(d, 1 :: Int) | name <- names, isPython name, d <- bundled name]
    description <- timeout maxTime $ do
        results <- inParallel (readPart root) (filter (null . bundled) (filter isRelevant names))
        let (problems, found) = partitionEithers results
            (files, trees) = partitionEithers found
            skipped = [labeled "skipped" [named (T.pack (path f)) <> maybe "" ((":" <>) . number) (line f), quoted (T.pack (message f))] | f <- unread ++ problems]
                ++ [labeled "skipped" [named (T.pack d), number n <> " Python files of libraries, which may differ from the originals"] | (d, n) <- Map.toList leftOut]
        evaluate . force . fmap (map (map toString) . (++ [skipped])) $ describeDjango (T.pack (takeFileName root)) files (makeProject trees)
    case description of
        Nothing -> pure (Left "gave up after five minutes, though an honest project takes seconds")
        Just Nothing -> pure (Left "no Django project found")
        Just (Just sections) -> do
            (_, findings) <- scan directory
            pure (Right (concatMap (++ [""]) (filter (not . null) (sections ++ [map toString (summary findings)]))))

maxTime :: Int
maxTime = 5 * 60 * 1000000

-- | The findings of a scan by rule, the worst first.
summary :: [Finding] -> [Shown]
summary findings = table "scan" $
    [ [named (T.pack (show s)), named (T.pack r), number (length group) <> (if length group == 1 then " finding in " else " findings, such as in ") <> named (T.pack (path first))]
    | ((Down s, r), group@(first : _)) <- Map.toList groups ]
    ++ [["no findings, which proves nothing"] | null findings]
  where groups = Map.fromListWith (flip (++)) [((Down (severity f), rule f), [f]) | f <- sortOn path findings]

-- | Read a file, and parse it if it is Python.
readPart :: FilePath -> FilePath -> IO (Either Finding (Either File (FilePath, Module)))
readPart root name = fmap join $ orNotScanned name $ do
    file <- readFileOf root name
    evaluate $ if isTruncated file then Left (problem "too large") else case pythonSource file of
        NotPython -> Right (Left file)
        Source source -> either (Left . notParsed) (\tree -> Right (Right (name, tree))) (parseModule source)
        UnusualEncoding _ -> Left (problem "unusual encoding")
        InvalidEncoding -> Left (problem "it is not valid UTF-8")
  where
    problem = finding MEDIUM "not-scanned" name
    notParsed e = (problem ("cannot be parsed as Python: " ++ errorMessage e)) { line = Just (errorLine e) }
