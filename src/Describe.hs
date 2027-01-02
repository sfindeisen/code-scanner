-- | Reads a project and describes what it is, without running any of it.
module Describe (describe) where

import Control.Exception (evaluate)
import Control.Monad (join)
import Data.Either (partitionEithers)
import Data.Char (toLower)
import Data.List (isInfixOf)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeDirectory, takeFileName)

import Django.Description
import File
import Language.Python.Parser
import Language.Python.Project
import Language.Python.Requirements
import Language.Python.Source
import Language.Python.Syntax (Module)
import Parallel
import Report
import Walk

-- | Describe the project in a directory, and list what could not be read. Nothing if it
-- is of no kind that we know. Throws an IOException if the directory itself cannot be read.
describe :: FilePath -> IO (Maybe [String], [Finding])
describe directory = do
    (root, unread, names) <- walk directory
    let own = filter (not . isForeign) names
        isForeign name = any (\d -> d `elem` ["node_modules", "site-packages"] || take 1 d == ".") (splitDirectories name)
            || any (`isAround` name) environments
        environments = [takeDirectory name | name <- names, takeFileName name == "pyvenv.cfg"]
        d `isAround` name = take (length (splitDirectories d)) (splitDirectories name) == splitDirectories d
    results <- inParallel (readPart root) (filter isRelevant own)
    let (problems, found) = partitionEithers results
        (files, trees) = partitionEithers found
        name = T.pack (takeFileName root)
    pure (map T.unpack <$> describeDjango name files (makeProject trees), unread ++ problems)
  where
    isRelevant name = suffix name == ".py" || isRequirementsFile name || "readme" `isInfixOf` map toLower (takeFileName name)

-- | Read a file, and parse it if it is Python.
readPart :: FilePath -> FilePath -> IO (Either Finding (Either File (FilePath, Module)))
readPart root name = fmap join $ orNotScanned name $ do
    file <- readFileOf root name
    evaluate $ case pythonSource file of
        NotPython -> Right (Left file)
        Source source -> either (Left . notParsed) (\tree -> Right (Right (name, tree))) (parseModule source)
        UnusualEncoding _ -> Left (problem "unusual encoding")
        InvalidEncoding -> Left (problem "it is not valid UTF-8")
  where
    problem = finding MEDIUM "not-scanned" name
    notParsed e = (problem ("cannot be parsed as Python: " ++ errorMessage e)) { line = Just (errorLine e) }
