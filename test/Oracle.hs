-- | Compares our parsers with those of the languages themselves.
--
-- Checks every Python file and shell script below the given directories. Files that
-- Python or bash reject are skipped, since there is nothing to compare with.
module Main (main) where

import Control.Monad (filterM)
import qualified Data.ByteString as B
import Data.List (intercalate, sort)
import Data.Maybe (catMaybes)
import System.Directory
import System.Environment (getArgs)
import System.Exit
import System.FilePath ((</>))
import System.IO

import File
import Language.Shell.Rules (isShellScript)
import Parallel
import PythonOracle
import ShellOracle

main :: IO ()
main = do
    hSetEncoding stdout utf8
    files <- getArgs >>= fmap concat . mapM filesBelow
    results <- inParallel compareFile files
    let found = concat (zipWith (\name -> map ((,) name)) files results)
        different = [(name, problem) | (name, Just (Just problem)) <- found]
        compared = catMaybes (map snd found)
    mapM_ (\(name, problem) -> putStrLn (name ++ ": " ++ problem)) different
    putStrLn $ intercalate ", "
        [ show (length compared) ++ " files compared", show (length different) ++ " different"
        , show (length found - length compared) ++ " skipped" ]
    if null different && not (null compared) then exitSuccess else exitFailure

filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
    names <- map (directory </>) . sort <$> listDirectory directory
    own <- filterM (fmap not . pathIsSymbolicLink) names
    directories <- filterM doesDirectoryExist own
    files <- filterM doesFileExist own
    (files ++) . concat <$> mapM filesBelow directories

-- | The result of the one comparison that applies to a file, if any: Nothing if its
-- language rejects it, or else the difference if there is one.
compareFile :: FilePath -> IO [Maybe (Maybe String)]
compareFile name = do
    file <- (\bytes -> makeFile name bytes False) <$> B.readFile name
    case () of
        _ | suffix name == ".py" -> (: []) <$> comparePython file
          | isShellScript file -> (: []) <$> compareShell file
          | otherwise -> pure []
