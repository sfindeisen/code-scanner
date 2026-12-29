{-# LANGUAGE ScopedTypeVariables #-}
-- | Reads a project and applies all rules to it.
module Scan (scan) where

import Control.DeepSeq (force)
import Control.Exception
import qualified Data.ByteString as B
import Data.List (isPrefixOf, sort)
import qualified Data.Text as T
import System.Directory (canonicalizePath, listDirectory)
import System.FilePath (splitDirectories, (</>))
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (ioeGetErrorString)
import System.Posix.Files

import File
import ProjectRules (checkProject)
import PythonRules (checkPython)
import Report
import TextRules (checkText)

-- | Scan everything below a directory. Returns the number of files read and the
-- findings; whatever cannot be read becomes a finding too. Symbolic links are
-- never followed. Throws an IOException if the directory itself cannot be read.
scan :: FilePath -> IO (Int, [Finding])
scan directory = do
    root <- canonicalizePath directory
    names <- listDirectory root
    total <$> mapM (scanEntry root) (sort names)

total :: [(Int, [Finding])] -> (Int, [Finding])
total results = let (counts, found) = unzip results in (sum counts, concat found)

scanEntry :: FilePath -> FilePath -> IO (Int, [Finding])
scanEntry root name = (status >>= scanAs) `catch` \(e :: IOException) ->
    pure (0, [notScanned (ioeGetErrorString e)])
  where
    full = root </> name
    status = getSymbolicLinkStatus full
    notScanned = finding MEDIUM "not-scanned" name
    scanAs s
        | isSymbolicLink s = (,) 0 <$> checkSymlink root name
        | isDirectory s = do
            names <- listDirectory full
            total <$> mapM (scanEntry root . (name </>)) (sort names)
        | isRegularFile s = do
            found <- scanFile root name
            pure (length found `seq` (1, found))
        | otherwise = pure (0, [notScanned "device, socket or FIFO"])

checkSymlink :: FilePath -> FilePath -> IO [Finding]
checkSymlink root name = do
    target <- canonicalizePath (root </> name)
    pure [ (finding MEDIUM "symlink" name "points outside the project") { excerpt = T.pack target }
         | not (splitDirectories root `isPrefixOf` splitDirectories target) ]

maxBytes :: Int
maxBytes = 10 * 1024 * 1024

scanFile :: FilePath -> FilePath -> IO [Finding]
scanFile root name = do
    bytes <- withBinaryFile (root </> name) ReadMode $ \h -> do
        size <- hFileSize h
        B.hGet h (fromInteger (min (toInteger maxBytes) size + 1))
    let file = makeFile name (B.take maxBytes bytes) (B.length bytes > maxBytes)
    concat <$> mapM (guarded . ($ file)) [checkProject, checkText, checkPython]
  where
    -- A crafted file must not end the scan.
    guarded found = evaluate (force found) `catches`
        [ Handler $ \(e :: AsyncException) -> case e of
            StackOverflow -> failed e
            HeapOverflow -> failed e
            _ -> throwIO e
        , Handler $ \(e :: SomeException) -> failed e ]
    failed :: Show e => e -> IO [Finding]
    failed e = pure [finding MEDIUM "not-scanned" name ("scanner error: " ++ show e)]
