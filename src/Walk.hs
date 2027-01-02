{-# LANGUAGE LambdaCase, ScopedTypeVariables #-}
-- | Finds and reads the files of a project that is not trusted.
module Walk (guarded, orNotScanned, readFileOf, walk) where

import Control.DeepSeq (NFData, force)
import Control.Exception
import qualified Data.ByteString as B
import Data.Either (partitionEithers)
import Data.List (isPrefixOf, sort)
import qualified Data.Text as T
import System.Directory (canonicalizePath, listDirectory)
import System.FilePath (splitDirectories, (</>))
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import System.IO.Error (ioeGetErrorString)
import System.Posix.Files

import File
import Report

-- | The canonical path of a directory, findings about whatever in it cannot be read,
-- and the regular files below it. Symbolic links are never followed. Throws an
-- IOException if the directory itself cannot be read.
walk :: FilePath -> IO (FilePath, [Finding], [FilePath])
walk directory = do
    root <- canonicalizePath directory
    names <- listDirectory root
    (unread, files) <- partitionEithers . concat <$> mapM (entries root) (sort names)
    pure (root, unread, files)

-- | The regular files at or below a path, and findings about whatever else is there.
entries :: FilePath -> FilePath -> IO [Either Finding FilePath]
entries root name = orNotScanned name (getSymbolicLinkStatus full >>= list) >>= \case
    Left problem -> pure [Left problem]
    Right found -> pure found
  where
    full = root </> name
    list s
        | isSymbolicLink s = map Left <$> checkSymlink root name
        | isDirectory s = listDirectory full >>= fmap concat . mapM (entries root . (name </>)) . sort
        | isRegularFile s = pure [Right name]
        | otherwise = pure [Left (finding MEDIUM "not-scanned" name "device, socket or FIFO")]

-- | Turn a failure to read a file into a finding.
orNotScanned :: FilePath -> IO a -> IO (Either Finding a)
orNotScanned name action = (Right <$> action) `catch` \(e :: IOException) ->
    pure (Left (finding MEDIUM "not-scanned" name (ioeGetErrorString e)))

checkSymlink :: FilePath -> FilePath -> IO [Finding]
checkSymlink root name = do
    target <- canonicalizePath (root </> name)
    pure [ (finding MEDIUM "symlink" name "points outside the project") { excerpt = T.pack target }
         | not (splitDirectories root `isPrefixOf` splitDirectories target) ]

maxBytes :: Int
maxBytes = 10 * 1024 * 1024

readFileOf :: FilePath -> FilePath -> IO File
readFileOf root name = do
    bytes <- withBinaryFile (root </> name) ReadMode $ \h -> do
        size <- hFileSize h
        B.hGet h (fromInteger (min (toInteger maxBytes) size + 1))
    pure (makeFile name (B.take maxBytes bytes) (B.length bytes > maxBytes))

-- | Evaluate what was found in a file, or return what the handler makes of the error:
-- a crafted file must not end the scan.
guarded :: NFData a => (String -> a) -> a -> IO a
guarded failed found = evaluate (force found) `catches`
    [ Handler $ \(e :: AsyncException) -> case e of
        StackOverflow -> pure (failed (show e))
        HeapOverflow -> pure (failed (show e))
        _ -> throwIO e
    , Handler $ \(e :: SomeException) -> pure (failed (show e)) ]
