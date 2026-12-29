{-# LANGUAGE LambdaCase, ScopedTypeVariables #-}
-- | Reads a project and applies all rules to it.
module Scan (scan) where

import Control.Concurrent
import Control.DeepSeq (force)
import Control.Exception
import Control.Monad (replicateM_)
import qualified Data.ByteString as B
import Data.Either (partitionEithers)
import Data.List (isPrefixOf, sort, uncons)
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
    (unread, files) <- partitionEithers . concat <$> mapM (entries root) (sort names)
    found <- inParallel (scanFile root) files
    pure (length [() | Right _ <- found], unread ++ concatMap (either pure id) found)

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

-- | Apply an action to all items, using all processors. The results keep their order.
inParallel :: (a -> IO b) -> [a] -> IO [b]
inParallel action items = do
    slots <- mapM (\item -> (,) item <$> newEmptyMVar) items
    queue <- newMVar slots
    let work = modifyMVar queue (pure . maybe ([], Nothing) (\(next, rest) -> (rest, Just next)) . uncons)
            >>= mapM_ (\(item, slot) -> action item >>= putMVar slot >> work)
    workers <- getNumCapabilities
    replicateM_ workers (forkIO work)
    mapM (takeMVar . snd) slots

checkSymlink :: FilePath -> FilePath -> IO [Finding]
checkSymlink root name = do
    target <- canonicalizePath (root </> name)
    pure [ (finding MEDIUM "symlink" name "points outside the project") { excerpt = T.pack target }
         | not (splitDirectories root `isPrefixOf` splitDirectories target) ]

maxBytes :: Int
maxBytes = 10 * 1024 * 1024

scanFile :: FilePath -> FilePath -> IO (Either Finding [Finding])
scanFile root name = orNotScanned name $ do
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
