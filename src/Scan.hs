-- | Reads a project and applies all rules to it.
module Scan (scan) where

import Languages (checkCode)
import Parallel
import ProjectRules (checkProject)
import Report
import TextRules (checkText)
import Walk

-- | Scan everything below a directory. Returns the number of files read and the
-- findings; whatever cannot be read becomes a finding too. Throws an IOException if
-- the directory itself cannot be read.
scan :: FilePath -> IO (Int, [Finding])
scan directory = do
    (root, unread, files) <- walk directory
    found <- inParallel (scanFile root) files
    pure (length [() | Right _ <- found], unread ++ concatMap (either pure id) found)

scanFile :: FilePath -> FilePath -> IO (Either Finding [Finding])
scanFile root name = orNotScanned name $ do
    file <- readFileOf root name
    concat <$> mapM (guarded failed . ($ file)) [checkProject, checkText, checkCode]
  where failed e = [finding MEDIUM "not-scanned" name ("scanner error: " ++ e)]
