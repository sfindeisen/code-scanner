-- | Applies the rules of each language to the files and to the pieces of code in them.
module Languages (checkCode) where

import qualified Data.Text as T

import Embedded
import File
import qualified Language.Python.Rules as Python
import qualified Language.Shell.Rules as Shell
import Report

checkCode :: File -> [Finding]
checkCode file = concatMap (withSnippets maxDepth (T.length (text file))) [Python.checkFile file, Shell.checkFile file]
  where maxDepth = 5

-- | Check the pieces of code within some code, too, given the length of the latter.
withSnippets :: Int -> Int -> ([Finding], [Snippet]) -> [Finding]
withSnippets depth size (found, snippets) = found ++ concat
    [ map (within s) (withSnippets (depth - 1) (T.length (snippetCode s)) (checkSnippet s))
    | depth > 0, s <- affordable ]
  where
    -- Code that repeats itself through variables must not take forever.
    affordable = map fst $ takeWhile ((<= 2 * size) . snd) $
        zip snippets (scanl1 (+) (map (T.length . snippetCode) snippets))
    -- Parts of a snippet may be unknown, so that it cannot be parsed is no surprise.
    within s f = f { line = Just (snippetLine s), severity = if rule f == "not-scanned" then LOW else severity f }

checkSnippet :: Snippet -> ([Finding], [Snippet])
checkSnippet s = case snippetLanguage s of
    Shell -> Shell.checkSource (snippetPath s) (snippetCode s)
    Python -> Python.checkSnippet (snippetPath s) (snippetCode s)
    OtherLanguage -> ([], [])
