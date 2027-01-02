{-# LANGUAGE OverloadedStrings #-}
module Report (Finding (..), Severity (..), finding, printable, readable, render) where

import Control.DeepSeq (NFData (..))
import Data.Char (isAscii, isPrint, ord)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Text.Printf (printf)

data Severity = LOW | MEDIUM | HIGH
    deriving (Bounded, Enum, Eq, Ord, Show)

data Finding = Finding
    { severity :: !Severity
    , rule :: !String
    , path :: !FilePath
    , message :: !String
    , line :: !(Maybe Int)
    , excerpt :: !Text
    } deriving (Eq, Show)

instance NFData Finding where
    rnf (Finding s r p m l e) = s `seq` rnf (r, p, m, l, e)

-- | A finding about a file as a whole.
finding :: Severity -> String -> FilePath -> String -> Finding
finding s r p m = Finding s r p m Nothing ""

-- | Escape everything but printable ASCII.
--
-- File names and code excerpts are untrusted: terminal escape sequences, line
-- breaks and direction controls in them could forge or hide output.
printable :: String -> String
printable = escapeUnless (\c -> isAscii c && isPrint c)

-- | Like 'printable', but for prose in any language: keep all visible characters.
readable :: String -> String
readable = escapeUnless isPrint

escapeUnless :: (Char -> Bool) -> String -> String
escapeUnless isKept = concatMap escape
  where
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c
        | isKept c = [c]
        | c <= '\xff' = printf "\\x%02x" (ord c)
        | c <= '\xffff' = printf "\\u%04x" (ord c)
        | otherwise = printf "\\U%08x" (ord c)

-- | The lines of the report, most severe last, so that it ends up on screen.
-- Repeats of one finding within a file share a line.
render :: [Finding] -> [String]
render findings = concatMap entry (Map.toList groups)
  where
    groups = Map.fromListWith (++)
        [((severity f, path f, rule f, message f), [f]) | f <- findings]

    entry ((s, p, r, m), group) =
        printf "%-6s  %s  [%s] %s" (show s) (location p (mapMaybe line group)) r m
        : [ "        > " ++ quoted
          | s > LOW, first : _ <- [sortOn line group], let quoted = quote (excerpt first)
          , not (null quoted) ]

    -- Collapsed, so that spaces cannot push the interesting part out.
    quote = printable . T.unpack . T.take 100 . T.unwords . T.words

location :: FilePath -> [Int] -> String
location p found
    | null distinct = printable p
    | otherwise = printable p ++ ":" ++ commas (take maxListed distinct) ++ more
  where
    distinct = Set.toAscList (Set.fromList found)
    maxListed = 10
    others = length distinct - maxListed
    more = if others > 0 then " (+" ++ show others ++ " more)" else ""
    commas = foldr1 (\a b -> a ++ "," ++ b) . map show
