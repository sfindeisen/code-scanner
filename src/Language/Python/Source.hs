{-# LANGUAGE OverloadedStrings #-}
-- | Tells which files are Python, and decodes them as Python does.
module Language.Python.Source (Source (..), pythonSource) where

import qualified Data.ByteString.Char8 as B
import Data.Char (isAlphaNum, isSpace)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import File

data Source
    = NotPython
    | UnusualEncoding Text
    | InvalidEncoding
    | Source Text                   -- ^ with "\n" as the only line break

pythonSource :: File -> Source
pythonSource file
    | not (isText file && (suffix (filePath file) `elem` [".py", ".pyw"] || hasPythonShebang)) = NotPython
    | not isUsual = UnusualEncoding encoding
    | isUnicode && not (isUtf8 file) = InvalidEncoding
    | otherwise = Source (fromMaybe decoded (T.stripPrefix "\xfeff" decoded))
  where
    encoding = declaredEncoding (text file)
    isUnicode = "utf-8" `T.isPrefixOf` encoding || encoding `elem` ["utf8", "ascii", "us-ascii"]
    -- Single-byte encodings that extend ASCII. Which other characters they contain
    -- does not matter here, so all are read as the first of them.
    isUsual = isUnicode || encoding `elem` ["latin1", "latin-1"]
        || any (`T.isPrefixOf` encoding) ["iso-8859-", "iso8859-", "cp125", "windows-125"]
    decoded = if isUnicode then text file else normalizeNewlines (T.decodeLatin1 (content file))
    hasPythonShebang = "#!" `B.isPrefixOf` content file
        && "python" `B.isInfixOf` B.take 200 (B.takeWhile (/= '\n') (content file))

-- | The encoding that a comment in the first two lines declares, or UTF-8.
declaredEncoding :: Text -> Text
declaredEncoding t = fromMaybe "utf-8" $
    firstOf (declaration first : [declaration second | isBlankOrComment first])
  where
    (first, rest) = T.break (== '\n') t
    second = T.takeWhile (/= '\n') (T.drop 1 rest)
    firstOf = listToMaybe . catMaybes
    isBlankOrComment l = T.take 1 (T.stripStart l) `elem` ["", "#"]
    declaration l = case T.uncons (T.stripStart l) of
        Just ('#', comment) -> firstOf (map declared (drop 1 (T.splitOn "coding" comment)))
        _ -> Nothing
    declared r = case T.uncons r of
        Just (c, value) | c `elem` [':', '='], not (T.null encoding) ->
            Just (T.toLower (T.replace "_" "-" encoding))
          where encoding = T.takeWhile isEncodingPart (T.dropWhile isSpace value)
        _ -> Nothing
    isEncodingPart c = isAlphaNum c || c `elem` ['-', '_', '.']
