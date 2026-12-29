{-# LANGUAGE OverloadedStrings #-}
module File (File (..), hasEnding, makeFile, normalizeNewlines, suffix) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Char (toLower)
import Data.List (isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath (splitDirectories, takeExtension, takeFileName)

data File = File
    { filePath :: FilePath          -- ^ relative to the scanned directory
    , content :: ByteString         -- ^ at most as much as is read of a file
    , isTruncated :: Bool
    , isText :: Bool
    , isUtf8 :: Bool
    , text :: Text                  -- ^ with "\n" as the only line break
    }

makeFile :: FilePath -> ByteString -> Bool -> File
makeFile name bytes truncated = File
    { filePath = name
    , content = bytes
    , isTruncated = truncated
    , isText = B.notElem 0 bytes
    , isUtf8 = either (const False) (const True) decoded
    , text = normalizeNewlines (either (const (T.decodeUtf8With lenientDecode bytes)) id decoded)
    }
  where decoded = T.decodeUtf8' bytes

-- | Leave "\n" as the only line break, as Python and editors see it.
normalizeNewlines :: Text -> Text
normalizeNewlines t
    | T.any (== '\r') t = T.replace "\r" "\n" (T.replace "\r\n" "\n" t)
    | otherwise = t

-- | The extension in lower case. A file name's leading dots do not start one.
suffix :: FilePath -> String
suffix = map toLower . takeExtension . dropWhile (== '.') . takeFileName

-- | Whether a path ends with the given components.
hasEnding :: [FilePath] -> FilePath -> Bool
hasEnding components = (components `isSuffixOf`) . splitDirectories
