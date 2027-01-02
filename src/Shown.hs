-- | Text that is fit to be shown, whoever wrote it.
--
-- The author of a project must not be able to forge or to hide a line of output. There
-- are only three ways to make a 'Shown': from a literal in our own code, from a name in
-- the project and from a quotation. So nothing gets into the output unescaped.
module Shown (Shown, commas, labeled, named, number, quoted, table, toString) where

import Data.Char (isPrint)
import Data.List (intersperse, transpose)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T

import Report (printable)

newtype Shown = Shown Text
    deriving (Eq, Ord)

instance IsString Shown where
    fromString = Shown . T.pack

instance Semigroup Shown where
    Shown a <> Shown b = Shown (a <> b)

instance Monoid Shown where
    mempty = Shown T.empty

-- | A name, path or URL: printable ASCII without spaces, because a space could make one
-- column look like several.
named :: Text -> Shown
named = Shown . T.pack . concatMap (\c -> if c == ' ' then "\\x20" else printable [c]) . T.unpack . shorten 200

-- | Prose, in any language, as a quotation. Its author need not tell the truth.
quoted :: Text -> Shown
quoted = Shown . T.pack . concat . (\s -> ["\""] ++ map visible s ++ ["\""]) . T.unpack . T.unwords . T.words . shorten 400
  where
    visible '"' = "'"
    visible c | isPrint c && c `notElem` blanks = [c]
              | otherwise = printable [c]
    -- They count as letters or symbols, but show nothing.
    blanks = ['\x115f', '\x1160', '\x2800', '\x3164', '\xffa0']

number :: Int -> Shown
number = Shown . T.pack . show

shorten :: Int -> Text -> Text
shorten limit t
    | T.compareLength t limit == GT = T.take limit t <> T.pack "..."
    | otherwise = t

commas :: [Shown] -> Shown
commas = mconcat . intersperse (Shown (T.pack ", "))

isEmpty :: Shown -> Bool
isEmpty (Shown t) = T.null t

-- | A line that starts with a label, and the parts of it that are not empty.
labeled :: Shown -> [Shown] -> Shown
labeled label = mconcat . (labelColumn label :) . intersperse gap . filter (not . isEmpty)

labelColumn :: Shown -> Shown
labelColumn (Shown label) = Shown (T.justifyLeft 12 ' ' label)

gap :: Shown
gap = Shown (T.pack "  ")

-- | Lines of columns, each line starting with the same label.
table :: Shown -> [[Shown]] -> [Shown]
table label rows = map line rows
  where
    line row = labelColumn label <> strip (mconcat (zipWith cell widths row))
    cell width c@(Shown t) = Shown (T.justifyLeft width ' ' t) <> if isEmpty c then mempty else gap
    strip (Shown t) = Shown (T.stripEnd t)
    widths = [min 50 (maximum (map (\(Shown t) -> T.length t) column)) | column <- transpose rows]

toString :: Shown -> String
toString (Shown t) = T.unpack t
