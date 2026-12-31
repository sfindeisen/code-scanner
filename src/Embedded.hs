-- | Code in one language within that of another.
module Embedded (Language (..), Snippet (..)) where

import Data.Text (Text)

data Language = Shell | Python | OtherLanguage
    deriving (Eq, Ord, Show)

-- | Code, and the file and line that contain it.
data Snippet = Snippet
    { snippetLanguage :: !Language, snippetPath :: !FilePath, snippetLine :: !Int, snippetCode :: !Text }
    deriving (Eq, Ord, Show)
