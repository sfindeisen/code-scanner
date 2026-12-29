{-# LANGUAGE BangPatterns #-}
-- | Text patterns as values, in the manner of regular expressions.
--
-- Repetition is always bounded, so matching at one place takes bounded time.
-- A hostile file must not be able to stall the scan.
module Pattern
    ( Match (..), Pattern, after, anyOf, atLeast, blank, blanks, char, computed, ignoringCase
    , lineEnd, lineStart, notAfter, notBefore, optional, search, skipTo, upTo, wordEdge, wordly
    ) where

import Data.Array (listArray, (!))
import Data.Char (chr, isAlphaNum, isAscii, ord, toLower)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T

-- | A place in a text: the character before it and what follows. A line break
-- stands for the one before the first character.
data Place = Place !Char !Text

-- | All but the last field serve to rule out places without trying to match there.
data Pattern = Pattern
    { width :: !Width
    , begins :: Char -> Bool            -- ^ which characters a match may begin with
    , holds :: Char -> Char -> Bool     -- ^ whether it may match between two characters
    , run :: Place -> [Place]           -- ^ the places where a match may end
    }

data Width = Zero | MaybeEmpty | NonEmpty
    deriving Eq

instance Semigroup Pattern where
    p <> q = Pattern joint
        (\c -> begins p c || width p /= NonEmpty && begins q c)
        (if width p == Zero then \b c -> holds p b c && holds q b c else holds p)
        (\place -> run p place >>= run q)
      where
        joint | width p == Zero = width q
              | width q == Zero = width p
              | NonEmpty `elem` [width p, width q] = NonEmpty
              | otherwise = MaybeEmpty

instance Monoid Pattern where
    mempty = condition (\_ _ -> True)

-- | A pattern that is never empty, given the characters it may begin with.
consuming :: (Char -> Bool) -> (Place -> [Place]) -> Pattern
consuming accepts = Pattern NonEmpty accepts (\_ _ -> True)

-- | A literal.
instance IsString Pattern where
    fromString "" = mempty
    fromString s = consuming (== head s) $ \(Place _ text) ->
        [Place (last s) rest | Just rest <- [T.stripPrefix literal text]]
      where literal = T.pack s

-- | A literal, given in lower case.
ignoringCase :: String -> Pattern
ignoringCase = foldMap (\c -> char ((== c) . toLower))

anyOf :: [Pattern] -> Pattern
anyOf ps = Pattern combined (\c -> any (`begins` c) ps) (\b c -> any (\p -> holds p b c) ps) $
    \place@(Place _ text) -> case T.uncons text of
        Nothing -> concatMap (`run` place) emptyable
        Just (c, _) -> concatMap (`run` place) (if isAscii c then table ! ord c else possible c)
  where
    combined | all ((== Zero) . width) ps = Zero
             | null emptyable = NonEmpty
             | otherwise = MaybeEmpty
    emptyable = filter ((/= NonEmpty) . width) ps
    possible c = [p | p <- ps, begins p c || width p /= NonEmpty]
    table = listArray (0, 127) (map possible ['\0' .. '\x7f'])

optional :: Pattern -> Pattern
optional p = anyOf [p, mempty]

char :: (Char -> Bool) -> Pattern
char accepts = consuming accepts $ \(Place _ text) ->
    [Place c rest | Just (c, rest) <- [T.uncons text], accepts c]

upTo :: Int -> (Char -> Bool) -> Pattern
upTo limit accepts = Pattern MaybeEmpty accepts (\_ _ -> True) (go limit)
  where
    go n place@(Place _ text) = place : case T.uncons text of
        Just (c, rest) | n > 0, accepts c -> go (n - 1) (Place c rest)
        _ -> []

-- | At most so many characters that the given ones do not include, then the last of these.
skipTo :: Int -> [Char] -> Pattern
skipTo limit stops = Pattern NonEmpty (const True) (\_ _ -> True) $ \(Place _ text) ->
    let (skipped, rest) = T.span (`notElem` stops) (T.take (limit + 1) text)
    in [ Place (last stops) (T.drop (T.length skipped + 1) text)
       | T.take 1 rest == T.singleton (last stops) ]

-- | The longest run of such characters, if it has the given positive length.
atLeast :: Int -> (Char -> Bool) -> Pattern
atLeast size accepts = consuming accepts $ \(Place _ text) ->
    let (found, rest) = T.span accepts text
    in [Place (T.last found) rest | T.compareLength found size /= LT]

blank :: Char -> Bool
blank c = c == ' ' || c == '\t'

blanks :: Int -> Pattern
blanks limit = upTo limit blank

-- | What a function can read from the text, which begins with one of the given characters.
computed :: (Char -> Bool) -> (Text -> Maybe Text) -> Pattern
computed accepts f = consuming accepts $ \(Place before text) ->
    [Place before rest | Just rest <- [f text]]

-- * Conditions on the surroundings

condition :: (Char -> Maybe Char -> Bool) -> Pattern
condition accepts = Pattern Zero (const False) (\b c -> accepts b (Just c)) $ \place@(Place before text) ->
    [place | accepts before (fst <$> T.uncons text)]

after, notAfter, notBefore :: (Char -> Bool) -> Pattern
after accepts = condition (\before _ -> accepts before)
notAfter accepts = condition (\before _ -> not (accepts before))
notBefore accepts = condition (\_ next -> maybe True (not . accepts) next)

lineStart, lineEnd, wordEdge :: Pattern
lineStart = after (== '\n')
lineEnd = notBefore (/= '\n')
wordEdge = condition (\before next -> wordly before /= maybe False wordly next)

wordly :: Char -> Bool
wordly c = isAlphaNum c || c == '_'

-- * Searching

data Match a = Match { matched :: a, matchLine :: !Int, context :: Text }

-- | Find where any of the labeled patterns match, in one pass over a text whose
-- only line break is "\n". The context is the part of the line around the match.
-- Apply it to the patterns once: this builds a table.
search :: [(Pattern, a)] -> Text -> [Match a]
search patterns = \text -> go 1 0 text '\n' text
  where
    -- The patterns to try between two ASCII characters: for most pairs, none.
    table = listArray (0, 128 * 128 - 1)
        [possible (chr b) (chr c) | b <- [0 .. 127], c <- [0 .. 127]]
    possible b c =
        [entry | entry@(p, _) <- patterns, holds p b c, begins p c || width p /= NonEmpty]
    candidates b c
        | isAscii b && isAscii c = table ! (ord b * 128 + ord c)
        | otherwise = possible b c

    go !line !column start !before text = case T.uncons text of
        Nothing -> []
        Just (c, rest) -> case candidates before c of
            [] -> next
            found -> [ Match label line (around column start)
                     | (p, label) <- found, not (null (run p (Place before text))) ] ++ next
          where
            {-# INLINE next #-}     -- or every character would allocate a thunk
            next | c == '\n' = go (line + 1) 0 rest c rest
                 | otherwise = go line (column + 1 :: Int) start c rest

    around column start = T.copy . T.takeWhile (/= '\n') . T.take (contextBefore + contextAfter) $
        T.drop (column - contextBefore) start
    contextBefore = 40
    contextAfter = 1000
