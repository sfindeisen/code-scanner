{-# LANGUAGE OverloadedStrings #-}
-- | Finds out what a project says about itself in its README.
module Readme (introduction) where

import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | The title and the first paragraph of prose of a README in Markdown,
-- reStructuredText or plain text.
introduction :: Text -> (Maybe Text, Maybe Text)
introduction whole = (listToMaybe [t | b <- blocks, not ("##" `T.isPrefixOf` head b), Just t <- [heading b]], prose)
  where
    -- Enough for an introduction. What follows is not made for large files.
    source = T.take 20000 whole
    blocks = filter (not . null) (paragraphs (T.lines (withoutTags source)))
    beginning = takeWhile (maybe True (not . isManual) . heading) blocks
    prose = find isProse [plain (T.unwords (map T.strip b)) | b <- beginning, heading b == Nothing, not (isList b)]
    -- What follows is about working with the code, not about what it does.
    isManual title = any (`T.isInfixOf` T.toLower title)
        ["install", "setup", "set up", "getting started", "develop", "contribut", "requirement", "licen", "deploy"]
    isProse t = length (filter (T.any isAlpha) (T.words t)) >= 4 && not (":" `T.isSuffixOf` t)
    isList b = any (\mark -> mark `T.isPrefixOf` T.stripStart (head b)) ["- ", "* ", "+ ", "1.", "#.", "..", "|", ">", "```", "    "]

paragraphs :: [Text] -> [[Text]]
paragraphs [] = []
paragraphs ls = case break (T.all isSpace) ls of
    (block, rest) -> split block ++ paragraphs (drop 1 rest)
  where
    -- A Markdown heading needs no empty line around it.
    split block = case break ("#" `T.isPrefixOf`) block of
        (before, title : after) | not ("#." `T.isPrefixOf` title) -> before : [title] : split after
        _ -> [block]

-- | The text of a heading: "# Title", or one that is underlined.
heading :: [Text] -> Maybe Text
heading block = case block of
    [l] | Just title <- T.stripPrefix "#" l, not ("." `T.isPrefixOf` title) -> nonEmpty (T.dropAround (`elem` ['#', ' ']) title)
    [l, title, l'] | isRule l, isRule l' -> nonEmpty title
    title : l : _ | isRule l -> nonEmpty title
    _ -> Nothing
  where
    isRule l = T.length l >= 3 && T.any (/= ' ') l && T.all (\c -> c == T.head l && c `elem` ("=-~*#^" :: String)) l
    nonEmpty t = let t' = plain t in if T.null t' then Nothing else Just t'

-- | Remove HTML tags and comments, but not what is between tags.
withoutTags :: Text -> Text
withoutTags t = case T.breakOn "<" t of
    (before, rest)
        | T.null rest -> before
        | Just comment <- T.stripPrefix "<!--" rest -> before <> withoutTags (T.drop 3 (snd (T.breakOn "-->" comment)))
        | Just (c, _) <- T.uncons (T.drop 1 rest), isAlpha c || c == '/' , not ("<http" `T.isPrefixOf` rest) ->
            before <> withoutTags (T.drop 1 (T.dropWhile (/= '>') rest))
        | otherwise -> before <> "<" <> withoutTags (T.drop 1 rest)

-- | Remove the markup of images, links and emphasis from a line.
plain :: Text -> Text
plain = T.unwords . map withoutUnderscores . T.words . T.filter (`notElem` ['*', '`']) . links (3 :: Int)
  where
    -- As emphasis, they stand before or after a word, not in it.
    withoutUnderscores w
        | T.any isAlphaNum w = prefix <> T.dropWhile (== '_') (T.dropWhileEnd (== '_') core) <> end
        | otherwise = w
      where
        isOuter c = not (isAlphaNum c || c == '_')
        (prefix, rest) = T.span isOuter w
        end = T.takeWhileEnd isOuter rest
        core = T.dropEnd (T.length end) rest
    -- Links can contain images, but need not be nested any deeper.
    links depth t = case T.breakOn "[" t of
        (before, rest)
            | T.null rest || depth <= 0 -> t
            | otherwise -> let (label, after) = bracketed (T.drop 1 rest)
                               isImage = "!" `T.isSuffixOf` before
                           in (if isImage then T.dropEnd 1 before else before <> links (depth - 1) label) <> links depth (withoutAddress after)
    withoutAddress t = case T.uncons t of
        Just ('(', _) -> T.drop 1 (T.dropWhile (/= ')') t)
        _ -> t
    -- The text up to the bracket that closes this one, and the rest.
    bracketed = go (0 :: Int) ""
    go depth label t = case T.break (`elem` ['[', ']']) t of
        (part, rest) -> case T.uncons rest of
            Just ('[', rest') -> go (depth + 1) (label <> part <> "[") rest'
            Just (_, rest') | depth == 0 -> (label <> part, rest')
                            | otherwise -> go (depth - 1) (label <> part <> "]") rest'
            Nothing -> (label <> part, "")
