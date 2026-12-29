{-# LANGUAGE OverloadedStrings #-}
-- | Just enough JSON to read notebooks.
module Json (Value (..), parseJson) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit, isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

data Value = Null | Flag Bool | Numeric Text | Text Text | Array [Value] | Object (Map Text Value)
    deriving (Eq, Show)

-- | Nothing if the text is not JSON or is nested too deeply.
parseJson :: Text -> Maybe Value
parseJson source = case value 0 source of
    Just (v, rest) | T.all isSpace rest -> Just v
    _ -> Nothing

type Reader a = Text -> Maybe (a, Text)

value :: Int -> Reader Value
value depth t
    | depth > 500 = Nothing
    | otherwise = case T.uncons trimmed of
        Just ('{', rest) -> reading (Object . Map.fromList) (items '}' member rest)
        Just ('[', rest) -> reading Array (items ']' (value (depth + 1)) rest)
        Just ('"', rest) -> reading Text (string rest)
        Just (c, _) | isDigit c || c == '-' ->
            reading Numeric (Just (T.span (\d -> isDigit d || d `elem` ("+-.eE" :: String)) trimmed))
        _ -> firstOf [("null", Null), ("true", Flag True), ("false", Flag False)]
  where
    trimmed = T.dropWhile isSpace t
    reading f = fmap (\(a, rest) -> (f a, rest))
    firstOf known = case [(v, rest) | (name, v) <- known, Just rest <- [T.stripPrefix name trimmed]] of
        found : _ -> Just found
        [] -> Nothing
    member r = do
        (key, afterKey) <- T.stripPrefix "\"" (T.dropWhile isSpace r) >>= string
        afterColon <- T.stripPrefix ":" (T.dropWhile isSpace afterKey)
        (v, rest) <- value (depth + 1) afterColon
        Just ((key, v), rest)

-- | Items separated by commas, up to the closing character.
items :: Char -> Reader a -> Reader [a]
items close item t = case T.uncons (T.dropWhile isSpace t) of
    Just (c, rest) | c == close -> Just ([], rest)
    _ -> go t
  where
    go r = do
        (first, afterFirst) <- item r
        (c, rest) <- T.uncons (T.dropWhile isSpace afterFirst)
        if c == close then Just ([first], rest)
        else if c == ',' then (\(others, end) -> (first : others, end)) <$> go rest
        else Nothing

-- | The rest of a string after its opening quote.
string :: Reader Text
string t = (\(parts, rest) -> (T.concat parts, rest)) <$> go t
  where
    go r = do
        let (plain, rest) = T.break (\c -> c == '"' || c == '\\') r
        (c, afterC) <- T.uncons rest
        if c == '"' then Just ([plain], afterC) else do
            (e, afterEscape) <- T.uncons afterC
            (decoded, next) <- if e == 'u' then unicode afterEscape else
                (\d -> (d, afterEscape)) <$> lookup e
                    [ ('"', '"'), ('\\', '\\'), ('/', '/'), ('b', '\b'), ('f', '\f'), ('n', '\n')
                    , ('r', '\r'), ('t', '\t') ]
            (\(more, end) -> (plain : T.singleton decoded : more, end)) <$> go next
    unicode r = do
        (high, rest) <- hexadecimal r
        case T.stripPrefix "\\u" rest >>= hexadecimal of
            Just (low, end) | high >= 0xd800, high < 0xdc00, low >= 0xdc00, low < 0xe000 ->
                Just (chr (0x10000 + (high - 0xd800) * 0x400 + low - 0xdc00), end)
            _ -> Just (chr high, rest)
    hexadecimal r
        | T.length digits == 4 && T.all isHexDigit digits =
            Just (T.foldl' (\n c -> n * 16 + digitToInt c) 0 digits, T.drop 4 r)
        | otherwise = Nothing
      where digits = T.take 4 r
