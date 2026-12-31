{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | Finds the shell commands that a program runs, as far as its source tells them.
module Language.Python.Commands (Constants, constants, shellCommands) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Language.Python.Syntax

-- | The values assigned to each name, wherever that is.
newtype Constants = Constants (Map Text [Expr])

constants :: [Stmt] -> Constants
constants statements = Constants $ Map.fromListWith (++) $ reverse
    [ (name, [value]) | Stmt _ (Assign targets value) <- statements, Expr _ (Name name) <- targets ]

-- | The commands that the arguments of a function that starts programs may stand for.
-- What is not known of them becomes a variable of the shell.
shellCommands :: Constants -> [Argument] -> [Text]
shellCommands known arguments = concatMap (mapMaybe asCommand . valuesOf known) candidates
  where
    candidates = take 2 [value | Positional value <- arguments] ++ [value | Named "args" value <- arguments]
    asCommand e = case shape e of
        Collection _ parts -> Just (T.unwords (map (maybe hole quoted . asText known) (take 1000 parts)))
        _ -> asText known e
    quoted t = T.concat ["'", T.replace "'" "'\\''" t, "'"]

hole :: Text
hole = "${x}"

valuesOf :: Constants -> Expr -> [Expr]
valuesOf (Constants known) e = case shape e of
    Name name -> take 3 (Map.findWithDefault [] name known)
    _ -> [e]

-- | The text of an expression, unless nothing of it is known.
asText :: Constants -> Expr -> Maybe Text
asText known e = if any isJust pieces then Just (T.concat (map (maybe hole id) pieces)) else Nothing
  where
    -- The limit is for hostile code, in which names refer to each other.
    pieces = take 1000 (go (3 :: Int) e [])
    go depth part rest = case shape part of
        Str t -> Just t : rest
        Format found -> foldr (\piece -> (:) (case piece of { Literal t -> Just t; Field {} -> Nothing })) rest found
        Binary a "+" b -> go depth a (go depth b rest)
        Binary a "%" _ | Str t <- shape a -> Just (foldr (`T.replace` hole) t ["%s", "%d", "%r"]) : rest
        Call function _ | Attribute value "format" <- shape function, Str t <- shape value ->
            Just (T.concat (withoutFields t)) : rest
        Name _ | depth > 0, value : _ <- valuesOf known part -> go (depth - 1) value rest
        _ -> Nothing : rest
    withoutFields t = case T.breakOn "{" t of
        (before, field) | T.null field -> [before]
                        | "{{" `T.isPrefixOf` field -> before : "{" : withoutFields (T.drop 2 field)
                        | otherwise -> before : hole : withoutFields (T.drop 1 (T.dropWhile (/= '}') field))
