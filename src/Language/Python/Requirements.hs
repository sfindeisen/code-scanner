{-# LANGUAGE OverloadedStrings #-}
-- | Finds the packages that a Python project declares to need.
module Language.Python.Requirements (Requirement (..), isRequirementsFile, lockedVersion, requirements) where

import Data.Char (isAlphaNum, isDigit)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeFileName)

import File
import Json

-- | A package, its version as written ("==4.2"), and the file that says so.
data Requirement = Requirement { package :: !Text, versions :: !Text, declaredIn :: !FilePath }
    deriving (Eq, Show)

-- | Whether a file lists what the project needs to run, not only to work on it.
isRequirementsFile :: FilePath -> Bool
isRequirementsFile p = name `elem` ["pyproject.toml", "Pipfile", "Pipfile.lock", "poetry.lock", "uv.lock"]
    || "requirements" `isInfixOf` p && suffix p `elem` [".txt", ".in"] && not (any (`isInfixOf` p) ["doc", "dev", "test"])
  where name = takeFileName p

-- | What a file declares. Lock files list what those packages need in turn, so they
-- only serve to look up versions.
requirements :: File -> [Requirement]
requirements file
    | not (isRequirementsFile p) = []
    | suffix p `elem` [".txt", ".in"] = concatMap fromLine ls
    | takeFileName p `elem` ["pyproject.toml", "Pipfile"] = fromToml "" ls
    | otherwise = []
  where
    p = filePath file
    ls = T.lines (text file)
    fromLine l = [ Requirement (normalize name) (T.strip (T.takeWhile (/= ';') (withoutExtras rest))) p
                 | let (name, rest) = T.span isNamePart (T.strip (fst (T.breakOn " #" l))), not (T.null name)
                 , maybe False (isAlphaNum . fst) (T.uncons name) ]
    withoutExtras rest = if "[" `T.isPrefixOf` rest then T.drop 1 (T.dropWhile (/= ']') rest) else rest
    fromToml _ [] = []
    fromToml section (l : rest)
        | "[" `T.isPrefixOf` l = fromToml (T.filter (`notElem` ['[', ']', ' ']) l) rest
        | section == "project", ("dependencies", value) <- entry l =
            let (items, after) = break (("]" `T.isPrefixOf`) . T.strip) rest
            in if "]" `T.isSuffixOf` T.strip value then concatMap fromLine (quoted value) ++ fromToml section rest
               else concatMap fromLine (concatMap quoted (value : items)) ++ fromToml section after
        | section `elem` ["tool.poetry.dependencies", "packages"], (name, value) <- entry l, not (T.null name), name /= "python" =
            -- The version may be one of several things in a table: { extras = ["a"], version = "1" }.
            Requirement (normalize name) (fromMaybe "" (listToMaybe (quoted (fromVersion value)))) p : fromToml section rest
        | otherwise = fromToml section rest
    fromVersion value = let after = snd (T.breakOn "version" value) in if T.null after then value else after
    entry l = let (key, value) = T.breakOn "=" l in (T.filter (/= '"') (T.strip key), T.drop 1 value)

-- | The texts in double quotes, or else in single ones.
quoted :: Text -> [Text]
quoted l = [part | (i, part) <- zip [0 :: Int ..] (T.splitOn mark l), odd i]
  where mark = if T.any (== '"') l then "\"" else "'"

isNamePart :: Char -> Bool
isNamePart c = isAlphaNum c || c `elem` ['-', '_', '.']

normalize :: Text -> Text
normalize = T.replace "_" "-" . T.replace "." "-" . T.toLower

-- | The version of a package that is certain to be installed: from a lock file, or from
-- a requirement that allows only one.
lockedVersion :: Text -> [File] -> Maybe (Text, FilePath)
lockedVersion name files = listToMaybe $
    [(v, filePath f) | f <- files, Just v <- [Map.lookup name (locked f)]]
    ++ [ (v, declaredIn r) | f <- files, r <- requirements f, package r == name
       , Just exact <- [T.stripPrefix "==" (versions r)], let v = T.dropWhileEnd (== '.') (T.takeWhile (\c -> isDigit c || c == '.') (T.strip exact))
       , not (T.null v) ]

locked :: File -> Map Text Text
locked file
    | takeFileName (filePath file) == "Pipfile.lock" = Map.fromList
        [ (normalize n, T.dropWhile (== '=') v) | Just (Object top) <- [parseJson (text file)]
        , Just (Object packages) <- [Map.lookup "default" top], (n, Object found) <- Map.toList packages
        , Just (Text v) <- [Map.lookup "version" found] ]
    | suffix (filePath file) == ".lock" = Map.fromList
        [ (normalize n, v) | (a, b) <- zip ls (drop 1 ls)
        , Just [n] <- [quoted <$> T.stripPrefix "name = " a], Just [v] <- [quoted <$> T.stripPrefix "version = " b] ]
    | otherwise = Map.empty
  where ls = T.lines (text file)
