{-# LANGUAGE OverloadedStrings #-}
-- | Rules for shell scripts, found by parsing them. The scripts never run.
module Language.Shell.Rules (isShellScript) where

import qualified Data.Text as T
import System.FilePath (takeFileName)

import File

-- | Whether a file is a script for sh, bash or a similar shell, by its name or its
-- first line. The scripts of zsh and fish have a syntax of their own.
isShellScript :: File -> Bool
isShellScript file = isText file
    && (suffix name `elem` [".sh", ".bash", ".ksh"] || takeFileName name `elem` knownNames || hasShebang)
  where
    name = filePath file
    hasShebang = case T.stripPrefix "#!" (T.takeWhile (/= '\n') (T.take 200 (text file))) of
        Just line -> any ((`elem` ["sh", "bash", "dash", "ash", "ksh", "mksh"]) . T.takeWhileEnd (/= '/')) (T.words line)
        Nothing -> False
    knownNames =
        [ ".bashrc", ".bash_profile", ".bash_login", ".bash_logout", ".bash_aliases", ".profile", ".envrc"
        , "PKGBUILD", "APKBUILD" ]
