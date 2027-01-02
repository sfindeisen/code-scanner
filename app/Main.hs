module Main (main) where

import Control.Exception (SomeException, try)
import Data.List (intercalate)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)
import System.Environment (getArgs)
import System.Exit
import System.IO (hPutStrLn, hGetEncoding, hSetEncoding, stderr, stdout)
import System.Posix.Signals (Handler (Default), installHandler, openEndedPipe)

import Describe
import Report
import Scan

main :: IO ()
main = do
    -- File names need not be text: read their bytes the same way in every locale.
    mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
    _ <- installHandler openEndedPipe Default Nothing   -- end quietly under "| head"
    arguments <- getArgs
    case arguments of
        [option] | option `elem` ["-h", "--help"] -> putStr usage
        [directory] | isPath directory -> try (scan directory) >>= either failed report
        ["--describe", directory] | isPath directory -> try (describe directory) >>= either failed explain
        _ -> hPutStrLn stderr usage >> exitWith (ExitFailure 2)
  where
    isPath argument = take 1 argument /= "-"
    failed e = do
        hPutStrLn stderr ("code-scanner: " ++ printable (show (e :: SomeException)))
        exitWith (ExitFailure 2)

usage :: String
usage = unlines
    [ "usage: code-scanner DIRECTORY"
    , "       code-scanner --describe DIRECTORY"
    , ""
    , "Look for signs of malicious code in a software project, without running it, or"
    , "describe what it is for and how it is built (Django projects only)."
    , ""
    , "Exit status: 0 nothing above LOW found, 1 findings to review, 2 scan failed."
    , "With --describe: 0 described, 2 failed."
    , "A clean report does not prove that the project is safe." ]

report :: (Int, [Finding]) -> IO ()
report (count, findings) = do
    mapM_ putStrLn (render findings)
    putStrLn $ show count ++ " files scanned: " ++ intercalate ", " (map total [HIGH, MEDIUM, LOW])
        ++ ". This is no proof of safety: run it in a sandbox."
    if any ((> LOW) . severity) findings then exitWith (ExitFailure 1) else exitSuccess
  where total s = show (length (filter ((== s) . severity) findings)) ++ " " ++ show s

explain :: (Maybe [String], [Finding]) -> IO ()
explain (Nothing, _) = do
    hPutStrLn stderr "code-scanner: no Django project found"
    exitWith (ExitFailure 2)
explain (Just description, unread) = do
    -- Characters that the terminal lacks must not end the program.
    hGetEncoding stdout >>= mapM_ (\e -> mkTextEncoding (takeWhile (/= '/') (show e) ++ "//TRANSLIT") >>= hSetEncoding stdout)
    mapM_ (putStrLn . readable) description
    mapM_ putStrLn (render unread)
