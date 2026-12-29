module Main (main) where

import Control.Exception (SomeException, try)
import Data.List (intercalate)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)
import System.Environment (getArgs)
import System.Exit
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (Handler (Default), installHandler, openEndedPipe)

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
        [directory] | take 1 directory /= "-" -> try (scan directory) >>= either failed report
        _ -> hPutStrLn stderr usage >> exitWith (ExitFailure 2)
  where
    failed e = do
        hPutStrLn stderr ("code-scanner: " ++ printable (show (e :: SomeException)))
        exitWith (ExitFailure 2)

usage :: String
usage = unlines
    [ "usage: code-scanner DIRECTORY"
    , ""
    , "Look for signs of malicious code in a software project, without running it."
    , ""
    , "Exit status: 0 nothing above LOW found, 1 findings to review, 2 scan failed."
    , "A clean report does not prove that the project is safe." ]

report :: (Int, [Finding]) -> IO ()
report (count, findings) = do
    mapM_ putStrLn (render findings)
    putStrLn $ show count ++ " files scanned: " ++ intercalate ", " (map total [HIGH, MEDIUM, LOW])
        ++ ". This is no proof of safety: run it in a sandbox."
    if any ((> LOW) . severity) findings then exitWith (ExitFailure 1) else exitSuccess
  where total s = show (length (filter ((== s) . severity) findings)) ++ " " ++ show s
