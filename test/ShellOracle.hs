{-# LANGUAGE LambdaCase, OverloadedStrings, RankNTypes #-}
-- | Compares our shell parser with bash, which can print a script the way it reads it.
--
-- bash does not tell its syntax tree, but we can parse what it prints. The original
-- and bash's version must have the same tree, except for line numbers and for what
-- bash writes differently.
module ShellOracle (compareShell) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, catch)
import qualified Data.ByteString as B
import Data.Data
import Data.List (intercalate, intersperse)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import System.Exit
import System.IO (hClose)
import System.Process

import File
import Language.Shell.Parser
import Language.Shell.Syntax

compareShell :: File -> IO (Maybe (Maybe String))
compareShell file = do
    source <- printed script
    -- Some of what bash prints is not valid. Then there is nothing to compare with.
    again <- maybe (pure Nothing) printed source
    pure (compareWith <$> (source <* again))
  where
    -- Outside of functions, bash loses line breaks after here-documents.
    script = "script () {\n" <> text file <> "\n:\n}\n"
    compareWith source = case (parseScript script, parseScript source) of
        ((_, Just e), _) -> Just ("we fail at " ++ describe e)
        (_, (_, Just e)) -> Just ("we cannot read bash's version: " ++ describe e)
        ((ours, _), (theirs, _)) -> difference (concatMap (body . plain) ours) (concatMap (body . plain) theirs)
    describe e = "line " ++ show (errorLine e) ++ ": " ++ errorMessage e
    body = \case
        Statement _ _ (Function "script" (Statement _ _ (Group found) [])) [] -> found
        other -> [other]

-- | bash's version of a script, which it does not run. Nothing if bash rejects it.
printed :: Text -> IO (Maybe Text)
printed script = withCreateProcess command' $ \stdin' stdout' _ process -> do
    _ <- forkIO (mapM_ (\h -> B.hPut h (T.encodeUtf8 script) >> hClose h) stdin' `catch` ignored)
    output <- maybe (pure "") B.hGetContents stdout'
    code <- waitForProcess process
    -- bash marks two control characters with an extra "\SOH", which is a bug of its own.
    let source = T.replace "\SOH\DEL" "\DEL" (T.replace "\SOH\SOH" "\SOH" (T.decodeUtf8With lenientDecode output))
    pure (if code == ExitSuccess then Just source else Nothing)
  where
    command' = (proc "bash" ["--norc", "--noprofile", "--pretty-print", "/dev/stdin"])
        { std_in = CreatePipe, std_out = CreatePipe, std_err = NoStream, env = Just [("LC_ALL", "C.UTF-8")] }
    ignored :: IOException -> IO ()
    ignored _ = pure ()

-- | The first statements that differ.
difference :: [Statement] -> [Statement] -> Maybe String
difference (a : as) (b : bs) | a == b = difference as bs
                             | otherwise = Just (apart (show a) (show b))
difference [] [] = Nothing
difference as bs = Just (show (length as) ++ " statements more than bash, which has " ++ show (length bs) ++ " more")

apart :: String -> String -> String
apart a b = "..." ++ take 160 (drop start a) ++ "\n    bash: ..." ++ take 160 (drop start b)
  where start = max 0 (length (takeWhile id (zipWith (==) a b)) - 60)

-- | A statement without its line and in the style of bash.
plain :: Statement -> Statement
plain = everywhere (alter statement' . alter command' . alter redirect' . alter parts)
  where
    statement' s = s { statementLine = 0 }
    command' = \case
        If (first : others@(_ : _)) end -> If [first] [plainStatement (command' (If others end))]
        ForArithmetic (Word' ps) body -> ForArithmetic (Word' (withoutBlanks ps)) body
        Test ws -> Test (tested ws)
        Function name body@(Statement _ _ (Group _) []) -> Function name body
        Function name body -> Function name (plainStatement (Group [body]))
        c -> c
    -- "[[ $x ]]" means "[[ -n $x ]]".
    tested ws = case break isConnective ws of
        (operand, others) -> [Word' [Plain "-n"] | length operand == 1] ++ operand ++ case others of
            connective : rest -> connective : tested rest
            [] -> []
    isConnective = (`elem` [Word' [Plain t] | t <- ["!", "&&", "||", "(", ")"]])
    -- An expression left out of "for ((;;))" is 1.
    withoutBlanks = intercalate [Plain ";"] . map (\e -> if null e then [Plain "1"] else e) . foldr add [[]] . concatMap
        (\case { Plain t -> split (T.filter (`notElem` [' ', '\t', '\n']) t); p -> [p] })
    split = filter (/= Plain "") . intersperse (Plain ";") . map Plain . T.splitOn ";"
    add p expressions = if p == Plain ";" then [] : expressions
        else (p : concat (take 1 expressions)) : drop 1 expressions
    redirect' (Redirect descriptor "<&" (Word' [Plain "-"]) document) =
        redirect' (Redirect (if T.null descriptor then "0" else descriptor) ">&" (Word' [Plain "-"]) document)
    redirect' (Redirect descriptor operator target document) = Redirect
        (if T.null descriptor then standard operator else descriptor) operator
        (maybe target (const (Word' [])) document) document
    standard operator = if "<" `T.isPrefixOf` operator then "0" else "1"
    parts = \case
        Plain a : Plain b : others -> parts (Plain (a <> b) : others)
        others -> others
    plainStatement c = Statement 0 False c []

everywhere :: (forall a. Data a => a -> a) -> (forall a. Data a => a -> a)
everywhere f = go
  where
    go :: forall a. Data a => a -> a
    go = f . gmapT go

alter :: (Typeable a, Typeable b) => (b -> b) -> a -> a
alter f a = maybe a id (cast a >>= cast . f)
