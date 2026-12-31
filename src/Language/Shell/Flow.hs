{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | Follows downloaded, decoded and secret data through a script: through pipelines,
-- variables, functions and files.
--
-- Neither the order of statements nor conditions matter: what may happen counts.
module Language.Shell.Flow
    ( Carriers, Origin (..), Origins, Step (..), Stream (..), originsOfFile, originsOfVariable, secretsIn, stepsOf
    ) where

import Control.Monad (foldM, forM, forM_)
import Control.Monad.Trans.State.Strict
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Language.Shell.Programs
import Language.Shell.Syntax
import Language.Shell.Values
import Pattern (Match, search)
import TextRules (credentials)

data Origin = Network | Decoded | Secret
    deriving (Eq, Ord, Show)

type Origins = Set Origin

-- | What passes from one command to the next: where it comes from, and what of it is
-- known, in pieces.
data Stream = Stream { origins :: !Origins, knownText :: [Text] }

instance Semigroup Stream where
    Stream a s <> Stream b t = Stream (a <> b) (s ++ t)

instance Monoid Stream where
    mempty = Stream Set.empty []

-- | What can hold data. A function holds what it prints, and separately what it reads.
data Carrier = Variable' Text | File Text | Printed Text | Read Text
    deriving (Eq, Ord, Show)

type Carriers = Map Carrier Origins

-- | One program, function or shell command that a statement may run. Its name comes
-- first. Each argument is given with the origins of what it was made from.
data Step = Step
    { stepLine :: !Int
    , isFunction :: !Bool               -- ^ whether the script defines what it runs
    , isCertain :: !Bool                -- ^ whether the words have one value only
    , invocation :: [(Text, Origins)]
    , stepInput :: Stream }

-- | The surroundings of a statement. Its input is direct if it comes from a pipe or a
-- redirection of its own; otherwise, few commands are expected to read it.
data Place = Place
    { values :: Values, functions :: Set Text, scope :: Scope, input :: Stream, isDirect :: !Bool }

data Found = Found { carriers :: !Carriers, steps :: [Step] }

type Flow = State Found

-- | All that a script may run, and what its variables, files and functions may hold.
stepsOf :: [Statement] -> [(Scope, Statement)] -> Values -> (Carriers, [Step])
stepsOf script everything known = go (8 :: Int) Map.empty
  where
    place = Place known (functionNames everything) "" mempty False
    -- Each pass can use what the one before found out about later statements.
    go passes before
        | passes == 0 || carriers found == before = (carriers found, steps found)
        | otherwise = go (passes - 1) (carriers found)
      where found = execState (mapM_ (outputOf place) script) (Found before [])

carry :: Carrier -> Origins -> Flow ()
carry c found
    | Set.null found = pure ()
    | otherwise = modify' (\s -> s { carriers = Map.insertWith Set.union c found (carriers s) })

carried :: Carrier -> Flow Origins
carried c = gets (Map.findWithDefault Set.empty c . carriers)

-- | Files are the same if their names are, wherever they are: a script may change its
-- directory in between.
keysOf :: Text -> [Text]
keysOf path = [name | isPath path, let name = baseName path, not (T.null name), T.any (`notElem` ("*." :: String)) name]

originsOfFile :: Carriers -> Text -> Origins
originsOfFile found path = Set.unions [Map.findWithDefault Set.empty (File name) found | name <- keysOf path]

originsOfVariable :: Carriers -> Text -> Origins
originsOfVariable found name = Map.findWithDefault Set.empty (Variable' name) found

originsOfFiles :: [Text] -> Flow Origins
originsOfFiles paths = gets (\s -> Set.unions (map (originsOfFile (carriers s)) paths))

store :: Origins -> Text -> Flow ()
store found path = forM_ (keysOf path) (\name -> carry (File name) found)

-- * Statements

-- | What a statement may print.
outputOf :: Place -> Statement -> Flow Stream
outputOf place s = do
    targets <- forM (redirects s) (redirected place)
    let sources = [source | Left source <- targets]
        inner = if null sources then place else place { input = mconcat sources, isDirect = True }
    output <- outputOfCommand inner (statementLine s) (command s)
    forM_ (concat [names | Right names <- targets]) (store (origins output))
    pure output

-- | What a redirection makes a command read, or the files that it writes to.
redirected :: Place -> Redirect -> Flow (Either Stream [Text])
redirected place (Redirect descriptor o target document) = do
    found <- originsOfWord place target
    let names = concat (fields (values place) (scope place) target)
        reads' origin w = Left (Stream origin [textOf (values place) (scope place) w])
        isNetwork = any (\n -> any (`T.isPrefixOf` n) ["/dev/tcp/", "/dev/udp/"]) names
        network = Set.fromList [Network | isNetwork]
        numbered = T.cons '&' (if T.null descriptor then "0" else descriptor)
    fromFiles <- originsOfFiles names
    -- "exec 3<>/dev/tcp/..." makes the descriptor a connection.
    carry (File numbered) network
    case o of
        _ | o `elem` ["<<", "<<-"], Just w <- document -> do
                inDocument <- originsOfWord place w
                pure (reads' inDocument w)
          | o == "<<<" -> pure (reads' found target)
          | o == "<&" -> Left . (`Stream` []) <$> originsOfFiles (map (T.cons '&') names)
          | o `elem` ["<", "<>"] -> pure (Left (Stream (Set.unions [found, fromFiles, network, secretsIn names]) []))
          | otherwise -> pure (Right names)

outputOfCommand :: Place -> Int -> Command -> Flow Stream
outputOfCommand place at = \case
    Simple assignments ws -> do
        forM_ assignments $ \(Assignment name subscript _ value) -> do
            _ <- originsOfWord place (Word' subscript)
            originsOfWord place value >>= carry (variable place name)
        if null ws then pure mempty else simple place at ws
    Pipeline ss -> foldM (\before s -> outputOf place { input = before, isDirect = True } s) (input place) ss
    For name ws body -> do
        found <- originsOfWords ws
        carry (variable place name) found
        block body
    Function name body -> do
        given <- carried (Read name)
        output <- outputOf place { scope = name, input = Stream given [], isDirect = False } body
        carry (Printed name) (origins output)
        pure mempty
    c -> do
        let whole = Statement at False c []
        _ <- originsOfWords (ownWords whole)
        block (nestedStatements whole)
  where
    originsOfWords = fmap Set.unions . mapM (originsOfWord place)
    block ss = mconcat <$> mapM (outputOf place { isDirect = False }) ss

variable :: Place -> Text -> Carrier
variable place = Variable' . variableIn (values place) (scope place)

originsOfWord :: Place -> Word' -> Flow Origins
originsOfWord place (Word' ps) = Set.unions <$> mapM inPart ps
  where
    inPart p = case p of
        Variable name _ inner -> Set.union <$> carried (variable place name) <*> originsOfWord place (Word' inner)
        Output ss -> printed ss
        ProcessFile _ ss -> printed ss
        _ -> originsOfWord place (Word' (partsOf p))
    printed ss = origins . mconcat <$> mapM (outputOf place) ss

-- | What names a file with secrets. An address on the network does not.
secretsIn :: [Text] -> Origins
secretsIn ts = Set.fromList [Secret | any isSecret ts]
  where isSecret t = not ("http" `T.isPrefixOf` t) && not (null (searchCredentials (T.take 300 t)))

searchCredentials :: Text -> [Match ()]
searchCredentials = search [(credentials, ())]

-- * Commands

simple :: Place -> Int -> [Word'] -> Flow Stream
simple place at ws = do
    found <- mapM (originsOfWord place) ws
    let readings (w, o) = map (map (\t -> (t, o))) (fields (values place) (scope place) w)
        alternatives = map concat (choices (map readings (zip ws found)))
    mconcat <$> mapM (run place at (length alternatives == 1)) (concatMap unwrapped alternatives)

run :: Place -> Int -> Bool -> [(Text, Origins)] -> Flow Stream
run _ _ _ [] = pure mempty
run place at isOnlyValue whole@((program, _) : arguments)
    | isOwn = do
        modify' (\s -> s { steps = step : steps s })
        carry (Read name) (origins (input place))
        forM_ (zip [1 :: Int ..] arguments) (\(i, (_, o)) -> carry (Variable' (name <> ":" <> T.pack (show i))) o)
        carry (Variable' (name <> ":@")) (Set.unions (map snd arguments))
        printed <- carried (Printed name)
        pure (Stream printed [])
    | otherwise = do
        modify' (\s -> s { steps = step : steps s })
        inFiles <- originsOfFiles (map (T.takeWhileEnd (/= '@')) texts)
        let saved = savesTo name texts
            made = Set.fromList $ [Network | downloads name texts] ++ [Decoded | decodes name texts]
                ++ [Secret | listsSecrets name texts]
            passedOn = if isDirect place || name `elem` filters then origins (input place) else Set.empty
            secret = secretsIn (filter (`notElem` saved) texts)
            result = Set.unions (made : inFiles : passedOn : secret : map snd arguments)
            (from, to) = copies name texts
        forM_ (if Set.null made then [] else saved) (store (Set.delete Secret result))
        copied <- originsOfFiles from
        forM_ to (store (Set.unions [copied, origins (input place), secretsIn from]))
        forM_ (assigned name texts) (\n -> carry (variable place n) (origins (input place)))
        forM_ (if name `elem` declaring then arguments else []) $ \(t, o) ->
            carry (variable place (T.takeWhile (/= '=') t)) o
        pure $ case name of
            _ | name `elem` ["echo", "printf"] -> Stream result (maybe [] (\t -> [t, "\n"]) (printedBy (name : texts)))
              | name == "tee" || name == "cat" && all (== "-") texts -> Stream result (knownText (input place))
              | name `elem` ["test", "[", "wc"] -> mempty
              | otherwise -> Stream result []
  where
    name = baseName program
    texts = map fst arguments
    isOwn = program `Set.member` functions place
    step = Step at isOwn isOnlyValue whole (input place)
    filters =
        [ "cat", "tee", "sed", "awk", "gawk", "grep", "egrep", "head", "tail", "tr", "cut", "sort", "jq", "base64"
        , "xxd", "openssl", "gzip", "gunzip", "zcat", "rev", "tar", "dd" ]
    declaring = ["local", "declare", "typeset", "export", "readonly"]

-- | The variables that a command fills with its input.
assigned :: Text -> [Text] -> [Text]
assigned name arguments
    | name `elem` ["read", "mapfile", "readarray"] = filter (not . T.isPrefixOf "-") arguments
    | otherwise = []
