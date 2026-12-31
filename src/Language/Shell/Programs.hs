{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | What well-known programs do with their arguments.
module Language.Shell.Programs
    ( Code (..), baseName, copies, decodes, downloads, executes, isCluster, isPath, listsSecrets, savesTo
    , unwrapped, usesNetwork ) where

import Data.Char (isAlphaNum, isDigit)
import Data.List (tails)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Embedded

-- | The name of a program without its directory.
baseName :: Text -> Text
baseName = T.takeWhileEnd (/= '/')

isOption :: Text -> Bool
isOption t = T.length (T.take 2 t) == 2 && T.head t `elem` ['-', '+']

-- | Whether an argument is made of options of one letter each, such as "-xe".
isCluster :: Text -> Bool
isCluster a = "-" `T.isPrefixOf` a && not ("--" `T.isPrefixOf` a)

-- * Programs that run other programs

-- | A command and those that it runs in turn, like the one after "sudo". Each argument
-- has something attached to it. Where an option may have an argument of its own, both
-- readings count.
unwrapped :: [(Text, a)] -> [[(Text, a)]]
unwrapped = take 20 . go
  where
    go = \case
        [] -> []
        c@((name, _) : arguments) -> c : concatMap go (inner (baseName name) arguments)
    inner name arguments
        -- This only looks for a program.
        | name == "command", any ((`elem` ["-v", "-V"]) . fst) (take 1 arguments) = []
        | name `elem` wrappers = candidates (name `elem` ["chroot", "flock", "gosu", "su-exec"]) arguments
        | name == "find" = [ takeWhile ((`notElem` [";", "+"]) . fst) rest
                           | (w, _) : rest <- tails arguments, w `elem` ["-exec", "-execdir", "-ok", "-okdir"] ]
        | otherwise = []
    wrappers =
        [ "sudo", "doas", "pkexec", "runuser", "gosu", "su-exec", "env", "nohup", "setsid", "exec", "command", "builtin"
        , "nice", "ionice", "time", "timeout", "xargs", "parallel", "stdbuf", "busybox", "toybox", "chroot", "unshare"
        , "nsenter", "flock", "strace", "watch", "systemd-run", "caffeinate", "faketime", "fakeroot", "retry" ]
    candidates hasOperand arguments = case arguments of
        (a, _) : rest
            | isOption a -> case rest of
                (next, _) : others | not (isOption next) ->
                    candidates hasOperand rest ++ take 1 (candidates hasOperand others)
                _ -> candidates hasOperand rest
            | isSetting a || isDuration a -> candidates hasOperand rest
            | otherwise -> arguments : if hasOperand then candidates False rest else []
        [] -> []
    isDuration = T.all (\c -> isDigit c || c `elem` ['.', 's', 'm', 'h', 'd'])
    isSetting a = let (name, value) = T.breakOn "=" a
                  in value /= "" && T.all (\c -> isAlphaNum c || c == '_') name

-- * Programs that run code

-- | Where the code comes from that a command executes.
data Code a = Given a | InFile a | FromInput

-- | The code that an interpreter executes, given its name and arguments.
executes :: Text -> [(Text, a)] -> Maybe (Language, [Code (Text, a)])
executes name arguments
    | name == "eval" = Just (Shell, map Given arguments)
    | name `elem` [".", "source"] = Just (Shell, map InFile (take 1 arguments))
    | name == "trap" = Just (Shell, map Given (take 1 arguments))
    | name `elem` ["su", "script"] = Just
        (Shell, [Given code | ((a, _), code) <- zip arguments (drop 1 arguments), a `elem` ["-c", "--command"]])
    | name `elem` shells = Just (Shell, interpreted ['c'] arguments)
    | any (`T.isPrefixOf` name) ["python", "pypy"] = Just (Python, interpreted ['c'] arguments)
    | name `elem` ["perl", "ruby"] = other ['e', 'E']
    | name `elem` ["node", "nodejs", "deno", "bun"] = other ['e', 'p']
    | name `elem` ["php", "lua", "osascript", "pwsh", "tclsh", "fish"] = other ['r', 'e', 'c']
    | otherwise = Nothing
  where
    shells = ["sh", "bash", "dash", "ash", "ksh", "mksh", "zsh", "rbash"]
    other letters = Just (OtherLanguage, interpreted letters arguments)
    -- The letters are those of the options that are followed by code.
    interpreted letters = \case
        (a, _) : rest
            | a `elem` ["-", "/dev/stdin", "/dev/fd/0", "/proc/self/fd/0"] -> [FromInput]
            -- "-m" runs an installed module of Python.
            | a `elem` ["-m", "--version", "-V", "-v", "--help"] && not (name `elem` shells && a == "-v") -> []
            | isCluster a, T.any (`elem` letters) a -> map Given (take 1 (dropWhile (isOption . fst) rest))
            | isCluster a, T.any (== 's') a, name `elem` shells -> [FromInput]
            | a `elem` ["-o", "+o", "-O", "+O", "-W", "-X", "-I", "--rcfile", "--init-file"] ->
                interpreted letters (drop 1 rest)
            | isOption a -> interpreted letters rest
        file : _ -> [InFile file]
        [] -> [FromInput]

-- * Programs that obtain or transform data

-- | Whether a command writes what it gets from the network.
downloads :: Text -> [Text] -> Bool
downloads name arguments = name `elem`
    [ "curl", "wget", "wget2", "aria2c", "axel", "nc", "ncat", "netcat", "telnet", "ftp", "tftp", "lftp", "lynx"
    , "links", "w3m", "http", "https", "xh", "GET", "lwp-download", "lwp-request", "socat" ]
    || name == "openssl" && "s_client" `elem` arguments

usesNetwork :: Text -> [Text] -> Bool
usesNetwork name arguments = downloads name arguments
    || name `elem` ["ssh", "scp", "sftp", "rsync", "dig", "nslookup", "host", "drill", "rclone"]
    || name `elem` ["git", "hg"] && action `elem` map pure ["clone", "fetch", "pull", "push", "ls-remote"]
    || name == "svn" && action `elem` map pure ["checkout", "co", "update", "up", "export", "commit"]
  where action = take 1 (operands arguments)

-- | Whether a command decodes or decompresses data, or otherwise makes it readable.
decodes :: Text -> [Text] -> Bool
decodes name arguments
    | name `elem` ["base64", "base32", "basenc", "gbase64"] =
        any (`elem` ["-d", "-D", "--decode", "-di", "-id"]) arguments
    | name == "openssl" = any (`elem` ["-d", "-decrypt"]) arguments
    | name == "xxd" = any (\a -> isOption a && T.any (== 'r') a) arguments
    | name `elem` ["gzip", "bzip2", "xz", "zstd", "lzma"] = any (\a -> isOption a && T.any (== 'd') a) arguments
    | name `elem` ["gpg", "gpg2"] = any (`elem` ["-d", "--decrypt"]) arguments
    | name == "tr" = any (\a -> any (`T.isInfixOf` a) ["n-za-m", "N-ZA-M"]) arguments
    | name `elem` ["echo", "printf"] = any ((> 3) . length . T.breakOnAll "\\x") arguments
    | otherwise = name `elem` decompressors ++ ["zcat", "gzcat", "bzcat", "xzcat", "zstdcat", "uudecode", "rev"]
        || any (\a -> any (`T.isInfixOf` a) ["b64decode", "decode_base64", "fromhex", "atob("]) arguments

-- | Programs that put the result in a file with one suffix less.
decompressors :: [Text]
decompressors = ["gunzip", "bunzip2", "unxz", "unlzma", "unzstd"]

-- | The files in which a command that downloads or decodes puts the result.
savesTo :: Text -> [Text] -> [Text]
savesTo name arguments = take 20 $ case name of
    "curl" -> named ++ if any isRemoteName arguments then addresses else []
    "wget" -> case option 'O' "--output-document" of { [] -> addresses; files -> files }
    "openssl" -> [file | (a, file) <- zip arguments (drop 1 arguments), a == "-out"]
    _ | name `elem` decompressors ++ ["gzip", "bzip2", "xz", "zstd"] -> named ++ map withoutSuffix (operands arguments)
      | otherwise -> named
  where
    named = option 'o' "--output"
    isRemoteName a = "--remote-name" `T.isPrefixOf` a || isCluster a && T.any (== 'O') a
    -- Without a name, the last part of the address becomes the name.
    addresses = [ T.takeWhile (`notElem` ['?', '#']) a
                | a <- operands arguments, T.any (== '/') a, T.head a `notElem` ['/', '~', '.'] ]
    withoutSuffix = T.dropWhileEnd (== '.') . T.dropWhileEnd (/= '.')
    option letter long = concat [valueOf letter long a rest | a : rest <- tails arguments]
    valueOf letter long a rest
        | a == long = take 1 rest
        | Just value <- T.stripPrefix (long <> "=") a = [value]
        | isCluster a, (_, value) <- T.breakOn (T.singleton letter) a, value /= "" =
            if T.length value > 1 then [T.drop 1 value] else take 1 rest
        | otherwise = []

-- | The files that a command copies, and where to. All input goes to the files of the
-- second list.
copies :: Text -> [Text] -> ([Text], [Text])
copies name arguments
    | name `elem` ["cp", "mv", "ln", "install"], _ : _ : _ <- files = (init files, [last files])
    | name `elem` ["tee", "sponge"] = ([], files)
    | name == "dd" = (mapMaybe (T.stripPrefix "if=") arguments, mapMaybe (T.stripPrefix "of=") arguments)
    | otherwise = ([], [])
  where files = operands arguments

operands :: [Text] -> [Text]
operands = filter (not . isOption)

isPath :: Text -> Bool
isPath t = not (T.null t) && t `notElem` ["-", "/dev/null", "/dev/stdin", "/dev/stdout", "/dev/stderr", "/dev/tty"]

-- | Whether a command prints all environment variables, which often hold secrets.
listsSecrets :: Text -> [Text] -> Bool
listsSecrets name arguments = name `elem` ["env", "printenv"] && null arguments
