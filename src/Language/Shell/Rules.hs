{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | Rules for shell scripts, found by parsing them. The scripts never run.
module Language.Shell.Rules (checkFile, checkSource, isShellScript) where

import Data.Array (Array, bounds, inRange, listArray, (!))
import Data.Char (isAlpha, isOctDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeFileName)

import Embedded
import File
import Language.Shell.Flow
import Language.Shell.Parser
import Language.Shell.Programs
import Language.Shell.Syntax
import Language.Shell.Values
import Report
import TextRules (contentFindings)

-- | Whether a file is a script for sh, bash or a similar shell, by its name or its
-- first line. The scripts of zsh and fish have a syntax of their own.
isShellScript :: File -> Bool
isShellScript file = isText file
    && (suffix name `elem` [".sh", ".bash", ".ksh"] || takeFileName name `elem` knownNames || hasShebang)
  where
    name = filePath file
    hasShebang = case T.stripPrefix "#!" (T.takeWhile (/= '\n') (T.take 200 (text file))) of
        Just line' -> any ((`elem` ["sh", "bash", "dash", "ash", "ksh", "mksh"]) . baseName) (T.words line')
        Nothing -> False
    knownNames =
        [ ".bashrc", ".bash_profile", ".bash_login", ".bash_logout", ".bash_aliases", ".profile", ".envrc"
        , "PKGBUILD", "APKBUILD" ]

checkFile :: File -> ([Finding], [Snippet])
checkFile file = if isShellScript file then checkSource (filePath file) (text file) else ([], [])

type Verdict = (Severity, String, String)

-- | Check source whose only line break is "\n". The code within it that has a
-- language of its own is left to the caller.
checkSource :: FilePath -> Text -> ([Finding], [Snippet])
checkSource name source = (found, snippets)
  where
    (script, problem) = parseScript source
    everything = scoped script
    known = valuesOf everything
    (carriers, steps) = stepsOf script everything known
    found = notParsed ++ concat
        [ [f { line = Just at } | f <- hidden]
            ++ [Finding s r name m (Just at) (quoteLine source at) | (s, r, m) <- Set.toList (Set.fromList verdicts)]
        | (at, verdicts, hidden) <-
            [(statementLine s, checkStatement s, checkWords scope s) | (scope, s) <- everything]
            ++ [(stepLine s, checkStep carriers s, []) | s <- steps] ]
    snippets = concatMap (embedded name (longValues known everything)) steps
    -- The shell never reads what follows its end, which can be anything.
    notParsed =
        [ Finding (if any isEnd script then LOW else MEDIUM) "not-scanned" name
            ("cannot be parsed as shell: " ++ errorMessage e) (Just (errorLine e)) ""
        | Just e <- [problem] ]
    isEnd s = case command s of
        Simple _ (w : ws) | not (isBackground s) ->
            literal w == Just "exit" || literal w == Just "exec" && not (null ws)
        _ -> False
    -- Values can complete what the text rules look for.
    checkWords scope s = concat
        [ contentFindings name (T.take 1000 (replaceSymbols "$x" t))
        | w@(Word' ps) <- commandWords s, isComposed ps, t <- take 2 (concat (fields known scope w)) ]
    isComposed = \case
        [DoubleQuoted ps] -> isComposed ps
        ps -> length ps > 1

quoteLine :: Text -> Int -> Text
quoteLine source = \at -> if inRange (bounds quoted) at then T.copy (T.take 1000 (quoted ! at)) else ""
  where
    lines' = T.splitOn "\n" source
    quoted = listArray (1, length lines') lines' :: Array Int Text

-- * Statements

-- | The words of a statement but for here-documents.
commandWords :: Statement -> [Word']
commandWords s = ownWords s { redirects = [Redirect d o target Nothing | Redirect d o target _ <- redirects s] }

-- | What the form of a statement tells.
checkStatement :: Statement -> [Verdict]
checkStatement s = concat
    [ [(MEDIUM, "obfuscation", "disguises which program it runs") | Simple _ (w : _) <- [command s], isDisguised w]
    , [(MEDIUM, "obfuscation", "uses $IFS in place of blanks") | Simple _ ws <- [command s], any joinsByIfs ws]
    , [ (HIGH, "destruction", "starts copies of itself without end")
      | Function name body <- [command s], repeats name body ]
    , [overwriting | t <- written, isDisk t]
    , [tracks | t <- written, isLog t]
    , concat [checkAssignment name t | (name, t) <- settings] ]
  where
    written = [t | Redirect _ o target _ <- redirects s, o `elem` [">", ">|"], Just t <- [literal target]]
    settings = case command s of
        Simple assignments ws -> [(name, t) | Assignment name _ _ w <- assignments, Just t <- [literal w]]
            -- "export NAME=VALUE"
            ++ [ (name, T.drop 1 value)
               | Just t <- map literal (take 100 ws), (name, value) <- [T.breakOn "=" t], value /= "" ]
        _ -> []
    repeats name body = or
        [ isBackground inner && length [() | Statement { command = Simple _ [w] } <- ss, literal w == Just name] > 1
        | (_, inner@Statement { command = Pipeline ss }) <- scoped [body] ]
    -- "x=$IFS" is harmless.
    joinsByIfs (Word' ps) = length ps > 1
        && or [isIfs p && not (endsInEquals before) | (before, p) <- zip (Plain "" : ps) ps]
    isIfs = (== Variable "IFS" "" [])
    endsInEquals = \case { Plain t -> "=" `T.isSuffixOf` t; _ -> False }

-- | Whether the name of a program is quoted within, picked from other text or
-- given as a pattern.
isDisguised :: Word' -> Bool
isDisguised (Word' ps) = not avoidsAlias && or (zipWith splits ps (drop 1 ps))
    || any isPicked ps || any isPattern ps && any hasSlash ps
  where
    -- "\\ls" is usual where "ls" might be an alias.
    avoidsAlias = case ps of { [Quoted first, Plain _] -> T.length first == 1; _ -> False }
    splits a b = isQuote a /= isQuote b && endsInLetter a && beginsWithLetter b || isEmptyQuote b && endsInLetter a
    isQuote = \case { Quoted _ -> True; DoubleQuoted _ -> True; _ -> False }
    isEmptyQuote p = p `elem` [Quoted "", DoubleQuoted []]
    endsInLetter p = maybe False (isLetter . T.takeEnd 1) (literal (Word' [p]))
    beginsWithLetter p = maybe False (isLetter . T.take 1) (literal (Word' [p]))
    isLetter = T.any isAlpha
    isPicked = \case
        Variable name ":" _ -> name `notElem` ["@", "*"]
        DoubleQuoted inner -> any isPicked inner
        _ -> False
    isPattern = \case { Plain t -> T.any (`elem` ['?', '*']) t; _ -> False }
    hasSlash = \case { Plain t -> T.any (== '/') t; _ -> False }

checkAssignment :: Text -> Text -> [Verdict]
checkAssignment name t = case name of
    "HISTFILE" | t `elem` ["", "/dev/null"] -> [tracks]
    _ | name `elem` ["HISTSIZE", "HISTFILESIZE"], t == "0" -> [tracks]
      | (name, t) `elem` [("NODE_TLS_REJECT_UNAUTHORIZED", "0"), ("PYTHONHTTPSVERIFY", "0")] -> [protection]
      | name == "GIT_SSL_NO_VERIFY", t `notElem` ["", "0", "false"] -> [protection]
      | otherwise -> []

-- * Commands

overwriting, tracks, protection :: Verdict
overwriting = (MEDIUM, "destruction", "overwrites a disk")
tracks = (MEDIUM, "cover-tracks", "removes traces of what it did")
protection = (MEDIUM, "protection-off", "switches off a protection")

checkStep :: Carriers -> Step -> [Verdict]
checkStep _ Step { invocation = [] } = []
checkStep carriers step@Step { invocation = (program, made) : arguments }
    | isFunction step = []
    | otherwise = concat
        [ [(HIGH, "download-to-shell", "runs a download") | Network `Set.member` code]
        , [(HIGH, "hidden-code", "runs decoded data") | Decoded `Set.member` code]
        , [(MEDIUM, "dynamic-code", "runs code built at run time") | isDynamic, Set.null code]
        , [(HIGH, "destruction", "deletes the home directory or the system") | name == "rm", isCertain step
            , any (hasFlag ['r', 'R'] "--recursive") texts, any isEverything texts]
        , [(HIGH, "exfiltration", "sends secrets over the network") | downloads name texts, Secret `Set.member` sent]
        , [(MEDIUM, "download-to-shell", "makes a download executable") | name == "chmod", any addsExecution texts
            , Network `Set.member` Set.unions (map (originsOfFile carriers) texts)]
        , [verdict | (verdict, applies) <- habits, applies name texts] ]
  where
    name = baseName program
    texts = map fst arguments
    code = Set.unions (originOfProgram (program, made) : maybe [] (map originOf . snd) executed)
    -- A name without a directory usually means an installed program.
    originOfProgram (t, o) = Set.unions
        [ if T.any (== '/') t || not (isKnown t) then originsOfFile carriers t else Set.empty
        , case symbolName t of
            Nothing -> Set.empty
            Just "" -> o
            Just variable -> originsOfVariable carriers variable ]
    executed = executes name arguments
    originOf = \case
        Given (_, o) -> o
        InFile (t, o) -> originsOfFile carriers t <> originOfProgram (t, o)
        FromInput -> origins (stepInput step)
    isDynamic = or [not (isKnown t) | Just (_, codes) <- [executed], Given (t, _) <- codes]
    saved = savesTo name texts
    sent = Set.unions (origins (stepInput step) : map snd arguments
        ++ [secretsIn [t] <> originsOfFile carriers (T.takeWhileEnd (/= '@') t) | t <- texts, t `notElem` saved])
    addsExecution t = "+x" `T.isSuffixOf` t
        || T.length t >= 3 && T.all isOctDigit t && T.any (`elem` ['1', '5', '7']) t

-- | What commands do that a reader should know, by name and arguments.
habits :: [(Verdict, Text -> [Text] -> Bool)]
habits =
    [ (overwriting, \name arguments ->
        (name `elem` ["dd", "shred", "wipefs"] || "mkfs" `T.isPrefixOf` name)
            && any (isDisk . (\a -> maybe a id (T.stripPrefix "of=" a))) arguments)
    , ((HIGH, "reverse-shell", "may open a remote shell"), \name arguments ->
        name `elem` ["nc", "ncat", "netcat"] && any (hasFlag ['e', 'c'] "--exec") arguments
        || name == "socat" && any (\a -> any (`T.isPrefixOf` T.toLower a) ["exec:", "system:"]) arguments)
    , (protection, disables)
    , (tracks, \name arguments ->
        name == "history" && "-c" `elem` arguments || name == "unset" && "HISTFILE" `elem` arguments
        || name == "set" && ["+o", "history"] == take 2 arguments
        || name `elem` ["rm", "shred", "truncate"] && any (\a -> isLog a || symbolName a == Just "0") arguments)
    , ((MEDIUM, "setuid", "lets others run a program with the rights of its owner"), \name arguments ->
        name == "chmod" && any setsUserId arguments)
    , ((LOW, "network", "uses the network"), usesNetwork)
    , ((LOW, "privileges", "runs programs as another user, such as root"), \name _ ->
        name `elem` ["sudo", "doas", "su", "pkexec", "runuser"])
    , ((LOW, "packages", "installs software"), \name arguments ->
        any (\(names, actions) -> name `elem` names && any (`elem` actions) arguments) installers) ]
  where
    setsUserId a = a `elem` ["+s", "u+s", "ug+s", "a+s"]
        || T.length a == 4 && T.all isOctDigit a && T.head a `elem` ['4', '6']
    installers =
        [ (["apt", "apt-get", "aptitude", "yum", "dnf", "zypper", "brew", "pkg", "snap", "flatpak"], ["install"])
        , (["conda", "port", "pip", "pip3", "pipx", "gem", "cargo", "go", "cabal", "poetry", "luarocks"], ["install"])
        , (["npm", "yarn", "pnpm", "bun"], ["install", "i", "ci", "add"]), (["apk", "uv"], ["add", "install", "pip"])
        , (["pacman"], ["-S", "-Sy", "-Syu", "-U"]), (["dpkg", "rpm"], ["-i", "--install", "-U", "-ivh", "-Uvh"]) ]

hasFlag :: [Char] -> Text -> Text -> Bool
hasFlag letters long a = a == long || isCluster a && T.any (`elem` letters) a

disables :: Text -> [Text] -> Bool
disables name arguments = case name of
    "setenforce" -> has ["0", "Permissive", "permissive"]
    "ufw" -> has ["disable"]
    "csrutil" -> has ["disable"]
    "spctl" -> has ["--master-disable", "--global-disable"]
    "xattr" -> has ["com.apple.quarantine"] && any (hasFlag ['d', 'c'] "") arguments
    "curl" -> has ["--insecure"] || any (\a -> isCluster a && T.takeEnd 1 a == "k") arguments
    "wget" -> has ["--no-check-certificate"]
    "git" -> any (\a -> T.toLower a `elem` ["http.sslverify", "http.sslverify=false"]) arguments && not (has ["true"])
    "npm" -> has ["strict-ssl"] && has ["false"] || has ["strict-ssl=false"]
    _ | name `elem` ["iptables", "ip6tables"] -> has ["-F", "--flush"]
      | name `elem` ["systemctl", "service"] -> has ["stop", "disable", "mask"]
            && any (\a -> any (`T.isPrefixOf` a) guardians) arguments
      | name `elem` ["apt", "apt-get"] -> has ["--allow-unauthenticated"]
      | otherwise -> False
  where
    has = any (`elem` arguments)
    guardians = ["firewalld", "ufw", "apparmor", "auditd", "falcon-sensor", "clamav", "fail2ban", "rsyslog"]

isEverything, isDisk, isLog :: Text -> Bool
isEverything t = T.take 1 t `elem` ["/", "~"] && T.dropWhileEnd (`elem` ['/', '*', '.']) t
    `elem` ["", "~", "/home", "/root", "/etc", "/usr", "/bin", "/lib", "/var", "/boot", "/Users", "/System"]
isDisk t = case T.stripPrefix "/dev/" t of
    Just device -> any (`T.isPrefixOf` device) ["sd", "hd", "vd", "xvd", "nvme", "mmcblk", "disk", "rdisk"]
    Nothing -> False
isLog t = any (`T.isSuffixOf` t) [".bash_history", ".zsh_history", ".ash_history"]
    || any (`T.isPrefixOf` t) (map ("/var/log/" <>)
        ["wtmp", "btmp", "lastlog", "auth", "secure", "syslog", "messages", "audit", "journal"])

-- * Code within

-- | The code that a command runs, as far as it is known. The long values of variables
-- are given separately.
embedded :: FilePath -> Map Text [Text] -> Step -> [Snippet]
embedded _ _ Step { invocation = [] } = []
embedded path' long step@Step { invocation = (program, _) : arguments } = case executes name arguments of
    Just (language, codes) | not (isFunction step) ->
        [ Snippet language path' (stepLine step) (replaceSymbols "x" t)
        | t <- concatMap complete (given codes) ++ [T.concat (knownText (stepInput step)) | FromInput <- codes]
        , T.any (`notElem` [' ', '\n']) (replaceSymbols "" t) ]
    _ -> []
  where
    name = baseName program
    complete t = maybe [t] (\variable -> Map.findWithDefault [] variable long) (symbolName t)
    given codes = [T.unwords ts | ts@(_ : _) <- [[t | Given (t, _) <- codes]]]
