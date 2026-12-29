{-# LANGUAGE OverloadedStrings #-}
-- | Rules for files that run by themselves, or are not what they seem.
module ProjectRules (checkProject, isInstallScript) where

import qualified Data.ByteString as B
import Data.Char (toLower)
import Data.List (isInfixOf, isSuffixOf, stripPrefix, tails)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeFileName)

import File
import Language.Python.StandardNames (isStandardModule)
import Pattern
import Report

-- | A rule for certain files, and for certain content of them unless their
-- presence is enough.
data FileRule = FileRule Severity String String (FilePath -> Bool) (Maybe (Text -> [Match ()]))

checkProject :: File -> [Finding]
checkProject file = concatMap ($ file) [checkSize, checkRules, checkType, checkShadowing]

checkSize :: File -> [Finding]
checkSize file =
    [ finding MEDIUM "not-scanned" (filePath file) "too large: only its start was scanned"
    | isTruncated file, isText file ]

-- * Files that run by themselves, and dependencies

rules :: [FileRule]
rules =
    [ FileRule HIGH "python-startup" "runs at every start of Python, once in site-packages"
        ((== ".pth") . suffix) (containing (lineStart <> "import" <> char blank))
    , FileRule HIGH "python-startup" "runs at every start of Python that finds it"
        (named ["sitecustomize.py", "usercustomize.py"]) Nothing
    , FileRule LOW "install-script" "runs when pip builds or installs the project" isInstallScript Nothing
    , FileRule MEDIUM "install-script" "build backend inside the project: runs when pip installs it"
        (named ["pyproject.toml"]) (containing (wordEdge <> "backend-path" <> wordEdge))
    , FileRule MEDIUM "obfuscation" "escaped key: hides which setting it is"
        (named ["pyproject.toml"]) (containing escapedKey)
    , FileRule LOW "pytest" "runs when pytest starts" (named ["conftest.py"]) Nothing
    , FileRule MEDIUM "bundled-venv" "ready-made virtualenv: delete it and create your own"
        (named ["pyvenv.cfg"]) Nothing
    , FileRule HIGH "git-command" "git hook: runs on git commands" isGitHook Nothing
    , FileRule HIGH "git-command" "git configuration that can run programs"
        isGitConfiguration (containing gitCommand)
    , FileRule MEDIUM "git-command" "hidden git repository: its configuration can run programs"
        isBareHead (containing (lineStart <> "ref: refs/"))
    , FileRule HIGH "editor" "VS Code task that runs when the folder is opened"
        (hasEnding [".vscode", "tasks.json"]) (containing (word ["folderOpen"]))
    , FileRule MEDIUM "editor" "VS Code tasks: read them before opening the folder"
        (hasEnding [".vscode", "tasks.json"]) Nothing
    , FileRule MEDIUM "editor" "VS Code settings that choose programs or their environment"
        (\p -> hasEnding [".vscode", "settings.json"] p || suffix p == ".code-workspace")
        (containing (word [ "defaultInterpreterPath", "pythonPath", "envFile", "automationProfile"
                    , "terminal.integrated.env", "terminal.integrated.profiles" ]))
    , FileRule MEDIUM "editor" "Emacs directory variables that evaluate code"
        (named [".dir-locals.el", ".dir-locals-2.el"]) (containing (word ["eval"]))
    , FileRule MEDIUM "editor" "dev container command that runs on the host"
        (named ["devcontainer.json", ".devcontainer.json"]) (containing (word ["initializeCommand"]))
    , FileRule MEDIUM "shell" "direnv runs it on entering the directory, once allowed"
        (named [".envrc"]) Nothing
    , FileRule MEDIUM "ai-agent" "AI agent hooks: commands run by the agent"
        (\p -> any (`hasEnding` p) [[".claude", "settings.json"], [".claude", "settings.local.json"]])
        (containing (word ["hooks"]))
    , FileRule MEDIUM "ai-agent" "servers that an AI agent may start"
        (named ["mcp.json", ".mcp.json"]) Nothing
    , FileRule LOW "ai-agent" "instructions that an AI agent would follow"
        (named ["AGENTS.md", "CLAUDE.md", "GEMINI.md", ".cursorrules", "copilot-instructions.md"]) Nothing
    , FileRule MEDIUM "dependency" "packages may come from an index other than PyPI"
        listsDependencies (containing customIndex)
    , FileRule MEDIUM "dependency" "dependency fetched from a URL, not from PyPI"
        listsDependencies (containing directUrl) ]

containing :: Pattern -> Maybe (Text -> [Match ()])
containing p = Just (search [(p, ())])

checkRules :: File -> [Finding]
checkRules file =
    [ (finding s r (filePath file) m) { line = at, excerpt = quoted }
    | FileRule s r m applies wanted <- rules, applies (filePath file)
    , (at, quoted) <- maybe [(Nothing, "")] contentMatches wanted ]
  where
    contentMatches find =
        [(Just at, quoted) | isText file, Match _ at quoted <- find (T.map breakLine (text file))]
    -- Python splits .pth files at more characters than "\n".
    breakLine c = if c `elem` ("\v\f\x1c\x1d\x1e\x85\x2028\x2029" :: String) then '\n' else c

-- * Paths

named :: [FilePath] -> FilePath -> Bool
named names = (`elem` names) . takeFileName

isInstallScript :: FilePath -> Bool
isInstallScript = named ["setup.py", "hatch_build.py"]

-- | Whether path components, the innermost first, name git's own directory or a submodule's.
isGitDirectory :: [FilePath] -> Bool
isGitDirectory (".git" : _) = True
isGitDirectory reversed = or [True | _ : "modules" : ".git" : _ <- tails reversed]

isGitHook, isGitConfiguration, isBareHead :: FilePath -> Bool
isGitHook p = case reverse (splitDirectories p) of
    name : "hooks" : directory -> '.' `notElem` name && isGitDirectory directory
    _ -> False
isGitConfiguration p = case reverse (splitDirectories p) of
    name : directory -> name `elem` ["config", "config.worktree"] && isGitDirectory directory
    _ -> False
isBareHead p = named ["HEAD"] p && ".git" `notElem` splitDirectories p

listsDependencies :: FilePath -> Bool
listsDependencies p = named names p || suffix p `elem` [".txt", ".in"] && any isListed (take 2 components)
  where
    names = [ "pyproject.toml", "setup.cfg", "setup.py", "Pipfile", "uv.toml", "pip.conf"
            , "environment.yml", "environment.yaml" ]
    components = zip [True, False] (reverse (splitDirectories p))
    isListed (isFile, name)
        | isFile = any (`isInfixOf` name) ["requirements", "constraints"]
        | otherwise = name == "requirements"

-- * Content

word :: [Pattern] -> Pattern
word names = wordEdge <> anyOf names <> wordEdge

indent :: Pattern
indent = lineStart <> blanks 1000

gitCommand, customIndex, directUrl, escapedKey :: Pattern
gitCommand = anyOf
    [ anyOf [indent, "]" <> blanks 1000] <> anyOf (map ignoringCase
        [ "fsmonitor", "hookspath", "sshcommand", "askpass", "gitproxy", "pager", "editor"
        , "textconv", "clean", "smudge", "process", "external", "helper", "driver" ]) <> blanks 1000 <> "="
    , indent <> "[" <> anyOf (map ignoringCase ["include", "includeif", "alias"]) <> wordEdge ]
customIndex = indent <> anyOf
    [ anyOf ["-i", "-f", "--index-url", "--extra-index-url", "--find-links", "--trusted-host"]
        <> char (`elem` [' ', '\t', '='])
    , optional "extra-" <> "index-url" <> blanks 1000 <> "="
    , "[[tool." <> anyOf ["poetry.source", "uv.index", "pdm.source"] <> "]]" ]
directUrl = anyOf
    [ wordEdge <> "git+" <> anyOf ["http", "https", "ssh", "git", "file"] <> "://"
    , "@" <> blanks 20 <> anyOf ["http", "https", "file"] <> "://"
    , indent <> optional ("-e" <> char blank <> blanks 19) <> anyOf ["http", "https"] <> "://" ]
escapedKey = "\"" <> part <> "\\" <> part <> "\"" <> blanks 20 <> "="
  where part = upTo 100 (`notElem` ['"', '\n'])

-- * What a file is, compared with what its name says

checkType :: File -> [Finding]
checkType file
    | is [".pyc", ".pyo"] = [checkBytecode file]
    | not (isText file), startsWith executableMagic =
        [ if isExecutableName (takeFileName name) then about MEDIUM "binary-code" "machine code: not analyzed"
          else about HIGH "disguised" "machine code under a misleading name" ]
    | is archives = [about MEDIUM "archive" "not analyzed: unpack it and scan the contents"]
    | is pickles, not (isText file) =
        [about MEDIUM "pickle" "may run code when loaded: not analyzed"]
    | is media =
        [ about (if isText file then HIGH else MEDIUM) "disguised" "not the image or font that its name says"
        | not (B.null (content file)), not (startsWith (gitLfsPointer : mediaMagic)) ]
    | isText file = []
    | is scripts || startsWith ["#!"] = [about HIGH "disguised" "script with NUL bytes: not analyzed"]
    | ".git" `elem` init (splitDirectories name) = []       -- git's own files are all opaque
    | otherwise = [about LOW "opaque" "binary data: not analyzed"]
  where
    name = filePath file
    about s r = finding s r name
    is = (suffix name `elem`)
    startsWith = any (`B.isPrefixOf` content file)
    archives = [ ".zip", ".whl", ".egg", ".pyz", ".tar", ".gz", ".tgz", ".bz2", ".xz", ".zst", ".7z"
               , ".rar", ".deb", ".rpm", ".jar", ".iso", ".appimage" ]
    pickles = [".pkl", ".pickle", ".joblib", ".pt", ".pth", ".ckpt"]
    media = [ ".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".ico", ".woff", ".woff2", ".ttf"
            , ".otf" ]
    scripts = [".py", ".pyw", ".pyx", ".sh", ".bash", ".js", ".pl", ".rb"]

executableMagic, mediaMagic :: [B.ByteString]
executableMagic = ["\x7f\&ELF", "MZ", "\xcf\xfa\xed\xfe", "\xca\xfe\xba\xbe"]
mediaMagic = [ "\x89PNG", "\xff\xd8\xff", "GIF8", "RIFF", "BM", "\0\0\1\0", "wOFF", "wOF2"
             , "\0\1\0\0", "OTTO", "true", "ttcf" ]

gitLfsPointer :: B.ByteString
gitLfsPointer = "version https://git-lfs.github.com/spec/"

-- | No extension at all, or one of machine code; .so may precede a version.
isExecutableName :: FilePath -> Bool
isExecutableName name = '.' `notElem` name
    || any (`isSuffixOf` lower) [".so", ".pyd", ".dll", ".exe", ".dylib", ".o", ".a", ".bin"]
    || or [all (`elem` ('.' : ['0' .. '9'])) version | Just version <- map (stripPrefix ".so.") (tails lower)]
  where lower = map toLower name

checkBytecode :: File -> Finding
checkBytecode file
    -- Header: 4 bytes of magic number, then flags. 1 means that Python loads the
    -- file without ever comparing it with the source.
    | B.take 4 (B.drop 4 (content file)) == "\1\0\0\0" =
        finding HIGH "bytecode" name "Python would run it even if it differs from the source"
    -- One finding per __pycache__: projects can have hundreds of these files.
    | otherwise = finding MEDIUM "bytecode" (cacheDirectory name)
        "Python may run it instead of the source: delete it"
  where
    name = filePath file
    cacheDirectory p = case break (== '/') (reverse p) of
        (_, directory) | "/__pycache__/" `isSuffixOf` ('/' : reverse directory) -> reverse directory
        _ -> p

-- | Scripts in the top directory import from it before the standard library.
checkShadowing :: File -> [Finding]
checkShadowing file =
    [ finding LOW "shadowing" (filePath file) "replaces a standard library module for scripts beside it"
    | Just name <- [moduleName (splitDirectories (filePath file))], isStandardModule name ]
  where
    moduleName [name, "__init__.py"] = Just (T.pack name)
    moduleName [name] = T.stripSuffix ".py" (T.pack name)
    moduleName _ = Nothing
