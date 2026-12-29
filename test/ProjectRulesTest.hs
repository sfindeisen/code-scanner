{-# LANGUAGE OverloadedStrings #-}
module ProjectRulesTest (projectChecks) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B

import Check
import File
import ProjectRules
import Report

projectChecks :: [Check]
projectChecks = group "project" $
    [ equal (show name ++ " with " ++ show bytes) expected (worst name bytes)
    | (name, bytes, expected) <- files ]
    ++
    [ equal "a finding names the line" [(Just 3, "  -i https://x.example")]
        [ (line f, excerpt f)
        | f <- checkProject (makeFile "requirements.txt" "a\n\n  -i https://x.example\n" False) ]
    , equal "bytecode is reported per cache directory" ["a/__pycache__/", "a/__pycache__/", "z.pyc"]
        [ path f | name <- ["a/__pycache__/x.pyc", "a/__pycache__/y.pyc", "z.pyc"]
                 , f <- checkProject (makeFile name (B.replicate 16 0) False) ]
    , equal "truncated text is reported" ["not-scanned"] (map rule (checkProject (makeFile "a.csv" "1" True))) ]

worst :: FilePath -> ByteString -> Maybe (Severity, String)
worst name bytes = case [(severity f, rule f) | f <- checkProject (makeFile name bytes False)] of
    [] -> Nothing
    found -> Just (maximum found)

files :: [(FilePath, ByteString, Maybe (Severity, String))]
files =
    -- Files that run by themselves
    [ ("a.pth", "import os; os.system('x')\n", Just (HIGH, "python-startup"))
    , ("a.pth", "# x\fimport\tos\n", Just (HIGH, "python-startup"))
    , ("a.pth", "../src\nimportant\n", Nothing)
    , ("lib/sitecustomize.py", "", Just (HIGH, "python-startup"))
    , ("lib/mysitecustomize.py", "", Nothing)
    , ("setup.py", "", Just (LOW, "install-script"))
    , ("presetup.py", "", Nothing)
    , ("tests/conftest.py", "", Just (LOW, "pytest"))
    , ("venv/pyvenv.cfg", "", Just (MEDIUM, "bundled-venv"))
    , (".git/hooks/pre-commit", "#!/bin/sh\n", Just (HIGH, "git-command"))
    , (".git/modules/a/b/hooks/pre-commit", "#!/bin/sh\n", Just (HIGH, "git-command"))
    , (".git/hooks/pre-commit.sample", "#!/bin/sh\n", Nothing)
    , (".githooks/pre-commit", "#!/bin/sh\n", Nothing)
    , (".git/config", "[core]\n\tfsmonitor = ./x\n", Just (HIGH, "git-command"))
    , (".git/config", "[core] SSHCommand=./x\n", Just (HIGH, "git-command"))
    , (".git/modules/a/b/config", "[include]\n\tpath = x\n", Just (HIGH, "git-command"))
    , (".git/config", "[remote \"origin\"]\n\turl = https://x.example/pager\n", Nothing)
    , ("data/HEAD", "ref: refs/heads/master\n", Just (MEDIUM, "git-command"))
    , (".git/HEAD", "ref: refs/heads/master\n", Nothing)
    , (".vscode/tasks.json", "{\"runOn\":\n\"folderOpen\"}", Just (HIGH, "editor"))
    , (".vscode/tasks.json", "{}", Just (MEDIUM, "editor"))
    , (".vscode/settings.json", "{\"python.defaultInterpreterPath\": \"./x\"}", Just (MEDIUM, "editor"))
    , (".vscode/settings.json", "{\"editor.tabSize\": 4}", Nothing)
    , (".dir-locals.el", "((nil . ((eval . (x)))))", Just (MEDIUM, "editor"))
    , (".dir-locals.el", "((nil . ((fill-column . 80))))", Nothing)
    , (".devcontainer/devcontainer.json", "{\"initializeCommand\": \"x\"}", Just (MEDIUM, "editor"))
    , (".devcontainer/devcontainer.json", "{\"postCreateCommand\": \"x\"}", Nothing)
    , (".envrc", "", Just (MEDIUM, "shell"))
    , (".claude/settings.json", "{\"hooks\": {}}", Just (MEDIUM, "ai-agent"))
    , (".claude/settings.json", "{\"model\": \"x\"}", Nothing)
    , (".mcp.json", "{}", Just (MEDIUM, "ai-agent"))
    , ("AGENTS.md", "", Just (LOW, "ai-agent"))
    -- Dependencies
    , ("requirements-dev.txt", "--extra-index-url https://x.example\n", Just (MEDIUM, "dependency"))
    , ("requirements/dev.txt", "x @ https://x.example/x\n", Just (MEDIUM, "dependency"))
    , ("notes/dev.txt", "x @ https://x.example/x\n", Nothing)
    , ("requirements.txt", "x @ git+https://x.example/x\n", Just (MEDIUM, "dependency"))
    , ("requirements.txt", "https://x.example/x.tar.gz\n", Just (MEDIUM, "dependency"))
    , ("requirements.txt", "flask==3.0  # https://x.example\n", Nothing)
    , ("pyproject.toml", "[[tool.uv.index]]\nurl = 'x'\n", Just (MEDIUM, "dependency"))
    , ("pyproject.toml", "[build-system]\n'backend-path' = ['.']\n", Just (MEDIUM, "install-script"))
    , ("pyproject.toml", "[build-system]\n\"backend\\u002dpath\" = ['.']\n", Just (MEDIUM, "obfuscation"))
    , ("pyproject.toml", "[build-system]\nrequires = [\"a\\\\b\"]\n", Nothing)
    -- Files that are not what they seem
    , ("x.pyc", "\0\0\r\n\1\0\0\0", Just (HIGH, "bytecode"))
    , ("x.pyc", "\0\0\r\n\0\0\0\0", Just (MEDIUM, "bytecode"))
    , ("x.so.1.2", "\x7f\&ELF\0", Just (MEDIUM, "binary-code"))
    , ("tool", "\x7f\&ELF\0", Just (MEDIUM, "binary-code"))
    , ("data.json", "\x7f\&ELF\0", Just (HIGH, "disguised"))
    , ("fa.woff2", "require('child_process')", Just (HIGH, "disguised"))
    , ("fa.woff2", "wOF2\0", Nothing)
    , ("a.png", "\x89PNG\r\n\0", Nothing)
    , ("a.png", "version https://git-lfs.github.com/spec/v1\n", Nothing)
    , ("a.png", "", Nothing)
    , ("x.py", "import os\0", Just (HIGH, "disguised"))
    , ("x.whl", "PK\3\4\0", Just (MEDIUM, "archive"))
    , ("model.pth", "PK\3\4\0", Just (MEDIUM, "pickle"))
    , ("x.dat", "\0", Just (LOW, "opaque"))
    , (".git/objects/aa/bb", "x\1\0", Nothing)
    -- Shadowing
    , ("json.py", "", Just (LOW, "shadowing"))
    , ("json/__init__.py", "", Just (LOW, "shadowing"))
    , ("pkg/json.py", "", Nothing) ]
