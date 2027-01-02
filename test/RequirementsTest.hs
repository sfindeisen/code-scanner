{-# LANGUAGE OverloadedStrings #-}
module RequirementsTest (requirementsChecks) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import Check
import File
import Language.Python.Requirements

requirementsChecks :: [Check]
requirementsChecks = group "requirements"
    [ declares "requirements.txt" [("django", "==4.2"), ("psycopg", ">=3"), ("my-lib", "")]
        ["# a comment", "-r base.txt", "Django==4.2 ; python_version > '3'  # why", "psycopg[binary]>=3", "My_Lib"]
    , declares "pyproject.toml" [("django", ">=5"), ("requests", "")]
        ["[project]", "name = 'a'", "dependencies = [", "  \"django>=5\",", "  'requests',", "]", "[tool.x]", "other = 1"]
    , declares "pyproject.toml" [("django", ">=5")] ["[project]", "dependencies = [\"django>=5\"]"]
    , declares "pyproject.toml" [("django", "^4.2"), ("celery", "^5")]
        ["[tool.poetry.dependencies]", "python = '^3.12'", "Django = '^4.2'", "celery = { extras = ['redis'], version = '^5' }"]
    , declares "README.txt" [] ["this is no requirement"]
    , declares "docs/requirements.txt" [] ["sphinx"]
    , equal "a lock file is certain" (Just ("5.2.1", "uv.lock")) $ lockedVersion "django"
        [file "pyproject.toml" ["[project]", "dependencies = ['django>=5']"], file "uv.lock" ["[[package]]", "name = \"django\"", "version = \"5.2.1\""]]
    , equal "Pipfile.lock" (Just ("4.2.1", "Pipfile.lock")) $ lockedVersion "django"
        [file "Pipfile.lock" ["{\"default\": {\"django\": {\"version\": \"==4.2.1\"}}}"]]
    , equal "a pinned version is certain" (Just ("6.1", "requirements.txt")) $ lockedVersion "django" [file "requirements.txt" ["Django==6.1.*"]]
    , equal "a range is not" Nothing $ lockedVersion "django" [file "requirements.txt" ["Django>=4.2"]] ]
  where
    declares name expected ls = equal (name ++ " " ++ show (take 1 ls)) expected [(package r, versions r) | r <- requirements (file name ls)]

file :: FilePath -> [Text] -> File
file name ls = makeFile name (T.encodeUtf8 (T.unlines ls)) False
