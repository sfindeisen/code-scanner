{-# LANGUAGE OverloadedStrings #-}
-- | The samples are inert: they are parsed, never run.
module PythonRulesTest (pythonChecks) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import Check
import File
import Language.Python.Rules
import Report

pythonChecks :: [Check]
pythonChecks = group "python" $ concat
    [ [equal (show code) (Just (HIGH, "hidden-code")) (worst "a.py" code) | code <- hiddenCode]
    , [equal (show code) (Just expected) (worst "a.py" code) | (code, expected) <- others]
    , [equal (show code) [] (findingsIn "a.py" code) | code <- harmless]
    , [ equal ("unparsable " ++ show code) (Just (MEDIUM, "not-scanned")) (worst "a.py" code)
      | code <- ["print 'Python 2'", "x = " <> T.replicate 50000 "a." <> "b", "x = \xfffd"] ]
    , [ equal ("malformed notebook " ++ show t) (Just (MEDIUM, "not-scanned")) (worst "a.ipynb" t)
      | t <- [ "", "{}", "[]", "null", "{\"cells\": [1]}", "{\"cells\": [{\"cell_type\": \"code\"}]}"
             , "{\"cells\": [{\"cell_type\": \"code\", \"source\": [1]}]}", "{\"cells\": []} x"
             , T.replicate 100000 "[" ] ]
    , [ equal "invalid UTF-8 is not parsed" ["not-scanned"]
          (map rule (checkPython (makeFile "a.py" "x = '\xff'" False)))
      , equal "Latin-1 is parsed if declared" []
          (checkPython (makeFile "a.py" "# coding: latin-1\nx = '\xff'" False))
      , equal "install scripts may not use the network" (Just (HIGH, "install-script"))
          (worst "setup.py" "import requests\nrequests.get(u)")
      , equal "install scripts should not start programs" (Just (MEDIUM, "install-script"))
          (worst "setup.py" "import os\nos.system('make')")
      , equal "a finding names the line despite form feeds" [(Just 3, "exec(x)")]
          [(line f, excerpt f) | f <- findingsIn "a.py" "\f\r\nx = 1\r\nexec(x)\r\n"]
      , equal "a script needs no suffix" (Just (MEDIUM, "dynamic-code"))
          (worst "bin/tool" "#!/usr/bin/env python3\nexec(x)")
      , equal "other scripts are not Python" [] (findingsIn "bin/tool" "#!/bin/sh\nexec(x)")
      , equal "notebook cells are analyzed" [("a.ipynb[2]", Just 4, "dynamic-code")]
          [(path f, line f, rule f) | f <- findingsIn "a.ipynb" notebook]
      , equal "many rebindings stay fast" (Just (HIGH, "hidden-code")) $ worst "a.py" $ T.unlines $
          ["import os", "a = os"] ++ concat (replicate 5000 ["a = a.path", "a = a.x"])
          ++ [T.pack ("b" ++ show n ++ " = b" ++ show (n + 1)) | n <- [0 .. 19999 :: Int]]
          ++ ["b20000 = chr(1)", "exec(b0)"] ] ]

checkPython :: File -> [Finding]
checkPython = fst . checkFile

worst :: FilePath -> Text -> Maybe (Severity, String)
worst name code = case [(severity f, rule f) | f <- findingsIn name code] of
    [] -> Nothing
    found -> Just (maximum found)

findingsIn :: FilePath -> Text -> [Finding]
findingsIn name code = checkPython (makeFile name (T.encodeUtf8 code) False)

notebook :: Text
notebook = "{\"cells\": [\
    \{\"cell_type\": \"markdown\", \"source\": [\"exec(x)\"]},\
    \{\"cell_type\": \"code\", \"source\": [\"if x:\\n\", \"  !ls\\n\", \"%time\\n\", \"\\u0065xec(x)\"]},\
    \{\"cell_type\": \"code\", \"source\": \"%%bash\\nls | wc\"}], \"nbformat\": 4}"

hiddenCode :: [Text]
hiddenCode =
    [ "import base64\nexec(base64.b64decode(x))"
    , "from base64 import b64decode as d\neval(d(x))"
    , "from zlib import *\nexec(decompress(x))"
    , "import base64\na = base64.b64decode(x)\nb = a\nc = b\nexec(c)"
    , "c = b\nb = a\na = bytes.fromhex(x)\nexec(c)"
    , "import zlib\ndef f():\n  return zlib.decompress(x)\nexec(f())"
    , "import marshal\nexec(marshal.loads(x))"
    , "exec(''.join(map(chr, x)))"
    , "e = exec\ne(bytes.fromhex(x))"
    , "f = e\ne = exec\nf(bytes.fromhex(x))"
    , "import builtins as b\nb.exec(bytes.fromhex(x))"
    , "getattr(__builtins__, 'exec')(bytes.fromhex(x))"
    , "g = getattr\ng(__builtins__, 'exec')(bytes.fromhex(x))"
    , "__import__('os').system(bytes.fromhex(x))"
    , "import importlib\nimportlib.import_module('subprocess').run(bytes.fromhex(x))"
    , "def unused():\n  exec = print\nexec(bytes.fromhex(x))"
    , "import os\nimport json as os\nos.system(bytes.fromhex(x))"
    , "import os, threading\nthreading.Thread(target=os.system, args=(bytes.fromhex(x),))"
    , "import requests\nexec(requests.get(u).text)"
    , "from urllib.request import urlopen\nwith urlopen(u) as r:\n  exec(r.read())"
    , "import socket\ns = socket.socket()\nexec(s.recv(9))"
    , "import subprocess, requests\nif (r := requests.get(u)):\n  subprocess.run(r.text)"
    , "f'{exec(bytes.fromhex(x))}'"
    , "match x:\n  case 1:\n    exec(bytes.fromhex(x))" ]

others :: [(Text, (Severity, String))]
others =
    [ ("exec(x)", (MEDIUM, "dynamic-code"))
    , ("list(map(eval, x))", (MEDIUM, "dynamic-code"))
    , ("\x1d41e\x1d431\x1d41e\x1d41c(x)", (MEDIUM, "obfuscation"))      -- exec in bold letters
    , ("import os\ngetattr(os, 'sys' + 'tem')(x)", (MEDIUM, "obfuscation"))
    , ("import os\nos.__dict__[x](y)", (MEDIUM, "obfuscation"))
    , ("x = '" <> T.replicate 250 "QUJD" <> "'", (MEDIUM, "encoded-data"))
    , ("x = '''" <> T.replicate 14 (T.replicate 19 "QUJD" <> "\n") <> "'''", (MEDIUM, "encoded-data"))
    , ("x = b'" <> T.replicate 500 "\\x80\\x01" <> "'", (MEDIUM, "encoded-data"))
    , ("x = '\\x2essh'", (MEDIUM, "credentials"))
    , ("x = 'curl x' ' | sh'", (HIGH, "download-to-shell"))
    , ("# coding: utf-7\nx = 1", (MEDIUM, "hidden-text"))
    , ("#!/usr/bin/python3\n# -*- coding: rot13 -*-", (MEDIUM, "hidden-text"))
    , ("#" <> T.replicate 100000 " " <> "\n# coding=utf_7", (MEDIUM, "hidden-text"))
    , ("import importlib\nimportlib.import_module(x)", (LOW, "import"))
    , ("import subprocess\nsubprocess.run(['ls'])", (MEDIUM, "import-time"))
    , ("import requests\nclass A:\n  x = requests.get(u)", (MEDIUM, "import-time"))
    , ("import os\nif x:\n  pass\nelse:\n  os.system(x)", (MEDIUM, "import-time"))
    , ("import os\nif __name__ != '__main__':\n  os.system(x)", (MEDIUM, "import-time"))
    , ("import os\ndef f(x=os.system(y)): pass", (MEDIUM, "import-time"))
    , ("import os\nif __name__ == '__main__':\n  os.system(x)", (LOW, "process"))
    , ("import os\ndef f():\n  os.system(x)", (LOW, "process"))
    , ("import requests\nf = lambda: requests.get(u)", (LOW, "network"))
    , ("import ctypes\nctypes.CDLL(x)", (LOW, "native"))
    , ("import pickle\npickle.load(x)", (LOW, "unpickle")) ]

harmless :: [Text]
harmless =
    [ "import base64\nx = base64.b64decode(y)"
    , "import re\nre.compile(x)"
    , "model.eval()"
    , "import pickle\npickle.dumps(x)"
    , "import os\nos.path.join(x)\ngetattr(os, 'getcwd')()"
    , "import types\nisinstance(x, types.FunctionType)"
    , "requests = []\nrequests.append(x)"
    , "from .subprocess import run\nrun(x)"
    , "x = '''" <> T.replicate 300 "word " <> "'''"
    , "x = '''" <> T.replicate 300 "word\n" <> "'''"
    , "x = '''" <> T.replicate 300 "w\xf6rter\n" <> "'''"
    , "# coding: iso-8859-2\nx = 1"
    , "# -*- coding: utf8 -*-\nx = 1"
    , "x = 1\n# coding: utf-7"
    , "\xe4 = \x3c3 = 1" ]
