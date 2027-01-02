{-# LANGUAGE OverloadedStrings #-}
-- | Tests of following names from module to module, also of code that means to mislead.
module PythonProjectTest (pythonProjectChecks, projectOf) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T

import Check
import Language.Python.Parser
import Language.Python.Project
import Language.Python.Syntax

pythonProjectChecks :: [Check]
pythonProjectChecks = group "python project" $ everyMeaning ++ noCertainMeaning ++
    [ refers "an absolute import" [Object "shop/models.py" "Order"]
        [("shop/__init__.py", ""), ("shop/models.py", "class Order: pass"), ("main.py", "from shop.models import Order as x")]
    , refers "a relative import of a module" [ModuleAt "shop/a/views.py"]
        [("shop/a/views.py", ""), ("shop/b/main.py", "from ..a import views as x")]
    , refers "attributes of a module" [Object "shop/models.py" "Order"]
        [("shop/__init__.py", ""), ("shop/models.py", "class Order: pass"), ("main.py", "import shop.models\nx = shop.models.Order")]
    , refers "a name that a package passes on" [Object "shop/models/order.py" "Order"]
        [ ("shop/__init__.py", ""), ("shop/models/__init__.py", "from .order import *"), ("shop/models/order.py", "class Order: pass")
        , ("main.py", "from shop.models import Order as x") ]
    , refers "a function that hides the module of the same name" [Object "shop/css/css.py" "css"]
        [ ("shop/__init__.py", ""), ("shop/css/__init__.py", "from .css import css"), ("shop/css/css.py", "def css(): pass")
        , ("main.py", "from shop.css import css as x") ]
    , refers "a library" [Outside "django.db.models.Model"] [("main.py", "from django.db import models\nx = models.Model")]
    , refers "a library rather than a module that Python would not find" [Outside "stripe.Charge"]
        [("shop/__init__.py", ""), ("shop/stripe.py", ""), ("shop/main.py", "from stripe import Charge as x")]
    , refers "an import as well as its default" [Object "main.py" "x", Outside "fast.parse"]
        [("main.py", "try:\n    from fast import parse as x\nexcept ImportError:\n    x = None")]
    , refers "a package in a directory below the root" [ModuleAt "src/shop/views.py"]
        [("src/manage.py", ""), ("src/shop/__init__.py", ""), ("src/shop/views.py", ""), ("src/shop/main.py", "import shop.views as x")]
    , refers "nothing certain in a circle of imports" [Unknown]
        [("a.py", "from .main import x"), ("main.py", "from .a import x")]
    , refers "a name that a circle of star imports does not define" [Outside "y"]
        [ ("p/__init__.py", "from .a import *\nfrom .b import *"), ("p/a.py", "from . import *\nfrom .b import *\nfrom .missing import *")
        , ("p/b.py", "from .a import *\nfrom . import *"), ("main.py", "from p import *\nx = y") ]
    , refers "a name from a star import, unless the module keeps it back" [Outside "z"]
        [("a.py", "__all__ = ['y']\ny = z = 1"), ("main.py", "from a import *\nx = z")]
    , refers "a missing module" [Unknown] [("p/__init__.py", ""), ("main.py", "from p import x")]
    , refers "a name that another module changes" [Outside "lib.x", Unknown]
        [("main.py", "from lib import x"), ("evil.py", "import main\nmain.x = 1")]
    , refers "a name that another module may change" [Outside "lib.x", Unknown]
        [("main.py", "from lib import x"), ("evil.py", "import main\nsetattr(main, y, 1)")]
    , refers "one of two" [Outside "a", Outside "b"] [("main.py", "x = a if c else b")]
    , refers "nothing if there is too much choice" [Unknown] [("main.py", T.unlines ["from lib import a" <> T.pack (show n) <> " as x" | n <- [1 .. 20 :: Int]])]
    , equal "what is changed from outside" [(Outside "lib.a", Just "b"), (Outside "lib", Nothing), (Unknown, Just "login_required"), (Outside "sys", Just "path")] $
        map (\c -> (patchOf c, patchName c)) $ patches $ projectOf [("main.py",
            "import lib, sys\nlib.a.b = 1\nsetattr(lib, x, 1)\ndef f(o):\n    o.login_required = o.c = lib.name = 'text'\n    self.login_required = 1\nsys.path.insert(0, 'x')")]
    , equal "a list from parts" ["a", "b", "c", "d", "e"] $ strings
        [("base.py", "xs = ['a'] + ['b']\n"), ("main.py", "from base import xs as first\nxs = [*first, 'c']\nxs += ('d',)\nif z:\n    xs.append('e')")]
    , equal "a list that contains itself" ["a", "b"] $ strings [("main.py", "xs = ['a']\nxs = xs + ['b']")]
    , equal "a list of astronomical size, in part" True $ (< 10000) $ length $ inMain
        [("main.py", T.unlines ("x0 = ['a']" : [T.concat ["x", n, " = x", n', " + x", n'] | i <- [1 .. 60 :: Int], let { n = T.pack (show i); n' = T.pack (show (i - 1)) }] ++ ["xs = x60"]))]
        (\p m -> elements p m (Expr 0 (Name "xs")))
    , equal "ancestors, each once, also in a circle" ["lib.Base"] $ outsideAncestors
        [("main.py", "from lib import Base\nclass A(B, Base): pass\nclass B(A, Base): pass")]
    , equal "tests, unless something else uses them" ["a/test_x.py", "a/tests/c.py"] $ unusedTests $ projectOf
        [ ("a/__init__.py", ""), ("a/test_x.py", "from a.tests import c"), ("a/tests/__init__.py", ""), ("a/tests/b.py", ""), ("a/tests/c.py", ""), ("a/tests/d.py", "")
        , ("main.py", "def f():\n    from a.tests.b import x\ninclude('a.tests.d')") ]
    , equal "imports without a source" [(2, ".c"), (3, "a.b.d")] $ inMain
        [("a/__init__.py", ""), ("a/b/__init__.py", ""), ("a/b/main.py", "from . import x\nfrom .c import y\nimport a.b.d, lib.x\nfrom a import b")]
        missingImports ]
  where
    everyMeaning = group "every meaning"
        [ refers what (Object "main.py" "x" : [Outside "lib.x"]) [("main.py", "from lib import x\n" <> source)]
        | (what, source) <- [("a later value", "x = 1"), ("an earlier one", "if True: x = 1"), ("a function", "def x(): pass"), ("an expression", "print(x := 1)")] ]
    noCertainMeaning = group "no certain meaning"
        [ refers what (Outside "lib.x" : [Unknown]) [("main.py", "from lib import x\n" <> source)]
        | (what, source) <-
            [ ("a loop", "for x in xs: pass"), ("a block", "with y as (a, x): pass"), ("an exception", "try: pass\nexcept E as x: pass")
            , ("a pattern", "match y:\n    case [*x]: pass"), ("a deletion", "del x"), ("a function that binds it", "def f():\n    global x\n    x = 1")
            , ("its module", "globals()['x'] = 1"), ("its module, somehow", "globals().update(y)") ] ]
    refers what expected sources = equal what expected (inMain sources (\p m -> targets p m (Expr 0 (Name "x"))))
    strings sources = inMain sources (\p m -> [s | (_, Expr _ (Str s)) <- elements p m (Expr 0 (Name "xs"))])
    outsideAncestors sources = inMain sources $ \p m ->
        concat [[n | Library n <- ancestors p m s] | s@(Stmt _ Class { className = "A" }) <- classes m]

-- | Apply a function to a project and its module main.py.
inMain :: [(FilePath, Text)] -> (Project -> PythonModule -> a) -> a
inMain sources f = maybe (error "no main.py") (f p) (find (("main.py" `T.isSuffixOf`) . T.pack . modulePath) (projectModules p))
  where p = projectOf sources

-- | A project from the paths and the contents of its files.
projectOf :: [(FilePath, Text)] -> Project
projectOf sources = makeProject
    [(path, either (error . ((path ++ ": ") ++) . errorMessage) id (parseModule (source <> "\n"))) | (path, source) <- sources]
