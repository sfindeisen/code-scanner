{-# LANGUAGE OverloadedStrings #-}
-- | Tests of following names from module to module.
module PythonProjectTest (pythonProjectChecks, projectOf) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T

import Check
import Language.Python.Parser
import Language.Python.Project
import Language.Python.Syntax

pythonProjectChecks :: [Check]
pythonProjectChecks = group "python project"
    [ refers "an absolute import" (Just (Object "shop/models.py" "Order"))
        [("shop/__init__.py", ""), ("shop/models.py", "class Order: pass"), ("main.py", "from shop.models import Order as x")]
    , refers "a relative import of a module" (Just (ModuleAt "shop/a/views.py"))
        [("shop/a/views.py", ""), ("shop/b/main.py", "from ..a import views as x")]
    , refers "attributes of a module" (Just (Object "shop/models.py" "Order"))
        [("shop/__init__.py", ""), ("shop/models.py", "class Order: pass"), ("main.py", "import shop.models\nx = shop.models.Order")]
    , refers "a name that a package passes on" (Just (Object "shop/models/order.py" "Order"))
        [ ("shop/__init__.py", ""), ("shop/models/__init__.py", "from .order import *"), ("shop/models/order.py", "class Order: pass")
        , ("main.py", "from shop.models import Order as x") ]
    , refers "a function that hides the module of the same name" (Just (Object "shop/css/css.py" "css"))
        [ ("shop/__init__.py", ""), ("shop/css/__init__.py", "from .css import css"), ("shop/css/css.py", "def css(): pass")
        , ("main.py", "from shop.css import css as x") ]
    , refers "a library" (Just (Outside "django.db.models.Model")) [("main.py", "from django.db import models\nx = models.Model")]
    , refers "a library rather than a module that Python would not find" (Just (Outside "stripe.Charge"))
        [("shop/__init__.py", ""), ("shop/stripe.py", ""), ("shop/main.py", "from stripe import Charge as x")]
    , refers "an import rather than its default" (Just (Outside "fast.parse"))
        [("main.py", "try:\n    from fast import parse as x\nexcept ImportError:\n    x = None")]
    , refers "a package in a directory below the root" (Just (ModuleAt "src/shop/views.py"))
        [("src/manage.py", ""), ("src/shop/__init__.py", ""), ("src/shop/views.py", ""), ("src/shop/main.py", "import shop.views as x")]
    , refers "nothing in a circle of imports" Nothing
        [("a.py", "from .main import x"), ("main.py", "from .a import x")]
    , refers "nothing in a circle of star imports" (Just (Outside "y"))
        [ ("p/__init__.py", "from .a import *\nfrom .b import *"), ("p/a.py", "from . import *\nfrom .b import *\nfrom .missing import *")
        , ("p/b.py", "from .a import *\nfrom . import *"), ("main.py", "from p import *\nx = y") ]
    , equal "a list from parts" ["a", "b", "c", "d", "e"] $ strings
        [("base.py", "xs = ['a'] + ['b']\n"), ("main.py", "from .base import xs as first\nxs = [*first, 'c']\nxs += ('d',)\nif z:\n    xs.append('e')")]
    , equal "a list that contains itself" ["a", "b"] $ strings [("main.py", "xs = ['a']\nxs = xs + ['b']")]
    , equal "ancestors, also in a circle" ["lib.Base", "lib.Base"] $ outsideAncestors
        [("main.py", "from lib import Base\nclass A(B, Base): pass\nclass B(A): pass")]
    , equal "what belongs to the tests" [True, True, True, True, False, False] $ map isTest
        ["a/tests/b.py", "a/tests.py", "test_a.py", "a/b_test.py", "a/latest.py", "contest/views.py"] ]
  where
    refers what expected sources = equal what expected (inMain sources (\p m -> target p m (Expr 0 (Name "x"))))
    strings sources = inMain sources (\p m -> [s | (_, Expr _ (Str s)) <- elements p m (Expr 0 (Name "xs"))])
    outsideAncestors sources = inMain sources $ \p m ->
        concat [[n | Left n <- ancestors p m s] | s@(Stmt _ Class { className = "A" }) <- topLevel m]

-- | Apply a function to a project and its module main.py.
inMain :: [(FilePath, Text)] -> (Project -> PythonModule -> a) -> a
inMain sources f = maybe (error "no main.py") (f p) (find (("main.py" `T.isSuffixOf`) . T.pack . modulePath) (projectModules p))
  where p = projectOf sources

-- | A project from the paths and the contents of its files.
projectOf :: [(FilePath, Text)] -> Project
projectOf sources = makeProject
    [(path, either (error . ((path ++ ": ") ++) . errorMessage) id (parseModule (source <> "\n"))) | (path, source) <- sources]
