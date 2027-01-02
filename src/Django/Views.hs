{-# LANGUAGE OverloadedStrings #-}
-- | Finds the code of a view.
module Django.Views (Alternative (..), Code (..), View (..), computed, describe, viewOf) where

import Data.Text (Text)

import Django.Site
import Language.Python.Project
import Language.Python.Syntax
import Shown

-- | A view, and everything that may run in its place.
data View = View { viewName :: Shown, alternatives :: [Alternative] }

data Alternative = Alternative
    { wrappers :: [(PythonModule, Expr)]    -- ^ decorators applied on the way, the outermost first
    , options :: [Argument]                 -- ^ of as_view()
    , code :: Code }

data Code
    = InProject PythonModule Stmt           -- ^ a class or function
    | FromLibrary Text
    | NotFollowed

-- | A view of which we only have a description.
computed :: Shown -> View
computed name = View ("(" <> name <> ")") [Alternative [] [] NotFollowed]

-- | Read the second argument of path().
viewOf :: Site -> PythonModule -> Expr -> View
viewOf site start whole = View (name start whole) (take maxAlternatives (follow (8 :: Int) [] start whole))
  where
    name m e = case shape e of
        Call (Expr _ (Attribute c "as_view")) _ -> describe site m c
        Call _ (Positional inner : others) | all isNamed others -> name m inner
        Str dotted -> names (locate (project site) m dotted)
        _ -> describe site m e
    names = commas . map (named . qualifiedName (project site))
    isNamed argument = case argument of { Named _ _ -> True; _ -> False }

    follow steps around m e = case shape e of
        Call (Expr _ (Attribute c "as_view")) arguments -> [a { options = arguments } | a <- follow steps around m c]
        Call f (Positional inner : others) | all isNamed others ->
            follow steps (around ++ [(m, if null others then f else e { shape = Call f others })]) m inner
        Str dotted -> concatMap (ofTarget steps around) (locate (project site) m dotted)
        Name _ -> concatMap (ofTarget steps around) (targets (project site) m e)
        Attribute _ _ -> concatMap (ofTarget steps around) (targets (project site) m e)
        _ -> [Alternative around [] NotFollowed]
    ofTarget steps around t = case t of
        Outside n -> [Alternative around [] (FromLibrary n)]
        _ | found@(_ : _) <- bindingsOf (project site) t -> concatMap (ofBinding steps around) found
        _ -> [Alternative around [] NotFollowed]
    ofBinding steps around (m, b) = case b of
        Definition s -> [Alternative around [] (InProject m s)]
        Value v | steps > 0 -> follow (steps - 1) around m v
        _ -> [Alternative around [] NotFollowed]
    maxAlternatives = 20

-- | A short text for an expression: what it may refer to or call.
describe :: Site -> PythonModule -> Expr -> Shown
describe site m e = case targets (project site) m e of
    found | Unknown `notElem` found -> commas (map (named . qualifiedName (project site)) found)
    _ -> case shape e of
        Name n -> named n
        Attribute v n -> describe site m v <> "." <> named n
        Call f _ -> describe site m f <> "(...)"
        Lambda _ _ -> "lambda"
        _ -> "..."
