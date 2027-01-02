{-# LANGUAGE OverloadedStrings #-}
module ReadmeTest (readmeChecks) where

import qualified Data.Text as T

import Check
import Readme

readmeChecks :: [Check]
readmeChecks = group "readme"
    [ says "Markdown" (Just "My Shop", Just "A shop for old_books, by me.")
        [ "<img src=\"a.png\">", "", "# My Shop #", "[![Build](https://a/b.svg)](https://a)", "", "<!-- a > b -->"
        , "- a list", "", "A **shop** for [old_books](https://b),", "by _me_.", "", "More text that comes later here." ]
    , says "reStructuredText" (Just "My Shop", Just "A shop for old books.")
        ["=======", "My Shop", "=======", "", ".. image:: a.png", "", "A shop for old books."]
    , says "a heading of a section is no title" (Nothing, Just "A shop for old books.") ["## Introduction", "A shop for old books."]
    , says "instructions are no introduction" (Just "My Shop", Nothing)
        ["# My Shop", "## Installation", "First of all, run this program here."]
    , says "only the beginning of a large file" (Nothing, Nothing) [T.replicate 3000000 "["]
    , says "nothing" (Nothing, Nothing) []
    , says "unclosed brackets and tags" (Just "a b", Nothing) ["# a [b", "", "<p", "[[[((("] ]
  where says what expected ls = equal what expected (introduction (T.unlines ls))
