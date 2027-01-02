{-# LANGUAGE OverloadedStrings #-}
module ShownTest (shownChecks) where

import Data.Char (isSpace)
import qualified Data.Text as T

import Check
import Shown

shownChecks :: [Check]
shownChecks = group "shown"
    [ equal "a name cannot look like two columns" "a\\x20\\x20[login_required]" (toString (named "a  [login_required]"))
    , equal "a name has no characters that look like others" "\\u0430dmin\\x1b\\n" (toString (named "\x430\&dmin\x1b\n"))
    , equal "prose is a quotation that cannot end early" "\"'), he 'said' f\xfcr\"" (toString (quoted "\"), he \"said\" f\xfcr"))
    , equal "prose cannot hide behind blanks" "\"a b\\u2800\\u202e\\x1b\"" (toString (quoted "a \xa0\n\t  b\x2800\x202e\x1b"))
    , equal "both are short" [203, 405] [length (toString (named long)), length (toString (quoted long))]
    , equal "a table" ["label       a   1", "label       bb  2", "label       c"] (map toString (table "label" [["a", "1"], ["bb", number 2], ["c", ""]]))
    , equal "a line" "label       a  b" (toString (labeled "label" ["a", "", "b"]))
    , equal "no line of a table has an end in white space" False (any (isSpace . last . toString) (table "x" [["a", ""], ["bb", "c"]])) ]
  where long = T.replicate 1000000 "x"
