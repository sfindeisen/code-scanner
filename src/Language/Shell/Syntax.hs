{-# LANGUAGE DeriveDataTypeable #-}
-- | The syntax tree of a shell script: POSIX sh with the extensions of bash.
module Language.Shell.Syntax
    ( Assignment (..), Command (..), Part (..), Redirect (..), Statement (..), Word' (..)
      -- * Traversal
    , nestedStatements, ownWords, partsOf
    ) where

import Data.Data (Data)
import Data.Text (Text)

data Statement = Statement
    { statementLine :: !Int
    , isBackground :: !Bool
    , command :: Command
    , redirects :: [Redirect]
    } deriving (Data, Eq, Show)

data Command
    = Simple [Assignment] [Word']
    | Pipeline [Statement]
    | Chain Statement [(Text, Statement)]           -- ^ "&&" and "||"
    | Modified Text Statement                       -- ^ "!", "time" or "coproc"
    | Group [Statement]
    | Subshell [Statement]
    | If [([Statement], [Statement])] [Statement]
    | While [Statement] [Statement]                 -- ^ also "until"
    | For Text [Word'] [Statement]                  -- ^ also "select"
    | ForArithmetic Word' [Statement]
    | Case Word' [([Word'], [Statement])]
    | Function Text Statement
    | Test [Word']                                  -- ^ "[[ ... ]]"
    | Arithmetic Word'                              -- ^ "((...))"
    deriving (Data, Eq, Show)

-- | Name, subscript, whether the value is appended, and the value.
data Assignment = Assignment Text [Part] Bool Word'
    deriving (Data, Eq, Show)

-- | File descriptor, operator, target, and the text of a here-document.
data Redirect = Redirect Text Text Word' (Maybe Word')
    deriving (Data, Eq, Show)

newtype Word' = Word' [Part]
    deriving (Data, Eq, Show)

data Part
    = Plain Text
    | Quoted Text                       -- ^ by single quotes or a backslash
    | DoubleQuoted [Part]
    | Variable Text Text [Part]         -- ^ name, operator and argument
    | Output [Statement]                -- ^ "$(...)" or "`...`"
    | ProcessFile Char [Statement]      -- ^ "<(...)" or ">(...)"
    | Calculation [Part]
    | Elements [Word']                  -- ^ value of an array
    deriving (Data, Eq, Show)

-- | The statements directly within a statement, except those within its words.
nestedStatements :: Statement -> [Statement]
nestedStatements s = case command s of
    Simple _ _ -> []
    Pipeline ss -> ss
    Chain first others -> first : map snd others
    Modified _ inner -> [inner]
    Group ss -> ss
    Subshell ss -> ss
    If branches otherwise' -> concat [test ++ body | (test, body) <- branches] ++ otherwise'
    While test body -> test ++ body
    For _ _ body -> body
    ForArithmetic _ body -> body
    Case _ branches -> concatMap snd branches
    Function _ body -> [body]
    Test _ -> []
    Arithmetic _ -> []

-- | The words of a statement, without those of the statements in it.
ownWords :: Statement -> [Word']
ownWords s = inCommand ++ concat [target : maybe [] pure document | Redirect _ _ target document <- redirects s]
  where
    inCommand = case command s of
        Simple assignments ws -> concat [[Word' subscript, value] | Assignment _ subscript _ value <- assignments] ++ ws
        For _ ws _ -> ws
        ForArithmetic w _ -> [w]
        Case w branches -> w : concatMap fst branches
        Test ws -> ws
        Arithmetic w -> [w]
        _ -> []

-- | The parts directly within a part, except those within statements.
partsOf :: Part -> [Part]
partsOf part = case part of
    DoubleQuoted ps -> ps
    Variable _ _ ps -> ps
    Calculation ps -> ps
    Elements ws -> concat [ps | Word' ps <- ws]
    _ -> []
