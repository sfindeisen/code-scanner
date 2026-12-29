{-# LANGUAGE OverloadedStrings #-}
-- | Finds which expressions carry decoded or downloaded data.
--
-- Data is followed through assignments and function results, by name only.
module Language.Python.Origins (Origins, carriers, origins) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

import Language.Python.Names
import Language.Python.Syntax

-- | For Decode and Network, the names that carry such data.
newtype Origins = Origins (Map Effect (Set Text))

carriers :: Names -> [Stmt] -> Origins
carriers names tree = Origins (Map.fromList [(effect, reach (seeds effect)) | effect <- sources])
  where
    flows = [(targets, contents names value) | (targets, value) <- dataFlows tree]
    seeds effect = Set.unions [targets | (targets, (_, found)) <- flows, effect `Set.member` found]
    users = Map.fromListWith Set.union
        [(name, targets) | (targets, (used, _)) <- flows, name <- Set.toList used]
    reach start = go start (Set.toList start)
    go found [] = found
    go found (name : pending) =
        let new = Map.findWithDefault Set.empty name users `Set.difference` found
        in go (Set.union found new) (Set.toList new ++ pending)

sources :: [Effect]
sources = [Decode, Network]

-- | The origins of the data in an expression.
origins :: Names -> Origins -> Expr -> Set Effect
origins names (Origins carrying) e = Set.union direct indirect
  where
    (used, direct) = contents names e
    indirect = Map.keysSet (Map.filter (not . Set.disjoint used) carrying)

-- | The names that an expression uses, and the sources of data that it calls.
contents :: Names -> Expr -> (Set Text, Set Effect)
contents names e =
    ( Set.fromList [name | Expr _ (Name name) <- parts]
    , Set.filter (`elem` sources) (Set.unions (map (effects names) parts)) )
  where parts = everyExpression [e]

-- | Which names receive which values.
dataFlows :: [Stmt] -> [(Set Text, Expr)]
dataFlows tree = concatMap flowsOfStatement (closure nested [(Set.empty, s) | s <- tree])
  where
    -- Statements go with the names of the functions around them.
    nested (around, s) = map ((,) (inner around s)) (nestedStatements s)
    inner around s = case statement s of
        Function { functionName = name } -> Set.insert name around
        _ -> around

flowsOfStatement :: (Set Text, Stmt) -> [(Set Text, Expr)]
flowsOfStatement (around, s) = own ++ concatMap flowsOf (everyExpression (ownExpressions s))
  where
    own = case statement s of
        Assign targets value -> [(namesIn targets, value)]
        AugmentedAssign target _ value -> [(namesIn [target], value)]
        AnnotatedAssign target _ (Just value) -> [(namesIn [target], value)]
        For _ target value _ _ -> [(namesIn [target], value)]
        With _ items _ -> [(namesIn [target], value) | (value, Just target) <- items]
        Return (Just value) -> [(around, value)]
        _ -> []
    flowsOf e = [(namesIn [target], value) | Clause _ target value _ <- clausesOf e] ++ case shape e of
        Walrus name value -> [(Set.singleton name, value)]
        Yield (Just value) -> [(around, value)]
        _ -> []
    namesIn targets = Set.fromList [name | Expr _ (Name name) <- everyExpression targets]
