-- | The hierarchies a chimera is grown from.
-- |
-- | A `Datum` is the data as written (`Chimera.Data.*` are generated from
-- | files); a `Node` is the same tree with what every form needs to know
-- | about a node, whatever the form: its key (the path of names from the
-- | root), depth, height, value, and the branch of the root it belongs to,
-- | which is what colours it.
module Chimera.Hierarchy
  ( Datum(..)
  , branch
  , leaf
  , Node(..)
  , annotate
  , prune
  , everyNode
  , size
  , depthOf
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, sum)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)

newtype Datum = Datum
  { name :: String
  , value :: Number
  , children :: Array Datum
  }

branch :: String -> Array Datum -> Datum
branch name children = Datum { name, value: 0.0, children }

leaf :: String -> Number -> Datum
leaf name value = Datum { name, value, children: [] }

newtype Node = Node
  { key :: String
  , name :: String
  , depth :: Int
  , height :: Int
  , value :: Number
  , branch :: Int
  , branches :: Int
  -- | The middle of the node's leaves, as a share of all the leaves in
  -- | order: where it sits along the hierarchy, from 0 to 1.
  , position :: Number
  , children :: Array Node
  }

-- | Annotate a hierarchy. A leaf's value is its own (at least a hair above
-- | nothing, so that every leaf has some room); a branch's is the sum of
-- | its leaves'.
annotate :: Datum -> Node
annotate root@(Datum top) = (go "" 0 0 0 root).node
  where
  branches = max 1 (Array.length top.children)
  total = toNumber (max 1 (leaves root))

  leaves (Datum datum)
    | Array.null datum.children = 1
    | otherwise = sum (leaves <$> datum.children)

  -- `before` is how many leaves come before this node, in order.
  go parentKey depth branchIndex before (Datum datum) =
    let
      key = if parentKey == "" then datum.name else parentKey <> "/" <> datum.name
      step acc child =
        let
          index = Array.length acc.done
          made = go key (depth + 1) (if depth == 0 then index else branchIndex) acc.before child
        in
          { done: Array.snoc acc.done made.node, before: acc.before + made.count }
      laid = Array.foldl step { done: [], before } datum.children
      children = laid.done
      isLeaf = Array.null children
      count = if isLeaf then 1 else laid.before - before
    in
      { count
      , node: Node
          { key
          , name: datum.name
          , depth
          , height: if isLeaf then 0 else 1 + fromMaybe 0 (maximum (children <#> \(Node child) -> child.height))
          , value: if isLeaf then max 1.0e-3 datum.value else sum (children <#> \(Node child) -> child.value)
          , branch: branchIndex
          , branches
          , position: (toNumber before + toNumber count / 2.0) / total
          , children
          }
      }

-- | The hierarchy cut off below a depth: a branch at the cut becomes a leaf
-- | holding the value of everything beneath it.
prune :: Int -> Datum -> Datum
prune deepest = go 0
  where
  go depth datum@(Datum inner)
    | Array.null inner.children = datum
    | depth >= deepest = Datum inner { value = total datum, children = [] }
    | otherwise = Datum inner { children = go (depth + 1) <$> inner.children }

  total (Datum inner)
    | Array.null inner.children = inner.value
    | otherwise = sum (total <$> inner.children)

everyNode :: Node -> Array Node
everyNode node@(Node inner) = [ node ] <> Array.concatMap everyNode inner.children

size :: Node -> Int
size = Array.length <<< everyNode

-- | How many levels below the root.
depthOf :: Node -> Int
depthOf (Node inner) = inner.height
