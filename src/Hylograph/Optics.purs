-- | Hylograph Optics
-- |
-- | A comprehensive optics library for Hylograph data structures.
-- |
-- | This module provides lenses, prisms, traversals, and affine traversals
-- | for working with Trees, Graphs, and other visualization data structures.
-- |
-- | ## Quick Reference
-- |
-- | **Trees** (`Data.Tree` from `tree-rose`; every optic is lawful):
-- | - `_root` - Lens onto the root value
-- | - `_children` - Lens onto the list of child trees
-- | - `_allNodes` - Fold over every subtree (for querying; not a traversal)
-- | - `_allValues` - Traverse every value, pre-order
-- | - `_allValuesWithDepth` - The same, indexed by depth
-- | - `_leaves`, `_branches` - Traverse leaf / branch values
-- | - `_atDepth n` - Traverse the values at depth n
-- | - `_childAt i` - Affine traversal onto the i-th child, if any
-- | - `nodeAtPath (i : j : Nil)` - The subtree at a path (an accessor)
-- |
-- | **Graphs:**
-- | - `_node id` - Focus on specific node
-- | - `_edge from to` - Focus on specific edge
-- | - `_edgeWeight from to` - Focus on edge weight
-- | - `_neighbors id` - Traverse neighbors
-- | - `_nodesWhere pred` - Traverse matching nodes
-- |
-- | ## Example Usage
-- |
-- | ```purescript
-- | import Hylograph.Optics
-- | import Data.Lens (view, set, over, preview, toListOf)
-- |
-- | -- Trees
-- | view _root myTree                    -- Get root value
-- | set _root 100 myTree                 -- Set root to 100
-- | over _leaves (_ * 2) myTree          -- Double all leaves
-- | over _allValues (_ + 1) myTree       -- Increment every value
-- | toListOf (_atDepth 2) myTree         -- Get all grandchildren
-- | lengthOf _allNodes myTree            -- Count the nodes
-- |
-- | -- Graphs
-- | preview (_node (NodeId "A")) graph   -- Get node if exists
-- | set (_edgeWeight a b) 2.5 graph      -- Update edge weight
-- | toListOf (_neighbors a) graph        -- Get all neighbors of A
-- | ```
module Hylograph.Optics
  ( module Hylograph.Optics.Tree
  , module Hylograph.Optics.Graph
  ) where

import Hylograph.Optics.Tree
import Hylograph.Optics.Graph
