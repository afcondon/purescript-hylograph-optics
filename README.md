# purescript-hylograph-optics

Optics (lenses, prisms, traversals) for Hylograph data structures.

## Overview

Provides optics for navigating and transforming rose trees (`Data.Tree` from `tree-rose`) and `hylograph-graph` graphs. Built on `profunctor-lenses`. These are optics over the *data* a visualization is made from; there are none over HATS trees.

## Installation

```bash
spago install hylograph-optics
```

## Modules

- `Hylograph.Optics` - Re-exports common optics
- `Hylograph.Optics.Tree` - Optics for rose trees
- `Hylograph.Optics.Graph` - Optics for graph structures

## Example

```purescript
import Data.Lens (filtered, lengthOf, over, toListOf, view)
import Data.List (List, null)
import Data.Tree (Tree)
import Hylograph.Optics.Tree (_allNodes, _allValues, _children, _leaves, _root)

-- Focus on the root value
rootLabel :: Tree String -> String
rootLabel = view _root

-- Modify every leaf
shout :: Tree String -> Tree String
shout = over _leaves (_ <> "!")

-- Collect the leaves
leaves :: Tree String -> List String
leaves = toListOf _leaves

-- Update every value (a lawful traversal)
shoutAll :: Tree String -> Tree String
shoutAll = over _allValues (_ <> "!")

-- Query every subtree (a fold: subtrees overlap, so nothing updates through it)
branchCount :: forall a. Tree a -> Int
branchCount = lengthOf (_allNodes <<< filtered (not <<< null <<< view _children))
```

Every tree optic obeys its laws, and `spago test` checks them. Where
something cannot be a lawful traversal it is offered as what it is:
`_allNodes` focuses overlapping subtrees, so it is a `Fold`. See
[CHANGELOG.md](CHANGELOG.md) for what changed in 0.3.0 and how to migrate.

## Part of Hylograph

- **hylograph-optics** - Optics utilities (this package)
- **hylograph-graph** - Graph data structures
- **hylograph-layout** - Layout algorithms

## License

MIT
