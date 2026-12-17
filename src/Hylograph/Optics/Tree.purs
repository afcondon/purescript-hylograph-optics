-- | Tree Optics
-- |
-- | Lenses, traversals and folds for rose trees: `Data.Tree` from
-- | `tree-rose`, which is `Cofree List`.
-- |
-- | Every optic here obeys its laws, and the test suite checks them. Where
-- | something cannot be a lawful traversal it is offered as what it is:
-- | `_allNodes` focuses every subtree, and subtrees overlap, so it is a
-- | `Fold` (for querying), not a traversal. To update every value use
-- | `_allValues`; to know each value's depth use `_allValuesWithDepth`.
module Hylograph.Optics.Tree
  ( -- * Lenses
    _root
  , _children
  , _forest
    -- * Folds
  , _allNodes
    -- * Traversals
  , _allValues
  , _allValuesWithDepth
  , _leaves
  , _branches
  , _atDepth
  , _matching
    -- * Indexed access
  , _childAt
  , nodeAtPath
  ) where

import Prelude

import Control.Comonad.Cofree (head, mkCofree, tail)
import Data.Foldable (foldMap)
import Data.Lens (Fold', Lens', Traversal', filtered, lens, traversed, wander)
import Data.Lens.Index (ix)
import Data.Lens.Indexed (itraversed)
import Data.Lens.Internal.Forget (Forget(..))
import Data.Lens.Types (AffineTraversal', IndexedTraversal')
import Data.List (List(..), (!!))
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Data.Tree (Forest, Tree)

-- =============================================================================
-- Lenses
-- =============================================================================

-- | The root value of a tree.
-- |
-- | ```purescript
-- | view _root (mkTree 1 (mkTree 2 Nil : Nil))   -- 1
-- | set _root 100 tree                          -- root 100, children unchanged
-- | ```
_root :: forall a. Lens' (Tree a) a
_root = lens head \tree newRoot -> mkCofree newRoot (tail tree)

-- | The children of a tree, as a `List` of trees.
_children :: forall a. Lens' (Tree a) (List (Tree a))
_children = lens tail \tree newChildren -> mkCofree (head tree) newChildren

-- | Alias for `_children` (`Forest a = List (Tree a)`).
_forest :: forall a. Lens' (Tree a) (Forest a)
_forest = _children

-- =============================================================================
-- Folds
-- =============================================================================

-- | Every subtree of the tree, the tree itself first, in pre-order.
-- |
-- | A `Fold`, not a traversal: the subtrees overlap (each contains its
-- | descendants' subtrees), so no update through all of them at once can be
-- | lawful. Use it to query; compose with `_root` to read every value with
-- | its subtree in reach.
-- |
-- | ```purescript
-- | toListOf _allNodes tree                       -- every subtree
-- | lengthOf (_allNodes <<< filtered isLeaf) tree  -- how many leaves
-- | ```
-- |
-- | To update every value, use `_allValues`.
_allNodes :: forall r a. Monoid r => Fold' r (Tree a) (Tree a)
_allNodes (Forget visit) = Forget go
  where
  go tree = visit tree <> foldMap go (tail tree)

-- =============================================================================
-- Traversals
-- =============================================================================

-- | Every value in the tree, in pre-order (the root, then each child's
-- | subtree in turn). Lawful: it is `traversed`, since `Cofree List` is
-- | `Traversable`.
-- |
-- | ```purescript
-- | over _allValues (_ * 2) tree
-- | toListOf _allValues tree == toListOf (_allNodes <<< _root) tree
-- | ```
_allValues :: forall a. Traversal' (Tree a) a
_allValues = traversed

-- | Every value in the tree, indexed by its depth (the root is at 0), in
-- | pre-order. It is `itraversed`: `Cofree`'s `TraversableWithIndex Int`
-- | index is the depth.
-- |
-- | ```purescript
-- | maximumOf (asIndex _allValuesWithDepth) tree     -- the tree's height
-- | iover _allValuesWithDepth (\depth v -> ...) tree
-- | ```
_allValuesWithDepth :: forall a. IndexedTraversal' Int (Tree a) a
_allValuesWithDepth = itraversed

-- | The values of every leaf (a node with no children), in pre-order.
-- | Lawful: updating a value never changes whether its node is a leaf.
_leaves :: forall a. Traversal' (Tree a) a
_leaves = wander go
  where
  go :: forall f. Applicative f => (a -> f a) -> Tree a -> f (Tree a)
  go visit tree = case tail tree of
    Nil -> (\value -> mkCofree value Nil) <$> visit (head tree)
    children -> mkCofree (head tree) <$> traverse (go visit) children

-- | The values of every branch (a node with children), in pre-order.
-- | Lawful for the same reason as `_leaves`.
_branches :: forall a. Traversal' (Tree a) a
_branches = wander go
  where
  go :: forall f. Applicative f => (a -> f a) -> Tree a -> f (Tree a)
  go visit tree = case tail tree of
    Nil -> pure tree
    children -> mkCofree <$> visit (head tree) <*> traverse (go visit) children

-- | The values at one depth: 0 is the root, 1 its children, and so on.
-- | A negative depth focuses nothing.
-- |
-- | ```purescript
-- | toListOf (_atDepth 2) tree   -- every grandchild's value
-- | ```
_atDepth :: forall a. Int -> Traversal' (Tree a) a
_atDepth depth = wander (go depth)
  where
  go :: forall f. Applicative f => Int -> (a -> f a) -> Tree a -> f (Tree a)
  go remaining visit tree = case compare remaining 0 of
    LT -> pure tree
    EQ -> (\value -> mkCofree value (tail tree)) <$> visit (head tree)
    GT -> mkCofree (head tree) <$> traverse (go (remaining - 1) visit) (tail tree)

-- | The values that satisfy a predicate, in pre-order.
-- |
-- | Lawful only for updates that keep the predicate true of the values
-- | they change, as for any `filtered`: `over (_matching (_ > 5)) (_ - 10)`
-- | is not.
_matching :: forall a. (a -> Boolean) -> Traversal' (Tree a) a
_matching predicate = _allValues <<< filtered predicate

-- =============================================================================
-- Indexed access
-- =============================================================================

-- | The child at an index, if there is one: `_children <<< ix index`.
-- | Setting it when there is no such child leaves the tree unchanged.
-- |
-- | ```purescript
-- | preview (_childAt 0) tree          -- Maybe the first child
-- | set (_childAt 1) replacement tree  -- replace the second child, if any
-- | ```
_childAt :: forall a. Int -> AffineTraversal' (Tree a) (Tree a)
_childAt index = _children <<< ix index

-- | The subtree at a path of child indices, if it exists. An accessor, not
-- | an optic.
-- |
-- | ```purescript
-- | nodeAtPath (0 : 1 : Nil) tree   -- the second child of the first child
-- | ```
nodeAtPath :: forall a. List Int -> Tree a -> Maybe (Tree a)
nodeAtPath path tree = case path of
  Nil -> Just tree
  Cons index rest -> case tail tree !! index of
    Nothing -> Nothing
    Just child -> nodeAtPath rest child
