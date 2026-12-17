-- | Law checks for every optic `Hylograph.Optics.Tree` exports, on a few
-- | fixed trees, plus the two regressions from 0.2.1.
module Test.Main (main) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Lens (Lens', Traversal', lengthOf, over, preview, set, toListOf, view)
import Data.Lens.Indexed (asIndex, unIndex)
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), maybe)
import Data.String (joinWith)
import Data.Tree (Tree, mkTree)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Optics.Tree (_allNodes, _allValues, _allValuesWithDepth, _atDepth, _branches, _childAt, _children, _forest, _leaves, _matching, _root, nodeAtPath)

-- =============================================================================
-- Fixtures
-- =============================================================================

leaf :: Int -> Tree Int
leaf value = mkTree value Nil

single :: Tree Int
single = leaf 1

chain :: Tree Int
chain = mkTree 1 (mkTree 2 (leaf 3 : Nil) : Nil)

-- |       1
-- |    /  |  \
-- |   2   3   8
-- |  / \  |
-- | 4  5  6
-- |       |
-- |       7
bushy :: Tree Int
bushy =
  mkTree 1
    ( mkTree 2 (leaf 4 : leaf 5 : Nil)
        : mkTree 3 (mkTree 6 (leaf 7 : Nil) : Nil)
        : leaf 8
        : Nil
    )

trees :: Array (Tree Int)
trees = [ single, chain, bushy ]

-- =============================================================================
-- Checking
-- =============================================================================

showTree :: Tree Int -> String
showTree tree = case tail tree of
  Nil -> show (head tree)
  children -> show (head tree) <> "[" <> joinWith " " (Array.fromFoldable (map showTree children)) <> "]"

checkThat :: String -> Boolean -> String -> Effect Unit
checkThat name holds detail =
  if holds then pure unit
  else throw (name <> " failed: " <> detail)

checkTree :: String -> Tree Int -> Tree Int -> Effect Unit
checkTree name expected actual =
  checkThat name (expected == actual) ("expected " <> showTree expected <> ", got " <> showTree actual)

checkEqual :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
checkEqual name expected actual =
  checkThat name (expected == actual) ("expected " <> show expected <> ", got " <> show actual)

-- | view-set, set-view, set-set.
lensLaws :: forall a. Eq a => String -> Lens' (Tree Int) a -> a -> a -> Effect Unit
lensLaws name optic first second = for_ trees \tree -> do
  checkThat (name <> ": view (set l v s) == v") (view optic (set optic first tree) == first) (showTree tree)
  checkTree (name <> ": set l (view l s) s == s") tree (set optic (view optic tree) tree)
  checkTree (name <> ": set l v (set l w s) == set l v s")
    (set optic first tree)
    (set optic first (set optic second tree))

-- | The traversal laws, stated on `over` (identity and composition), the
-- | law that an update is seen by the next read, and set-set.
traversalLaws :: String -> Traversal' (Tree Int) Int -> (Int -> Int) -> (Int -> Int) -> Effect Unit
traversalLaws name optic outer inner = for_ trees \tree -> do
  checkTree (name <> ": over t identity == identity") tree (over optic identity tree)
  checkTree (name <> ": over t f <<< over t g == over t (f <<< g)")
    (over optic (outer <<< inner) tree)
    (over optic outer (over optic inner tree))
  checkEqual (name <> ": toListOf t (over t f s) == map f (toListOf t s)")
    (Array.fromFoldable (map outer (toListOf optic tree)))
    (Array.fromFoldable (toListOf optic (over optic outer tree)))
  checkTree (name <> ": set t v (set t w s) == set t v s")
    (set optic 0 tree)
    (set optic 0 (set optic 42 tree))

-- | An affine traversal's laws: what is set is what is previewed, and
-- | setting what was previewed changes nothing.
affineLaws :: String -> Traversal' (Tree Int) (Tree Int) -> Tree Int -> Effect Unit
affineLaws name optic replacement = for_ trees \tree -> do
  checkThat (name <> ": preview t (set t v s) == (v <$ preview t s)")
    (preview optic (set optic replacement tree) == (replacement <$ preview optic tree))
    (showTree tree)
  checkTree (name <> ": maybe s (\\a -> set t a s) (preview t s) == s")
    tree
    (maybe tree (\focus -> set optic focus tree) (preview optic tree))
  checkThat (name <> ": at most one focus") (lengthOf optic tree <= 1) (showTree tree)

-- =============================================================================
-- Main
-- =============================================================================

main :: Effect Unit
main = do
  lensLaws "_root" _root 99 98
  lensLaws "_children" _children (leaf 9 : Nil) Nil
  lensLaws "_forest" _forest Nil (leaf 9 : leaf 10 : Nil)
  log "ok   lens laws: _root, _children, _forest"

  traversalLaws "_allValues" _allValues (_ + 1) (_ * 3)
  traversalLaws "_leaves" _leaves (_ + 1) (_ * 3)
  traversalLaws "_branches" _branches (_ + 1) (_ * 3)
  for_ [ -1, 0, 1, 2, 3, 4 ] \depth ->
    traversalLaws ("_atDepth " <> show depth) (_atDepth depth) (_ + 1) (_ * 3)
  traversalLaws "unIndex _allValuesWithDepth" (unIndex _allValuesWithDepth) (_ + 1) (_ * 3)
  -- `filtered` is lawful for updates that keep the predicate: even stays even.
  traversalLaws "_matching even" (_matching (\value -> value `mod` 2 == 0)) (_ + 2) (_ * 3)
  log "ok   traversal laws: _allValues, _leaves, _branches, _atDepth -1..4, _allValuesWithDepth, _matching"

  for_ [ -1, 0, 1, 2, 3 ] \index ->
    affineLaws ("_childAt " <> show index) (_childAt index) (leaf 77)
  log "ok   affine traversal laws: _childAt -1..3"

  -- What the optics focus on, in order.
  checkEqual "_allValues is pre-order" [ 1, 2, 4, 5, 3, 6, 7, 8 ] (Array.fromFoldable (toListOf _allValues bushy))
  checkEqual "_allNodes <<< _root agrees with _allValues"
    (Array.fromFoldable (toListOf _allValues bushy))
    (Array.fromFoldable (toListOf (_allNodes <<< _root) bushy))
  checkEqual "_allNodes: one subtree per node" 8 (lengthOf _allNodes bushy)
  checkEqual "_allNodes: subtree sizes"
    [ 8, 3, 1, 1, 3, 2, 1, 1 ]
    (Array.fromFoldable (map (lengthOf _allValues) (toListOf _allNodes bushy)))
  checkEqual "_leaves" [ 4, 5, 7, 8 ] (Array.fromFoldable (toListOf _leaves bushy))
  checkEqual "_branches" [ 1, 2, 3, 6 ] (Array.fromFoldable (toListOf _branches bushy))
  checkEqual "_atDepth 2" [ 4, 5, 6 ] (Array.fromFoldable (toListOf (_atDepth 2) bushy))
  checkEqual "_atDepth -1 focuses nothing" 0 (lengthOf (_atDepth (-1)) bushy)
  checkEqual "_allValuesWithDepth indices are depths"
    [ 0, 1, 2, 2, 1, 2, 3, 1 ]
    (Array.fromFoldable (toListOf (asIndex _allValuesWithDepth) bushy))
  checkEqual "nodeAtPath" (Just 7) (head <$> nodeAtPath (1 : 0 : 0 : Nil) bushy)
  checkEqual "nodeAtPath off the tree" Nothing (head <$> nodeAtPath (5 : Nil) bushy)
  log "ok   foci and order"

  -- Regression, 0.2.1: `over _allNodes (set _children Nil) t` returned `t`
  -- unchanged, because `_allNodes` rebuilt each node's children from the
  -- originals. `_allNodes` is now a `Fold`, so that update no longer
  -- type-checks; the lawful way to update every value is `_allValues`,
  -- and an update through it is seen by the next read:
  checkEqual "regression: an update through every value is kept"
    [ 10, 20, 40, 50, 30, 60, 70, 80 ]
    (Array.fromFoldable (toListOf _allValues (over _allValues (_ * 10) bushy)))

  -- Regression, 0.2.1: `_childAt` was a lens onto `Maybe (Tree a)`, and
  -- `set (_childAt 0) Nothing t` changed nothing, so
  -- `view (_childAt 0) (set (_childAt 0) Nothing t)` was still `Just`.
  -- Now it is an affine traversal: there is no `Nothing` to set; a set
  -- where there is no child changes nothing and previews nothing.
  checkTree "regression: set _childAt replaces the child"
    (mkTree 1 (leaf 77 : mkTree 3 (mkTree 6 (leaf 7 : Nil) : Nil) : leaf 8 : Nil))
    (set (_childAt 0) (leaf 77) bushy)
  checkTree "regression: set _childAt past the end changes nothing" bushy (set (_childAt 5) (leaf 77) bushy)
  checkEqual "regression: and previews nothing" Nothing (head <$> preview (_childAt 5) (set (_childAt 5) (leaf 77) bushy))
  log "ok   regressions from 0.2.1"
  log "all checks passed"
