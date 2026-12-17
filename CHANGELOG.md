# Changelog

## 0.3.0

Every optic in `Hylograph.Optics.Tree` is now lawful, and a test suite
(`spago test`) checks the laws for each of them. Breaking.

### Changed

- **`_allNodes` is a `Fold`, no longer a `Traversal`.**
  It was `Traversal' (Tree a) (Tree a)` and is now
  `forall r. Monoid r => Fold' r (Tree a) (Tree a)`: every subtree, the tree
  itself first, in pre-order. The subtrees overlap, so no update through all
  of them can be lawful, and 0.2.1's was not: `over _allNodes f t` kept only
  the new root value of each `f` result and discarded any change to the
  children, so `over _allNodes (set _children Nil) t == t`.
  - Queries are unchanged: `toListOf _allNodes`, `lengthOf`, `preview`,
    `has`, `foldMapOf`, and compositions such as `_allNodes <<< _root` used
    only with them, keep compiling and give the same results.
  - Updates no longer type-check. To update every value use the new
    `_allValues`: `over (_allNodes <<< _root) f` becomes `over _allValues f`
    (same values, same pre-order). There is no lawful replacement for
    updating whole subtrees through `_allNodes`.
- **`_childAt i` is an `AffineTraversal'`, no longer a `Lens'` onto `Maybe`.**
  It was `Lens' (Tree a) (Maybe (Tree a))`, whose setter ignored `Nothing`
  (so `view (_childAt 0) (set (_childAt 0) Nothing t)` was still `Just`). It
  is now `AffineTraversal' (Tree a) (Tree a)`, exactly `_children <<< ix i`.
  - `view (_childAt i) t` becomes `preview (_childAt i) t` (the same `Maybe`).
  - `set (_childAt i) (Just c) t` becomes `set (_childAt i) c t`; setting
    where there is no child `i` leaves the tree unchanged, as before.
  - `set (_childAt i) Nothing t` had no effect; drop it. Removing a child is
    `over _children (deleteAt i)`, not an optic onto the child.
- `_leaves`, `_branches` and `_atDepth` keep their types and results; they
  are now written directly rather than through `_allNodes`. `_atDepth` with
  a negative depth focuses nothing, as it effectively did.
- `_matching` keeps its type and results. It is `_allValues <<< filtered p`
  and, like any `filtered`, lawful only for updates that keep the predicate
  true of what they change.

### Added

- `_allValues :: Traversal' (Tree a) a`: every value, pre-order. It is
  `traversed` (`Cofree List` is `Traversable`), named and documented.
- `_allValuesWithDepth :: IndexedTraversal' Int (Tree a) a`: every value
  indexed by its depth, the root at 0. It is `itraversed`: `Cofree`'s
  `TraversableWithIndex Int` index is the depth. The tree's height is
  `maximumOf (asIndex _allValuesWithDepth) t`.
- A test suite checking the lens laws (`_root`, `_children`, `_forest`), the
  traversal laws (every traversal above; `_atDepth` from -1 to 4), the
  affine traversal laws (`_childAt` from -1 to 3), the foci and their order,
  and the two 0.2.1 failures as regressions.

### Fixed

- Documentation: the tree type is `tree-rose`'s `Data.Tree`, not
  "psd3-tree"; `Hylograph.Optics` listed a `_nodeAtPath` optic that does not
  exist (it is the accessor `nodeAtPath`).
- Builds on package set 87.3.0.

### Migrating

| 0.2.1 | 0.3.0 |
|---|---|
| `toListOf _allNodes t` (and other folds) | unchanged |
| `over (_allNodes <<< _root) f t` | `over _allValues f t` |
| `set (_allNodes <<< _root) v t` | `set _allValues v t` |
| `over _allNodes g t` | no lawful equivalent; restructure with `_children` |
| `view (_childAt i) t` | `preview (_childAt i) t` |
| `set (_childAt i) (Just c) t` | `set (_childAt i) c t` |
| `set (_childAt i) Nothing t` | remove it (it did nothing) |

Takers widen their range to `hylograph-optics: ">=0.3.0 <0.4.0"`.

## 0.2.1

Takes hylograph-graph 0.3 from the registry.
