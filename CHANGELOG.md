# Changelog

Versions before 0.7.1 are recorded in the git history.

## 0.7.1

Additive: nothing that existed in 0.7.0 changes type or behaviour.

### Added

- `DataViz.Layout.Sized`: the contract for layouts that honour each node's
  own size, as shared types and law checks (no type class).

  ```purescript
  type Size = { width :: Number, height :: Number }
  type Box = { x :: Number, y :: Number, width :: Number, height :: Number } -- top-left, y down
  type Laid a = { nodes :: Array { node :: a, box :: Box }, extent :: Box }
  boxAround :: { x :: Number, y :: Number } -> Size -> Box
  boundingBox :: Array Box -> Maybe Box
  data Law = Apart | Within | Kept | Homogeneous
  type Fault = { law :: Law, words :: String }
  apart :: forall a. Laid a -> Array Fault
  within :: forall a. Laid a -> Array Fault
  kept :: forall a. (a -> Size) -> Laid a -> Array Fault
  homogeneous :: forall input a. (Number -> input -> input) -> (input -> Laid a) -> Number -> input -> Array Fault
  ```

  The laws are the ones `Hylograph.Flow.Render.Laws` holds its engines to,
  and `Box` is the same shape as its `Box`. Equality is up to a billionth
  of the extent's larger side, so that boxes placed edge to edge are not
  reported as overlapping by a rounding error. The module documentation
  says which layouts here meet the contract (`treeSizedNatural`) and which
  do not and why (`treeSized`, the Sankey's `FitExtent`; pack, treemap and
  partition are out of scope).

- `DataViz.Layout.Hierarchy.Tree.treeSizedNatural`: size-aware tidy tree
  in the node sizes' own units, with the extent of what it laid out, and
  `laidTree` to view its result as a `Laid`.

  ```purescript
  type NaturalTreeConfig = { siblingGap :: Number, layerGap :: Number }

  treeSizedNatural
    :: forall r
     . NaturalTreeConfig
    -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
    -> Tree { x :: Number, y :: Number, depth :: Int | r }
    -> { tree :: Tree { x :: Number, y :: Number, depth :: Int | r }, extent :: Box }

  laidTree
    :: forall r
     . ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
    -> { tree :: Tree { x :: Number, y :: Number, depth :: Int | r }, extent :: Box }
    -> Laid { x :: Number, y :: Number, depth :: Int | r }
  ```

  Nodes keep their centres in `x` and `y`. Nothing is stretched, so both
  axes share one scale and the result can be drawn with a `viewBox` of
  `extent`. No two nodes on a layer come closer than `siblingGap`, edge to
  edge; each sibling subtree is cleared against every subtree already
  placed, not only its neighbour. Each layer is a band as tall as its
  tallest node, bands `layerGap` apart. The root's centre is at `x = 0` and
  the first band's top at `y = 0`.

  Tested (`Test.Layout.TreeSizedNaturalSpec`) with the `Sized` checks
  (apart, within, kept, homogeneous at ×2.5 and ×0.4) on trees built to
  break it, plus its own promises: the tightest neighbours exactly
  `siblingGap` apart, layers exactly `layerGap` apart, a tight extent. The
  four checks are themselves tested: each reports a fault on a hand-made
  layout that breaks exactly its law and none on one that keeps it, and
  `homogeneous` catches a layout stretched to a width that the other three
  pass.

### Changed (same types)

- `Tree.NodeSize` is now defined as `Sized.Size`, and `Pattern.Types.Rect`
  as `Sized.Box`. Both are type synonyms for exactly the record types they
  were (`{ width, height }` and `{ x, y, width, height }`, all `Number`),
  so every use of them is unchanged.

### Documented

- `treeSized` now says plainly what it does with `size.width`: it stretches
  the node centres so the outermost land on `±size.width / 2`, so a width
  below the tree's natural width overlaps nodes, the outermost nodes hang
  half their width outside, and x and y are on different scales. It also
  documents two limits of its spacing: a deeper layer taller than the one
  above can overlap it, and subtrees that meet only below a narrow sibling
  are spaced as if they did not meet. These are kept because callers
  depend on them; the test suite checks that `treeSized` still behaves as
  documented. Callers that measured the stretch and undid it (laying out
  twice) can use `treeSizedNatural` instead.

### Why 0.7.1 and not 0.8.0

Takers hold `>=0.7.0 <0.8.0`. A patch release admits the new function to
all of them without a range change, and nothing they use behaves
differently.
