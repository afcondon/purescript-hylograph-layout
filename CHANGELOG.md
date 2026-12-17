# Changelog

Versions before 0.7.1 are recorded in the git history.

## 0.7.1

Additive: nothing that existed changes behaviour.

### Added

- `DataViz.Layout.Hierarchy.Tree.treeSizedNatural`: size-aware tidy tree
  in the node sizes' own units, with the extent of what it laid out.

  ```purescript
  type NaturalTreeConfig = { siblingGap :: Number, layerGap :: Number }
  type TreeExtent = { left :: Number, top :: Number, width :: Number, height :: Number }

  treeSizedNatural
    :: forall r
     . NaturalTreeConfig
    -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
    -> Tree { x :: Number, y :: Number, depth :: Int | r }
    -> { tree :: Tree { x :: Number, y :: Number, depth :: Int | r }, extent :: TreeExtent }
  ```

  Nothing is stretched, so both axes share one scale and the result can be
  drawn with a `viewBox` of `extent`. No two nodes on a layer come closer
  than `siblingGap`, edge to edge; each sibling subtree is cleared against
  every subtree already placed, not only its neighbour. Each layer is a
  band as tall as its tallest node, bands `layerGap` apart, so nodes on
  different layers never overlap. Every node lies inside `extent`. The
  root's centre is at `x = 0` and the first band's top at `y = 0`.

  Tested (`Test.Layout.TreeSizedNaturalSpec`) on trees built to break it:
  no overlap on a layer, the tightest neighbours exactly `siblingGap` apart,
  layers exactly `layerGap` apart, every node inside a tight extent, and
  one scale on both axes (scaling every size and both gaps by k scales
  every coordinate and the extent by k).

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
