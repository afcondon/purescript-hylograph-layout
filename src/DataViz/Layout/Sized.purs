-- | DataViz.Layout.Sized
-- |
-- | Layouts that honour each node's own size: the shapes they share and the
-- | laws they keep.
-- |
-- | **The contract.** A sized layout is given a size for every node and
-- | places each node as a box of exactly that size, without stretching
-- | either axis, and reports the extent of what it placed. Concretely, for
-- | the `Laid` it returns:
-- |
-- | - `Apart`: no two node boxes overlap (they may touch);
-- | - `Within`: every node box lies inside the extent;
-- | - `Kept`: every node box is the size the node was given;
-- | - `Homogeneous`: scaling every size and every gap by `k` scales every
-- |   coordinate and the extent by `k`. This is the testable form of "both
-- |   axes share one scale, the sizes' own": a layout that stretched an axis
-- |   to a given width, or fitted each axis on its own, would not scale with
-- |   its input.
-- |
-- | Gaps a particular layout promises (the tidy tree's sibling and layer
-- | gaps, say) are that layout's own promises and are tested there; they are
-- | not part of this contract.
-- |
-- | **Which layouts in this library meet it.**
-- |
-- | - `DataViz.Layout.Hierarchy.Tree.treeSizedNatural` does; `laidTree`
-- |   gives its result as a `Laid`.
-- | - `treeSized` does not: it stretches the node centres to a given width,
-- |   so it is not homogeneous and nodes can overlap or fall outside.
-- | - The Sankey's `FitExtent` does not, by design: it fits each axis to the
-- |   extent it is given independently.
-- | - Pack, treemap and partition are out of scope: there a node's size is
-- |   an output of the layout, not an input it must keep.
-- |
-- | The same laws are what `Hylograph.Flow.Render.Laws` (hylograph-flow-render)
-- | holds its engines to; `Box` here is the same shape as its `Box`, so the
-- | two can share values directly.
-- |
-- | All coordinates are in the units of the sizes; `Box` is top-left
-- | corner, y down.
module DataViz.Layout.Sized
  ( Size
  , Box
  , Laid
  , boxAround
  , boundingBox
  , Law(..)
  , Fault
  , apart
  , within
  , kept
  , homogeneous
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Maybe (Maybe(..))
import Data.Number (abs)

-- | How big a node is.
type Size = { width :: Number, height :: Number }

-- | A placed rectangle: top-left corner, y down, in the sizes' own units.
type Box = { x :: Number, y :: Number, width :: Number, height :: Number }

-- | What a sized layout returns: each node with its box, and the box that
-- | contains them all.
type Laid a = { nodes :: Array { node :: a, box :: Box }, extent :: Box }

-- | The box of a given size centred on a point.
boxAround :: { x :: Number, y :: Number } -> Size -> Box
boxAround centre size =
  { x: centre.x - size.width / 2.0
  , y: centre.y - size.height / 2.0
  , width: size.width
  , height: size.height
  }

-- | The smallest box containing all the boxes; `Nothing` for none.
boundingBox :: Array Box -> Maybe Box
boundingBox boxes = do
  left <- minimum (map _.x boxes)
  top <- minimum (map _.y boxes)
  right <- maximum (map (\box -> box.x + box.width) boxes)
  bottom <- maximum (map (\box -> box.y + box.height) boxes)
  pure { x: left, y: top, width: right - left, height: bottom - top }

data Law = Apart | Within | Kept | Homogeneous

derive instance Eq Law

instance Show Law where
  show = case _ of
    Apart -> "Apart"
    Within -> "Within"
    Kept -> "Kept"
    Homogeneous -> "Homogeneous"

-- | A broken law, and what broke it in words.
type Fault = { law :: Law, words :: String }

-- | How far two numbers may differ and still count as equal: a billionth
-- | of the extent's larger side (and never less than a billionth of a unit).
-- |
-- | Laid-out coordinates are sums and halves of sizes and gaps, so they
-- | carry floating-point rounding of the order of 1e-16 of their magnitude.
-- | Two boxes that the layout puts exactly edge to edge can therefore
-- | appear to overlap by a rounding error. A billionth of the picture is
-- | far above that rounding and far below anything that could be seen.
tolerance :: Box -> Number
tolerance extent = 1.0e-9 * max 1.0 (max extent.width extent.height)

describe :: Box -> String
describe box =
  "(" <> show box.x <> ", " <> show box.y <> ") " <> show box.width <> " × " <> show box.height

-- | No two node boxes overlap by more than the tolerance in both
-- | directions; boxes that touch are apart.
apart :: forall a. Laid a -> Array Fault
apart laid =
  let
    slack = tolerance laid.extent
    boxes = Array.mapWithIndex (\index placed -> { index, box: placed.box }) laid.nodes
    overlap first second =
      let
        across = min (first.x + first.width) (second.x + second.width) - max first.x second.x
        down = min (first.y + first.height) (second.y + second.height) - max first.y second.y
      in
        across > slack && down > slack
  in
    Array.concatMap
      ( \first ->
          Array.mapMaybe
            ( \second ->
                if second.index > first.index && overlap first.box second.box then
                  Just
                    { law: Apart
                    , words: "nodes " <> show first.index <> " and " <> show second.index <> " overlap: "
                        <> describe first.box <> " and " <> describe second.box
                    }
                else Nothing
            )
            boxes
      )
      boxes

-- | Every node box lies inside the extent.
within :: forall a. Laid a -> Array Fault
within laid =
  let
    slack = tolerance laid.extent
    extent = laid.extent
    outside box =
      box.x < extent.x - slack
        || box.y < extent.y - slack
        || box.x + box.width > extent.x + extent.width + slack
        || box.y + box.height > extent.y + extent.height + slack
  in
    Array.catMaybes $ Array.mapWithIndex
      ( \index placed ->
          if outside placed.box then
            Just { law: Within, words: "node " <> show index <> " " <> describe placed.box <> " is outside the extent " <> describe extent }
          else Nothing
      )
      laid.nodes

-- | Every node box is the size its node was given.
kept :: forall a. (a -> Size) -> Laid a -> Array Fault
kept sizeOf laid =
  let
    slack = tolerance laid.extent
  in
    Array.catMaybes $ Array.mapWithIndex
      ( \index placed ->
          let
            wanted = sizeOf placed.node
          in
            if abs (placed.box.width - wanted.width) > slack || abs (placed.box.height - wanted.height) > slack then
              Just
                { law: Kept
                , words: "node " <> show index <> " was given " <> show wanted.width <> " × " <> show wanted.height
                    <> " and placed as " <> describe placed.box
                }
            else Nothing
      )
      laid.nodes

-- | Lay out an input, and the same input with every size and gap scaled by
-- | `factor` (`scale factor input` must do that), and check that every box
-- | and the extent scale by `factor`, nodes compared in order.
homogeneous :: forall input a. (Number -> input -> input) -> (input -> Laid a) -> Number -> input -> Array Fault
homogeneous scale layOut factor input =
  let
    base = layOut input
    scaled = layOut (scale factor input)
    slack = tolerance scaled.extent
    near expected actual = abs (expected - actual) <= slack
    matches expected actual =
      near (expected.x * factor) actual.x
        && near (expected.y * factor) actual.y
        && near (expected.width * factor) actual.width
        && near (expected.height * factor) actual.height
    nodeFaults = Array.catMaybes $ Array.zipWith
      ( \index pair ->
          if matches pair.base pair.scaled then Nothing
          else Just
            { law: Homogeneous
            , words: "node " <> show index <> " " <> describe pair.base <> " became " <> describe pair.scaled
                <> " when scaled by " <> show factor
            }
      )
      (Array.range 0 (Array.length base.nodes - 1))
      (Array.zipWith (\first second -> { base: first.box, scaled: second.box }) base.nodes scaled.nodes)
    countFault =
      if Array.length base.nodes == Array.length scaled.nodes then []
      else [ { law: Homogeneous, words: "scaling changed the number of nodes" } ]
    extentFault =
      if matches base.extent scaled.extent then []
      else [ { law: Homogeneous, words: "the extent " <> describe base.extent <> " became " <> describe scaled.extent <> " when scaled by " <> show factor } ]
  in
    countFault <> extentFault <> nodeFaults

