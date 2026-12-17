-- | Test.Layout.TreeSizedNaturalSpec
-- |
-- | `treeSizedNatural` is held to what it promises, on trees chosen to break
-- | it: no two nodes on a layer closer than the sibling gap; layers a layer
-- | gap apart, so no node overlaps another layer's; every node inside the
-- | reported extent, which is tight; and one scale on both axes (scaling
-- | every size and gap by k scales every coordinate by k).
-- |
-- | The same trees also check that `treeSized` still does what its
-- | documentation says it does, so the documentation cannot go stale.
module Test.Layout.TreeSizedNaturalSpec
  ( runTreeSizedNaturalTests
  , treeSizedNaturalTestCount
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (all, any, maximum, minimum)
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Tree (Tree, mkTree)
import DataViz.Layout.Hierarchy.Tree (NodeSize, TreeExtent, defaultTreeConfig, treeSized, treeSizedNatural)
import Effect (Effect)
import Effect.Console (log)

type Box = { name :: String, x :: Number, y :: Number, depth :: Int, width :: Number, height :: Number }

box :: String -> Number -> Number -> List (Tree Box) -> Tree Box
box name width height = mkTree { name, x: 0.0, y: 0.0, depth: 0, width, height }

sizeOf :: Box -> NodeSize
sizeOf node = { width: node.width, height: node.height }

-- | Shapes and tables of many sizes, tables as leaves and as branches.
heterogeneous :: Tree Box
heterogeneous =
  box "root" 40.0 40.0
    ( box "table" 208.0 72.0
        ( box "a" 24.0 24.0 (box "a1" 10.0 10.0 Nil : box "a2" 16.0 16.0 Nil : Nil)
            : box "b" 15.0 15.0 (box "b1" 104.0 36.0 Nil : box "b2" 8.0 10.0 Nil : Nil)
            : box "c" 14.0 12.0 Nil
            : Nil
        )
        : box "d" 30.0 30.0 (box "d1" 10.0 10.0 Nil : box "d2" 12.0 14.0 Nil : Nil)
        : box "wide" 156.0 90.0 (box "w1" 20.0 20.0 Nil : box "w2" 6.0 6.0 Nil : Nil)
        : box "e" 18.0 18.0 Nil
        : Nil
    )

-- | A narrow leaf between two subtrees with wide grandchildren: the outer
-- | two meet only below the leaf, so clearing each sibling against its
-- | neighbour alone lets them overlap.
reachUnder :: Tree Box
reachUnder =
  box "root" 10.0 10.0
    ( box "left" 10.0 10.0 (box "left wide" 200.0 20.0 Nil : Nil)
        : box "narrow" 4.0 10.0 Nil
        : box "right" 10.0 10.0 (box "right wide" 200.0 20.0 Nil : Nil)
        : Nil
    )

-- | `reachUnder` without the wide grandchildren.
reachUnderBare :: Tree Box
reachUnderBare =
  box "root" 10.0 10.0
    ( box "left" 10.0 10.0 Nil
        : box "narrow" 4.0 10.0 Nil
        : box "right" 10.0 10.0 Nil
        : Nil
    )

-- | A short root over a tall child.
tallBelow :: Tree Box
tallBelow = box "root" 10.0 10.0 (box "tall" 30.0 80.0 Nil : box "short" 30.0 10.0 Nil : Nil)

single :: Tree Box
single = box "alone" 30.0 20.0 Nil

trees :: Array { name :: String, tree :: Tree Box }
trees =
  [ { name: "heterogeneous", tree: heterogeneous }
  , { name: "reach under", tree: reachUnder }
  , { name: "tall below", tree: tallBelow }
  , { name: "single node", tree: single }
  ]

siblingGap :: Number
siblingGap = 10.0

layerGap :: Number
layerGap = 20.0

epsilon :: Number
epsilon = 1.0e-6

laidOut :: Tree Box -> { nodes :: Array Box, extent :: TreeExtent }
laidOut tree =
  let
    result = treeSizedNatural { siblingGap, layerGap } sizeOf tree
  in
    { nodes: Array.fromFoldable result.tree, extent: result.extent }

layersOf :: Array Box -> Array (Array Box)
layersOf nodes =
  map (Array.sortWith _.x <<< NonEmptyArray.toArray) (Array.groupAllBy (comparing _.depth) nodes)

-- | Edge-to-edge gaps between neighbours on each layer.
siblingGaps :: Array Box -> Array Number
siblingGaps nodes =
  Array.concatMap
    (\layer -> Array.zipWith (\left right -> (right.x - right.width / 2.0) - (left.x + left.width / 2.0)) layer (Array.drop 1 layer))
    (layersOf nodes)

-- | Gaps between the lowest edge on each layer and the highest on the next.
layerGaps :: Array Box -> Array Number
layerGaps nodes =
  let
    layers = layersOf nodes
    bottom layer = fromMaybe 0.0 (maximum (map (\node -> node.y + node.height / 2.0) layer))
    top layer = fromMaybe 0.0 (minimum (map (\node -> node.y - node.height / 2.0) layer))
  in
    Array.zipWith (\upper lower -> top lower - bottom upper) layers (Array.drop 1 layers)

inside :: TreeExtent -> Box -> Boolean
inside extent node =
  node.x - node.width / 2.0 >= extent.left - epsilon
    && node.x + node.width / 2.0 <= extent.left + extent.width + epsilon
    && node.y - node.height / 2.0 >= extent.top - epsilon
    && node.y + node.height / 2.0 <= extent.top + extent.height + epsilon

-- | Some node touches each side of the extent.
tight :: TreeExtent -> Array Box -> Boolean
tight extent nodes =
  any (\node -> abs (node.x - node.width / 2.0 - extent.left) < epsilon) nodes
    && any (\node -> abs (node.x + node.width / 2.0 - (extent.left + extent.width)) < epsilon) nodes
    && any (\node -> abs (node.y - node.height / 2.0 - extent.top) < epsilon) nodes
    && any (\node -> abs (node.y + node.height / 2.0 - (extent.top + extent.height)) < epsilon) nodes

scaled :: Number -> Tree Box -> Tree Box
scaled factor = map \node -> node { width = node.width * factor, height = node.height * factor }

-- | Scaling every size and both gaps by `factor` scales every coordinate
-- | and the extent by `factor`, on both axes.
sameScaleBothAxes :: Tree Box -> Boolean
sameScaleBothAxes tree =
  let
    factor = 2.5
    base = laidOut tree
    grown = treeSizedNatural { siblingGap: siblingGap * factor, layerGap: layerGap * factor } sizeOf (scaled factor tree)
    near left right = abs (left - right) < epsilon
  in
    all identity
      ( Array.zipWith (\small large -> near (small.x * factor) large.x && near (small.y * factor) large.y)
          base.nodes
          (Array.fromFoldable grown.tree)
      )
      && near (base.extent.width * factor) grown.extent.width
      && near (base.extent.height * factor) grown.extent.height
      && near (base.extent.left * factor) grown.extent.left
      && near (base.extent.top * factor) grown.extent.top

type Check = { name :: String, passed :: Boolean }

checksFor :: { name :: String, tree :: Tree Box } -> Array Check
checksFor { name, tree } =
  let
    laid = laidOut tree
    gaps = siblingGaps laid.nodes
    layered = layerGaps laid.nodes
    root = Array.head laid.nodes
  in
    [ { name: name <> ": no two nodes on a layer closer than the sibling gap"
      , passed: all (_ >= siblingGap - epsilon) gaps
      }
    , { name: name <> ": the tightest neighbours are exactly the sibling gap apart (x is in size units)"
      , passed: Array.null gaps || any (\gap -> abs (gap - siblingGap) < epsilon) gaps
      }
    , { name: name <> ": consecutive layers exactly the layer gap apart (y is in size units)"
      , passed: all (\gap -> abs (gap - layerGap) < epsilon) layered
      }
    , { name: name <> ": every node inside the extent", passed: all (inside laid.extent) laid.nodes }
    , { name: name <> ": the extent is tight", passed: tight laid.extent laid.nodes }
    , { name: name <> ": one scale on both axes", passed: sameScaleBothAxes tree }
    , { name: name <> ": root centred at x 0, first layer's top at y 0"
      , passed: case root of
          Just node -> abs node.x < epsilon && abs (node.y - node.height / 2.0) < epsilon
          Nothing -> false
      }
    ]

-- | What `treeSized`'s documentation says, on the trees that show it.
treeSizedAsDocumented :: Array Check
treeSizedAsDocumented =
  let
    stretched tree width = Array.fromFoldable
      (treeSized (defaultTreeConfig { size = { width, height: 0.0 }, minSeparation = siblingGap, layerSeparation = Just layerGap }) sizeOf tree)
    centres nodes = map _.x nodes
    outermost nodes = { least: fromMaybe 0.0 (minimum (centres nodes)), most: fromMaybe 0.0 (maximum (centres nodes)) }
    wide = stretched heterogeneous 300.0
  in
    [ { name: "treeSized: outermost centres land on ±size.width / 2"
      , passed: abs ((outermost wide).least + 150.0) < epsilon && abs ((outermost wide).most - 150.0) < epsilon
      }
    , { name: "treeSized: a narrow size.width makes neighbours overlap"
      , passed: any (_ < 0.0) (siblingGaps wide)
      }
    , { name: "treeSized: a taller layer below can overlap the layer above"
      , passed: any (_ < 0.0) (layerGaps (stretched tallBelow 100.0))
      }
    , { name: "treeSized: subtrees meeting below a narrow sibling are spaced as if they did not meet"
      , passed: layerOne (stretched reachUnder 100.0) == layerOne (stretched reachUnderBare 100.0)
      }
    , { name: "treeSizedNatural: and here they are pushed apart"
      , passed: layerOne (laidOut reachUnder).nodes /= layerOne (laidOut reachUnderBare).nodes
      }
    ]
  where
  layerOne nodes = map _.x (Array.filter (\node -> node.depth == 1) nodes)

allChecks :: Array Check
allChecks = Array.concatMap checksFor trees <> treeSizedAsDocumented

treeSizedNaturalTestCount :: Int
treeSizedNaturalTestCount = Array.length allChecks

runTreeSizedNaturalTests :: Effect Int
runTreeSizedNaturalTests = do
  log "\n=== Tree (natural, size-aware) ==="
  failures <- Array.foldM
    ( \failed check ->
        if check.passed then do
          log ("  ✓ " <> check.name)
          pure failed
        else do
          log ("  ✗ " <> check.name)
          pure (failed + 1)
    )
    0
    allChecks
  pure failures
