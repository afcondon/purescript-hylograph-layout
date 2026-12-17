-- | Test.Layout.TreeSizedNaturalSpec
-- |
-- | `treeSizedNatural` is held to the sized-layout contract of
-- | `DataViz.Layout.Sized` (apart, within, kept, homogeneous), checked by
-- | that module's own functions on `laidTree` of its result, on trees chosen
-- | to break it. It is also held to its own promises: the tightest
-- | neighbours on a layer exactly the sibling gap apart, layers exactly the
-- | layer gap apart, a tight extent, the root at the origin.
-- |
-- | The four checks themselves are tested first: each must report a fault
-- | on a hand-made `Laid` that breaks exactly its law, and none on one that
-- | keeps it.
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
import Data.Foldable (all, any, for_, maximum, minimum)
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Tree (Tree, mkTree)
import DataViz.Layout.Hierarchy.Tree (NodeSize, defaultTreeConfig, laidTree, treeSized, treeSizedNatural)
import DataViz.Layout.Sized (Box, Fault, Laid, Law(..), Size, apart, homogeneous, kept, within)
import Effect (Effect)
import Effect.Console (log)

type Node = { name :: String, x :: Number, y :: Number, depth :: Int, width :: Number, height :: Number }

node :: String -> Number -> Number -> List (Tree Node) -> Tree Node
node name width height = mkTree { name, x: 0.0, y: 0.0, depth: 0, width, height }

sizeOf :: Node -> NodeSize
sizeOf node = { width: node.width, height: node.height }

-- | Shapes and tables of many sizes, tables as leaves and as branches.
heterogeneous :: Tree Node
heterogeneous =
  node "root" 40.0 40.0
    ( node "table" 208.0 72.0
        ( node "a" 24.0 24.0 (node "a1" 10.0 10.0 Nil : node "a2" 16.0 16.0 Nil : Nil)
            : node "b" 15.0 15.0 (node "b1" 104.0 36.0 Nil : node "b2" 8.0 10.0 Nil : Nil)
            : node "c" 14.0 12.0 Nil
            : Nil
        )
        : node "d" 30.0 30.0 (node "d1" 10.0 10.0 Nil : node "d2" 12.0 14.0 Nil : Nil)
        : node "wide" 156.0 90.0 (node "w1" 20.0 20.0 Nil : node "w2" 6.0 6.0 Nil : Nil)
        : node "e" 18.0 18.0 Nil
        : Nil
    )

-- | A narrow leaf between two subtrees with wide grandchildren: the outer
-- | two meet only below the leaf, so clearing each sibling against its
-- | neighbour alone lets them overlap.
reachUnder :: Tree Node
reachUnder =
  node "root" 10.0 10.0
    ( node "left" 10.0 10.0 (node "left wide" 200.0 20.0 Nil : Nil)
        : node "narrow" 4.0 10.0 Nil
        : node "right" 10.0 10.0 (node "right wide" 200.0 20.0 Nil : Nil)
        : Nil
    )

-- | `reachUnder` without the wide grandchildren.
reachUnderBare :: Tree Node
reachUnderBare =
  node "root" 10.0 10.0
    ( node "left" 10.0 10.0 Nil
        : node "narrow" 4.0 10.0 Nil
        : node "right" 10.0 10.0 Nil
        : Nil
    )

-- | A short root over a tall child.
tallBelow :: Tree Node
tallBelow = node "root" 10.0 10.0 (node "tall" 30.0 80.0 Nil : node "short" 30.0 10.0 Nil : Nil)

single :: Tree Node
single = node "alone" 30.0 20.0 Nil

trees :: Array { name :: String, tree :: Tree Node }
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

type Input = { tree :: Tree Node, siblingGap :: Number, layerGap :: Number }

layOutInput :: Input -> Laid Node
layOutInput input = laidTree sizeOf (treeSizedNatural { siblingGap: input.siblingGap, layerGap: input.layerGap } sizeOf input.tree)

-- | Every size and both gaps scaled.
scaleInput :: Number -> Input -> Input
scaleInput factor input =
  { tree: map (\node -> node { width = node.width * factor, height = node.height * factor }) input.tree
  , siblingGap: input.siblingGap * factor
  , layerGap: input.layerGap * factor
  }

laidOut :: Tree Node -> { nodes :: Array Node, extent :: Box }
laidOut tree =
  let
    result = treeSizedNatural { siblingGap, layerGap } sizeOf tree
  in
    { nodes: Array.fromFoldable result.tree, extent: result.extent }

layersOf :: Array Node -> Array (Array Node)
layersOf nodes =
  map (Array.sortWith _.x <<< NonEmptyArray.toArray) (Array.groupAllBy (comparing _.depth) nodes)

-- | Edge-to-edge gaps between neighbours on each layer.
siblingGaps :: Array Node -> Array Number
siblingGaps nodes =
  Array.concatMap
    (\layer -> Array.zipWith (\left right -> (right.x - right.width / 2.0) - (left.x + left.width / 2.0)) layer (Array.drop 1 layer))
    (layersOf nodes)

-- | Gaps between the lowest edge on each layer and the highest on the next.
layerGaps :: Array Node -> Array Number
layerGaps nodes =
  let
    layers = layersOf nodes
    bottom layer = fromMaybe 0.0 (maximum (map (\node -> node.y + node.height / 2.0) layer))
    top layer = fromMaybe 0.0 (minimum (map (\node -> node.y - node.height / 2.0) layer))
  in
    Array.zipWith (\upper lower -> top lower - bottom upper) layers (Array.drop 1 layers)

-- | Some node touches each side of the extent.
tight :: Box -> Array Node -> Boolean
tight extent nodes =
  any (\at -> abs (at.x - at.width / 2.0 - extent.x) < epsilon) nodes
    && any (\at -> abs (at.x + at.width / 2.0 - (extent.x + extent.width)) < epsilon) nodes
    && any (\at -> abs (at.y - at.height / 2.0 - extent.y) < epsilon) nodes
    && any (\at -> abs (at.y + at.height / 2.0 - (extent.y + extent.height)) < epsilon) nodes

-- | A named check and what went wrong, if anything.
type Check = { name :: String, problems :: Array String }

holds :: String -> Boolean -> Check
holds name passed = { name, problems: if passed then [] else [ "does not hold" ] }

-- | A law check passes when it reports no fault.
lawful :: String -> Array Fault -> Check
lawful name faults = { name, problems: map (\fault -> show fault.law <> ": " <> fault.words) faults }

-- | A law check, given a layout that breaks its law, reports a fault of
-- | that law and of no other.
catches :: String -> Law -> Array Fault -> Check
catches name law faults =
  { name
  , problems:
      if Array.null faults then [ "no fault reported" ]
      else map (\fault -> "reported " <> show fault.law <> ": " <> fault.words) (Array.filter (\fault -> fault.law /= law) faults)
  }

checksFor :: { name :: String, tree :: Tree Node } -> Array Check
checksFor { name, tree } =
  let
    input = { tree, siblingGap, layerGap }
    laid = layOutInput input
    placed = laidOut tree
    gaps = siblingGaps placed.nodes
    layered = layerGaps placed.nodes
    root = Array.head placed.nodes
  in
    [ lawful (name <> ": apart") (apart laid)
    , lawful (name <> ": within") (within laid)
    , lawful (name <> ": kept") (kept sizeOf laid)
    , lawful (name <> ": homogeneous (×2.5)") (homogeneous scaleInput layOutInput 2.5 input)
    , lawful (name <> ": homogeneous (×0.4)") (homogeneous scaleInput layOutInput 0.4 input)
    , holds (name <> ": no two nodes on a layer closer than the sibling gap") (all (_ >= siblingGap - epsilon) gaps)
    , holds (name <> ": the tightest neighbours are exactly the sibling gap apart")
        (Array.null gaps || any (\gap -> abs (gap - siblingGap) < epsilon) gaps)
    , holds (name <> ": consecutive layers exactly the layer gap apart") (all (\gap -> abs (gap - layerGap) < epsilon) layered)
    , holds (name <> ": the extent is tight") (tight placed.extent placed.nodes)
    , holds (name <> ": root centred at x 0, first layer's top at y 0")
        ( case root of
            Just at -> abs at.x < epsilon && abs (at.y - at.height / 2.0) < epsilon
            Nothing -> false
        )
    ]

-- =============================================================================
-- The checks themselves
-- =============================================================================

square :: Number -> Number -> Size -> { node :: Size, box :: Box }
square x y size = { node: size, box: { x, y, width: size.width, height: size.height } }

unit10 :: Size
unit10 = { width: 10.0, height: 10.0 }

-- | Two 10 × 10 boxes side by side, touching, in an extent that holds them:
-- | keeps every law.
lawfulLaid :: Laid Size
lawfulLaid = { nodes: [ square 0.0 0.0 unit10, square 10.0 0.0 unit10 ], extent: { x: 0.0, y: 0.0, width: 20.0, height: 10.0 } }

-- | Overlapping by 2 across: breaks only Apart.
overlapping :: Laid Size
overlapping = { nodes: [ square 0.0 0.0 unit10, square 8.0 0.0 unit10 ], extent: { x: 0.0, y: 0.0, width: 18.0, height: 10.0 } }

-- | The second box hangs 5 past the extent's right edge: breaks only Within.
hanging :: Laid Size
hanging = lawfulLaid { extent = { x: 0.0, y: 0.0, width: 15.0, height: 10.0 } }

-- | The second box is drawn 12 wide though its node is 10: breaks only Kept.
resized :: Laid Size
resized =
  { nodes: [ square 0.0 0.0 unit10, { node: unit10, box: { x: 10.0, y: 0.0, width: 12.0, height: 10.0 } } ]
  , extent: { x: 0.0, y: 0.0, width: 22.0, height: 10.0 }
  }

-- | Inputs for `homogeneous`: a row of sizes with a gap.
type Row = { sizes :: Array Size, gap :: Number }

scaleRow :: Number -> Row -> Row
scaleRow factor row = { sizes: map (\size -> { width: size.width * factor, height: size.height * factor }) row.sizes, gap: row.gap * factor }

-- | Lays a row out left to right in the sizes' own units: homogeneous.
rowInOwnUnits :: Row -> Laid Size
rowInOwnUnits row =
  let
    step state size = { x: state.x + size.width + row.gap, nodes: Array.snoc state.nodes (square state.x 0.0 size) }
    laid = Array.foldl step { x: 0.0, nodes: [] } row.sizes
    tallest = fromMaybe 0.0 (maximum (map _.height row.sizes))
  in
    { nodes: laid.nodes, extent: { x: 0.0, y: 0.0, width: laid.x - row.gap, height: tallest } }

-- | Lays a row out, then stretches x so the row is always 100 wide (as
-- | `treeSized` does): apart, within and kept can all hold, but it is not
-- | homogeneous.
rowStretchedTo100 :: Row -> Laid Size
rowStretchedTo100 row =
  let
    own = rowInOwnUnits row
    stretch = 100.0 / own.extent.width
  in
    { nodes: map (\placed -> placed { box = placed.box { x = placed.box.x * stretch } }) own.nodes
    , extent: own.extent { width = 100.0 }
    }

row :: Row
row = { sizes: [ unit10, { width: 20.0, height: 6.0 }, unit10 ], gap: 4.0 }

checkChecks :: Array Check
checkChecks =
  [ lawful "checks: a lawful Laid passes apart" (apart lawfulLaid)
  , lawful "checks: a lawful Laid passes within" (within lawfulLaid)
  , lawful "checks: a lawful Laid passes kept" (kept identity lawfulLaid)
  , lawful "checks: a lawful layout passes homogeneous" (homogeneous scaleRow rowInOwnUnits 3.0 row)
  , catches "checks: apart catches an overlap" Apart (apart overlapping <> within overlapping <> kept identity overlapping)
  , catches "checks: within catches a box outside the extent" Within (apart hanging <> within hanging <> kept identity hanging)
  , catches "checks: kept catches a box not its node's size" Kept (apart resized <> within resized <> kept identity resized)
  , lawful "checks: the stretched row is apart, within and kept"
      (let laid = rowStretchedTo100 row in apart laid <> within laid <> kept identity laid)
  , catches "checks: homogeneous catches a layout stretched to a width" Homogeneous (homogeneous scaleRow rowStretchedTo100 3.0 row)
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
    [ holds "treeSized: outermost centres land on ±size.width / 2"
        (abs ((outermost wide).least + 150.0) < epsilon && abs ((outermost wide).most - 150.0) < epsilon)
    , holds "treeSized: a narrow size.width makes neighbours overlap" (any (_ < 0.0) (siblingGaps wide))
    , holds "treeSized: a taller layer below can overlap the layer above" (any (_ < 0.0) (layerGaps (stretched tallBelow 100.0)))
    , holds "treeSized: subtrees meeting below a narrow sibling are spaced as if they did not meet"
        (layerOne (stretched reachUnder 100.0) == layerOne (stretched reachUnderBare 100.0))
    , holds "treeSizedNatural: and here they are pushed apart"
        (layerOne (laidOut reachUnder).nodes /= layerOne (laidOut reachUnderBare).nodes)
    ]
  where
  layerOne nodes = map _.x (Array.filter (\node -> node.depth == 1) nodes)

allChecks :: Array Check
allChecks = checkChecks <> Array.concatMap checksFor trees <> treeSizedAsDocumented

treeSizedNaturalTestCount :: Int
treeSizedNaturalTestCount = Array.length allChecks

runTreeSizedNaturalTests :: Effect Int
runTreeSizedNaturalTests = do
  log "\n=== Tree (natural, size-aware) ==="
  failures <- Array.foldM
    ( \failed check ->
        if Array.null check.problems then do
          log ("  ✓ " <> check.name)
          pure failed
        else do
          log ("  ✗ " <> check.name)
          for_ check.problems \problem -> log ("      " <> problem)
          pure (failed + 1)
    )
    0
    allChecks
  pure failures
