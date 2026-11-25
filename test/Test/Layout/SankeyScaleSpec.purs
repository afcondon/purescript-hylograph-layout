-- | Test.Layout.SankeyScaleSpec
-- |
-- | The Sankey layout on graphs of the size real pictures have (a package
-- | graph: some hundreds of nodes, 677 links, cycles among them), and on
-- | graphs that are nothing but a cycle. Through 0.6.0 such a graph took
-- | some 20 s, and one with cycles and long links overflowed the stack.
-- |
-- | The cycle policy held here is the layout's own (see
-- | `DataViz.Layout.Sankey.Compute`): a depth-first search from the nodes in
-- | the order the rows first name them, following each node's links in the
-- | same order, sets aside every link that returns to a node still on the
-- | search's path. d3-sankey has no such policy (it throws on a cycle).
module Test.Layout.SankeyScaleSpec
  ( runSankeyScaleTests
  , generated
  , withReturns
  , sankeyScaleTestCount
  ) where

import Prelude

import Data.Argonaut.Core (Json, fromArray, fromNumber, fromObject, fromString, stringify)
import Data.Array as Array
import Data.Foldable (all)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number (floor, isFinite)
import Data.Tuple.Nested ((/\))
import DataViz.Layout.Sankey.BackEdge (backEdges)
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)
import DataViz.Layout.Sankey.Lanes (computeLayoutWithLanes)
import DataViz.Layout.Sankey.Types (Alignment(..), LinkCSVRow, LinkID(..), NodeID(..), SankeyConfig, SankeyLink, SankeyNode, defaultSankeyConfig)
import DataViz.Layout.Sankey.Whole (Sizing(..), WholeLayout, WholeOptions, computeWholeLayout)
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as FO
import Test.Golden.Util (GoldenResult(..), assertGolden)

foreign import milliseconds :: Effect Number

sankeyScaleTestCount :: Int
sankeyScaleTestCount = 9

-- | `count` rows among `nodes` nodes, from a seeded generator (Park and
-- | Miller's), so every run sees the same graph. `cyclic`: a link may run
-- | either way, or from a node to itself; otherwise only from a lower number
-- | to a higher, so the graph has no cycle.
generated :: Boolean -> Int -> Int -> Number -> Array LinkCSVRow
generated cyclic nodes count seed0 = go seed0 []
  where
  modulus = 2147483647.0
  next seed = let product = seed * 16807.0 in product - modulus * floor (product / modulus)
  pick seed = Int.floor (seed / modulus * Int.toNumber nodes)
  go seed rows
    | Array.length rows >= count = rows
    | otherwise =
        let
          s1 = next seed
          s2 = next s1
          s3 = next s2
          a = pick s1
          b = pick s2
          value = 1.0 + floor (s3 / modulus * 5.0)
          name i = "p" <> show i
        in
          if cyclic then go s3 (Array.snoc rows { s: name a, t: name b, v: value })
          else if a == b then go s3 rows
          else go s3 (Array.snoc rows { s: name (min a b), t: name (max a b), v: value })

-- | A package graph's shape: links from lower numbers to higher, with one
-- | in every `every` turned round, so that some close cycles.
withReturns :: Int -> Array LinkCSVRow -> Array LinkCSVRow
withReturns every = Array.mapWithIndex \i row -> if i `mod` every == 0 then row { s = row.t, t = row.s } else row

-- | A ring of `n` nodes: each to the next, the last back to the first.
ring :: Int -> Array LinkCSVRow
ring n = Array.range 0 (n - 1) <#> \i -> { s: "r" <> show i, t: "r" <> show ((i + 1) `mod` n), v: 1.0 }

leftAligned :: SankeyConfig
leftAligned = (defaultSankeyConfig 900.0 500.0)
  { alignment = Left
  , nodeWidth = 40.0
  , nodePadding = 14.0
  , extent = { x0: 0.0, y0: 0.0, x1: 900.0, y1: 500.0 }
  }

-- | As `hylograph-flow-render`'s Sankey engine asks for it.
atScale :: WholeOptions
atScale =
  { sizing: AtScale { pixelsPerUnit: 4.0, columnPitch: 120.0 }
  , backEdges: { margin: 10.0, gap: 5.0, reach: 20.0 }
  , shelf: { margin: 20.0, minimumColumns: 4, columnPitch: 120.0, nodeHeight: 10.0, rowGap: 10.0 }
  }

whole :: Array LinkCSVRow -> WholeLayout
whole rows = computeWholeLayout atScale (\_ _ -> true) [] rows leftAligned

-- | Every link drawn forward goes forward, every box is finite, and every
-- | row is drawn: forward, or set aside as a back-edge.
sound :: Array LinkCSVRow -> WholeLayout -> Boolean
sound rows laid =
  all forward segments
    && all finiteBox boxes
    && all (\l -> all isFinite [ l.y0, l.y1, l.width ]) segments
    && Array.length (Array.filter (not <<< Array.null <<< _.segments) laid.routes) + Array.length laid.backEdges == Array.length rows
  where
  boxes = laid.nodes <> laid.waypoints
  layerOf = Map.fromFoldable (boxes <#> \n -> n.index /\ n.layer)
  segments = Array.concatMap _.segments laid.routes
  forward l = case Map.lookup l.sourceIndex layerOf, Map.lookup l.targetIndex layerOf of
    Just a, Just b -> a < b
    _, _ -> false
  finiteBox n = all isFinite [ n.x0, n.y0, n.x1, n.y1 ] && n.y1 >= n.y0

timed :: forall a. (Unit -> a) -> Effect { result :: a, ms :: Number }
timed f = do
  start <- milliseconds
  let result = f unit
  end <- milliseconds
  pure { result, ms: end - start }

nodeJson :: SankeyNode -> Json
nodeJson node = fromObject $ FO.fromFoldable
  [ "name" /\ fromString node.name
  , "x0" /\ fromNumber node.x0
  , "y0" /\ fromNumber node.y0
  , "x1" /\ fromNumber node.x1
  , "y1" /\ fromNumber node.y1
  , "value" /\ fromNumber node.value
  , "layer" /\ fromNumber (Int.toNumber node.layer)
  , "index" /\ (case node.index of NodeID i -> fromNumber (Int.toNumber i))
  , "color" /\ fromString node.color
  ]

linkJson :: SankeyLink -> Json
linkJson link = fromObject $ FO.fromFoldable
  [ "sourceIndex" /\ (case link.sourceIndex of NodeID i -> fromNumber (Int.toNumber i))
  , "targetIndex" /\ (case link.targetIndex of NodeID i -> fromNumber (Int.toNumber i))
  , "width" /\ fromNumber link.width
  , "y0" /\ fromNumber link.y0
  , "y1" /\ fromNumber link.y1
  , "color" /\ fromString link.color
  , "index" /\ (case link.index of LinkID i -> fromNumber (Int.toNumber i))
  ]

-- | A generated graph with cycles and long links, at full precision, laid
-- | out three ways. Written by 0.6.0, before the layout was made fast: the
-- | speed must not move a node.
medium :: Json
medium = fromObject $ FO.fromFoldable
  [ "plain" /\ result (computeLayoutWithConfig rows (defaultSankeyConfig 1000.0 800.0))
  , "left" /\ result (computeLayoutWithConfig rows leftAligned { iterations = 10 })
  , "lanes" /\ lanes
  ]
  where
  rows = generated true 40 90 7.0
  result r = fromObject $ FO.fromFoldable
    [ "nodes" /\ fromArray (map nodeJson r.nodes)
    , "links" /\ fromArray (map linkJson r.links)
    , "backEdges" /\ fromArray (map linkJson (r.cycleAnalysis.endCycles <> r.cycleAnalysis.interiorCycles))
    ]
  laid = computeLayoutWithLanes (\i _ -> i `mod` 3 /= 0) rows leftAligned
  lanes = fromObject $ FO.fromFoldable
    [ "nodes" /\ fromArray (map nodeJson (laid.nodes <> laid.waypoints))
    , "routes" /\ fromArray (laid.routes <#> \r -> fromArray (map linkJson r.segments))
    , "backEdges" /\ fromArray (laid.backEdges <#> \e -> fromArray (map fromNumber [ Int.toNumber e.index, e.width, e.y0, e.y1 ]))
    ]

runSankeyScaleTests :: Effect Int
runSankeyScaleTests = do
  log "\n=== Sankey: cycles and size ==="

  golden <- assertGolden "sankey-generated-cyclic-full-precision.golden.json" (stringify medium)
  goldenFailure <- report "a generated graph with cycles and lanes is laid out as 0.6.0 laid it out, to full precision" (passed golden)

  -- A graph that is one cycle has no node without a link in: the search
  -- starts from the node named first.
  let
    triangle = computeLayoutWithConfig [ { s: "A", t: "B", v: 1.0 }, { s: "B", t: "C", v: 1.0 }, { s: "C", t: "A", v: 1.0 } ] leftAligned
    rotated = computeLayoutWithConfig [ { s: "B", t: "C", v: 1.0 }, { s: "C", t: "A", v: 1.0 }, { s: "A", t: "B", v: 1.0 } ] leftAligned
    identities result = backEdges result <#> \e -> e.source <> ">" <> e.target
    layers result = result.nodes <#> \n -> n.name /\ n.layer
  sourcelessFailure <- report "a graph that is one cycle: the link back to the node named first is set aside, and the rest go forward"
    ( identities triangle == [ "C>A" ] && layers triangle == [ "A" /\ 0, "B" /\ 1, "C" /\ 2 ]
        && identities rotated == [ "A>B" ] && layers rotated == [ "B" /\ 0, "C" /\ 1, "A" /\ 2 ]
    )

  let long = ring 3000
  longRing <- timed \_ -> whole long
  ringFailure <- report "a ring of 3,000 nodes: one link set aside, 3,000 columns, no stack overflow"
    ( sound long longRing.result
        && map _.backEdge.index longRing.result.backEdges == [ 2999 ]
        && Array.length longRing.result.nodes == 3000
    )
  log $ "    ring of 3,000: " <> show longRing.ms <> " ms"

  -- Links every which way: a deep graph, so long links and some 11,000
  -- waypoints. Held to soundness, not to time.
  let tangledRows = generated true 300 677 42.0
  tangled <- timed \_ -> whole tangledRows
  tangledFailure <- report "677 links every which way, with lanes: no stack overflow, every link drawn, forward ones forward"
    (sound tangledRows tangled.result && not (Array.null tangled.result.backEdges) && not (Array.null tangled.result.waypoints))
  log $ "    677 links every which way: " <> show tangled.ms <> " ms (" <> show (Array.length tangled.result.waypoints) <> " waypoints)"

  let
    acyclicRows = generated false 300 677 42.0
    cyclicRows = withReturns 25 acyclicRows
  cyclic <- timed \_ -> whole cyclicRows
  cyclicFailure <- report "677 links, one in 25 turned back, with lanes: every link drawn, forward ones forward"
    (sound cyclicRows cyclic.result && not (Array.null cyclic.result.backEdges))
  acyclic <- timed \_ -> whole acyclicRows
  acyclicFailure <- report "677 links, no cycle, with lanes: every link drawn forward"
    (sound acyclicRows acyclic.result && Array.null acyclic.result.backEdges)
  log $ "    677 links, some turned back: " <> show cyclic.ms <> " ms (" <> show (Array.length cyclic.result.waypoints) <> " waypoints, " <> show (Array.length cyclic.result.backEdges) <> " back-edges); none: " <> show acyclic.ms <> " ms (" <> show (Array.length acyclic.result.waypoints) <> " waypoints)"
  -- (on the MBP, 2026-11-25: about 0.35 s without cycles, 0.85 s with,
  -- where 0.6.0 took 29 s without and overflowed the stack with; the one
  -- with cycles has three times the waypoints, as its links turned back
  -- make the graph deeper)
  cyclicSpeedFailure <- report "677 links with cycles, laid out whole in under two seconds" (cyclic.ms < 2000.0)
  acyclicSpeedFailure <- report "677 links without cycles, laid out whole in under a second" (acyclic.ms < 1000.0)
  ringSpeedFailure <- report "a ring of 3,000 nodes, laid out whole in under five seconds" (longRing.ms < 5000.0)

  let
    failures = Array.length $ Array.filter identity
      [ goldenFailure, sourcelessFailure, ringFailure, tangledFailure, cyclicFailure, acyclicFailure, cyclicSpeedFailure, acyclicSpeedFailure, ringSpeedFailure ]
  log $ "\nSankey scale tests: " <> show (sankeyScaleTestCount - failures) <> "/" <> show sankeyScaleTestCount <> " passed"
  pure failures
  where
  passed = case _ of
    GoldenMismatch _ _ -> false
    GoldenMatch -> true
    GoldenCreated -> true

-- | Logs the outcome; `true` is a failure.
report :: String -> Boolean -> Effect Boolean
report name ok = do
  log $ (if ok then "  PASS: " else "  FAIL: ") <> name
  pure (not ok)
