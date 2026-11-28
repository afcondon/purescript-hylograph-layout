-- | Test.Layout.AbacusSpec
-- |
-- | The abacus diagram, held to its laws: how many units a node has, how
-- | they are shared between kinds, that nothing overlaps, and that the
-- | columns, the order and the links that turn back are the Sankey's.
-- |
-- | Each law is checked on every case below: four written by hand (a flow
-- | with no cycle, one with a cycle, one with links from a node to itself,
-- | one of no quantity at all) and sixty made by a fixed generator, which
-- | makes cycles, self-links, parallel links and links of nothing freely;
-- | each at several worths, line lengths and tallies.
module Test.Layout.AbacusSpec
  ( runAbacusTests
  , abacusTestCount
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, pow)
import Data.Number as Number
import Data.Set as Set
import Data.Tuple (Tuple(..))
import DataViz.Layout.Abacus (AbacusConfig, AbacusLayout, AbacusLink, AbacusNode, Tally(..), UnitMark(..), UnitWorth(..), WireCourse(..), computeLayout, defaultAbacusConfig, kindedBy, niceWorth, niceWorthFor, ofOneKind, throughput, turnsBack, unitMarks, wirePath, worthOf)
import DataViz.Layout.Sankey.BackEdge (backEdges)
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)
import Effect (Effect)
import Effect.Console (log)

abacusTestCount :: Int
abacusTestCount = 16

-- ============================================================================
-- Cases
-- ============================================================================

-- | What flows, in the cases written by hand.
data Kind = Heat | Power | Loss

derive instance eqKind :: Eq Kind
derive instance ordKind :: Ord Kind

link :: forall kind. String -> String -> Number -> kind -> AbacusLink kind
link s t v kind = { s, t, v, kind }

-- | No cycle: two sources, a carrier, three ends; two kinds into one node.
acyclic :: Array (AbacusLink Kind)
acyclic =
  [ link "Sun" "Array" 26.0 Power
  , link "Array" "House" 21.4 Power
  , link "Array" "Surroundings" 4.6 Loss
  , link "Air" "Pump" 12.3 Heat
  , link "House" "Pump" 4.2 Power
  , link "Pump" "Rooms" 15.9 Heat
  , link "Pump" "Surroundings" 0.6 Loss
  , link "House" "Appliances" 17.2 Power
  ]

-- | The gallery's circular economy: recycled material returns to the start.
cyclic :: Array (AbacusLink Kind)
cyclic = map (\row -> link row.s row.t row.v Power)
  [ { s: "Raw Material", t: "Manufacturing", v: 50.0 }
  , { s: "Manufacturing", t: "Distribution", v: 45.0 }
  , { s: "Manufacturing", t: "Scrap", v: 5.0 }
  , { s: "Distribution", t: "Consumer", v: 40.0 }
  , { s: "Distribution", t: "Waste", v: 5.0 }
  , { s: "Consumer", t: "Disposal", v: 15.0 }
  , { s: "Consumer", t: "Collection", v: 25.0 }
  , { s: "Collection", t: "Recycling", v: 20.0 }
  , { s: "Collection", t: "Waste", v: 5.0 }
  , { s: "Recycling", t: "Raw Material", v: 18.0 }
  , { s: "Scrap", t: "Recycling", v: 4.0 }
  ]

-- | A loss that feeds itself (B), and a node that only a link to itself
-- | mentions (Alone).
selfLinked :: Array (AbacusLink Kind)
selfLinked =
  [ link "A" "B" 30.0 Power
  , link "B" "B" 6.0 Loss
  , link "B" "C" 30.0 Power
  , link "Alone" "Alone" 3.0 Heat
  ]

-- | Links that carry nothing, one of them below nothing.
nothing :: Array (AbacusLink Kind)
nothing =
  [ link "A" "B" 0.0 Power
  , link "B" "C" (-4.0) Heat
  ]

-- | A fixed sequence of numbers below 65537, for making cases.
next :: Int -> Int
next seed = (seed * 75 + 74) `mod` 65537

-- | A case from a seed: up to twelve nodes, up to thirty links between any
-- | two of them (so cycles, self-links and parallel links), of four kinds,
-- | a fifth of the links carrying nothing and a fifth very little.
generated :: Int -> Array (AbacusLink Int)
generated seed = (Array.foldl step { seed: next (seed * 7 + 1), links: [] } (Array.range 1 count)).links
  where
  nodeCount = 2 + seed `mod` 11
  count = 1 + (seed * 13) `mod` 30
  step acc _ =
    let
      a = next acc.seed
      b = next a
      c = next b
      d = next c
      carried = case c `mod` 5 of
        0 -> 0.0
        1 -> toNumber (c `mod` 97) / 100.0
        _ -> toNumber (c `mod` 9000) / 37.0
    in
      { seed: d
      , links: Array.snoc acc.links (link ("n" <> show (a `mod` nodeCount)) ("n" <> show (b `mod` nodeCount)) carried (d `mod` 4))
      }

-- | The ways each case is laid out.
configs :: forall kind. Ord kind => Array (AbacusLink kind) -> Array AbacusConfig
configs links =
  [ defaultAbacusConfig (niceWorthFor 40 links)
  , (defaultAbacusConfig (niceWorthFor 150 links)) { tally = TalliedBy { every: 5, gap: 2.0 }, labelRoom = { above: 14.0, below: 11.0 } }
  , (defaultAbacusConfig (UnitWorth 1.0)) { unitsPerLine = 7, unitSize = 3.0, unitGap = 0.5, nodeMinWidth = const 40.0 }
  , (defaultAbacusConfig (UnitWorth 1000.0)) { tally = TalliedBy { every: 10, gap: 3.0 } }
  ]

-- | A law that speaks of one layout, tried on every case at every config.
everywhere :: (forall kind. Ord kind => Array (AbacusLink kind) -> AbacusConfig -> AbacusLayout kind -> Boolean) -> Boolean
everywhere law =
  all (holds law) [ acyclic, cyclic, selfLinked, nothing ]
    && all (\seed -> holds law (generated seed)) (Array.range 1 60)

holds :: forall kind. Ord kind => (forall k. Ord k => Array (AbacusLink k) -> AbacusConfig -> AbacusLayout k -> Boolean) -> Array (AbacusLink kind) -> Boolean
holds law links = all (\config -> law links config (computeLayout links config)) (configs links)

-- ============================================================================
-- What the laws are stated in
-- ============================================================================

near :: Number -> Number -> Boolean
near a b = abs (a - b) < 1.0e-6

-- | A node's total, worked out from the links alone.
totalOf :: forall kind. Array (AbacusLink kind) -> String -> Number
totalOf links name = max (sum (map quantity (Array.filter (\l -> l.t == name) links))) (sum (map quantity (Array.filter (\l -> l.s == name) links)))

quantity :: forall kind. AbacusLink kind -> Number
quantity l = max 0.0 l.v

isWhole :: forall kind. UnitMark kind -> Boolean
isWhole = case _ of
  Whole _ -> true
  _ -> false

-- | How many of a node's units are whole units of `kind`.
wholeOf :: forall kind. Eq kind => kind -> AbacusNode kind -> Int
wholeOf kind node = Array.length (Array.filter (\unit -> unit.mark == Whole kind) node.units)

type Box = { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number }

apart :: Box -> Box -> Boolean
apart a b = a.x1 <= b.x0 + 1.0e-9 || b.x1 <= a.x0 + 1.0e-9 || a.y1 <= b.y0 + 1.0e-9 || b.y1 <= a.y0 + 1.0e-9

inside :: Box -> Box -> Boolean
inside inner outer = inner.x0 >= outer.x0 - 1.0e-9 && inner.y0 >= outer.y0 - 1.0e-9 && inner.x1 <= outer.x1 + 1.0e-9 && inner.y1 <= outer.y1 + 1.0e-9

boxOfUnit :: forall r. { x :: Number, y :: Number, size :: Number | r } -> Box
boxOfUnit unit = { x0: unit.x, y0: unit.y, x1: unit.x + unit.size, y1: unit.y + unit.size }

boxOfNode :: forall r. { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number | r } -> Box
boxOfNode node = { x0: node.x0, y0: node.y0, x1: node.x1, y1: node.y1 }

-- | Every two different members of `boxes` are apart.
allApart :: Array Box -> Boolean
allApart boxes = all identity do
  Tuple i a <- Array.mapWithIndex Tuple boxes
  Tuple j b <- Array.mapWithIndex Tuple boxes
  if i < j then [ apart a b ] else []

-- | 1, 2 or 5 times a power of ten.
isNice :: Number -> Boolean
isNice worth = any (\step -> near (mantissa / step) 1.0) [ 1.0, 2.0, 5.0, 10.0 ]
  where
  mantissa = worth / pow 10.0 (toNumber (floor (Number.log worth / Number.log 10.0 + 1.0e-9)))

-- | The nice worth next below a nice worth.
nextBelow :: Number -> Number
nextBelow worth = fromMaybe (worth / 2.0) (Array.find isNice [ worth / 2.0, worth / 2.5 ])

-- ============================================================================
-- The laws
-- ============================================================================

runAbacusTests :: Effect Int
runAbacusTests = do
  log "\n=== Abacus: counted units on a Sankey's graph ==="

  -- 1
  totalFailure <- report "a node's total is the larger of what comes in and what goes out; there is one node for each name"
    ( everywhere \links _ laid ->
        Array.sort (map _.name laid.nodes) == Array.sort (Array.nub (links >>= \l -> [ l.s, l.t ]))
          && all (\node -> near node.total (totalOf links node.name)) laid.nodes
    )

  -- 2
  countFailure <- report "units: nothing is one Empty; less than one unit is one Part; otherwise round (total / worth), all Whole"
    ( everywhere \_ config laid -> laid.nodes # all \node ->
        let
          exact = node.total / worthOf config.worth
        in
          if node.total == 0.0 then map _.mark node.units == [ Empty ]
          else if exact < 1.0 then case map _.mark node.units of
            [ Part _ ] -> true
            _ -> false
          else Array.length node.units == round exact && all (isWhole <<< _.mark) node.units
    )

  -- 3
  shareFailure <- report "kinds: each has the floor of its share or one more, and they sum to the node's units"
    ( everywhere \links config laid -> throughput links # all \through ->
        case Array.find (\node -> node.name == through.name) laid.nodes of
          Nothing -> false
          Just node | through.total / worthOf config.worth < 1.0 -> all (not <<< isWhole <<< _.mark) node.units
          Just node ->
            let
              given = through.byKind <#> \share ->
                { units: wholeOf share.kind node, lower: floor (share.quantity / worthOf config.worth) }
            in
              all (\kind -> kind.units == kind.lower || kind.units == kind.lower + 1) given
                && sum (map _.units given) == Array.length node.units
    )

  -- 4
  remainderFailure <- report "kinds: a unit left over goes to no kind with a smaller remainder than one that went without"
    ( everywhere \links config laid -> throughput links # all \through ->
        case Array.find (\node -> node.name == through.name) laid.nodes of
          Nothing -> false
          Just _ | through.total / worthOf config.worth < 1.0 -> true
          Just node ->
            let
              given = through.byKind <#> \share ->
                let exact = share.quantity / worthOf config.worth
                in { favoured: wholeOf share.kind node > floor exact, rest: exact - toNumber (floor exact) }
              favoured = Array.filter _.favoured given
              without = Array.filter (not <<< _.favoured) given
            in
              all (\a -> all (\b -> a.rest >= b.rest - 1.0e-9) without) favoured
    )

  -- 5
  let
    worked = unitMarks (UnitWorth 1.0)
      [ { kind: Power, quantity: 2.6 }, { kind: Heat, quantity: 1.7 }, { kind: Loss, quantity: 0.7 } ]
  workedFailure <- report "worked by hand: 2.6, 1.7 and 0.7 at 1 a unit are 2, 2 and 1; 2.5 is 3 units; 0.9 is a Part; 0 is Empty"
    ( worked == [ Whole Power, Whole Power, Whole Heat, Whole Heat, Whole Loss ]
        && unitMarks (UnitWorth 1.0) [ { kind: Power, quantity: 2.5 } ] == [ Whole Power, Whole Power, Whole Power ]
        && unitMarks (UnitWorth 1.0) [ { kind: Heat, quantity: 0.5 }, { kind: Loss, quantity: 0.4 } ] == [ Part Heat ]
        && unitMarks (UnitWorth 1.0) ([] :: Array { kind :: Kind, quantity :: Number }) == [ Empty ]
        && unitMarks (UnitWorth 5.0) [ { kind: Power, quantity: 0.0 } ] == [ Empty ]
        -- a worth that cannot be divided by is taken as 1
        && unitMarks (UnitWorth 0.0) [ { kind: Power, quantity: 3.0 } ] == [ Whole Power, Whole Power, Whole Power ]
    )

  -- 6
  unitsApartFailure <- report "no two units of a node overlap"
    (everywhere \_ _ laid -> all (\node -> allApart (map boxOfUnit node.units)) laid.nodes)

  -- 7
  insideFailure <- report "every unit lies inside its node's box, and the box is no larger than its units need"
    ( everywhere \_ _ laid -> laid.nodes # all \node ->
        all (\unit -> boxOfUnit unit `inside` boxOfNode node) node.units
          && any (\unit -> near unit.x node.x0) node.units
          && any (\unit -> near unit.y node.y0) node.units
          && any (\unit -> near (unit.x + unit.size) node.x1) node.units
          && any (\unit -> near (unit.y + unit.size) node.y1) node.units
    )

  -- 8
  nodesApartFailure <- report "no two nodes overlap, and the extent holds every node and every wire"
    ( everywhere \_ _ laid ->
        allApart (map boxOfNode laid.nodes)
          && all (\node -> boxOfNode node `inside` laid.extent) laid.nodes
          && all
            ( \wire -> case wire.course of
                Onward -> true
                TurningBack { under } -> under <= laid.extent.y1 + 1.0e-9 && under >= max wire.from.y wire.to.y
            )
            laid.wires
    )

  -- 9
  gridFailure <- report "ten to a line unless told otherwise; a tally of five leaves its gap after every fifth, across and down"
    ( let
        thirty = [ link "A" "B" 30.0 Power ]
        plain = computeLayout thirty (defaultAbacusConfig (UnitWorth 1.0))
        tallied = computeLayout thirty ((defaultAbacusConfig (UnitWorth 1.0)) { tally = TalliedBy { every: 5, gap: 2.0 }, unitsPerLine = 5 })
        unitsOf laid = fromMaybe [] (map _.units (Array.head laid.nodes))
        place laid n = map (\unit -> [ unit.x, unit.y ]) (Array.index (unitsOf laid) n)
      in
        place plain 9 == Just [ 45.0, 0.0 ] && place plain 10 == Just [ 0.0, 5.0 ] && place plain 29 == Just [ 45.0, 10.0 ]
          && place tallied 4 == Just [ 20.0, 0.0 ]
          && place tallied 5 == Just [ 0.0, 5.0 ]
          -- the sixth line is the first of the second group of five lines
          && place tallied 25 == Just [ 0.0, 27.0 ]
    )

  -- 10
  sankeyFailure <- report "the columns, and the order down each, are the Sankey's of the same rows"
    ( everywhere \links config laid ->
        let
          sankey = computeLayoutWithConfig (links <#> \l -> { s: l.s, t: l.t, v: quantity l }) config.sankey
          down :: forall r. Array { name :: String, layer :: Int, y0 :: Number | r } -> Array (Array String)
          down nodes = Array.nub (Array.sort (map _.layer nodes)) <#> \layer ->
            map _.name (Array.sortWith _.y0 (Array.filter (\node -> node.layer == layer) nodes))
        in
          map _.name laid.nodes == map _.name sankey.nodes && down laid.nodes == down sankey.nodes
    )

  -- 11
  wireFailure <- report "one wire for each pair of different nodes that links of a quantity join, of the kind of the largest of them"
    ( everywhere \links _ laid ->
        let
          joining = Array.filter (\l -> l.s /= l.t && quantity l > 0.0) links
          pairs = Array.nub (map (\l -> Tuple l.s l.t) joining)
        in
          map (\wire -> Tuple wire.source wire.target) laid.wires == pairs
            && all
              ( \wire ->
                  let
                    between = Array.filter (\l -> l.s == wire.source && l.t == wire.target) joining
                    most = Array.foldl (\acc l -> max acc (quantity l)) 0.0 between
                  in
                    any (\l -> l.kind == wire.kind && quantity l == most) between
                      && Array.length wire.links == Array.length between
              )
              laid.wires
    )

  -- 12
  acyclicFailure <- report "with no cycle no wire turns back, and every wire runs from left to right"
    ( holds (\_ _ laid -> not (Array.null laid.wires) && all (\wire -> not (turnsBack wire) && wire.from.x < wire.to.x) laid.wires) acyclic
        && holds (\_ _ laid -> all (not <<< turnsBack) laid.wires) (ofOneKind [ { s: "A", t: "B", v: 3.0 }, { s: "A", t: "C", v: 2.0 }, { s: "B", t: "C", v: 1.0 } ])
    )

  -- 13
  cyclicFailure <- report "with a cycle the layout ends, and the wires that turn back are the links the Sankey set aside"
    ( holds (\_ _ laid -> map (\wire -> Tuple wire.source wire.target) (Array.filter turnsBack laid.wires) == [ Tuple "Recycling" "Raw Material" ]) cyclic
        -- a graph that is nothing but a cycle
        && holds (\_ _ laid -> Array.length (Array.filter turnsBack laid.wires) == 1 && Array.length laid.wires == 3)
          (ofOneKind [ { s: "A", t: "B", v: 3.0 }, { s: "B", t: "C", v: 3.0 }, { s: "C", t: "A", v: 3.0 } ])
        && everywhere \links config laid ->
          let
            sankey = computeLayoutWithConfig (links <#> \l -> { s: l.s, t: l.t, v: quantity l }) config.sankey
            setAside = Set.fromFoldable (map _.index (backEdges sankey))
          in
            all (\wire -> turnsBack wire == any (\place -> Set.member place setAside) wire.links) laid.wires
    )

  -- 14
  selfFailure <- report "a link from a node to itself is a mark on the node and no wire; a node only such a link names is still a node"
    ( holds
        ( \_ _ laid ->
            map _.name (Array.filter _.returnsToItself laid.nodes) == [ "B", "Alone" ]
              && map (\wire -> Tuple wire.source wire.target) laid.wires == [ Tuple "A" "B", Tuple "B" "C" ]
        )
        selfLinked
        && everywhere \links _ laid ->
          all (\wire -> wire.source /= wire.target) laid.wires
            && all (\node -> node.returnsToItself == any (\l -> l.s == node.name && l.t == node.name && quantity l > 0.0) links) laid.nodes
    )

  -- 15
  niceFailure <- report "niceWorth is 1, 2 or 5 times a power of ten, keeps the largest at or under N units, and no finer worth would"
    ( all identity do
        largest <- [ 0.003, 0.04, 0.5, 1.0, 7.0, 39.9, 40.0, 40.1, 337.0, 1000.0, 86543.2, 4.0e9 ]
        most <- [ 1, 10, 40, 60, 250 ]
        let worth = worthOf (niceWorth most largest)
        pure
          ( isNice worth
              && largest / worth <= toNumber most
              && round (largest / worth) <= most
              && largest / nextBelow worth > toNumber most
          )
        && niceWorth 40 337.0 == UnitWorth 10.0
        && niceWorth 40 0.0 == UnitWorth 1.0
        && everywhere \links _ _ ->
          all (\node -> Array.length node.units <= 25) (computeLayout links (defaultAbacusConfig (niceWorthFor 25 links))).nodes
    )

  -- 16
  nothingFailure <- report "links of no quantity: their nodes are Empty and unjoined; a wire's line starts and ends at its two ends"
    ( holds (\_ _ laid -> Array.null laid.wires && all (\node -> map _.mark node.units == [ Empty ]) laid.nodes && Array.length laid.nodes == 3) nothing
        && map wirePath (computeLayout (kindedBy _.s [ { s: "A", t: "B", v: 30.0 } ]) (defaultAbacusConfig (UnitWorth 1.0))).wires
          == [ "M49,7 C59,7 59,7 69,7" ]
    )

  let
    failures = Array.length $ Array.filter identity
      [ totalFailure, countFailure, shareFailure, remainderFailure, workedFailure, unitsApartFailure, insideFailure, nodesApartFailure
      , gridFailure, sankeyFailure, wireFailure, acyclicFailure, cyclicFailure, selfFailure, niceFailure, nothingFailure
      ]
  log $ "\nAbacus tests: " <> show (abacusTestCount - failures) <> "/" <> show abacusTestCount <> " passed"
  pure failures

-- | Logs the outcome; `true` is a failure.
report :: String -> Boolean -> Effect Boolean
report name ok = do
  log $ (if ok then "  PASS: " else "  FAIL: ") <> name
  pure (not ok)
