-- | Test.Layout.AbacusSpec
-- |
-- | The abacus diagram, held to its laws: how many units a node has, how
-- | they are shared between kinds, that nothing overlaps, that the columns,
-- | the order and the links that turn back are the Sankey's, and that a
-- | wire which passes over a column runs through no node.
-- |
-- | Each law is checked on every case below: four written by hand (a flow
-- | with no cycle, one with a cycle, one with links from a node to itself,
-- | one of no quantity at all) and sixty made by a fixed generator, which
-- | makes cycles, self-links, parallel links and links of nothing freely;
-- | each at several worths, line lengths, tallies, compositions and with
-- | and without lanes.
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
import DataViz.Layout.Abacus (AbacusConfig, AbacusLayout, AbacusLink, AbacusNode, Composition(..), Lanes(..), Origin(..), Point, Tally(..), UnitMark(..), UnitWorth(..), WireCourse(..), WireSegment(..), computeLayout, defaultAbacusConfig, kindedBy, niceWorth, niceWorthFor, ofOneKind, throughput, turnsBack, unitMarks, wirePath, wireSegments, worthOf)
import DataViz.Layout.Sankey.BackEdge (backEdges)
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)
import Effect (Effect)
import Effect.Console (log)

abacusTestCount :: Int
abacusTestCount = 23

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
  , (defaultAbacusConfig (niceWorthFor 150 links))
      { tally = TalliedBy { every: 5, gap: 2.0 }, labelRoom = { above: 14.0, below: 11.0 }, nodeMinWidth = const 60.0, composition = IncomingScaled }
  , (defaultAbacusConfig (UnitWorth 1.0))
      { unitsPerLine = 7, unitSize = 3.0, unitGap = 0.5, nodeMinWidth = const 40.0, composition = LargerSide, lanes = WithoutLanes }
  , (defaultAbacusConfig (UnitWorth 1000.0)) { tally = TalliedBy { every: 10, gap: 3.0 }, lanes = WithLanes { gap: 10.0 } }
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
  Whole _ _ -> true
  _ -> false

-- | How many of a node's units are whole units of `kind`, carried or arising.
wholeOf :: forall kind. Eq kind => Origin -> kind -> AbacusNode kind -> Int
wholeOf origin kind node = Array.length (Array.filter (\unit -> unit.mark == Whole origin kind) node.units)

isArising :: forall kind. UnitMark kind -> Boolean
isArising = case _ of
  Whole Arising _ -> true
  Part Arising _ -> true
  _ -> false

isCarried :: forall kind. UnitMark kind -> Boolean
isCarried = case _ of
  Whole Carried _ -> true
  Part Carried _ -> true
  _ -> false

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

-- | What comes into and goes out of a node, in all and of one kind.
type Sides = { cameIn :: Number, wentOut :: Number, inOfKind :: Number, outOfKind :: Number }

sidesOf :: forall kind. Eq kind => Array (AbacusLink kind) -> String -> kind -> Sides
sidesOf links name kind =
  { cameIn: sum (map quantity into)
  , wentOut: sum (map quantity out)
  , inOfKind: sum (map quantity (Array.filter (\l -> l.kind == kind) into))
  , outOfKind: sum (map quantity (Array.filter (\l -> l.kind == kind) out))
  }
  where
  into = Array.filter (\l -> l.t == name) links
  out = Array.filter (\l -> l.s == name) links

-- | How much of a node's total is of one kind and origin: the law, restated.
shareOf :: Composition -> Origin -> Sides -> Number
shareOf composition origin sides = case composition, origin of
  IncomingAndArising, Carried -> sides.inOfKind
  IncomingAndArising, Arising ->
    if sides.wentOut > sides.cameIn then sides.outOfKind * (sides.wentOut - sides.cameIn) / sides.wentOut else 0.0
  IncomingScaled, Carried -> if sides.cameIn > 0.0 then sides.inOfKind * max 1.0 (sides.wentOut / sides.cameIn) else 0.0
  IncomingScaled, Arising -> if sides.cameIn > 0.0 then 0.0 else sides.outOfKind
  LargerSide, Carried ->
    if sides.cameIn >= sides.wentOut then sides.inOfKind
    else if sides.cameIn > 0.0 then sides.outOfKind
    else 0.0
  LargerSide, Arising -> if sides.cameIn >= sides.wentOut || sides.cameIn > 0.0 then 0.0 else sides.outOfKind

-- | Points along a piece of a wire's line, its two ends among them.
alongSegment :: WireSegment -> Array Point
alongSegment segment = Array.range 0 24 <#> \step ->
  let
    t = toNumber step / 24.0
    u = 1.0 - t
  in
    case segment of
      Straight a b -> { x: u * a.x + t * b.x, y: u * a.y + t * b.y }
      Curved a b c d ->
        { x: u * u * u * a.x + 3.0 * u * u * t * b.x + 3.0 * u * t * t * c.x + t * t * t * d.x
        , y: u * u * u * a.y + 3.0 * u * u * t * b.y + 3.0 * u * t * t * c.y + t * t * t * d.y
        }

-- | The point is within the box, and not merely on its edge.
within :: Box -> Point -> Boolean
within box point = point.x > box.x0 + 1.0e-6 && point.x < box.x1 - 1.0e-6 && point.y > box.y0 + 1.0e-6 && point.y < box.y1 - 1.0e-6

-- | What a node keeps wires out of: its box, and its room for a name above
-- | and below, as wide as the node's least width.
keptClear :: forall kind. AbacusConfig -> AbacusNode kind -> Array Box
keptClear config node =
  [ boxOfNode node
  , { x0: node.x0, x1: wide, y0: node.y0 - config.labelRoom.above, y1: node.y0 }
  , { x0: node.x0, x1: wide, y0: node.y1, y1: node.y1 + config.labelRoom.below }
  ]
  where
  wide = node.x0 + max (node.x1 - node.x0) (config.nodeMinWidth node.name)

isLaned :: WireCourse -> Boolean
isLaned = case _ of
  Laned _ -> true
  _ -> false

isOnward :: WireCourse -> Boolean
isOnward = case _ of
  Onward _ -> true
  _ -> false

-- | Two cycles: B back to A, and C back to B.
twiceBack :: Array (AbacusLink Kind)
twiceBack =
  [ link "A" "B" 9.0 Power
  , link "B" "A" 4.0 Heat
  , link "B" "C" 5.0 Power
  , link "C" "B" 2.0 Loss
  ]

-- | A long link over a column: A to C passes the column B stands in.
passingOver :: Array (AbacusLink Kind)
passingOver =
  [ link "A" "B" 20.0 Power
  , link "B" "C" 20.0 Power
  , link "A" "C" 7.0 Heat
  ]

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
            [ Part _ _ ] -> true
            _ -> false
          else Array.length node.units == round exact && all (isWhole <<< _.mark) node.units
    )

  -- 3
  shareFailure <- report "kinds: each has the floor of its share or one more, and they sum to the node's units"
    ( everywhere \links config laid -> throughput config.composition links # all \through ->
        case Array.find (\node -> node.name == through.name) laid.nodes of
          Nothing -> false
          Just node | through.total / worthOf config.worth < 1.0 -> all (not <<< isWhole <<< _.mark) node.units
          Just node ->
            let
              given = through.byKind <#> \share ->
                { units: wholeOf share.origin share.kind node, lower: floor (share.quantity / worthOf config.worth) }
            in
              all (\kind -> kind.units == kind.lower || kind.units == kind.lower + 1) given
                && sum (map _.units given) == Array.length node.units
    )

  -- 4
  remainderFailure <- report "kinds: a unit left over goes to no kind with a smaller remainder than one that went without"
    ( everywhere \links config laid -> throughput config.composition links # all \through ->
        case Array.find (\node -> node.name == through.name) laid.nodes of
          Nothing -> false
          Just _ | through.total / worthOf config.worth < 1.0 -> true
          Just node ->
            let
              given = through.byKind <#> \share ->
                let exact = share.quantity / worthOf config.worth
                in { favoured: wholeOf share.origin share.kind node > floor exact, rest: exact - toNumber (floor exact) }
              favoured = Array.filter _.favoured given
              without = Array.filter (not <<< _.favoured) given
            in
              all (\a -> all (\b -> a.rest >= b.rest - 1.0e-9) without) favoured
    )

  -- 5
  let
    carried kind amount = { kind, origin: Carried, quantity: amount }
    worked = unitMarks (UnitWorth 1.0) [ carried Power 2.6, carried Heat 1.7, carried Loss 0.7 ]
  workedFailure <- report "worked by hand: 2.6, 1.7 and 0.7 at 1 a unit are 2, 2 and 1; 2.5 is 3 units; 0.9 is a Part; 0 is Empty"
    ( worked == [ Whole Carried Power, Whole Carried Power, Whole Carried Heat, Whole Carried Heat, Whole Carried Loss ]
        && unitMarks (UnitWorth 1.0) [ carried Power 2.5 ] == [ Whole Carried Power, Whole Carried Power, Whole Carried Power ]
        && unitMarks (UnitWorth 1.0) [ carried Heat 0.5, carried Loss 0.4 ] == [ Part Carried Heat ]
        && unitMarks (UnitWorth 1.0) ([] :: Array { kind :: Kind, origin :: Origin, quantity :: Number }) == [ Empty ]
        && unitMarks (UnitWorth 5.0) [ carried Power 0.0 ] == [ Empty ]
        -- a worth that cannot be divided by is taken as 1
        && unitMarks (UnitWorth 0.0) [ carried Power 3.0 ] == [ Whole Carried Power, Whole Carried Power, Whole Carried Power ]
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
                Onward _ -> true
                Laned _ -> true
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
  sankeyFailure <- report "the columns are the Sankey's of the same rows; without lanes, so is the order down each"
    ( everywhere \links config laid ->
        let
          sankey = computeLayoutWithConfig (links <#> \l -> { s: l.s, t: l.t, v: quantity l }) config.sankey
          layers :: forall r. Array { name :: String, layer :: Int | r } -> Array (Tuple String Int)
          layers nodes = Array.sort (map (\node -> Tuple node.name node.layer) nodes)
          down :: forall r. Array { name :: String, layer :: Int, y0 :: Number | r } -> Array (Array String)
          down nodes = Array.nub (Array.sort (map _.layer nodes)) <#> \layer ->
            map _.name (Array.sortWith _.y0 (Array.filter (\node -> node.layer == layer) nodes))
        in
          layers laid.nodes == layers sankey.nodes
            && (config.lanes /= WithoutLanes || (map _.name laid.nodes == map _.name sankey.nodes && down laid.nodes == down sankey.nodes))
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
          == [ "M49,7 L49,7 C59,7 59,7 69,7" ]
    )

  -- 17
  compositionFailure <- report "kinds: what comes in is carried, at its own amount; what more goes out arises, shared as what goes out is (and the two other compositions)"
    ( everywhere \links config laid -> throughput config.composition links # all \through ->
        ( Array.nub (map _.kind links) # all \kind -> [ Carried, Arising ] # all \origin ->
            let
              expected = shareOf config.composition origin (sidesOf links through.name kind)
              given = fromMaybe 0.0 (map _.quantity (Array.find (\share -> share.kind == kind && share.origin == origin) through.byKind))
            in
              abs (given - expected) <= 1.0e-9 * max 1.0 expected
        )
          -- a node nothing comes into is all arising; one where no more goes out than comes in is all carried
          && case Array.find (\node -> node.name == through.name) laid.nodes of
            Nothing -> false
            Just node ->
              let
                cameIn = sum (map quantity (Array.filter (\l -> l.t == node.name) links))
                wentOut = sum (map quantity (Array.filter (\l -> l.s == node.name) links))
              in
                (cameIn > 0.0 || not (any (isCarried <<< _.mark) node.units))
                  && (wentOut > cameIn || not (any (isArising <<< _.mark) node.units))
    )

  -- 18
  let
    -- N takes in 3 of power and 1 of heat, and sends out 8 as loss
    arising = [ link "X" "N" 3.0 Power, link "Y" "N" 1.0 Heat, link "N" "Z" 8.0 Loss ]
    marksOf name composition = map (map _.mark <<< _.units)
      (Array.find (\node -> node.name == name) (computeLayout arising ((defaultAbacusConfig (UnitWorth 1.0)) { composition = composition })).nodes)
    times = Array.replicate
  composedFailure <- report "worked by hand: 3 and 1 in, 8 out is 3 and 1 carried and 4 arising; 6 and 2 scaled; 8 by the larger side; a source arises, an end is carried"
    ( marksOf "N" IncomingAndArising == Just (times 4 (Whole Arising Loss) <> times 3 (Whole Carried Power) <> times 1 (Whole Carried Heat))
        && map (map _.mark <<< _.units) (Array.find (\node -> node.name == "N") (computeLayout arising (defaultAbacusConfig (UnitWorth 1.0))).nodes) == marksOf "N" IncomingAndArising
        && marksOf "N" IncomingScaled == Just (times 6 (Whole Carried Power) <> times 2 (Whole Carried Heat))
        && marksOf "N" LargerSide == Just (times 8 (Whole Carried Loss))
        && all (\composition -> marksOf "X" composition == Just (times 3 (Whole Arising Power)) && marksOf "Z" composition == Just (times 8 (Whole Carried Loss)))
          [ IncomingScaled, IncomingAndArising, LargerSide ]
    )

  -- 19
  courseFailure <- report "every wire runs from its source's right side to its target's left; it is Laned exactly when lanes are on, it goes forward and its target is two or more columns on; otherwise it leaves level and crosses in one S"
    ( everywhere \_ config laid -> laid.wires # all \wire ->
        case Array.find (\node -> node.name == wire.source) laid.nodes, Array.find (\node -> node.name == wire.target) laid.nodes of
          Just source, Just target ->
            let
              long = config.lanes /= WithoutLanes && not (turnsBack wire) && target.layer - source.layer > 1
              sideToSide = near wire.from.x source.x1 && near wire.from.y ((source.y0 + source.y1) / 2.0)
                && near wire.to.x target.x0
                && near wire.to.y ((target.y0 + target.y1) / 2.0)
              -- the right side of the source's column: no node of that column reaches beyond it
              columnHolds leaves = laid.nodes # all \node ->
                node.layer /= source.layer || node.x0 + max (node.x1 - node.x0) (config.nodeMinWidth node.name) <= leaves + 1.0e-9
            in
              isLaned wire.course == long
                && sideToSide
                && case wire.course of
                  Onward { leaves } ->
                    let
                      edge = { x: leaves, y: wire.from.y }
                      middle = (leaves + wire.to.x) / 2.0
                    in
                      columnHolds leaves
                        && wireSegments wire == [ Straight wire.from edge, Curved edge { x: middle, y: wire.from.y } { x: middle, y: wire.to.y } wire.to ]
                  Laned { leaves, through } -> columnHolds leaves && map _.layer through == Array.range (source.layer + 1) (target.layer - 1)
                  TurningBack { down, up, under } ->
                    columnHolds (down - 1.0e-9) && up < target.x0
                      && all (\node -> under >= node.y1 + config.labelRoom.below) laid.nodes
          _, _ -> false
    )

  -- 20
  clearFailure <- report "the line of a wire to the next column, of a laned wire and of one that turns back passes through no node's box and through no node's room for a name"
    ( everywhere \_ config laid ->
        let
          kept = laid.nodes >>= keptClear config
          layerOf name = map _.layer (Array.find (\node -> node.name == name) laid.nodes)
          promised wire = case wire.course of
            Onward _ -> map (_ + 1) (layerOf wire.source) == layerOf wire.target
            Laned _ -> true
            TurningBack _ -> true
        in
          Array.filter promised laid.wires # all \wire ->
            (wireSegments wire >>= alongSegment) # all \point -> not (any (\box -> within box point) kept)
    )

  -- 21
  heldFailure <- report "the extent holds every wire's line, and a wire's line is unbroken from its one end to its other"
    ( everywhere \_ _ laid -> laid.wires # all \wire ->
        let
          segments = wireSegments wire
          ends = segments <#> case _ of
            Straight a b -> { first: a, last: b }
            Curved a _ _ d -> { first: a, last: d }
        in
          all (\point -> point.x >= laid.extent.x0 - 1.0e-9 && point.x <= laid.extent.x1 + 1.0e-9 && point.y >= laid.extent.y0 - 1.0e-9 && point.y <= laid.extent.y1 + 1.0e-9)
            (segments >>= alongSegment)
            && map _.first (Array.head ends) == Just wire.from
            && map _.last (Array.last ends) == Just wire.to
            && all identity (Array.zipWith (\one following -> one.last == following.first) ends (Array.drop 1 ends))
    )

  -- 22
  let
    over = computeLayout passingOver ((defaultAbacusConfig (UnitWorth 1.0)) { labelRoom = { above: 0.0, below: 12.0 } })
    direct = computeLayout passingOver ((defaultAbacusConfig (UnitWorth 1.0)) { labelRoom = { above: 0.0, below: 12.0 }, lanes = WithoutLanes })
    longWire laid = Array.find (\wire -> wire.source == "A" && wire.target == "C") laid.wires
    middleNode = Array.find (\node -> node.name == "B") over.nodes
  laneFailure <- report "worked by hand: A to C over B's column has one lane there, above or below B and its name; without lanes it runs straight through"
    ( case longWire over, middleNode of
        Just wire, Just middle -> case wire.course of
          Laned { leaves, through: [ slot ] } ->
            slot.layer == 1 && near slot.x0 middle.x0 && slot.x1 >= middle.x1
              && (slot.y < middle.y0 || slot.y > middle.y1 + 12.0)
              && leaves <= slot.x0
              && Array.length (wireSegments wire) == 4
          _ -> false
        _, _ -> false
        && map (isOnward <<< _.course) (longWire direct) == Just true
        && Array.length over.wires == 3
        && Array.length (Array.filter (isLaned <<< _.course) over.wires) == 1
    )

  -- 23
  let
    back = computeLayout twiceBack ((defaultAbacusConfig (UnitWorth 1.0)) { labelRoom = { above: 0.0, below: 12.0 } })
    unders = Array.mapMaybe
      ( \wire -> case wire.course of
          TurningBack { under } -> Just (Tuple (wire.source <> wire.target) under)
          _ -> Nothing
      )
      back.wires
    lowest = Array.foldl (\acc node -> max acc (node.y1 + 12.0)) 0.0 back.nodes
  channelFailure <- report "worked by hand: two wires that turn back have a channel each, 16 and 21 below the lowest name, and the first runs out to the left of the first column"
    ( map (\(Tuple name under) -> Tuple name (near under (lowest + 16.0) || near under (lowest + 21.0))) unders == [ Tuple "BA" true, Tuple "CB" true ]
        && (Array.nub (map (\(Tuple _ under) -> under) unders) # Array.length) == 2
        && back.extent.x0 < 0.0
        && back.extent.y1 >= lowest + 21.0 - 1.0e-9
    )

  let
    failures = Array.length $ Array.filter identity
      [ totalFailure, countFailure, shareFailure, remainderFailure, workedFailure, unitsApartFailure, insideFailure, nodesApartFailure
      , gridFailure, sankeyFailure, wireFailure, acyclicFailure, cyclicFailure, selfFailure, niceFailure, nothingFailure
      , compositionFailure, composedFailure, courseFailure, clearFailure, heldFailure, laneFailure, channelFailure
      ]
  log $ "\nAbacus tests: " <> show (abacusTestCount - failures) <> "/" <> show abacusTestCount <> " passed"
  pure failures

-- | Logs the outcome; `true` is a failure.
report :: String -> Boolean -> Effect Boolean
report name ok = do
  log $ (if ok then "  PASS: " else "  FAIL: ") <> name
  pure (not ok)
