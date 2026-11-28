-- | **The abacus diagram.** A flow (nodes, and links that carry a quantity
-- | of some kind) drawn with **counted units** where a Sankey has ribbons of
-- | a width: each node is a small grid of equal units, ten to a line unless
-- | told otherwise; one unit is worth a declared amount; a unit's kind (its
-- | colour, when drawn) is the kind of what flows. The links are wires that
-- | say only that two nodes are joined. It is Neurath's rule for Isotype
-- | (more of a thing is shown by more signs, never by a bigger sign) on a
-- | Sankey's graph.
-- |
-- | ```
-- |   ▪▪▪▪▪▪▪▪▪▪        ▪▪▪▪▪▪▪▪▪▪
-- |   ▪▪▪▪▪▪▪▪▪▪ ────── ▪▪▪▪▪▪▪▫▫▫ ────── ▪▪▪▪▪▪▪
-- |   ▪▪▪▪▪                    ╲
-- |   a source                  ╲──────── ▫▫▫
-- | ```
-- |
-- | The columns, the order down a column and the links that close a cycle
-- | are the Sankey's (`computeLayoutWithConfig` on the same rows with
-- | `config.sankey`, or `computeLayoutWithLanes` when wires have lanes): the
-- | abacus keeps them and replaces the sizes, since a node here is as large
-- | as its units.
-- |
-- | **The laws** (the test suite holds the layout to each):
-- |
-- | - *A node's total* is the larger of what comes in and what goes out.
-- | - *A node's kinds, and what arises* (`Composition`;
-- |   `IncomingAndArising` unless told otherwise). What comes in, by kind,
-- |   is in the node at its own amount, `Carried`. If more goes out than
-- |   comes in, the rest (`outgoing - incoming`) arises in the node: a kind
-- |   has `rest * (outgoing of that kind / outgoing)` of it, `Arising`. So
-- |   the quantities sum to the total, a node that nothing comes into is
-- |   all `Arising`, and a node where no more goes out than comes in is all
-- |   `Carried`.
-- | - *How many units.* With `n = total / worth`: a total of nothing is one
-- |   `Empty`; `0 < n < 1` is one `Part`, of the node's largest share;
-- |   otherwise the node has `round n` units, all `Whole` (a half rounds
-- |   up).
-- | - *Which kinds get them.* Those `round n` units are shared out by
-- |   largest remainder: a share (a kind, carried or arising) of quantity
-- |   `q`, worth `w = q / worth` units, gets `floor w` or `floor w + 1` of them, the extra ones going
-- |   to the kinds with the largest fractions `w - floor w` (of two equal
-- |   fractions, to the larger kind). So the kinds' units sum to the
-- |   node's, and no kind is more than one unit from its share. A kind
-- |   worth less than one unit may get none.
-- | - *Places.* A unit lies inside its node's box, which is exactly the box
-- |   around the node's units; no two units of a node overlap; no two nodes
-- |   overlap.
-- | - *Wires.* One for each ordered pair of different nodes that links of a
-- |   quantity join, from the right side of its source to the left side of
-- |   its target. It turns back exactly when the Sankey set those links
-- |   aside as back-edges, so an input with no cycle has none that do. A
-- |   link from a node to itself is no wire: its node `returnsToItself`.
-- | - *A wire's line keeps clear* (`wireSegments`). Every wire first runs
-- |   level to the right side of its source's column. The line of a wire
-- |   to the next column (`Onward`), of a wire with lanes (`Laned`: one
-- |   that passes over one or more columns, when `lanes` are on, as they
-- |   are unless told otherwise) and of a wire that turns back
-- |   (`TurningBack`: down the space after its source's column, along a
-- |   channel of its own below every node, up the space before its
-- |   target's column) goes through no node's box and through no node's
-- |   room for a name (`labelRoom`, `nodeMinWidth`). Not promised: two
-- |   wires may cross, or run together, in the space between columns;
-- |   with `WithoutLanes` a wire over a column goes straight through it;
-- |   and a caller's `nodeLayer` can put a forward wire's target in its
-- |   source's column or before it, where nothing is promised either.
-- | - *The extent holds every wire's line.*
-- |
-- | ```purescript
-- | let links = kindedBy _.s rows                     -- a kind for each row
-- | let worth = niceWorthFor 40 links                 -- the largest node at most 40 units
-- | let laid = computeLayout links (defaultAbacusConfig worth)
-- | laid.nodes <#> \node -> node.units <#> \unit -> … -- a square at (unit.x, unit.y)
-- | laid.wires <#> wirePath                           -- a thin stroke
-- | ```
module DataViz.Layout.Abacus
  ( computeLayout
  , throughput
  , unitMarks
  , niceWorth
  , niceWorthFor
  , wireSegments
  , wirePath
  , module DataViz.Layout.Abacus.Types
  ) where

import Prelude

import Data.Array (concat, filter, foldl, head, length, mapMaybe, mapWithIndex, nub, null, replicate, snoc, sortBy, take, zipWith)
import Data.Foldable (any, maximum, sum)
import Data.Int (ceil, floor, round, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, isFinite, log, pow)
import Data.Number.Format (toString)
import Data.Ord.Down (Down(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import DataViz.Layout.Abacus.Types (AbacusConfig, AbacusLayout, AbacusLink, AbacusNode, AbacusUnit, AbacusWire, Composition(..), Extent, KindQuantity, LabelRoom, LaneSlot, Lanes(..), Origin(..), Point, Tally(..), Throughput, UnitMark(..), UnitWorth(..), WireCourse(..), WireSegment(..), defaultAbacusConfig, kindedBy, ofOneKind, turnsBack, worthOf)
import DataViz.Layout.Sankey.BackEdge (backEdges, routeUnder)
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)
import DataViz.Layout.Sankey.Lanes (computeLayoutWithLanes, laneOf)

-- ============================================================================
-- What passes through each node
-- ============================================================================

-- | A link's quantity as the abacus counts it: below zero is none.
quantityOf :: forall kind. AbacusLink kind -> Number
quantityOf link = max 0.0 link.v

-- | What passes through each node, in the order the links first name the
-- | nodes. A link from a node to itself counts once as coming in and once
-- | as going out, as it does in the Sankey.
throughput :: forall kind. Ord kind => Composition -> Array (AbacusLink kind) -> Array (Throughput kind)
throughput composition links = names <#> \name ->
  let
    byKind = largestFirst (composed composition (side comingIn name) (side goingOut name))
  in
    -- summed in the order of `byKind`, so that `unitMarks` counts the same number
    { name, total: sum (map _.quantity byKind), byKind }
  where
  names = nub (links >>= \link -> [ link.s, link.t ])

  -- each kind's place in the order the links first name the kinds
  firstNamed :: Map kind Int
  firstNamed = foldl (\acc (Tuple place kind) -> Map.insertWith (\old _ -> old) kind place acc) Map.empty
    (mapWithIndex (\place link -> Tuple place link.kind) links)

  sideBy :: (AbacusLink kind -> String) -> Map String (Map kind Number)
  sideBy end = foldl
    (\acc link -> Map.insertWith (Map.unionWith (+)) (end link) (Map.singleton link.kind (quantityOf link)) acc)
    Map.empty
    links

  comingIn = sideBy _.t
  goingOut = sideBy _.s

  side :: Map String (Map kind Number) -> String -> Map kind Number
  side sides name = fromMaybe Map.empty (Map.lookup name sides)

  largestFirst :: Map (Tuple kind Origin) Number -> Array (KindQuantity kind)
  largestFirst byKind =
    (Map.toUnfoldable byKind :: Array (Tuple (Tuple kind Origin) Number))
      # map (\(Tuple (Tuple kind origin) quantity) -> { kind, origin, quantity })
      # filter (\share -> share.quantity > 0.0)
      # sortBy (comparing (\share -> Tuple (Down share.quantity) (Tuple (Map.lookup share.kind firstNamed) share.origin)))

-- | A node's total by kind and origin, from what comes in and what goes
-- | out of it, each by kind. See `Composition`.
composed :: forall kind. Ord kind => Composition -> Map kind Number -> Map kind Number -> Map (Tuple kind Origin) Number
composed composition into out = case composition of
  IncomingAndArising
    | wentOut > cameIn -> Map.union (being Carried into) (being Arising (map (_ * ((wentOut - cameIn) / wentOut)) out))
    | otherwise -> being Carried into
  IncomingScaled
    | not (cameIn > 0.0) -> being Arising out
    | wentOut > cameIn -> being Carried (map (_ * (wentOut / cameIn)) into)
    | otherwise -> being Carried into
  LargerSide
    | cameIn >= wentOut -> being Carried into
    | cameIn > 0.0 -> being Carried out
    | otherwise -> being Arising out
  where
  cameIn = sum into
  wentOut = sum out

  being :: Origin -> Map kind Number -> Map (Tuple kind Origin) Number
  being origin byKind = Map.fromFoldable
    (map (\(Tuple kind quantity) -> Tuple (Tuple kind origin) quantity) (Map.toUnfoldable byKind :: Array (Tuple kind Number)))

-- ============================================================================
-- A node's units
-- ============================================================================

-- | A worth the layout can divide by: one that is not above zero, or not a
-- | number, is taken as 1.
soundWorth :: UnitWorth -> Number
soundWorth (UnitWorth worth) = if isFinite worth && worth > 0.0 then worth else 1.0

-- | The units of a node whose kinds are `byKind` (the largest first, as
-- | `throughput` gives them), in order: every unit of the first kind, then
-- | every unit of the second, and so on. See the module's laws.
unitMarks :: forall kind. UnitWorth -> Array (KindQuantity kind) -> Array (UnitMark kind)
unitMarks unitWorth byKind = case byKind of
  [] -> [ Empty ]
  _ | not (total > 0.0) -> [ Empty ]
  _ | total / worth < 1.0 -> take 1 (map (\share -> Part share.origin share.kind) byKind)
  _ -> concat (shares <#> \share -> replicate (share.whole + (if Set.member share.place favoured then 1 else 0)) (Whole share.origin share.kind))
  where
  worth = soundWorth unitWorth
  total = sum (map _.quantity byKind)

  shares = byKind # mapWithIndex \place share ->
    let
      exact = share.quantity / worth
      whole = floor exact
    in
      { kind: share.kind, origin: share.origin, place, whole, rest: exact - toNumber whole }

  -- the units that whole shares leave over go to the largest remainders
  left = round (total / worth) - sum (map _.whole shares)
  favoured = Set.fromFoldable (map _.place (take left (sortBy (comparing (Down <<< _.rest)) shares)))

-- | Where the `place`th unit of a line (or line of a grid) starts, from the
-- | grid's corner.
offsetOf :: AbacusConfig -> Int -> Number
offsetOf config place = toNumber place * (config.unitSize + config.unitGap) + case config.tally of
  Untallied -> 0.0
  TalliedBy tally -> toNumber (place / max 1 tally.every) * tally.gap

-- | The width and height of a grid of `count` units.
gridSize :: AbacusConfig -> Int -> { width :: Number, height :: Number }
gridSize config count =
  { width: offsetOf config (min units perLine - 1) + config.unitSize
  , height: offsetOf config (ceil (toNumber units / toNumber perLine) - 1) + config.unitSize
  }
  where
  units = max 1 count
  perLine = max 1 config.unitsPerLine

-- | The marks set out as a grid whose top left corner is `corner`.
unitsAt :: forall kind. AbacusConfig -> Point -> Array (UnitMark kind) -> Array (AbacusUnit kind)
unitsAt config corner = mapWithIndex \place mark ->
  { x: corner.x + offsetOf config (place `mod` perLine)
  , y: corner.y + offsetOf config (place / perLine)
  , size: config.unitSize
  , mark
  }
  where
  perLine = max 1 config.unitsPerLine

-- ============================================================================
-- The layout
-- ============================================================================

-- | The abacus of `links`. See the module's own account for what it keeps
-- | of the Sankey's layout and for its laws.
computeLayout :: forall kind. Ord kind => Array (AbacusLink kind) -> AbacusConfig -> AbacusLayout kind
computeLayout links config =
  { nodes
  , wires
  , worth: config.worth
  , extent:
      { x0: config.origin.x
      , y0: config.origin.y
      , x1: foldl (\acc wire -> max acc (reachOf wire).right) placing.right wires
      , y1: foldl (\acc wire -> max acc (reachOf wire).bottom) placing.bottom wires
      }
      { x0 = foldl (\acc wire -> min acc (reachOf wire).left) config.origin.x wires }
  }
  where
  -- the Sankey of the same rows: its columns, its order, its back-edges,
  -- and (with lanes) a waypoint in every column a long wire passes
  rows = links <#> \link -> { s: link.s, t: link.t, v: quantityOf link }
  sankey = case config.lanes of
    WithoutLanes ->
      let plain = computeLayoutWithConfig rows config.sankey
      in { nodes: plain.nodes, waypoints: [], backEdges: backEdges plain }
    WithLanes _ ->
      let laned = computeLayoutWithLanes (\place _ -> Set.member place leading) rows config.sankey
      in { nodes: laned.nodes, waypoints: laned.waypoints, backEdges: laned.backEdges }
  laneGap = case config.lanes of
    WithoutLanes -> 0.0
    WithLanes { gap } -> max 0.0 gap
  setAside = Set.fromFoldable (map _.index sankey.backEdges)

  passing = Map.fromFoldable (map (\through -> Tuple through.name through) (throughput config.composition links))
  selfLinked = Set.fromFoldable (map _.s (filter (\link -> link.s == link.t && quantityOf link > 0.0) links))

  -- one wire for each pair of different nodes joined in one direction
  joined = foldl join { pairs: [], byPair: Map.empty } (mapWithIndex (\place link -> { place, link }) links)
  join acc { place, link }
    | link.s == link.t || not (quantityOf link > 0.0) = acc
    | otherwise =
        let
          pair = Tuple link.s link.t
          one = { links: [ place ], most: quantityOf link, kind: link.kind }
          both old new = { links: old.links <> new.links, most: max old.most new.most, kind: if new.most > old.most then new.kind else old.kind }
        in
          { pairs: if Map.member pair acc.byPair then acc.pairs else snoc acc.pairs pair
          , byPair: Map.insertWith both pair one acc.byPair
          }

  -- a wire's lanes are asked for by the first of its links
  leading = Set.fromFoldable (mapMaybe (\pair -> Map.lookup pair joined.byPair >>= \together -> head together.links) joined.pairs)

  -- each column's nodes and lanes from the top, the columns from the left
  columns =
    foldl (\acc item -> Map.insertWith (<>) item.layer [ item ] acc) Map.empty (sankey.nodes <> sankey.waypoints)
      # Map.toUnfoldable
      # map (\(Tuple layer column) -> { layer, column: sortBy (comparing _.y0) column })

  placing = foldl placeColumn
    { placed: [], slots: Map.empty, sides: Map.empty, left: config.origin.x, right: config.origin.x, bottom: config.origin.y }
    columns

  placeColumn acc { layer, column } =
    let
      stood = foldl (standItem layer acc.left) { placed: [], lanes: [], top: config.origin.y, widest: 0.0, bottom: config.origin.y } column
      right = acc.left + stood.widest
    in
      { placed: acc.placed <> stood.placed
      , slots: foldl (\slots lane -> Map.insertWith (<>) lane.link [ { layer, x0: acc.left, x1: right, y: lane.y } ] slots) acc.slots stood.lanes
      , sides: Map.insert layer right acc.sides
      , left: right + config.layerGap
      , right
      , bottom: max acc.bottom stood.bottom
      }

  standItem layer left acc item = case laneOf item.name of
    Just lane -> acc
      { lanes = snoc acc.lanes { link: lane.link, y: acc.top + laneGap / 2.0 }
      , top = acc.top + laneGap
      , bottom = max acc.bottom (acc.top + laneGap)
      }
    Nothing ->
      let
        through = fromMaybe { name: item.name, total: 0.0, byKind: [] } (Map.lookup item.name passing)
        marks = unitMarks config.worth through.byKind
        size = gridSize config (length marks)
        corner = { x: left, y: acc.top + config.labelRoom.above }
        node =
          { name: item.name
          , layer
          , x0: corner.x
          , y0: corner.y
          , x1: corner.x + size.width
          , y1: corner.y + size.height
          , total: through.total
          , units: unitsAt config corner marks
          , returnsToItself: Set.member item.name selfLinked
          }
        bottom = node.y1 + config.labelRoom.below
      in
        acc
          { placed = snoc acc.placed node
          , top = bottom + config.nodeGap
          , widest = max acc.widest (max size.width (config.nodeMinWidth node.name))
          , bottom = max acc.bottom bottom
          }

  byName :: Map String (AbacusNode kind)
  byName = Map.fromFoldable (map (\node -> Tuple node.name node) placing.placed)
  nodes = mapMaybe (\sankeyNode -> Map.lookup sankeyNode.name byName) sankey.nodes

  -- a channel under everything for each wire that turns back, in input order
  channels = Map.fromFoldable
    ( map (\routed -> Tuple routed.backEdge.index routed.channel)
        ( routeUnder { top: placing.bottom + dip, gap: max 0.0 config.backWireGap }
            (map (_ { width = 0.0 }) (filter (\backEdge -> Set.member backEdge.index leading) sankey.backEdges))
        ).routed
    )
  dip = max 0.0 config.backWireDip
  halfGap = max 0.0 config.layerGap / 2.0

  wires = joined.pairs # mapMaybe \pair@(Tuple sourceName targetName) -> ado
    together <- Map.lookup pair joined.byPair
    source <- Map.lookup sourceName byName
    target <- Map.lookup targetName byName
    in
      let
        leaves = fromMaybe source.x1 (Map.lookup source.layer placing.sides)
        onward =
          { source: sourceName
          , target: targetName
          , links: together.links
          , kind: together.kind
          , from: { x: source.x1, y: (source.y0 + source.y1) / 2.0 }
          , to: { x: target.x0, y: (target.y0 + target.y1) / 2.0 }
          , course: Onward { leaves }
          }
        through = fromMaybe [] (head together.links >>= \place -> Map.lookup place placing.slots)
        down = leaves + halfGap
        up = target.x0 - halfGap
      in
        if any (\place -> Set.member place setAside) together.links then onward
          { course = TurningBack
              { down
              , up
              , under: fromMaybe (placing.bottom + dip) (head together.links >>= \place -> Map.lookup place channels)
              , turn: min (min halfGap (dip / 2.0)) (abs (down - up) / 2.0)
              }
          }
        else if null through then onward
        else onward { course = Laned { leaves, through } }

  -- how far a wire's line reaches beyond its two ends
  reachOf wire = case wire.course of
    Onward _ -> { left: wire.from.x, right: wire.to.x, bottom: max wire.from.y wire.to.y }
    Laned { through } -> { left: wire.from.x, right: wire.to.x, bottom: foldl (\acc slot -> max acc slot.y) (max wire.from.y wire.to.y) through }
    TurningBack { down, up, under } -> { left: min up down, right: max up down, bottom: under }

-- ============================================================================
-- A unit's worth
-- ============================================================================

-- | The least worth of the form 1, 2 or 5 times a power of ten at which
-- | `largest` is no more than `most` units. `niceWorth 40 337.0` is
-- | `UnitWorth 10.0`. With nothing to count (`largest` not above zero) it
-- | is 1.
niceWorth :: Int -> Number -> UnitWorth
niceWorth most largest
  | not (isFinite largest && largest > 0.0) = UnitWorth 1.0
  | otherwise = UnitWorth (fromMaybe (pow 10.0 (toNumber (lowest + 3))) (firstFitting candidates))
      where
      room = toNumber (max 1 most)
      lowest = floor (log (largest / room) / log 10.0) - 1
      candidates = zipWith (\step power -> step * pow 10.0 (toNumber power))
        (concat (replicate 4 [ 1.0, 2.0, 5.0 ]))
        ([ lowest, lowest + 1, lowest + 2, lowest + 3 ] >>= replicate 3)
      firstFitting = foldl (\found worth -> case found of
        Just _ -> found
        Nothing -> if largest / worth <= room then Just worth else Nothing) Nothing

-- | `niceWorth` for the largest node of `links`: at that worth no node has
-- | more than `most` units.
niceWorthFor :: forall kind. Ord kind => Int -> Array (AbacusLink kind) -> UnitWorth
niceWorthFor most links = niceWorth most (fromMaybe 0.0 (maximum (map _.total (throughput LargerSide links))))

-- ============================================================================
-- Drawing a wire
-- ============================================================================

-- | A wire's line, piece by piece. Every wire starts level, to the right
-- | side of its source's column. `Onward`: then one S across to its
-- | target's side. `Laned`: then an S across each space between columns
-- | and level through each lane, and a last S into its target's side.
-- | `TurningBack`: on to `down`, down to the channel at `under`, along it
-- | to `up`, up, and level into its target's side, each of the four turns
-- | rounded by `turn`.
wireSegments :: forall kind. AbacusWire kind -> Array WireSegment
wireSegments wire = case wire.course of
  Onward { leaves } ->
    let edge = { x: leaves, y: wire.from.y }
    in [ Straight wire.from edge, across edge wire.to ]
  Laned { leaves, through } ->
    let
      edge = { x: leaves, y: wire.from.y }
      laned = foldl
        ( \acc slot ->
            { segments: acc.segments <> [ across acc.at { x: slot.x0, y: slot.y }, Straight { x: slot.x0, y: slot.y } { x: slot.x1, y: slot.y } ]
            , at: { x: slot.x1, y: slot.y }
            }
        )
        { segments: [ Straight wire.from edge ], at: edge }
        through
    in
      snoc laned.segments (across laned.at wire.to)
  TurningBack { down, up, under, turn } ->
    let
      along = if up < down then -turn else turn
      beforeDown = { x: down - turn, y: wire.from.y }
      afterDown = { x: down, y: wire.from.y + turn }
      beforeChannel = { x: down, y: under - turn }
      onChannel = { x: down + along, y: under }
      offChannel = { x: up - along, y: under }
      afterChannel = { x: up, y: under - turn }
      beforeTarget = { x: up, y: wire.to.y + turn }
      level = { x: up + turn, y: wire.to.y }
    in
      [ Straight wire.from beforeDown
      , rounded beforeDown { x: down, y: wire.from.y } afterDown
      , Straight afterDown beforeChannel
      , rounded beforeChannel { x: down, y: under } onChannel
      , Straight onChannel offChannel
      , rounded offChannel { x: up, y: under } afterChannel
      , Straight afterChannel beforeTarget
      , rounded beforeTarget { x: up, y: wire.to.y } level
      , Straight level wire.to
      ]
  where
  across from to =
    let middle = (from.x + to.x) / 2.0
    in Curved from { x: middle, y: from.y } { x: middle, y: to.y } to
  rounded from corner to = Curved from corner corner to

-- | A wire's line as an SVG path, to be stroked thin.
wirePath :: forall kind. AbacusWire kind -> String
wirePath wire = "M" <> at wire.from <> foldl (\path segment -> path <> piece segment) "" (wireSegments wire)
  where
  piece = case _ of
    Straight _ to -> " L" <> at to
    Curved _ first second to -> " C" <> at first <> " " <> at second <> " " <> at to
  at point = toString point.x <> "," <> toString point.y
