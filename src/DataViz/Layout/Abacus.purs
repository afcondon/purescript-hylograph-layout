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
-- | The columns, the order of the nodes down a column and the links that
-- | close a cycle are the Sankey's (`computeLayoutWithConfig` on the same
-- | rows, with `config.sankey`): the abacus keeps them and replaces the
-- | sizes, since a node here is as large as its units.
-- |
-- | **The laws** (the test suite holds the layout to each):
-- |
-- | - *A node's total* is the larger of what comes in and what goes out,
-- |   and its kinds are that side's (`throughput`).
-- | - *How many units.* With `n = total / worth`: a total of nothing is one
-- |   `Empty`; `0 < n < 1` is one `Part`, of the node's largest kind;
-- |   otherwise the node has `round n` units, all `Whole` (a half rounds
-- |   up).
-- | - *Which kinds.* Those `round n` units are shared out by largest
-- |   remainder: a kind worth `q / worth = w` units gets `floor w` or
-- |   `floor w + 1` of them, the extra ones going to the kinds with the
-- |   largest fractions `w - floor w` (of two equal fractions, to the larger
-- |   kind). So the kinds' units sum to the node's, and no kind is more
-- |   than one unit from its true share. A kind worth less than one unit
-- |   may get none.
-- | - *Places.* A unit lies inside its node's box, which is exactly the box
-- |   around the node's units; no two units of a node overlap; no two nodes
-- |   overlap.
-- | - *Wires.* One for each ordered pair of different nodes that links of a
-- |   quantity join. It turns back exactly when the Sankey set those links
-- |   aside as back-edges, so an input with no cycle has none that do. A
-- |   link from a node to itself is no wire: its node `returnsToItself`.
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
  , wirePath
  , module DataViz.Layout.Abacus.Types
  ) where

import Prelude

import Data.Array (concat, filter, foldl, length, mapMaybe, mapWithIndex, nub, replicate, snoc, sortBy, take, zipWith)
import Data.Foldable (any, maximum, sum)
import Data.Int (ceil, floor, round, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (isFinite, log, pow)
import Data.Number.Format (toString)
import Data.Ord.Down (Down(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import DataViz.Layout.Abacus.Types (AbacusConfig, AbacusLayout, AbacusLink, AbacusNode, AbacusUnit, AbacusWire, Extent, KindQuantity, LabelRoom, Point, Tally(..), Throughput, UnitMark(..), UnitWorth(..), WireCourse(..), defaultAbacusConfig, kindedBy, ofOneKind, turnsBack, worthOf)
import DataViz.Layout.Sankey.BackEdge (backEdges)
import DataViz.Layout.Sankey.Compute (computeLayoutWithConfig)

-- ============================================================================
-- What passes through each node
-- ============================================================================

-- | A link's quantity as the abacus counts it: below zero is none.
quantityOf :: forall kind. AbacusLink kind -> Number
quantityOf link = max 0.0 link.v

-- | What passes through each node, in the order the links first name the
-- | nodes. A link from a node to itself counts once as coming in and once
-- | as going out, as it does in the Sankey.
throughput :: forall kind. Ord kind => Array (AbacusLink kind) -> Array (Throughput kind)
throughput links = names <#> \name ->
  let
    into = side comingIn name
    out = side goingOut name
    byKind = largestFirst (if total into >= total out then into else out)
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

  total :: Map kind Number -> Number
  total = sum

  largestFirst :: Map kind Number -> Array (KindQuantity kind)
  largestFirst byKind =
    (Map.toUnfoldable byKind :: Array (Tuple kind Number))
      # map (\(Tuple kind quantity) -> { kind, quantity })
      # filter (\share -> share.quantity > 0.0)
      # sortBy (comparing (\share -> Tuple (Down share.quantity) (Map.lookup share.kind firstNamed)))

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
  _ | total / worth < 1.0 -> take 1 (map (Part <<< _.kind) byKind)
  _ -> concat (shares <#> \share -> replicate (share.whole + (if Set.member share.place favoured then 1 else 0)) (Whole share.kind))
  where
  worth = soundWorth unitWorth
  total = sum (map _.quantity byKind)

  shares = byKind # mapWithIndex \place share ->
    let
      exact = share.quantity / worth
      whole = floor exact
    in
      { kind: share.kind, place, whole, rest: exact - toNumber whole }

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
      , x1: placing.right
      , y1: foldl (\acc wire -> max acc (lowestOf wire)) placing.bottom wires
      }
  }
  where
  -- the Sankey of the same rows: its columns, its order, its back-edges
  rows = links <#> \link -> { s: link.s, t: link.t, v: quantityOf link }
  sankey = computeLayoutWithConfig rows config.sankey
  setAside = Set.fromFoldable (map _.index (backEdges sankey))

  passing = Map.fromFoldable (map (\through -> Tuple through.name through) (throughput links))
  selfLinked = Set.fromFoldable (map _.s (filter (\link -> link.s == link.t && quantityOf link > 0.0) links))

  -- each column's nodes from the top, the columns from the left
  columns =
    foldl (\acc node -> Map.insertWith (flip (<>)) node.layer [ node ] acc) Map.empty sankey.nodes
      # Map.toUnfoldable
      # map (\(Tuple layer column) -> { layer, column: sortBy (comparing _.y0) column })

  placing = foldl placeColumn { placed: [], left: config.origin.x, right: config.origin.x, bottom: config.origin.y } columns

  placeColumn acc { layer, column } =
    let
      stood = foldl (standNode layer acc.left) { placed: [], top: config.origin.y, widest: 0.0, bottom: config.origin.y } column
    in
      { placed: acc.placed <> stood.placed
      , left: acc.left + stood.widest + config.layerGap
      , right: acc.left + stood.widest
      , bottom: max acc.bottom stood.bottom
      }

  standNode layer left acc sankeyNode =
    let
      through = fromMaybe { name: sankeyNode.name, total: 0.0, byKind: [] } (Map.lookup sankeyNode.name passing)
      marks = unitMarks config.worth through.byKind
      size = gridSize config (length marks)
      corner = { x: left, y: acc.top + config.labelRoom.above }
      node =
        { name: sankeyNode.name
        , layer
        , x0: corner.x
        , y0: corner.y
        , x1: corner.x + size.width
        , y1: corner.y + size.height
        , total: through.total
        , units: unitsAt config corner marks
        , returnsToItself: Set.member sankeyNode.name selfLinked
        }
      bottom = node.y1 + config.labelRoom.below
    in
      { placed: snoc acc.placed node
      , top: bottom + config.nodeGap
      , widest: max acc.widest (max size.width (config.nodeMinWidth node.name))
      , bottom
      }

  byName :: Map String (AbacusNode kind)
  byName = Map.fromFoldable (map (\node -> Tuple node.name node) placing.placed)
  nodes = mapMaybe (\sankeyNode -> Map.lookup sankeyNode.name byName) sankey.nodes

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

  wires = joined.pairs # mapMaybe \pair@(Tuple sourceName targetName) -> ado
    together <- Map.lookup pair joined.byPair
    source <- Map.lookup sourceName byName
    target <- Map.lookup targetName byName
    in
      if any (\place -> Set.member place setAside) together.links then
        let
          from = { x: (source.x0 + source.x1) / 2.0, y: source.y1 + config.labelRoom.below }
          to = { x: (target.x0 + target.x1) / 2.0, y: target.y1 + config.labelRoom.below }
        in
          { source: sourceName, target: targetName, links: together.links, kind: together.kind, from, to, course: TurningBack { under: max from.y to.y + config.backWireDip } }
      else
        { source: sourceName
        , target: targetName
        , links: together.links
        , kind: together.kind
        , from: { x: source.x1, y: (source.y0 + source.y1) / 2.0 }
        , to: { x: target.x0, y: (target.y0 + target.y1) / 2.0 }
        , course: Onward
        }

  lowestOf wire = case wire.course of
    Onward -> max wire.from.y wire.to.y
    TurningBack { under } -> under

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
niceWorthFor most links = niceWorth most (fromMaybe 0.0 (maximum (map _.total (throughput links))))

-- ============================================================================
-- Drawing a wire
-- ============================================================================

-- | A wire's line, to be stroked thin. `Onward`: an S from its source's
-- | side to its target's. `TurningBack`: down from under its source, along
-- | and up to under its target, dipping towards `under`.
wirePath :: forall kind. AbacusWire kind -> String
wirePath wire = case wire.course of
  Onward ->
    let middle = (wire.from.x + wire.to.x) / 2.0
    in "M" <> at wire.from.x wire.from.y <> " C" <> at middle wire.from.y <> " " <> at middle wire.to.y <> " " <> at wire.to.x wire.to.y
  TurningBack { under } ->
    "M" <> at wire.from.x wire.from.y <> " C" <> at wire.from.x under <> " " <> at wire.to.x under <> " " <> at wire.to.x wire.to.y
  where
  at x y = toString x <> "," <> toString y
