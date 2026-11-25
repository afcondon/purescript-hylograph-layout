-- | DataViz.Layout.Sankey.Compute
-- |
-- | Pure PureScript implementation of Sankey diagram layout computation.
-- | Uses State monad to thread graph model through all layout functions.
-- | Starts with Array SankeyLinkInput and generates nodes dynamically.
-- |
-- | Reference: https://github.com/d3/d3-sankey (ISC License)
-- |
-- | **Cycles.** d3-sankey throws on a cycle. Here a depth-first search sets
-- | aside, as a back-edge, every link that returns to a node still on the
-- | search's path: the search starts from each node in the order the rows
-- | first name it, and follows a node's links in the same order (of their
-- | targets' first naming). So a graph that is one cycle, with no node
-- | without a link in, starts from the node named first, and the link back
-- | to it is the one set aside. A link from a node to itself is always a
-- | back-edge. The rest is a DAG and is laid out as d3-sankey would lay it
-- | out; the back-edges keep their widths and a place on their nodes
-- | (`computeBackEdgeBreadths`), and `DataViz.Layout.Sankey.BackEdge` routes
-- | them under the chart.
-- |
-- | **Size.** Through 0.6.0 every step looked nodes and links up by
-- | scanning arrays (`find`, `filter` inside loops and inside sort
-- | comparators), so relaxation was cubic or worse in practice: 677 links,
-- | with lanes, took 20 to 30 s. They are now looked up in maps built once a
-- | step, with the same arithmetic in the same order, so every position is
-- | what it was, to the bit. The rows are folded in without `State`, and the
-- | back-edge search keeps its own stack: both overflowed the JS stack at
-- | about 3,000 rows or 3,000 nodes deep, which lanes reach quickly.
module DataViz.Layout.Sankey.Compute
  ( epsilon
  , computeLayout
  , computeLayoutWithConfig
  , Scale
  , configAtScale
  , computeLayoutAtScale
  ) where

import Prelude

import Control.Monad.State (State, execState, get, modify_)
import Data.Array (catMaybes, drop, filter, foldl, length, mapWithIndex, snoc, sortBy, take, (!!))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (all)
import Data.Graph.Algorithms (SimpleGraph)
import Data.Graph.Weighted as WG
import Data.Int (toNumber)
import Data.List (List(..), (:))
import Data.Map (Map)
import Data.Map as M
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (infinity, pow)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (mapAccumL, mapAccumR)
import Data.Tuple (Tuple(..))
import DataViz.Layout.Sankey.Types (Alignment(..), CycleAnalysis, CycleTopology(..), FlowContext, LinkCSVRow, LinkColorMode(..), LinkID(..), NodeID(..), NodeValueStrategy(..), SankeyConfig, SankeyGraphModel, SankeyLayoutResult, SankeyLink, SankeyNode, defaultSankeyConfig, initialSankeyGraphModel, initialiseSankeyLink, initialiseSankeyNode)

-- Constants
epsilon :: Number
epsilon = 1.0e-6

-- ============================================================================
-- Main Entry Points
-- ============================================================================

-- | Main entry point: Compute Sankey layout with default configuration
-- | Takes array of link inputs with named nodes (from CSV parsing)
computeLayout
  :: Array LinkCSVRow
  -> Number -- SVG width
  -> Number -- SVG height
  -> SankeyLayoutResult
computeLayout linkInputs width height =
  computeLayoutWithConfig linkInputs $ defaultSankeyConfig width height

-- | Compute Sankey layout with custom configuration
-- | This is the main algorithm using State monad to thread the graph model
computeLayoutWithConfig
  :: Array LinkCSVRow
  -> SankeyConfig
  -> SankeyLayoutResult
computeLayoutWithConfig linkInputs config = resultOf (execState laidOut (read linkInputs config))

-- | The graph read, its cycles broken, and each node's value, depth and
-- | height: everything before the nodes are placed, none of which depends
-- | on `extent`.
read :: Array LinkCSVRow -> SankeyConfig -> SankeyGraphModel
read linkInputs config = flip execState (addRows linkInputs (initialSankeyGraphModel config)) do
  detectAndRemoveBackEdges
  initialiseSankeyNodes
  computeNodeValues
  computeNodeDepths
  computeNodeHeights

-- | The rest: the nodes placed and relaxed, the links stood on them, colour.
laidOut :: State SankeyGraphModel Unit
laidOut = do
  computeNodeBreadths
  computeLinkBreadths
  computeBackEdgeBreadths
  assignColors

resultOf :: SankeyGraphModel -> SankeyLayoutResult
resultOf model =
  { nodes: model.sankeyNodes
  , links: model.sankeyLinks
  , cycleAnalysis: classifyBackEdges model.sankeyNodes model.backEdgeLinks
  }

-- | A scale fixed by the caller, where `extent` would otherwise fit the
-- | chart to a box: `pixelsPerUnit` is the height of one unit of value, and
-- | `columnPitch` the distance from the left of one column to the left of
-- | the next.
type Scale = { pixelsPerUnit :: Number, columnPitch :: Number }

-- | The configuration whose extent gives the chart that scale: it keeps
-- | `extent.x0` and `extent.y0` and sets `extent.x1` and `extent.y1`, so
-- | that the fullest column is exactly full and the columns are
-- | `columnPitch` apart. Lay out with the result:
-- |
-- | ```purescript
-- | computeLayoutWithConfig rows (configAtScale scale rows config)
-- | ```
-- |
-- | which is `computeLayoutAtScale scale rows config`, but for reading the
-- | graph twice. It runs the layout as far as the columns (no relaxation),
-- | which is all the extent depends on. The scale comes out to within
-- | rounding: the layout still divides the height it is given by the
-- | fullest column.
configAtScale :: Scale -> Array LinkCSVRow -> SankeyConfig -> SankeyConfig
configAtScale scale linkInputs config = scaled scale (read linkInputs config)

-- | `computeLayoutWithConfig rows (configAtScale scale rows config)`, the
-- | same to the bit, reading the graph once.
computeLayoutAtScale :: Scale -> Array LinkCSVRow -> SankeyConfig -> SankeyLayoutResult
computeLayoutAtScale scale linkInputs config =
  resultOf $ flip execState model do
    modify_ _ { config = scaled scale model }
    laidOut
  where
  model = read linkInputs config

-- | The configuration of a model read, with the extent its scale gives.
scaled :: Scale -> SankeyGraphModel -> SankeyConfig
scaled scale model =
  config
    { extent =
        { x0: config.extent.x0
        , y0: config.extent.y0
        , x1: config.extent.x0 + config.nodeWidth + scale.columnPitch * toNumber (max 0 (columnCount - 1))
        , y1: config.extent.y0 + foldl max 0.0 (map columnHeight columns)
        }
    }
  where
  config = model.config
  nodes = computeNodeLayers model.sankeyNodes config config.extent.x0 config.extent.x1
  columnCount = if Array.null nodes then 0 else countLayers model.sankeyNodes config
  columns = columnsOf nodes
  columnHeight column
    | all (\node -> config.nodeMinHeight node.name <= 0.0) column =
        scale.pixelsPerUnit * foldl (\acc node -> acc + node.value) 0.0 column
          + config.nodePadding * toNumber (max 0 (length column - 1))
    | otherwise =
        foldl (\acc node -> acc + max (scale.pixelsPerUnit * node.value) (config.nodeMinHeight node.name)) 0.0 column
          + config.nodePadding * toNumber (max 0 (length column - 1))

-- ============================================================================
-- Step 1: Build Graph from Link Inputs
-- ============================================================================

-- | Every row, in order, as a fold. (Through 0.6.0 this was `for_` over
-- | `State`, which is not stack-safe: it overflowed at about 3,000 rows.)
addRows :: Array LinkCSVRow -> SankeyGraphModel -> SankeyGraphModel
addRows rows model = foldl (flip addRow) model rows

-- | Process each row of the CSV to get the information needed to build a Sankey
-- | Builds the DAG incrementally by adding edges
addRow :: LinkCSVRow -> SankeyGraphModel -> SankeyGraphModel
addRow link model =
  let
    -- A row may close a cycle, and may run from a node to itself: those are
    -- set aside as back-edges by `detectAndRemoveBackEdges`.
    s = M.lookup link.s model.nodeNameToID
    t = M.lookup link.t model.nodeNameToID

    -- Track which nodes are new (for nodeOrder - must match D3's Set insertion order: source first, then target)
    { sid, tid, nodeCount, newNodes } =
      case s, t of -- have we seen either or both of these nodes before?
        (Just sid), (Just tid) -> -- neither new, simple
          { nodeCount: model.nodeCount, sid, tid, newNodes: [] }
        -- one new, count increments by one
        (Just sid), Nothing ->
          { nodeCount: model.nodeCount + 1, sid, tid: NodeID model.nodeCount, newNodes: [ NodeID model.nodeCount ] }
        Nothing, (Just tid) ->
          { nodeCount: model.nodeCount + 1, sid: NodeID model.nodeCount, tid: tid, newNodes: [ NodeID model.nodeCount ] }
        -- both new, count increments by two (source added first, then target - matches D3's Set.add order)
        Nothing, Nothing
          -- a link from a new node to itself introduces one node, not two
          | link.s == link.t ->
              { nodeCount: model.nodeCount + 1, sid: NodeID model.nodeCount, tid: NodeID model.nodeCount, newNodes: [ NodeID model.nodeCount ] }
          | otherwise ->
              { nodeCount: model.nodeCount + 2, sid: NodeID model.nodeCount, tid: NodeID (model.nodeCount + 1), newNodes: [ NodeID model.nodeCount, NodeID (model.nodeCount + 1) ] }
  in
    model
    { linkCount = model.linkCount + 1
    , nodeCount = nodeCount
    , nodeNameToID = M.insert link.s sid $ M.insert link.t tid model.nodeNameToID
    , nodeIDToName = M.insert sid link.s $ M.insert tid link.t model.nodeIDToName
    , nodeOrder = model.nodeOrder <> newNodes -- Append new nodes in encounter order
    , graph = WG.addEdge sid tid link.v model.graph -- Add edge to digraph
    , sankeyLinks =
        snoc model.sankeyLinks $ initialiseSankeyLink { source: sid, target: tid, value: link.v, id: LinkID model.linkCount }
    }

-- | Once all the links have been made and all the source and target maps are filled we can create the sankeyNodes
-- | Uses nodeOrder to preserve encounter order (matching D3's JavaScript Set insertion order)
initialiseSankeyNodes :: State SankeyGraphModel Unit
initialiseSankeyNodes = do
  model <- get
  let
    -- Use nodeOrder (encounter order) instead of Map.keys (sorted order)
    -- This matches D3's JavaScript Set which preserves insertion order
    sankeyNodes = catMaybes $ (initialiseSankeyNode model) <$> model.nodeOrder
  modify_ _ { sankeyNodes = sankeyNodes }

-- ============================================================================
-- Step 1.5: Detect and remove back-edges (cycle support)
-- ============================================================================

-- | Detect cycles in the graph and partition edges into forward and back-edges.
-- | Uses findBackEdges from hylograph-graph for DFS back-edge classification.
-- | After this step, model.graph contains only forward edges (safe for BFS),
-- | model.sankeyLinks has forward links, and model.backEdgeLinks has back-edge links.
-- |
-- | **A link from a node to itself is a back-edge**, always: the depth-first
-- | search meets its target while that node is still open. So it gives its
-- | node no column and moves no other node. Like every back-edge it does
-- | count towards its node's value, once as flow in and once as flow out
-- | (`computeNodeValues`), so the node is tall enough for it to stand on
-- | both sides beside the links that go forward, and the widths on each side
-- | of a node still sum to no more than the node's height.
detectAndRemoveBackEdges :: State SankeyGraphModel Unit
detectAndRemoveBackEdges = do
  model <- get
  let backEdgePairs = findBackEdges (WG.toSimpleGraph model.graph)
  if Set.isEmpty backEdgePairs then pure unit -- Acyclic: no changes needed
  else do
    let isBackEdge link = Set.member (Tuple link.sourceIndex link.targetIndex) backEdgePairs
    let { yes: backLinks, no: forwardLinks } = Array.partition isBackEdge model.sankeyLinks
    let forwardEdges = Array.filter (\e -> not (Set.member (Tuple e.source e.target) backEdgePairs)) (WG.edges model.graph)
    let forwardGraph = WG.fromEdges forwardEdges
    modify_ _ { graph = forwardGraph, sankeyLinks = forwardLinks, backEdgeLinks = backLinks }

-- | The edges a depth-first search finds closing a cycle: the same edges,
-- | found in the same order, as `findBackEdges` in hylograph-graph (roots in
-- | the order of `graph.nodes`, each node's targets in their order), but the
-- | search keeps its own stack. hylograph-graph's recurses, and overflowed
-- | the JS stack on a path about 3,000 nodes deep.
findBackEdges :: forall node. Ord node => SimpleGraph node -> Set (Tuple node node)
findBackEdges graph = (foldl fromRoot { unseen: Set.fromFoldable graph.nodes, open: Set.empty, found: Set.empty } graph.nodes).found
  where
  targetsOf node = maybe [] Set.toUnfoldable (Map.lookup node graph.edges)

  enter node search = search { unseen = Set.delete node search.unseen, open = Set.insert node search.open }

  fromRoot search root
    | Set.member root search.unseen = descend ({ node: root, targets: targetsOf root, next: 0 } : Nil) (enter root search)
    | otherwise = search

  -- the path from the root, deepest node first; `next`: the place in its
  -- targets the search has reached
  descend path search = case path of
    Nil -> search
    frame : above -> case Array.index frame.targets frame.next of
      Nothing -> descend above search { open = Set.delete frame.node search.open }
      Just target
        | Set.member target search.open ->
            descend (frame { next = frame.next + 1 } : above) search { found = Set.insert (Tuple frame.node target) search.found }
        | Set.member target search.unseen ->
            descend ({ node: target, targets: targetsOf target, next: 0 } : frame { next = frame.next + 1 } : above) (enter target search)
        | otherwise ->
            descend (frame { next = frame.next + 1 } : above) search

-- ============================================================================
-- Step 2: computeNodeLinks - Build sourceLinks/targetLinks arrays
-- ============================================================================
-- | Done in first pass in PureScript solution

-- ============================================================================
-- Step 3: computeNodeValues - Calculate node.value (max flow)
-- ============================================================================

-- | For each node, compute value using the configured node value strategy.
-- | Includes BOTH forward and back-edge flows for accurate node sizing.
computeNodeValues :: State SankeyGraphModel Unit
computeNodeValues = do
  model <- get
  let (NodeValueStrategy valueFn) = model.config.nodeValueStrategy
  -- Include all flows (forward + back-edge) so node values reflect total throughput
  let allLinks = model.sankeyLinks <> model.backEdgeLinks
  -- each node's flows in the order of the links
  let incoming = foldl (\acc l -> Map.insertWith (<>) l.targetIndex [ l.value ] acc) Map.empty allLinks
  let outgoing = foldl (\acc l -> Map.insertWith (<>) l.sourceIndex [ l.value ] acc) Map.empty allLinks
  let updatedNodes = (setNodeValue valueFn incoming outgoing) <$> model.sankeyNodes
  modify_ _ { sankeyNodes = updatedNodes }
  where
  setNodeValue :: (FlowContext -> Number) -> Map NodeID (Array Number) -> Map NodeID (Array Number) -> SankeyNode -> SankeyNode
  setNodeValue valueFn incoming outgoing n = n
    { value = valueFn
        { incoming: fromMaybe [] (Map.lookup n.index incoming)
        , outgoing: fromMaybe [] (Map.lookup n.index outgoing)
        }
    }

-- ============================================================================
-- Step 4: computeNodeDepths - Left-to-right BFS (depth)
-- ============================================================================

-- | Compute depth for each node using breadth-first search from left
-- | This gives each node the depth of its longest path from any source
-- | D3 algorithm: start with SOURCE nodes (no incoming links), assign depth, then process targets
computeNodeDepths :: State SankeyGraphModel Unit
computeNodeDepths = do
  model <- get
  let n = length model.sankeyNodes
  -- Start with source nodes only (nodes with no incoming links)
  let sourceNodes = filter (\node -> Set.isEmpty node.targetLinks) model.sankeyNodes
  let initialCurrent = Set.fromFoldable $ map (_.index) sourceNodes
  -- Collect all targets from nodes in current set (targets = sourceLinks)
  let depths = breadthFirst _.sourceLinks model.sankeyNodes initialCurrent n
  modify_ _ { sankeyNodes = model.sankeyNodes <#> \node -> node { depth = fromMaybe node.depth (Map.lookup node.index depths) } }

-- | The last step at which a breadth-first walk along `onward` from `start`
-- | reaches each node: the longest path to it. Stops after `limit` steps
-- | (circular link detection). Visits only each step's nodes, where
-- | through 0.6.0 every step went through every node, which was quadratic
-- | in a chart's columns.
breadthFirst :: (SankeyNode -> Set NodeID) -> Array SankeyNode -> Set NodeID -> Int -> Map NodeID Int
breadthFirst onward nodes start limit = go 0 start Map.empty
  where
  byIndex = positionsOf nodes

  go :: Int -> Set NodeID -> Map NodeID Int -> Map NodeID Int
  go step current reached
    | Set.isEmpty current = reached
    | step > limit = reached
    | otherwise =
        let
          here = Array.mapMaybe (\id -> Map.lookup id byIndex) (Set.toUnfoldable current)
        in
          go (step + 1)
            (foldl (\acc node -> Set.union acc (onward node)) Set.empty here)
            (foldl (\acc node -> Map.insert node.index step acc) reached here)

-- ============================================================================
-- Step 5: computeNodeHeights - Right-to-left BFS (height)
-- ============================================================================

-- | Compute height for each node using breadth-first search from right
-- | Mirror of computeNodeDepths but going backwards using targetLinks
-- | Start with SINK nodes (no outgoing links), then process sources
computeNodeHeights :: State SankeyGraphModel Unit
computeNodeHeights = do
  model <- get
  let n = length model.sankeyNodes
  -- Start with sink nodes only (nodes with no outgoing links)
  let sinkNodes = filter (\node -> Set.isEmpty node.sourceLinks) model.sankeyNodes
  let initialCurrent = Set.fromFoldable $ map (_.index) sinkNodes
  -- Collect all sources from nodes in current set (sources = targetLinks)
  let heights = breadthFirst _.targetLinks model.sankeyNodes initialCurrent n
  modify_ _ { sankeyNodes = model.sankeyNodes <#> \node -> node { nodeHeight = fromMaybe node.nodeHeight (Map.lookup node.index heights) } }

-- ============================================================================
-- Step 6: computeNodeBreadths - Vertical positioning with relaxation
-- ============================================================================

-- | Calculate the global scale factor (ky) - pixels per unit of value
-- | Uses the minimum scale across all layers to ensure all nodes fit
calculateGlobalKy :: (String -> Number) -> Array SankeyNode -> Number -> Number -> Number -> Number
calculateGlobalKy least nodes y0 y1 padding = fittingScale least (columnsOf nodes) (y1 - y0) padding

-- | The scale (pixels to one unit of value) at which every column fits in
-- | `height`, with `padding` between nodes: the least of the columns'
-- | scales, leaving out a column that cannot fit at any scale.
fittingScale :: (String -> Number) -> Array (Array SankeyNode) -> Number -> Number -> Number
fittingScale least layers height padding =
  let
    scaleForLayer layerNodes =
      columnScale least (height - (toNumber (length layerNodes) - 1.0) * padding) layerNodes

    scales = map scaleForLayer layers
    nonEmptyScales = filter (\s -> s > 0.0) scales
  in
    -- Use minimum scale to ensure all nodes fit
    case Array.head nonEmptyScales of
      Just firstScale -> foldl min firstScale nonEmptyScales
      Nothing -> 1.0

-- | The scale at which a column's nodes are `available` pixels tall in
-- | all, a node being as tall as its value at the scale or as its least
-- | height (`least`, by name), whichever is more. 1.0 for a column with no
-- | value; no more than 0.0 where the least heights alone do not fit.
-- | Where no node has a least height it is D3's: `available` over the
-- | column's value.
columnScale :: (String -> Number) -> Number -> Array SankeyNode -> Number
columnScale least available column =
  if not (totalValue > 0.0) then 1.0
  else if all (\node -> least node.name <= 0.0) column then available / totalValue
  else fromMaybe (-1.0) (Array.findMap within segments)
  where
  totalValue = foldl (\sum node -> sum + node.value) 0.0 column

  -- a node with no value is its least height at any scale
  still = foldl (\sum node -> if node.value > 0.0 then sum else sum + max 0.0 (least node.name)) 0.0 column

  -- the nodes with value, by the scale at which their value outgrows
  -- their least height
  flowing = Array.sortWith _.turn $ Array.mapMaybe
    (\node -> if node.value > 0.0 then Just { value: node.value, least: max 0.0 (least node.name), turn: max 0.0 (least node.name) / node.value } else Nothing)
    column

  -- between the j-th turn and the next, the first j nodes are as tall as
  -- their value and the rest as their least height: a straight line in
  -- the scale, which meets `available` once if at all
  segments = Array.range 1 (length flowing) <#> \j ->
    let
      grown = Array.take j flowing
      held = Array.drop j flowing
      scale = (available - still - foldl (\sum f -> sum + f.least) 0.0 held) / foldl (\sum f -> sum + f.value) 0.0 grown
    in
      { scale
      , from: maybe 0.0 _.turn (Array.last grown)
      , to: maybe infinity _.turn (Array.head held)
      }

  within segment = if segment.scale >= segment.from && segment.scale <= segment.to then Just segment.scale else Nothing

-- | The nodes of each column from 0 to the furthest, in the order given;
-- | a column no node is in is empty. (A node in a column below 0 is in
-- | none, as through 0.6.0.)
columnsOf :: Array SankeyNode -> Array (Array SankeyNode)
columnsOf nodes = Array.range 0 maxLayer <#> \layer -> fromMaybe [] (Map.lookup layer grouped)
  where
  maxLayer = foldl (\acc node -> max acc node.layer) 0 nodes
  grouped = Map.fromFoldable $
    Array.groupBy (\a b -> a.layer == b.layer) (Array.sortWith _.layer nodes) <#> \column ->
      Tuple (NonEmptyArray.head column).layer (NonEmptyArray.toArray column)

-- | Compute node layers, x positions, and y positions with relaxation
-- | This is the main positioning algorithm that makes the Sankey look good
computeNodeBreadths :: State SankeyGraphModel Unit
computeNodeBreadths = do
  model <- get
  let config = model.config
  let extent = config.extent

  -- Step 6a: Assign nodes to layers and compute x positions
  let nodesWithLayers = computeNodeLayers model.sankeyNodes config extent.x0 extent.x1

  -- Calculate adjusted padding BEFORE initializeNodeBreadths
  -- D3 sankey.js:219: py = Math.min(py, (y1 - y0) / (d3.max(columns, c => c.length) - 1))
  let totalHeight = extent.y1 - extent.y0
  let layers = columnsOf nodesWithLayers
  let maxNodesInLayer = foldl (\acc layer -> max acc (length layer)) 0 layers
  let
    adjustedPadding =
      if maxNodesInLayer > 1 then min config.nodePadding (totalHeight / (toNumber maxNodesInLayer - 1.0))
      else config.nodePadding

  -- Step 6b: Initialize y positions by stacking nodes in each layer
  let nodesWithY = initializeNodeBreadths nodesWithLayers model.sankeyLinks config adjustedPadding extent.y0 extent.y1

  -- CRITICAL: Set link widths NOW, before relaxation (D3 does this in initializeNodeBreadths)
  -- Without this, targetTop/sourceTop use link.width=0 and calculations are wrong
  let ky = calculateGlobalKy config.nodeMinHeight nodesWithY extent.y0 extent.y1 adjustedPadding
  let linksWithWidth = map (\link -> link { width = link.value * ky }) model.sankeyLinks

  -- Step 6c: Run relaxation iterations to minimize crossings
  -- D3 doesn't pre-sort, it relies on relaxation + collision resolution to establish order
  -- IMPORTANT: Use linksWithWidth so targetTop/sourceTop have correct link widths
  -- Pass adjustedPadding to ensure consistent spacing throughout the algorithm
  let relaxedNodes = relaxation nodesWithY linksWithWidth config adjustedPadding extent.y0 extent.y1

  -- Store both nodes AND links (with widths) so computeLinkBreadths can use them
  modify_ _ { sankeyNodes = relaxedNodes, sankeyLinks = linksWithWidth }

-- | Step 6a: Compute node layers and x positions based on alignment strategy
computeNodeLayers :: Array SankeyNode -> SankeyConfig -> Number -> Number -> Array SankeyNode
computeNodeLayers nodes config x0 x1 =
  let
    numLayers = countLayers nodes config
    kx = (x1 - x0 - config.nodeWidth) / max 1.0 (toNumber (numLayers - 1))

    -- Apply alignment function to determine layer for each node
    nodesWithLayer = map
      ( \node ->
          let
            layer = fromMaybe (alignNodeToLayer config.alignment node numLayers) (config.nodeLayer node.name)
          in
            node { layer = layer }
      )
      nodes

    -- Set x0 and x1 based on layer
    nodesWithX = map
      ( \node ->
          let
            x0Pos = x0 + toNumber node.layer * kx
          in
            node { x0 = x0Pos, x1 = x0Pos + config.nodeWidth }
      )
      nodesWithLayer
  in
    nodesWithX

-- | How many columns the chart has: one more than the deepest node's depth,
-- | or than the furthest column the caller names, whichever is more.
countLayers :: Array SankeyNode -> SankeyConfig -> Int
countLayers nodes config =
  let
    maxDepth = foldl (\acc node -> max acc node.depth) 0 nodes
    maxNamed = foldl (\acc node -> max acc (fromMaybe 0 (config.nodeLayer node.name))) 0 nodes
  in
    max maxDepth maxNamed + 1

-- | Helper: Apply alignment strategy to determine which layer a node belongs to
alignNodeToLayer :: Alignment -> SankeyNode -> Int -> Int
alignNodeToLayer alignment node numLayers =
  case alignment of
    Left -> node.depth
    Right -> max 0 (numLayers - 1 - node.nodeHeight)
    Justify ->
      if Set.isEmpty node.sourceLinks -- sink node (no outgoing links)
      then numLayers - 1
      else node.depth
    Center ->
      if not (Set.isEmpty node.targetLinks) -- has incoming links
      then node.depth
      else 0 -- source node

-- | Step 6b: Initialize vertical (y) positions by stacking nodes in each layer
-- | Takes pre-calculated adjustedPadding from caller
-- | D3 behavior: uses input order (no sorting) unless a custom sort is specified
initializeNodeBreadths :: Array SankeyNode -> Array SankeyLink -> SankeyConfig -> Number -> Number -> Number -> Array SankeyNode
initializeNodeBreadths nodes _links config padding y0 y1 =
  let
    -- Group nodes by layer (preserving input order within each layer)
    layers = map (maybe identity sortBy config.nodeSort) (columnsOf nodes)

    -- Calculate ky: vertical scale factor (pixels per unit of value)
    totalHeight = y1 - y0
    ky = fittingScale config.nodeMinHeight layers totalHeight padding

    -- Position nodes in each layer vertically (using adjusted padding from caller)
    -- D3 uses input order - no sorting here
    positionedLayers = map (positionLayer ky padding y0) layers

    -- Flatten back to single array
    positioned = Array.concat positionedLayers
  in
    positioned
  where
  -- Position all nodes in a single layer
  positionLayer :: Number -> Number -> Number -> Array SankeyNode -> Array SankeyNode
  positionLayer ky gap yStart layerNodes =
    let
      -- Phase 1: Stack nodes vertically with padding
      stacked = foldl
        ( \acc node ->
            let
              currentY = acc.y
              nodeHeight = max (node.value * ky) (config.nodeMinHeight node.name)
              positioned = node { y0 = currentY, y1 = currentY + nodeHeight }
            in
              { nodes: Array.snoc acc.nodes positioned
              , y: currentY + nodeHeight + gap
              }
        )
        { nodes: [], y: yStart }
        layerNodes

      -- Phase 2: Add extra spacing adjustment (D3 sankey.js:223-228)
      -- This distributes unused vertical space evenly across nodes
      lastY = stacked.y
      extraSpacing = (y1 - lastY + gap) / (toNumber (length layerNodes) + 1.0)

      adjusted = mapWithIndex
        ( \i node ->
            let
              shift = extraSpacing * (toNumber (i + 1))
            in
              node { y0 = node.y0 + shift, y1 = node.y1 + shift }
        )
        stacked.nodes
    in
      adjusted

-- | Step 6c: Relaxation - iteratively adjust node positions to minimize crossings
-- Uses exponential decay of alpha to dampen adjustments over iterations (like D3)
--
-- Known difference from d3-sankey 0.12.3. D3 keeps each node's link order
-- (`sourceLinks`, `targetLinks`) as state and re-sorts it only when a
-- neighbouring node is relaxed, not after collision resolution; `sourceTop` and
-- `targetTop` therefore often read an order that is stale for the current
-- positions. Here the order is derived from current positions every time it is
-- needed. Layering, node heights and the initial stacking are identical to
-- D3's; from the first relaxation pass on the y positions differ (up to 37px
-- in 600 on the energy dataset after 6 iterations). A copy of d3-sankey
-- changed to read a fresh order agrees with this module to 1e-12 at every
-- iteration count, which is what shows this is the only difference.
relaxation :: Array SankeyNode -> Array SankeyLink -> SankeyConfig -> Number -> Number -> Number -> Array SankeyNode
relaxation nodes links config padding y0 y1 =
  -- Guard: if iterations <= 0, skip relaxation entirely (prevents NaN from 0/0)
  if iterations <= 0 then nodes
  else
    let
      done = relaxed unit
    in
      map (\node -> fromMaybe node (Map.lookup node.index done)) nodes
  where
  iterations = config.iterations

  -- Run iterations with decreasing alpha
  -- D3 uses exponential decay: alpha = Math.pow(0.99, i)
  -- (a function, so that it is not worked out when there are no iterations)
  relaxed :: Unit -> Positions
  relaxed _ = foldl
    ( \positions i ->
        let
          -- Exponential decay matching D3 exactly
          alpha = pow 0.99 (toNumber i)
          -- Beta parameter for collision resolution (increases over iterations)
          beta = max (1.0 - alpha) (toNumber (i + 1) / toNumber iterations)
        in
          -- Relax right to left (by decreasing layer), then left to right
          relaxByLayer true alpha beta (relaxByLayer false alpha beta positions)
    )
    (positionsOf nodes)
    (Array.range 0 (iterations - 1))

  -- D3's ascendingBreadth, unless the caller fixed the order within columns.
  order :: SankeyNode -> SankeyNode -> Ordering
  order = fromMaybe (\a b -> compare a.y0 b.y0) config.nodeSort

  -- each column's nodes, in the order of `nodes`; links by node, in the
  -- order of `links`
  columns :: Array (Array NodeID)
  columns = map (map _.index) (columnsOf nodes)
  maxLayer = foldl (\acc node -> max acc node.layer) 0 nodes
  outgoing = linksBy _.sourceIndex links
  incoming = linksBy _.targetIndex links

  current :: Positions -> Array NodeID -> Array SankeyNode
  current positions = Array.mapMaybe (\id -> Map.lookup id positions)

  -- Relax all nodes layer by layer, with alpha controlling adjustment strength
  -- D3 skips: layer 0 in left-to-right pass, last layer in right-to-left pass
  -- (`Array.range 1 0` is [1, 0]: a chart of one column relaxes it, as
  -- through 0.6.0)
  relaxByLayer :: Boolean -> Number -> Number -> Positions -> Positions
  relaxByLayer ascending alpha beta positions =
    foldl (\ps layerIdx -> relaxLayer ascending alpha beta layerIdx ps) positions layerIndices
    where
    layerIndices =
      if ascending then Array.range 1 maxLayer -- Skip layer 0
      else Array.reverse (Array.range 0 (maxLayer - 1)) -- Skip last layer

  -- Relax a single layer, with alpha controlling how much to move toward weighted center
  -- ascending tells us if we're going left-to-right (true) or right-to-left (false)
  -- KEY: D3 processes nodes ONE AT A TIME, updating positions immediately
  relaxLayer :: Boolean -> Number -> Number -> Int -> Positions -> Positions
  relaxLayer ascending alpha beta layerIdx positions =
    let
      members = fromMaybe [] (columns !! layerIdx)
      -- D3 processes the column in y0 order from the previous iteration
      inOrder = map _.index (Array.sortBy order (current positions members))

      -- Process each node one at a time, so the next node sees the change
      afterRelax = foldl
        ( \ps nodeIdx -> case Map.lookup nodeIdx ps of
            Nothing -> ps
            Just node ->
              let
                -- D3: relaxLeftToRight (ascending) looks at INCOMING links, uses sourceTop
                -- D3: relaxRightToLeft (descending) looks at OUTGOING links, uses targetTop
                weightedY =
                  if ascending then weightedFromSources node ps
                  else weightedFromTargets node ps
                -- D3 formula: dy = (y / w - node.y0) * alpha
                dy = (weightedY - node.y0) * alpha
              in
                Map.insert nodeIdx (node { y0 = node.y0 + dy, y1 = node.y1 + dy }) ps
        )
        positions
        inOrder

      -- Sort by y0 position (D3's ascendingBreadth), then resolve overlaps
      resolved = resolveCollisions (Array.sortBy order (current afterRelax members)) padding y0 y1 beta
    in
      foldl (\ps node -> Map.insert node.index node ps) afterRelax resolved

  -- A node's links, ordered by where the node at their other end stands
  -- (ties by link index, as D3's ascendingSourceBreadth and
  -- ascendingTargetBreadth)
  byBreadth :: (SankeyLink -> NodeID) -> Positions -> Array SankeyLink -> Array SankeyLink
  byBreadth end positions = sortByBreadth (\link -> _.y0 <$> Map.lookup (end link) positions)

  outOf :: NodeID -> Array SankeyLink
  outOf id = fromMaybe [] (Map.lookup id outgoing)

  inOf :: NodeID -> Array SankeyLink
  inOf id = fromMaybe [] (Map.lookup id incoming)

  -- Calculate weighted y-position based on OUTGOING links (targets)
  -- Used in relaxRightToLeft - D3 uses targetTop for this pass
  -- D3 sankey.js:268-289
  weightedFromTargets :: SankeyNode -> Positions -> Number
  weightedFromTargets node positions =
    let
      -- outgoing links sorted by target y position (with tie-breaker by link index)
      sourceOutgoing = byBreadth _.targetIndex positions (outOf node.index)
      result = foldl
        ( \acc link -> case Map.lookup link.targetIndex positions of
            Just targetNode ->
              let
                layerDist = toNumber (targetNode.layer - node.layer)
                v = link.value * max 1.0 layerDist
                -- targetTop(source, target) - calculate ideal y for source based on target
                idealY = targetTop node targetNode sourceOutgoing positions
              in
                { sum: acc.sum + idealY * v, totalWeight: acc.totalWeight + v }
            Nothing -> acc
        )
        { sum: 0.0, totalWeight: 0.0 }
        sourceOutgoing
    in
      if result.totalWeight > 0.0 then result.sum / result.totalWeight
      else node.y0

  -- Calculate weighted y-position based on INCOMING links (sources)
  -- Used in relaxLeftToRight - D3 uses sourceTop for this pass
  -- D3 sankey.js:245-266
  weightedFromSources :: SankeyNode -> Positions -> Number
  weightedFromSources node positions =
    let
      -- incoming links sorted by source y position (with tie-breaker by link index)
      targetIncoming = byBreadth _.sourceIndex positions (inOf node.index)
      result = foldl
        ( \acc link -> case Map.lookup link.sourceIndex positions of
            Just sourceNode ->
              let
                layerDist = toNumber (node.layer - sourceNode.layer)
                v = link.value * max 1.0 layerDist
                -- sourceTop(source, target) - calculate ideal y for target based on source
                idealY = sourceTop sourceNode node targetIncoming positions
              in
                { sum: acc.sum + idealY * v, totalWeight: acc.totalWeight + v }
            Nothing -> acc
        )
        { sum: 0.0, totalWeight: 0.0 }
        targetIncoming
    in
      if result.totalWeight > 0.0 then result.sum / result.totalWeight
      else node.y0

  -- D3's targetTop: Calculate ideal source.y0 based on target position
  -- Used in relaxRightToLeft: sources are positioned based on their targets
  -- D3 formula: starts from target.y0, adjusts for link stacking at both ends.
  -- `sourceOutgoing`: the source's outgoing links, by target breadth.
  targetTop :: SankeyNode -> SankeyNode -> Array SankeyLink -> Positions -> Number
  targetTop source target sourceOutgoing positions =
    let
      -- all incoming links to target, sorted by source y (with tie-breaker by link index)
      targetIncoming = byBreadth _.sourceIndex positions (inOf target.index)

      numTargetLinks = toNumber (Array.length targetIncoming)

      -- Start position: target.y0 offset for centering links at target
      startY = target.y0 - (numTargetLinks - 1.0) * padding / 2.0

      -- Sum widths of links before this source-target link at target
      yAtTarget = foldl
        ( \acc link ->
            if acc.found then acc
            else if link.sourceIndex == source.index then acc { found = true }
            else { y: acc.y + link.width + padding, found: false }
        )
        { y: startY, found: false }
        targetIncoming

      -- Subtract widths of links before this source-target link at source
      yFinal = foldl
        ( \acc link ->
            if acc.found then acc
            else if link.targetIndex == target.index then acc { found = true }
            else { y: acc.y - link.width, found: false }
        )
        { y: yAtTarget.y, found: false }
        sourceOutgoing
    in
      yFinal.y

  -- D3's sourceTop: Calculate ideal target.y0 based on source position
  -- Used in relaxLeftToRight: targets are positioned based on their sources
  -- D3 formula: starts from source.y0, adjusts for link stacking at both ends.
  -- `targetIncoming`: the target's incoming links, by source breadth.
  sourceTop :: SankeyNode -> SankeyNode -> Array SankeyLink -> Positions -> Number
  sourceTop source target targetIncoming positions =
    let
      -- all outgoing links from source, sorted by target y (with tie-breaker by link index)
      sourceOutgoing = byBreadth _.targetIndex positions (outOf source.index)

      numSourceLinks = toNumber (Array.length sourceOutgoing)

      -- Start position: source.y0 offset for centering links at source
      startY = source.y0 - (numSourceLinks - 1.0) * padding / 2.0

      -- Sum widths of links before this source-target link at source
      yAtSource = foldl
        ( \acc link ->
            if acc.found then acc
            else if link.targetIndex == target.index then acc { found = true }
            else { y: acc.y + link.width + padding, found: false }
        )
        { y: startY, found: false }
        sourceOutgoing

      -- Subtract widths of links before this source-target link at target
      yFinal = foldl
        ( \acc link ->
            if acc.found then acc
            else if link.sourceIndex == source.index then acc { found = true }
            else { y: acc.y - link.width, found: false }
        )
        { y: yAtSource.y, found: false }
        targetIncoming
    in
      yFinal.y

-- | Resolve collisions by pushing overlapping nodes apart, the nodes of one
-- | column in order. D3 approach: start from MIDDLE, push outward in both
-- | directions. This preserves the relative positions better than starting
-- | from edges. beta dampens collision resolution (starts low, increases
-- | over iterations).
resolveCollisions :: Array SankeyNode -> Number -> Number -> Number -> Number -> Array SankeyNode
resolveCollisions sorted padding yMin yMax beta = case sorted !! middleIdx of
  Nothing -> sorted
  Just middle ->
    sorted
      -- Phase 1: push nodes UP from the middle, from just above its top
      # upFrom (middleIdx - 1) (middle.y0 - padding)
      -- Phase 2: push nodes DOWN from the middle, from just below its bottom
      # downFrom (middleIdx + 1) (middle.y1 + padding)
      -- Phase 3: clamp to bounds - push up from bottom edge
      # upFrom (n - 1) yMax
      -- Phase 4: clamp to bounds - push down from top edge
      # downFrom 0 yMin
  where
  n = Array.length sorted
  middleIdx = n / 2

  -- Push overlapping nodes UP, from `start` down to the first; those below
  -- `start` are left alone (D3 multiplies the displacement by beta)
  upFrom :: Int -> Number -> Array SankeyNode -> Array SankeyNode
  upFrom start y nodes
    | start < 0 || start >= Array.length nodes = nodes
    | otherwise = (mapAccumR pushUp y (take (start + 1) nodes)).value <> drop (start + 1) nodes

  pushUp below node =
    let
      dy = (node.y1 - below) * beta
      moved = if dy > epsilon then node { y0 = node.y0 - dy, y1 = node.y1 - dy } else node
    in
      { accum: moved.y0 - padding, value: moved }

  -- Push overlapping nodes DOWN, from `start` to the last
  downFrom :: Int -> Number -> Array SankeyNode -> Array SankeyNode
  downFrom start y nodes
    | start < 0 || start >= Array.length nodes = nodes
    | otherwise = take start nodes <> (mapAccumL pushDown y (drop start nodes)).value

  pushDown above node =
    let
      dy = (above - node.y0) * beta
      moved = if dy > epsilon then node { y0 = node.y0 + dy, y1 = node.y1 + dy } else node
    in
      { accum: moved.y1 + padding, value: moved }

-- | Links ordered by where the node at one end stands (`breadth`: its top,
-- | if it is placed), ties and unplaced ends by link index, as D3's
-- | ascendingSourceBreadth and ascendingTargetBreadth. Each end is looked
-- | up once, not once a comparison.
sortByBreadth :: (SankeyLink -> Maybe Number) -> Array SankeyLink -> Array SankeyLink
sortByBreadth breadth links = map _.link $ Array.sortBy order (links <#> \link -> { link, at: breadth link })
  where
  order a b = case a.at, b.at of
    Just ya, Just yb -> compare ya yb <> compare a.link.index b.link.index
    _, _ -> compare a.link.index b.link.index

-- | Where each node stands, by its index.
type Positions = Map NodeID SankeyNode

positionsOf :: Array SankeyNode -> Positions
positionsOf nodes = Map.fromFoldable (nodes <#> \node -> Tuple node.index node)

-- | Links by one of their ends, each node's in the order given.
linksBy :: (SankeyLink -> NodeID) -> Array SankeyLink -> Map NodeID (Array SankeyLink)
linksBy end = foldl (\acc link -> Map.insertWith (<>) (end link) [ link ] acc) Map.empty

-- ============================================================================
-- Step 7: computeLinkBreadths - Link y positions
-- ============================================================================

-- | Compute y0 and y1 positions for each link and set link widths
-- | This determines where each link connects to its source and target nodes
computeLinkBreadths :: State SankeyGraphModel Unit
computeLinkBreadths = do
  model <- get
  let config = model.config

  -- First, set link widths based on values (need ky from nodes)
  let ky = calculateGlobalKy config.nodeMinHeight model.sankeyNodes config.extent.y0 config.extent.y1 config.nodePadding
  let linksWithWidth = map (\link -> link { width = link.value * ky }) model.sankeyLinks

  -- Then calculate y positions for each link
  let linksWithY = calculateLinkYPositions model.sankeyNodes linksWithWidth

  modify_ _ { sankeyLinks = linksWithY }
  where
  -- Calculate y0 and y1 for each link based on node positions: each node's
  -- links stacked down its side from its top, ordered by where the node at
  -- the other end stands (ties by link index, as D3's ascendingTargetBreadth
  -- and ascendingSourceBreadth), so as to cross as little as may be
  calculateLinkYPositions :: Array SankeyNode -> Array SankeyLink -> Array SankeyLink
  calculateLinkYPositions nodes links =
    links <#> \link -> link
      { y0 = fromMaybe link.y0 (Map.lookup link.index y0s)
      , y1 = fromMaybe link.y1 (Map.lookup link.index y1s)
      }
    where
    positions = positionsOf nodes
    outgoing = linksBy _.sourceIndex links
    incoming = linksBy _.targetIndex links

    y0s = foldl (\acc node -> stack _.targetIndex node (fromMaybe [] (Map.lookup node.index outgoing)) acc) Map.empty nodes
    y1s = foldl (\acc node -> stack _.sourceIndex node (fromMaybe [] (Map.lookup node.index incoming)) acc) Map.empty nodes

    -- the centre of each link, stacked from the node's top
    stack :: (SankeyLink -> NodeID) -> SankeyNode -> Array SankeyLink -> Map LinkID Number -> Map LinkID Number
    stack end node side centres =
      ( foldl
          (\acc link -> { y: acc.y + link.width, centres: Map.insert link.index (acc.y + link.width / 2.0) acc.centres })
          { y: node.y0, centres }
          (byEnd end side)
      ).centres

    byEnd end = sortByBreadth (\link -> _.y0 <$> Map.lookup (end link) positions)

-- ============================================================================
-- Step 7.5: Compute back-edge link widths
-- ============================================================================

-- | Set widths on back-edge links using the same scale factor as forward
-- | links, and where each stands on its two nodes: `y0` is its centre on the
-- | right side of its source, `y1` its centre on the left side of its target.
-- | On each side the back-edges stand below the links that go forward, in
-- | input order. A node's value counts its back-edges, so under
-- | `sankeyNodeValue` there is room for them inside the node.
-- |
-- | (Through 0.5.0 both were left at 0.0.)
computeBackEdgeBreadths :: State SankeyGraphModel Unit
computeBackEdgeBreadths = do
  model <- get
  let config = model.config
  let ky = calculateGlobalKy config.nodeMinHeight model.sankeyNodes config.extent.y0 config.extent.y1 config.nodePadding
  let widened = sortBy (\a b -> compare a.index b.index) (map (\link -> link { width = link.value * ky }) model.backEdgeLinks)
  let
    -- the forward links' widths on each side of each node, summed in link order
    forwardOuts = foldl (\acc link -> Map.insertWith (+) link.sourceIndex link.width acc) Map.empty model.sankeyLinks
    forwardIns = foldl (\acc link -> Map.insertWith (+) link.targetIndex link.width acc) Map.empty model.sankeyLinks
    forwardOut node = fromMaybe 0.0 (Map.lookup node forwardOuts)
    forwardIn node = fromMaybe 0.0 (Map.lookup node forwardIns)
    tops = Map.fromFoldable (model.sankeyNodes <#> \n -> Tuple n.index n.y0)
    top node = fromMaybe 0.0 (Map.lookup node tops)
    stood = foldl
      ( \acc link ->
          let
            leftBefore = fromMaybe 0.0 (Map.lookup link.sourceIndex acc.out)
            enteredBefore = fromMaybe 0.0 (Map.lookup link.targetIndex acc.into)
          in
            { links: Map.insert link.index link
                { y0 = top link.sourceIndex + forwardOut link.sourceIndex + leftBefore + link.width / 2.0
                , y1 = top link.targetIndex + forwardIn link.targetIndex + enteredBefore + link.width / 2.0
                }
                acc.links
            , out: Map.insertWith (+) link.sourceIndex link.width acc.out
            , into: Map.insertWith (+) link.targetIndex link.width acc.into
            }
      )
      { links: Map.empty, out: Map.empty, into: Map.empty }
      widened
  -- in the order they were set aside in, as before
  let placed = map (\link -> fromMaybe link (Map.lookup link.index stood.links)) model.backEdgeLinks
  modify_ _ { backEdgeLinks = placed }

-- ============================================================================
-- Cycle classification
-- ============================================================================

-- | Classify back-edges into end-cyclic and interior-cyclic based on node layers.
-- | End-cyclic: source in max layer AND target in layer 0 (the diagram "repeats").
-- | Interior-cyclic: all other back-edges (local loops within the diagram).
classifyBackEdges :: Array SankeyNode -> Array SankeyLink -> CycleAnalysis
classifyBackEdges nodes backLinks =
  if Array.null backLinks then
    { topology: Acyclic, endCycles: [], interiorCycles: [] }
  else
    let
      maxLayer = foldl (\acc node -> max acc node.layer) 0 nodes
      nodeLayerMap = M.fromFoldable $ map (\n -> Tuple n.index n.layer) nodes

      isEndCyclic :: SankeyLink -> Boolean
      isEndCyclic link =
        let srcLayer = fromMaybe (-1) $ M.lookup link.sourceIndex nodeLayerMap
            tgtLayer = fromMaybe (-1) $ M.lookup link.targetIndex nodeLayerMap
        in srcLayer == maxLayer && tgtLayer == 0

      { yes: endCycles, no: interiorCycles } = Array.partition isEndCyclic backLinks

      topology = case Array.null endCycles, Array.null interiorCycles of
        true, true -> Acyclic
        false, true -> EndCyclic
        true, false -> InteriorCyclic
        false, false -> MixedCyclic
    in
      { topology, endCycles, interiorCycles }

-- ============================================================================
-- Step 8: Assign Colors
-- ============================================================================

-- | Assign colors to nodes and links based on color mode
assignColors :: State SankeyGraphModel Unit
assignColors = do
  model <- get
  let config = model.config

  -- Assign colors to nodes using a simple color palette
  let
    colors =
      [ "#1f77b4"
      , "#ff7f0e"
      , "#2ca02c"
      , "#d62728"
      , "#9467bd"
      , "#8c564b"
      , "#e377c2"
      , "#7f7f7f"
      , "#bcbd22"
      , "#17becf"
      ]
    nodesWithColor = mapWithIndex
      ( \i node ->
          node { color = fromMaybe "#999" (colors !! (i `mod` length colors)) }
      )
      model.sankeyNodes

  -- Helper function to assign link color based on mode
  let
    colorOf :: Map NodeID String
    colorOf = Map.fromFoldable (nodesWithColor <#> \n -> Tuple n.index n.color)

    assignLinkColor :: LinkColorMode -> SankeyLink -> SankeyLink
    assignLinkColor mode link =
      case mode of
        SourceColor ->
          link { color = fromMaybe "#999" (Map.lookup link.sourceIndex colorOf) }
        TargetColor ->
          link { color = fromMaybe "#999" (Map.lookup link.targetIndex colorOf) }
        SourceTargetGradient ->
          let (LinkID idx) = link.index
          in link { color = "url(#sankey-gradient-" <> show idx <> ")" }
        StaticColor c ->
          link { color = c }

  -- Assign colors to forward links and back-edge links
  let linksWithColor = map (assignLinkColor config.linkColorMode) model.sankeyLinks
  let backLinksWithColor = map (assignLinkColor config.linkColorMode) model.backEdgeLinks

  modify_ _ { sankeyNodes = nodesWithColor, sankeyLinks = linksWithColor, backEdgeLinks = backLinksWithColor }
