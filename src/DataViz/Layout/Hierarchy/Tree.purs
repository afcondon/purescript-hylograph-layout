-- | DataViz.Layout.Hierarchy.Tree
-- |
-- | Tidy tree layout: Reingold-Tilford contours, with sibling subtrees placed
-- | by the rule of Buchheim, Jünger and Leipert ("Improving Walker's Algorithm
-- | to Run in Linear Time", 2002), which is what d3-hierarchy's `d3.tree` uses.
-- | With uniform separation the x coordinates agree with `d3.tree` up to the
-- | scaling to `size` (checked against d3-hierarchy on random trees; see
-- | `placeSiblings`). This implementation is not linear time: contours are
-- | plain lists, merged at every level.
module DataViz.Layout.Hierarchy.Tree
  ( TreeConfig
  , defaultTreeConfig
  , withLayerScale
  , withLayerSeparation
  , withSeparation
  , Contour
  , Contours(..)
  , tree
  , treeWithSorting
  -- * Size-aware layout
  , NodeSize
  , treeSized
  , NaturalTreeConfig
  , treeSizedNatural
  , laidTree
  ) where

import Prelude

import Control.Comonad.Cofree (head, tail)
import Data.Tree (Tree, mkTree)
import Data.List (List(..), fromFoldable, length, scanl, zipWith)
import Data.Foldable (maximum, minimum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Data.Array as Array
import Data.Int (toNumber)
import Data.Map as Map
import Data.Map (Map)
import DataViz.Layout.Sized (Box, Laid, Size, boundingBox, boxAround)

-- | Configuration for tree layout
-- |
-- | The `separation` function controls horizontal spacing between adjacent nodes.
-- | It receives the node data for two adjacent nodes and returns the desired separation.
-- | Default behavior uses `minSeparation` for all nodes.
-- |
-- | The `layerScale` function controls vertical spacing between depth levels.
-- | It receives the depth (0 = root) and returns a scale factor for that level.
-- | Default is identity (linear scaling).
-- |
-- | Example for "flatter at top" effect:
-- | ```purescript
-- | config { layerScale = \depth -> toNumber depth ** 1.5 }
-- | ```
type TreeConfig a =
  { size :: { width :: Number, height :: Number }
  , minSeparation :: Number -- Minimum horizontal separation between siblings
  , separation :: Maybe (a -> a -> Number) -- Custom separation function based on node data
  , layerScale :: Maybe (Int -> Number) -- Custom vertical spacing by depth
  , layerSeparation :: Maybe Number -- Fixed pixel separation between layers (overrides height-based scaling)
  }

-- | Default configuration
defaultTreeConfig :: forall a. TreeConfig a
defaultTreeConfig =
  { size: { width: 800.0, height: 600.0 }
  , minSeparation: 1.0
  , separation: Nothing
  , layerScale: Nothing
  , layerSeparation: Nothing
  }

-- | Configuration with custom layer scaling
-- |
-- | Common patterns:
-- | - `\d -> toNumber d ** 1.5` - compressed at top, expanded at bottom
-- | - `\d -> log (toNumber d + 1.0)` - very flat at top
-- | - `\d -> sqrt (toNumber d)` - moderate compression at top
withLayerScale :: forall a. (Int -> Number) -> TreeConfig a -> TreeConfig a
withLayerScale scale config = config { layerScale = Just scale }

-- | Configuration with custom separation function
-- |
-- | Example for radius-based separation:
-- | ```purescript
-- | withSeparation (\a b -> (a.radius + b.radius) / 2.0 + 1.0) config
-- | ```
withSeparation :: forall a. (a -> a -> Number) -> TreeConfig a -> TreeConfig a
withSeparation sep config = config { separation = Just sep }

-- | Configuration with fixed layer separation in pixels
-- |
-- | When set, layers are spaced by a fixed pixel amount rather than
-- | being normalized to fit within the configured height. This gives
-- | consistent vertical spacing regardless of tree depth.
-- |
-- | Example for 60px between layers:
-- | ```purescript
-- | withLayerSeparation 60.0 config
-- | ```
withLayerSeparation :: forall a. Number -> TreeConfig a -> TreeConfig a
withLayerSeparation sep config = config { layerSeparation = Just sep }

-- | A contour is a list of offsets at each depth level
-- | Represents the left or right edge of a subtree
type Contour = List Number

-- | Contours for a subtree: left edge and right edge at each depth
data Contours = Contours
  { left :: Contour -- Leftmost x offset at each depth
  , right :: Contour -- Rightmost x offset at each depth
  }

-- | Single node contours (just the root at position 0)
singletonContours :: Contours
singletonContours = Contours { left: Cons 0.0 Nil, right: Cons 0.0 Nil }

-- | Tree layout in 3 steps:
-- | 1. render: Bottom-up pass computing relative positions (distances from parent)
-- | 2. petrify: Top-down pass converting distances to absolute (x,y) coordinates
-- | 3. scale: Scale abstract coordinates to pixel coordinates
-- |
-- | Uses Tuple annotation to temporarily hold offset values during layout computation
-- | Input must have x, y, depth fields (initial values don't matter, they'll be overwritten)
tree
  :: forall r
   . TreeConfig { x :: Number, y :: Number, depth :: Int | r }
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
tree config inputTree =
  let
    -- Step 1: Add depth field
    withDepth = addDepth 0 inputTree

    -- Step 2: Compute relative positions (bottom-up)
    -- Annotates tree with Tuple { offset :: Number } original
    rendered = render config.minSeparation config.separation withDepth

    -- Step 3: Convert offsets to absolute coordinates (top-down)
    -- Strips Tuple annotation, adds x and y fields
    withCoords = petrify 0.0 rendered

    -- Step 4: Scale to final pixel coordinates
    scaled = scaleToPixels config withCoords
  in
    scaled

-- | Tree layout with height-based sorting for consistent ordering with Cluster
-- | Use this variant when your tree has height computed and you want sorted children
treeWithSorting
  :: forall r
   . TreeConfig { x :: Number, y :: Number, depth :: Int, height :: Int | r }
  -> Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r }
  -> Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r }
treeWithSorting config inputTree =
  let
    -- Step 1: Add depth field
    withDepth = addDepth 0 inputTree

    -- Step 2: Compute height field (distance from deepest leaf)
    withHeight = addHeightField withDepth

    -- Step 3: Sort children by height (descending) for consistent ordering with Cluster
    sorted = sortByHeight withHeight

    -- Step 4: Compute relative positions (bottom-up)
    -- Annotates tree with Tuple { offset :: Number } original
    rendered = render config.minSeparation config.separation sorted

    -- Step 5: Convert offsets to absolute coordinates (top-down)
    -- Strips Tuple annotation, adds x and y fields
    withCoords = petrify 0.0 rendered

    -- Step 6: Scale to final pixel coordinates
    scaled = scaleToPixels config withCoords
  in
    scaled

-- | Update depth field (top-down traversal)
-- | Input must already have depth field, which gets overwritten
addDepth :: forall r. Int -> Tree { x :: Number, y :: Number, depth :: Int | r } -> Tree { x :: Number, y :: Number, depth :: Int | r }
addDepth currentDepth t =
  let val = head t
      children = tail t
  in mkTree (val { depth = currentDepth }) (map (addDepth (currentDepth + 1)) children)

-- | Bottom-up pass: compute relative positions using contour scanning
-- | Annotates tree with Tuple containing offset and original data
render
  :: forall r
   . Number
  -> Maybe ({ x :: Number, y :: Number, depth :: Int | r } -> { x :: Number, y :: Number, depth :: Int | r } -> Number)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
render minSep separationFn inputTree =
  case renderWithContours inputTree of
    Tuple t _ -> t
  where
  -- Internal function that also returns contours (captures minSep and separationFn from outer scope)
  renderWithContours :: Tree { x :: Number, y :: Number, depth :: Int | r } -> Tuple (Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })) Contours
  renderWithContours t =
    let
      val = head t
      children = tail t
      childCount = length children
    in
      case childCount of
        -- Leaf node: offset = 0, contours = singleton
        0 -> Tuple (mkTree (Tuple { offset: 0.0 } val) Nil) singletonContours

        -- Internal node: process children, position them, compute contours
        _ ->
          let
            -- Recursively process all children to get their trees and contours
            childResults = map renderWithContours children
            childTrees = map (\(Tuple tr _) -> tr) childResults
            childContours = map (\(Tuple _ c) -> c) childResults

            -- Extract root node data from each child tree for separation calculation
            childRootData = map getRootData childTrees

            -- Compute base separations for adjacent pairs using separation function
            baseSeparations = computeBaseSeparations minSep separationFn childRootData

            -- Position children: first at 0, each later one against everything
            -- already placed to its left. These are absolute positions within
            -- the sibling group.
            childAbsoluteOffsets = fromFoldable $ placeSiblings
              (Array.fromFoldable baseSeparations)
              (Array.fromFoldable childContours)

            -- Parent is centered at midpoint of leftmost and rightmost child
            leftmostOffset = fromMaybe 0.0 $ Array.head $ Array.fromFoldable childAbsoluteOffsets
            rightmostOffset = fromMaybe 0.0 $ Array.last $ Array.fromFoldable childAbsoluteOffsets
            parentOffset = (leftmostOffset + rightmostOffset) / 2.0

            -- Convert child offsets to be relative to parent's centered position
            -- Each child's offset = absoluteOffset - parentOffset
            childRelativeOffsets = map (\absOffset -> absOffset - parentOffset) childAbsoluteOffsets

            -- Update each child tree with its relative offset
            childrenWithOffsets = zipWith updateOffset childTrees childRelativeOffsets

            -- Combine child contours into parent contours
            parentContours = spliceContours childRelativeOffsets childContours

            resultTree = mkTree (Tuple { offset: parentOffset } val) childrenWithOffsets
          in
            Tuple resultTree parentContours

  -- Update a child tree's offset in its Tuple annotation
  updateOffset :: Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r }) -> Number -> Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
  updateOffset tr newOffset =
    let Tuple offsetRec original = head tr
        children = tail tr
    in mkTree (Tuple (offsetRec { offset = newOffset }) original) children

-- | Extract root node data from a tree with Tuple annotation
getRootData :: forall r. Tree (Tuple { offset :: Number } r) -> r
getRootData t = case head t of
  Tuple _ nodeData -> nodeData

-- | Compute base separations for adjacent pairs using separation function
-- | For n nodes, returns (n-1) separation values
computeBaseSeparations
  :: forall r
   . Number
  -> -- default minSep
  Maybe (r -> r -> Number)
  -> -- optional separation function
  List r
  -> -- node data for each child
  List Number -- base separation for each adjacent pair
computeBaseSeparations minSep separationFn nodes =
  case nodes of
    Nil -> Nil
    Cons _ Nil -> Nil
    _ -> zipWith (getSep separationFn minSep) nodes (tailSafe nodes)
  where
  -- When separation function exists, ADD minSep to it (minSep acts as base spacing)
  getSep :: Maybe (r -> r -> Number) -> Number -> r -> r -> Number
  getSep Nothing defSep _ _ = defSep
  getSep (Just sepFn) baseMinSep a b = sepFn a b + baseMinSep

  tailSafe :: forall a. List a -> List a
  tailSafe Nil = Nil
  tailSafe (Cons _ xs) = xs

-- | Place sibling subtrees left to right, returning each one's position with
-- | the first at 0.
-- |
-- | `baseSeps` holds the separation wanted between child `i - 1` and child `i`
-- | (one fewer than there are children); `contours` holds each child's own
-- | contours, relative to that child's root.
-- |
-- | Each child is placed against the right-hand front of ALL the subtrees
-- | already placed, not only its left neighbour: a shallow subtree between two
-- | deep ones does not shield them from each other. At every level the two
-- | share, the child must clear the front by its base separation; where one of
-- | them has no nodes at a level there is nothing to clear, so a shallow
-- | subtree may sit above a deeper neighbour's overhang.
-- |
-- | When the child has to move right to clear a subtree that is not its
-- | immediate neighbour, the subtrees in between are spread evenly across the
-- | gap that opens, rather than left packed against the left. That is the step
-- | Walker added to Reingold and Tilford's algorithm, and it is what makes the
-- | result agree with `d3.tree`.
-- |
-- | The front records, for each level, the rightmost x reached so far and
-- | which child reaches it. The owner of a level is always the latest child
-- | that is deep enough to have nodes there, so a child that is spread
-- | sideways (necessarily shallower than the level that caused the move) is
-- | never still the owner of a level a later child will be compared with.
placeSiblings :: Array Number -> Array Contours -> Array Number
placeSiblings baseSeps contours =
  case Array.uncons contours of
    Nothing -> []
    Just { head: Contours first, tail: rest } ->
      let
        start =
          { positions: [ 0.0 ]
          , front: map (\x -> { x, owner: 0 }) (Array.fromFoldable first.right)
          }
      in
        (Array.foldl place start (Array.zip baseSeps rest)).positions
  where
  place
    :: { positions :: Array Number, front :: Array { x :: Number, owner :: Int } }
    -> Tuple Number Contours
    -> { positions :: Array Number, front :: Array { x :: Number, owner :: Int } }
  place placed (Tuple baseSep (Contours child)) =
    let
      index = Array.length placed.positions
      childLeft = Array.fromFoldable child.left
      childRight = Array.fromFoldable child.right
      leftNeighbour = fromMaybe 0.0 (Array.last placed.positions)

      -- Level 0 is the row of sibling roots: start one base separation to the
      -- right of the left neighbour, then check each deeper shared level.
      cleared = Array.foldl (clearLevel baseSep index)
        { position: leftNeighbour + baseSep, positions: placed.positions }
        (Array.drop 1 (Array.zip placed.front childLeft))

      -- The new child owns every level it reaches; deeper levels keep their
      -- earlier owners.
      front =
        map (\x -> { x: x + cleared.position, owner: index }) childRight
          <> Array.drop (Array.length childRight) placed.front
    in
      { positions: Array.snoc cleared.positions cleared.position, front }

  clearLevel
    :: Number
    -> Int
    -> { position :: Number, positions :: Array Number }
    -> Tuple { x :: Number, owner :: Int } Number
    -> { position :: Number, positions :: Array Number }
  clearLevel baseSep index state (Tuple frontHere childLeftHere) =
    let
      shift = frontHere.x + baseSep - (state.position + childLeftHere)
    in
      if shift > 0.0 then
        { position: state.position + shift
        , positions: spreadBetween frontHere.owner index shift state.positions
        }
      else state

  -- Children strictly between `owner` and `index` take an even share of the
  -- shift: the k-th of them moves by k / (index - owner) of it.
  spreadBetween :: Int -> Int -> Number -> Array Number -> Array Number
  spreadBetween owner index shift positions =
    Array.mapWithIndex
      ( \k position ->
          if k > owner then position + shift * toNumber (k - owner) / toNumber (index - owner)
          else position
      )
      positions

-- | Combine child contours into parent contours
-- | Given n children at positions offsets[0..n-1], build the parent's contours
-- | At each depth level, take the minimum of all left contours and maximum of all right contours
spliceContours :: List Number -> List Contours -> Contours
spliceContours offsets contours =
  case Array.fromFoldable $ zipWith Tuple offsets contours of
    [] -> singletonContours -- No children (shouldn't happen, but safe)
    [ Tuple offset (Contours c) ] ->
      -- Single child: shift its contours by offset
      Contours
        { left: Cons 0.0 (map (\x -> x + offset) c.left)
        , right: Cons 0.0 (map (\x -> x + offset) c.right)
        }
    pairs ->
      -- Multiple children: merge all contours level by level
      -- At each level, take the leftmost of all left contours and rightmost of all right contours
      let
        -- Shift all contours by their offsets
        shiftedContours = map
          ( \(Tuple offset (Contours c)) ->
              Contours
                { left: map (\x -> x + offset) c.left
                , right: map (\x -> x + offset) c.right
                }
          )
          pairs

        -- Merge contours level by level
        mergedLeft = mergeContoursLeft (map (\(Contours c) -> c.left) shiftedContours)
        mergedRight = mergeContoursRight (map (\(Contours c) -> c.right) shiftedContours)
      in
        Contours { left: Cons 0.0 mergedLeft, right: Cons 0.0 mergedRight }

-- | Merge left contours: at each level, take the minimum
mergeContoursLeft :: Array Contour -> Contour
mergeContoursLeft contours =
  case contours of
    [] -> Nil
    _ -> mergeLevel contours
  where
  mergeLevel :: Array Contour -> Contour
  mergeLevel cs =
    let
      -- Get all values at current level (filter out Nil)
      currentLevels = Array.mapMaybe
        ( \c -> case c of
            Cons x _ -> Just x
            Nil -> Nothing
        )
        cs
    in
      case Array.head currentLevels of
        Nothing -> Nil -- All contours ended
        Just _ ->
          let
            minVal = fromMaybe 0.0 $ minimum currentLevels
            -- Get rest of each contour
            restContours = Array.mapMaybe
              ( \c -> case c of
                  Cons _ rest -> Just rest
                  Nil -> Nothing
              )
              cs
          in
            Cons minVal (mergeLevel restContours)

-- | Merge right contours: at each level, take the maximum
mergeContoursRight :: Array Contour -> Contour
mergeContoursRight contours =
  case contours of
    [] -> Nil
    _ -> mergeLevel contours
  where
  mergeLevel :: Array Contour -> Contour
  mergeLevel cs =
    let
      -- Get all values at current level (filter out Nil)
      currentLevels = Array.mapMaybe
        ( \c -> case c of
            Cons x _ -> Just x
            Nil -> Nothing
        )
        cs
    in
      case Array.head currentLevels of
        Nothing -> Nil -- All contours ended
        Just _ ->
          let
            maxVal = fromMaybe 0.0 $ maximum currentLevels
            -- Get rest of each contour
            restContours = Array.mapMaybe
              ( \c -> case c of
                  Cons _ rest -> Just rest
                  Nil -> Nothing
              )
              cs
          in
            Cons maxVal (mergeLevel restContours)

-- | Top-down pass: convert offsets to absolute (x, y) coordinates
-- | Strips Tuple annotation and updates x, y fields in the original record
-- | Each node's x = parent.x + node.offset
-- | Each node's y = depth
petrify
  :: forall r
   . Number
  -> -- Parent's x coordinate
  Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
petrify parentX t =
  let
    Tuple offsetRec original = head t
    children = tail t
    -- Node's x is parent's x plus its offset
    nodeX = parentX + offsetRec.offset
    nodeY = toNumber original.depth -- y is just depth (will be scaled later)

    -- Recursively process children with this node's x as parent
    childrenWithCoords = map (petrify nodeX) children
  in
    mkTree (original { x = nodeX, y = nodeY }) childrenWithCoords

-- | Scale abstract coordinates to pixel coordinates
scaleToPixels
  :: forall r
   . TreeConfig { depth :: Int, x :: Number, y :: Number | r }
  -> Tree { depth :: Int, x :: Number, y :: Number | r }
  -> Tree { depth :: Int, x :: Number, y :: Number | r }
scaleToPixels config inputTree =
  let
    -- Find x range using Foldable instance
    allNodes = Array.fromFoldable inputTree
    allX = map (\n -> n.x) allNodes
    minX = fromMaybe 0.0 $ minimum allX
    maxX = fromMaybe 1.0 $ maximum allX
    xRange = if maxX - minX == 0.0 then 1.0 else maxX - minX

    -- Apply layer scale function if provided
    layerScaleFn = fromMaybe toNumber config.layerScale

    -- Compute scaled depths for normalization
    scaledDepths = map (\n -> layerScaleFn n.depth) allNodes
    maxScaledDepth = fromMaybe 1.0 $ maximum scaledDepths

    -- Scale functions
    scaleX x = ((x - minX) / xRange) * config.size.width
    scaleY depth = case config.layerSeparation of
      -- Fixed layer separation: y = depth * separation
      Just sep -> toNumber depth * sep
      -- Default: normalize to fit within height
      Nothing ->
        let scaledDepth = layerScaleFn depth
        in (scaledDepth / maxScaledDepth) * config.size.height

    -- Apply scaling via map
    go tr =
      let val = head tr
          cs = tail tr
      in mkTree (val { x = scaleX val.x, y = scaleY val.depth }) (map go cs)
  in
    go inputTree

-- | Compute height field (distance from deepest leaf)
-- | Bottom-up traversal: leaves get 0, parents get 1 + max(children's height)
addHeightField :: forall r. Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r } -> Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r }
addHeightField t =
  let
    val = head t
    children = tail t
    -- Recursively compute children's heights
    childrenWithHeight = map addHeightField children

    -- Leaf: height = 0
    -- Internal: height = 1 + max(children's height)
    nodeHeight = case Array.fromFoldable childrenWithHeight of
      [] -> 0
      childArray ->
        let
          childHeights = map (\c -> (head c).height) childArray
          maxChildHeight = fromMaybe 0 (maximum childHeights)
        in
          maxChildHeight + 1
  in
    mkTree (val { height = nodeHeight }) childrenWithHeight

-- | Sort children by height (descending) to minimize crossovers
-- | This matches Cluster's behavior for consistent child ordering during animations
sortByHeight :: forall r. Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r } -> Tree { x :: Number, y :: Number, depth :: Int, height :: Int | r }
sortByHeight t =
  let
    val = head t
    children = tail t
    -- Recursively sort grandchildren first
    sortedGrandchildren = map sortByHeight children

    -- Convert to Array, sort, then back to List
    childArray = Array.fromFoldable sortedGrandchildren
    sortedArray = Array.sortBy compareByHeight childArray
    sortedChildrenList = fromFoldable sortedArray
  in
    mkTree val sortedChildrenList
  where
  compareByHeight :: forall s. Tree { height :: Int | s } -> Tree { height :: Int | s } -> Ordering
  compareByHeight t1 t2 = compare (head t2).height (head t1).height -- Descending

-- =============================================================================
-- Size-Aware Tree Layout
-- =============================================================================

-- | Node size for layout calculations
-- | Width affects horizontal spacing (contours track edges, not centers)
-- | Height affects vertical layer spacing (each layer uses max height at that depth)
-- | The same shape as `DataViz.Layout.Sized.Size`, which it names.
type NodeSize = Size

-- | Size-aware tree layout for heterogeneous nodes, stretched to a width.
-- |
-- | Unlike the standard `tree` function which assumes uniform node sizes,
-- | this variant uses a sizing function to query each node's dimensions.
-- |
-- | Key differences from standard layout:
-- | - Contours track node edges (center ± width/2), not centers
-- | - Layer y-positions based on accumulated max heights, not uniform spacing
-- | - minSeparation becomes pure gap between node edges
-- |
-- | **What it does with `size.width`.** After spacing the nodes by their
-- | widths, it stretches the node *centres* linearly so that the leftmost
-- | and rightmost centres land at exactly `-size.width / 2` and
-- | `+size.width / 2`. The size-aware spacing survives only up to that
-- | factor, so:
-- | - a `size.width` smaller than the tree's natural width makes nodes
-- |   overlap, and a larger one spreads them out;
-- | - the outermost nodes extend half their own width beyond
-- |   `±size.width / 2`, so a drawing sized to `size.width` cuts them off;
-- | - y is not stretched (layers are stacked in the same units as the node
-- |   heights), so the two axes are on different scales unless the stretch
-- |   happens to be 1;
-- | - `size.height`, `separation` and `layerScale` are not used.
-- |
-- | Also:
-- | - each layer's centre is placed below the previous one's by the previous
-- |   layer's tallest node plus `layerSeparation`, which leaves less than the
-- |   gap, or an overlap, when a deeper layer's nodes are taller;
-- | - siblings are cleared only against their immediate neighbour, so two
-- |   subtrees that meet only below a narrow sibling between them are spaced
-- |   as if they did not meet at all: after the stretch that shows as an
-- |   overlap, or, if the width is raised until it does not, as width the
-- |   rest of the tree did not need.
-- |
-- | This is kept as it is because callers depend on it. For a layout whose
-- | coordinates are the node sizes' own units, with no node outside a
-- | reported extent, use `treeSizedNatural`.
-- |
-- | Example for a tree with circles and tables:
-- | ```purescript
-- | treeSized config nodeSize myTree
-- |   where
-- |   nodeSize node = case node.shape of
-- |     Circle { radius } -> { width: radius * 2.0, height: radius * 2.0 }
-- |     Table { rows } -> { width: 50.0 * numCols, height: 20.0 * numRows }
-- | ```
treeSized
  :: forall r
   . TreeConfig { x :: Number, y :: Number, depth :: Int | r }
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
treeSized config getSize inputTree =
  let
    -- Step 1: Add depth field
    withDepth = addDepth 0 inputTree

    -- Step 2: Compute relative positions with size-aware contours (bottom-up)
    rendered = renderSized config.minSeparation getSize withDepth

    -- Step 3: Convert offsets to absolute x coordinates (top-down)
    withCoords = petrify 0.0 rendered

    -- Step 4: Compute max height at each depth level
    maxHeights = computeMaxHeights getSize withCoords

    -- Step 5: Scale to final pixel coordinates with variable layer heights
    scaled = scaleToPixelsSized config getSize maxHeights withCoords
  in
    scaled

-- | Bottom-up pass with size-aware contours
-- | Contours now track edges (center ± width/2) instead of centers
renderSized
  :: forall r
   . Number
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
renderSized minSep getSize inputTree =
  case renderWithContours inputTree of
    Tuple t _ -> t
  where
  renderWithContours :: Tree { x :: Number, y :: Number, depth :: Int | r } -> Tuple (Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })) Contours
  renderWithContours t =
    let
      val = head t
      children = tail t
      childCount = length children
      size = getSize val
    in
      case childCount of
        -- Leaf node: contours are edges based on width
        0 -> Tuple
          (mkTree (Tuple { offset: 0.0 } val) Nil)
          (sizedContours size.width)

        -- Internal node: process children, position them, compute contours
        _ ->
          let
            -- Recursively process all children
            childResults = map renderWithContours children
            childTrees = map (\(Tuple tr _) -> tr) childResults
            childContours = map (\(Tuple _ c) -> c) childResults

            -- For size-aware layout, separation is just the gap (edges already in contours)
            -- Scan adjacent pairs to find needed separations
            separations = computeSeparationsSized minSep childContours

            -- Position children: first at 0, rest offset by cumulative separations
            childAbsoluteOffsets = Cons 0.0 (scanl (+) 0.0 separations)

            -- Parent is centered at midpoint of leftmost and rightmost child
            leftmostOffset = fromMaybe 0.0 $ Array.head $ Array.fromFoldable childAbsoluteOffsets
            rightmostOffset = fromMaybe 0.0 $ Array.last $ Array.fromFoldable childAbsoluteOffsets
            parentOffset = (leftmostOffset + rightmostOffset) / 2.0

            -- Convert child offsets to be relative to parent's centered position
            childRelativeOffsets = map (\absOffset -> absOffset - parentOffset) childAbsoluteOffsets

            -- Update each child tree with its relative offset
            childrenWithOffsets = zipWith updateOffsetSized childTrees childRelativeOffsets

            -- Combine child contours into parent contours (adding parent's own width)
            parentContours = spliceContoursSized size.width childRelativeOffsets childContours

            resultTree = mkTree (Tuple { offset: parentOffset } val) childrenWithOffsets
          in
            Tuple resultTree parentContours

  updateOffsetSized :: Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r }) -> Number -> Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
  updateOffsetSized tr newOffset =
    let Tuple offsetRec original = head tr
        cs = tail tr
    in mkTree (Tuple (offsetRec { offset = newOffset }) original) cs

-- | Contours for a single node with given width
-- | Edges are at ±width/2 from center
sizedContours :: Number -> Contours
sizedContours width = Contours
  { left: Cons (-(width / 2.0)) Nil
  , right: Cons (width / 2.0) Nil
  }

-- | Compute separations between adjacent subtrees using edge-based contours
-- | Since contours already include node widths, minSep is pure gap
computeSeparationsSized :: Number -> List Contours -> List Number
computeSeparationsSized minSep contours =
  case contours of
    Nil -> Nil
    Cons _ Nil -> Nil
    _ ->
      let contourPairs = zipWith Tuple contours (tailList contours)
      in map (scanContoursSized minSep) contourPairs
  where
  tailList :: forall a. List a -> List a
  tailList Nil = Nil
  tailList (Cons _ xs) = xs

  scanContoursSized :: Number -> Tuple Contours Contours -> Number
  scanContoursSized gap (Tuple (Contours left) (Contours right)) =
    go gap 0.0 0.0 left.right right.left
    where
    go :: Number -> Number -> Number -> Contour -> Contour -> Number
    go currentSep _ _ Nil Nil = currentSep
    go currentSep lastLr _ Nil (Cons rl rest2) =
      let actualSep = currentSep + rl - lastLr
          neededSep = if actualSep < gap then currentSep + (gap - actualSep) else currentSep
      in go neededSep lastLr rl Nil rest2
    go currentSep _ lastRl (Cons lr rest1) Nil =
      let actualSep = currentSep + lastRl - lr
          neededSep = if actualSep < gap then currentSep + (gap - actualSep) else currentSep
      in go neededSep lr lastRl rest1 Nil
    go currentSep _ _ (Cons lr rest1) (Cons rl rest2) =
      let actualSep = currentSep + rl - lr
          neededSep = if actualSep < gap then currentSep + (gap - actualSep) else currentSep
      in go neededSep lr rl rest1 rest2

-- | Splice child contours with parent's own width at root level
spliceContoursSized :: Number -> List Number -> List Contours -> Contours
spliceContoursSized parentWidth offsets contours =
  case Array.fromFoldable $ zipWith Tuple offsets contours of
    [] -> sizedContours parentWidth
    [ Tuple offset (Contours c) ] ->
      Contours
        { left: Cons (-(parentWidth / 2.0)) (map (\x -> x + offset) c.left)
        , right: Cons (parentWidth / 2.0) (map (\x -> x + offset) c.right)
        }
    pairs ->
      let
        shiftedContours = map
          (\(Tuple offset (Contours c)) ->
            Contours
              { left: map (\x -> x + offset) c.left
              , right: map (\x -> x + offset) c.right
              }
          )
          pairs
        mergedLeft = mergeContoursLeft (map (\(Contours c) -> c.left) shiftedContours)
        mergedRight = mergeContoursRight (map (\(Contours c) -> c.right) shiftedContours)
      in
        Contours
          { left: Cons (-(parentWidth / 2.0)) mergedLeft
          , right: Cons (parentWidth / 2.0) mergedRight
          }

-- | Compute maximum node height at each depth level
computeMaxHeights
  :: forall r
   . ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Map Int Number
computeMaxHeights getSize t = go Map.empty t
  where
  go :: Map Int Number -> Tree { x :: Number, y :: Number, depth :: Int | r } -> Map Int Number
  go acc subtree =
    let
      val = head subtree
      children = tail subtree
      size = getSize val
      depth = val.depth
      currentMax = fromMaybe 0.0 $ Map.lookup depth acc
      newMax = max currentMax size.height
      updatedAcc = Map.insert depth newMax acc
    in
      Array.foldl go updatedAcc (Array.fromFoldable children)

-- | Scale to pixels with variable layer heights
scaleToPixelsSized
  :: forall r
   . TreeConfig { depth :: Int, x :: Number, y :: Number | r }
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Map Int Number
  -> Tree { depth :: Int, x :: Number, y :: Number | r }
  -> Tree { depth :: Int, x :: Number, y :: Number | r }
scaleToPixelsSized config _getSize maxHeights inputTree =
  let
    -- Find x range
    allNodes = Array.fromFoldable inputTree
    allX = map (\n -> n.x) allNodes
    minX = fromMaybe 0.0 $ minimum allX
    maxX = fromMaybe 1.0 $ maximum allX
    xRange = if maxX - minX == 0.0 then 1.0 else maxX - minX

    -- Compute cumulative y offsets per depth
    -- Each layer starts after the previous layer's max height + gap
    layerGap = fromMaybe 20.0 config.layerSeparation
    maxDepth = fromMaybe 0 $ maximum $ map _.depth allNodes

    -- Build cumulative heights: depth 0 at y=0, depth 1 at y=maxHeight[0]+gap, etc.
    cumulativeY = Array.foldl
      (\acc d ->
        let prevY = fromMaybe 0.0 $ Map.lookup (d - 1) acc
            prevHeight = fromMaybe 0.0 $ Map.lookup (d - 1) maxHeights
            thisY = if d == 0 then 0.0 else prevY + prevHeight + layerGap
        in Map.insert d thisY acc
      )
      Map.empty
      (Array.range 0 maxDepth)

    -- Scale functions
    -- Center horizontally: map to [-width/2, +width/2] instead of [0, width]
    scaleX x = ((x - minX) / xRange - 0.5) * config.size.width
    getY depth = fromMaybe 0.0 $ Map.lookup depth cumulativeY

    -- Apply scaling
    go tr =
      let val = head tr
          cs = tail tr
      in mkTree (val { x = scaleX val.x, y = getY val.depth }) (map go cs)
  in
    go inputTree

-- =============================================================================
-- Natural size-aware layout
-- =============================================================================

-- | Gaps for `treeSizedNatural`, in the units of the node sizes.
-- |
-- | - `siblingGap`: the least horizontal gap between the edges of any two
-- |   nodes on one layer.
-- | - `layerGap`: the vertical gap between one layer's band and the next,
-- |   where a layer's band is as tall as its tallest node.
type NaturalTreeConfig =
  { siblingGap :: Number
  , layerGap :: Number
  }

-- | Size-aware tidy tree in the node sizes' own units, with its extent.
-- |
-- | Nothing is stretched: x and y are in the same units as the sizes the
-- | function returns, so the result can be drawn as it is (a `viewBox` of
-- | the extent fits it exactly) and both axes share one scale.
-- |
-- | - Each node's `(x, y)` is its centre. The root's centre is at `x = 0`;
-- |   the top of the first layer's band is at `y = 0`.
-- | - On every layer, no two nodes come closer than `siblingGap`, edge to
-- |   edge. Every sibling subtree is cleared against all the subtrees
-- |   already placed to its left, not only its neighbour; when a subtree has
-- |   to move right past several, the ones between are spread evenly (as in
-- |   `tree`).
-- | - Each layer is a band as tall as its tallest node, its nodes centred in
-- |   it; consecutive bands are `layerGap` apart, so nodes on different
-- |   layers never overlap.
-- | - `extent` is the bounding box of every node's box (top-left corner,
-- |   y down, as `DataViz.Layout.Sized.Box`).
-- |
-- | It meets the sized-layout contract of `DataViz.Layout.Sized` (apart,
-- | within, kept, homogeneous); `laidTree` gives the result as a `Laid` for
-- | those checks or for any consumer of boxes.
-- |
-- | ```purescript
-- | laid = treeSizedNatural { siblingGap: 10.0, layerGap: 24.0 } nodeSize myTree
-- | -- viewBox: laid.extent.x laid.extent.y laid.extent.width laid.extent.height
-- | ```
treeSizedNatural
  :: forall r
   . NaturalTreeConfig
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> { tree :: Tree { x :: Number, y :: Number, depth :: Int | r }, extent :: Box }
treeSizedNatural config getSize inputTree =
  let
    withDepth = addDepth 0 inputTree
    rendered = renderNatural config.siblingGap getSize withDepth
    -- petrify adds the root's own offset; start from its negation so that
    -- the root's centre is at x = 0.
    rootOffset = case head rendered of
      Tuple offset _ -> offset.offset
    across = petrify (negate rootOffset) rendered
    centres = layerCentres config.layerGap (computeMaxHeights getSize across)
    placed = map (\node -> node { y = fromMaybe 0.0 (Map.lookup node.depth centres) }) across
  in
    { tree: placed, extent: extentOfLayout getSize placed }

-- | Bottom-up pass for `treeSizedNatural`: edge contours, every sibling
-- | placed against all those already placed.
-- |
-- | `placeSiblings` starts each child one separation from its neighbour's
-- | *centre* and clears only the levels below the sibling roots, which is
-- | right for the centre contours of `tree`. With edge contours every level
-- | must clear, the roots' own included, so each child is given a level of
-- | zero width above its root: the roots become the first level cleared.
renderNatural
  :: forall r
   . Number
  -> ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })
renderNatural gap getSize inputTree = case go inputTree of
  Tuple laid _ -> laid
  where
  go
    :: Tree { x :: Number, y :: Number, depth :: Int | r }
    -> Tuple (Tree (Tuple { offset :: Number } { x :: Number, y :: Number, depth :: Int | r })) Contours
  go subtree =
    let
      value = head subtree
      width = (getSize value).width
    in
      case tail subtree of
        Nil -> Tuple (mkTree (Tuple { offset: 0.0 } value) Nil) (sizedContours width)
        children ->
          let
            results = map go children
            childTrees = map (\(Tuple laid _) -> laid) results
            childContours = map (\(Tuple _ contours) -> contours) results
            raised = map
              (\(Contours contours) -> Contours { left: Cons 0.0 contours.left, right: Cons 0.0 contours.right })
              (Array.fromFoldable childContours)
            positions = placeSiblings (Array.replicate (Array.length raised - 1) gap) raised
            parentOffset =
              (fromMaybe 0.0 (Array.head positions) + fromMaybe 0.0 (Array.last positions)) / 2.0
            relative = fromFoldable (map (\position -> position - parentOffset) positions)
            moved = zipWith
              (\laid offset -> case head laid of
                  Tuple _ original -> mkTree (Tuple { offset } original) (tail laid)
              )
              childTrees
              relative
          in
            Tuple
              (mkTree (Tuple { offset: parentOffset } value) moved)
              (spliceContoursSized width relative childContours)

-- | The centre of each layer's band: the first band's top at 0, each band as
-- | tall as its tallest node, `gap` between bands.
layerCentres :: Number -> Map Int Number -> Map Int Number
layerCentres gap heights =
  let
    deepest = fromMaybe 0 (maximum (Map.keys heights))
    step state depth =
      let
        height = fromMaybe 0.0 (Map.lookup depth heights)
      in
        { top: state.top + height + gap
        , centres: Map.insert depth (state.top + height / 2.0) state.centres
        }
  in
    (Array.foldl step { top: 0.0, centres: Map.empty } (Array.range 0 deepest)).centres

-- | The bounding box of every node's box.
extentOfLayout
  :: forall r
   . ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> Tree { x :: Number, y :: Number, depth :: Int | r }
  -> Box
extentOfLayout getSize laid =
  fromMaybe { x: 0.0, y: 0.0, width: 0.0, height: 0.0 }
    (boundingBox (map (\node -> boxAround { x: node.x, y: node.y } (getSize node)) (Array.fromFoldable laid)))

-- | A `treeSizedNatural` result as a `Laid`: each node, in pre-order, with
-- | the box of its size around its centre, and the extent.
laidTree
  :: forall r
   . ({ x :: Number, y :: Number, depth :: Int | r } -> NodeSize)
  -> { tree :: Tree { x :: Number, y :: Number, depth :: Int | r }, extent :: Box }
  -> Laid { x :: Number, y :: Number, depth :: Int | r }
laidTree getSize laid =
  { nodes: map (\node -> { node, box: boxAround { x: node.x, y: node.y } (getSize node) }) (Array.fromFoldable laid.tree)
  , extent: laid.extent
  }
