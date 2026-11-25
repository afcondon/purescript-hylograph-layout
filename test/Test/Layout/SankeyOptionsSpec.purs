-- | Test.Layout.SankeyOptionsSpec
-- |
-- | The options a caller can set beyond D3's: a least height by node.
module Test.Layout.SankeyOptionsSpec
  ( runSankeyOptionsTests
  , sankeyOptionsTestCount
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (all)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import DataViz.Layout.Sankey.Compute (computeLayoutAtScale, computeLayoutWithConfig, configAtScale)
import DataViz.Layout.Sankey.Types (Alignment(..), LinkCSVRow, SankeyConfig, SankeyLayoutResult, SankeyNode, defaultSankeyConfig)
import Effect (Effect)
import Effect.Console (log)

sankeyOptionsTestCount :: Int
sankeyOptionsTestCount = 4

-- | One source, three targets: one large, two small.
rows :: Array LinkCSVRow
rows =
  [ { s: "A", t: "X", v: 10.0 }
  , { s: "A", t: "Y", v: 1.0 }
  , { s: "A", t: "Z", v: 1.0 }
  ]

-- | Y and Z want 60 px whatever their value.
labelled :: SankeyConfig
labelled = (defaultSankeyConfig 400.0 300.0)
  { alignment = Left
  , nodePadding = 10.0
  , extent = { x0: 0.0, y0: 0.0, x1: 400.0, y1: 300.0 }
  , nodeMinHeight = \name -> if name == "Y" || name == "Z" then 60.0 else 0.0
  }

near :: Number -> Number -> Boolean
near a b = abs (a - b) < 1.0e-6

named :: String -> SankeyLayoutResult -> Maybe SankeyNode
named name result = Array.find (\n -> n.name == name) result.nodes

height :: SankeyNode -> Number
height n = n.y1 - n.y0

-- | Each link stands down its target's side from the target's top, at the
-- | chart's scale.
linksFromTheTop :: Number -> SankeyLayoutResult -> Boolean
linksFromTheTop scale result = all ok result.links
  where
  ok link = near link.width (scale * link.value) && case Array.find (\n -> n.index == link.targetIndex) result.nodes of
    Just target -> near (link.y1 - link.width / 2.0) target.y0
    Nothing -> false

runSankeyOptionsTests :: Effect Int
runSankeyOptionsTests = do
  log "\n=== Sankey: a least height by node ==="

  -- Fitting 300 px with two gaps of 10: the small nodes take 60 each, and
  -- the scale is what leaves for X: (280 - 120) / 10 = 16.
  let fitted = computeLayoutWithConfig rows labelled
  fitFailure <- report "fitting the extent: the small nodes are their least height, and the scale is what the rest leaves"
    ( map (near 60.0 <<< height) (named "Y" fitted) == Just true
        && map (near 60.0 <<< height) (named "Z" fitted) == Just true
        && map (near 160.0 <<< height) (named "X" fitted) == Just true
        && linksFromTheTop 16.0 fitted
    )
  columnFailure <- report "the column with the least heights is exactly full, its nodes clear of one another"
    ( let
        column = Array.sortWith _.y0 (Array.filter (\n -> n.layer == 1) fitted.nodes)
        gaps = Array.zipWith (\a b -> b.y0 - a.y1) column (Array.drop 1 column)
      in
        Array.length column == 3
          && all (\gap -> gap >= 10.0 - 1.0e-6) gaps
          && all (\n -> n.y0 >= -1.0e-6 && n.y1 <= 300.0 + 1.0e-6) column
    )

  -- At 4 px a unit: X is 40, Y and Z 60, and the extent is as tall as
  -- that column with its gaps: 180.
  let
    scale = { pixelsPerUnit: 4.0, columnPitch: 100.0 }
    scaled = computeLayoutAtScale scale rows labelled
    extent = (configAtScale scale rows labelled).extent
  scaleFailure <- report "at a fixed scale: a unit is that many pixels, the small nodes their least height, the extent as tall as the column"
    ( map (near 60.0 <<< height) (named "Y" scaled) == Just true
        && map (near 40.0 <<< height) (named "X" scaled) == Just true
        && near (extent.y1 - extent.y0) 180.0
        && linksFromTheTop 4.0 scaled
    )

  -- A least height below the value's changes nothing.
  let
    loose = labelled { nodeMinHeight = const 1.0 }
    plain = labelled { nodeMinHeight = const 0.0 }
    positions result = result.nodes <#> \n -> [ n.y0, n.y1 ]
  looseFailure <- report "a least height every node exceeds anyway changes nothing"
    (all identity (Array.zipWith (\a b -> all identity (Array.zipWith near a b)) (positions (computeLayoutWithConfig rows loose)) (positions (computeLayoutWithConfig rows plain))))

  let
    failures = Array.length $ Array.filter identity [ fitFailure, columnFailure, scaleFailure, looseFailure ]
  log $ "\nSankey options tests: " <> show (sankeyOptionsTestCount - failures) <> "/" <> show sankeyOptionsTestCount <> " passed"
  pure failures

-- | Logs the outcome; `true` is a failure.
report :: String -> Boolean -> Effect Boolean
report name ok = do
  log $ (if ok then "  PASS: " else "  FAIL: ") <> name
  pure (not ok)
