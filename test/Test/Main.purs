-- | Test.Main
-- |
-- | Main test runner for psd3-layout golden tests.
-- | Runs all layout algorithm tests and reports results.
module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Node.Process as Process
import Test.Layout.SankeySpec (runSankeyTests)
import Test.Layout.SankeyWholeSpec (runSankeyWholeTests, sankeyWholeTestCount)
import Test.Layout.SankeyScaleSpec (runSankeyScaleTests, sankeyScaleTestCount)
import Test.Layout.SankeyOptionsSpec (runSankeyOptionsTests, sankeyOptionsTestCount)
import Test.Layout.AbacusSpec (runAbacusTests, abacusTestCount)
import Test.Layout.TreeSpec (runTreeTests)
import Test.Layout.ClusterSpec (runClusterTests)
import Test.Layout.StateMachineSpec (runStateMachineTests)
import Test.Layout.AdjacencySpec (runAdjacencyTests)
import Test.Layout.PackSpec (runPackTests)
import Test.Layout.TreemapSpec (runTreemapTests)
import Test.Layout.PartitionSpec (runPartitionTests)
import Test.Layout.EdgeBundleSpec (runEdgeBundleTests)
import Test.Layout.MasonrySpec (runMasonryTests)
import Test.Layout.ShelfSpec (runShelfTests)
import Test.Layout.WaffleSpec (runWaffleTests)
import Test.Layout.StackedSpec (runStackedTests)
import Test.Layout.WaterfallSpec (runWaterfallTests)
import Test.Layout.JustifiedSpec (runJustifiedTests)
import Test.Layout.BinPackSpec (runBinPackTests)
import Test.Layout.CalendarGridSpec (runCalendarGridTests)
import Test.Layout.SwimlaneSpec (runSwimlaneTests)
import Test.Layout.AdaptersSpec (runAdaptersTests)
import Test.Layout.PlacedSpec (runPlacedTests)
import Test.Layout.TreeSizedNaturalSpec (runTreeSizedNaturalTests, treeSizedNaturalTestCount)

main :: Effect Unit
main = do
  log "================================"
  log "psd3-layout Golden Tests"
  log "================================"

  -- Run all test suites
  sankeyFailures <- runSankeyTests
  sankeyWholeFailures <- runSankeyWholeTests
  sankeyScaleFailures <- runSankeyScaleTests
  sankeyOptionsFailures <- runSankeyOptionsTests
  abacusFailures <- runAbacusTests
  treeFailures <- runTreeTests
  clusterFailures <- runClusterTests
  stateMachineFailures <- runStateMachineTests
  adjacencyFailures <- runAdjacencyTests
  packFailures <- runPackTests
  treemapFailures <- runTreemapTests
  partitionFailures <- runPartitionTests
  edgebundleFailures <- runEdgeBundleTests
  masonryFailures <- runMasonryTests
  shelfFailures <- runShelfTests
  waffleFailures <- runWaffleTests
  stackedFailures <- runStackedTests
  waterfallFailures <- runWaterfallTests
  justifiedFailures <- runJustifiedTests
  binpackFailures <- runBinPackTests
  calendarFailures <- runCalendarGridTests
  swimlaneFailures <- runSwimlaneTests
  adaptersFailures <- runAdaptersTests
  placedFailures <- runPlacedTests
  treeNaturalFailures <- runTreeSizedNaturalTests

  -- Summary
  let totalFailures = sankeyFailures + sankeyWholeFailures + sankeyScaleFailures + sankeyOptionsFailures + abacusFailures + treeFailures + clusterFailures + stateMachineFailures + adjacencyFailures + packFailures + treemapFailures + partitionFailures + edgebundleFailures + masonryFailures + shelfFailures + waffleFailures + stackedFailures + waterfallFailures + justifiedFailures + binpackFailures + calendarFailures + swimlaneFailures + adaptersFailures + placedFailures + treeNaturalFailures
  log "\n================================"
  log "Summary"
  log "================================"
  log $ "Sankey: " <> show (11 - sankeyFailures) <> "/11 passed"
  log $ "Sankey whole: " <> show (sankeyWholeTestCount - sankeyWholeFailures) <> "/" <> show sankeyWholeTestCount <> " passed"
  log $ "Sankey scale: " <> show (sankeyScaleTestCount - sankeyScaleFailures) <> "/" <> show sankeyScaleTestCount <> " passed"
  log $ "Sankey options: " <> show (sankeyOptionsTestCount - sankeyOptionsFailures) <> "/" <> show sankeyOptionsTestCount <> " passed"
  log $ "Abacus: " <> show (abacusTestCount - abacusFailures) <> "/" <> show abacusTestCount <> " passed"
  log $ "Tree: " <> show (6 - treeFailures) <> "/6 passed"
  log $ "Cluster: " <> show (4 - clusterFailures) <> "/4 passed"
  log $ "StateMachine: " <> show (6 - stateMachineFailures) <> "/6 passed"
  log $ "Adjacency: " <> show (4 - adjacencyFailures) <> "/4 passed"
  log $ "Pack: " <> show (5 - packFailures) <> "/5 passed"
  log $ "Treemap: " <> show (4 - treemapFailures) <> "/4 passed"
  log $ "Partition: " <> show (4 - partitionFailures) <> "/4 passed"
  log $ "EdgeBundle: " <> show (4 - edgebundleFailures) <> "/4 passed"
  log $ "Masonry: " <> show (4 - masonryFailures) <> "/4 passed"
  log $ "Shelf: " <> show (4 - shelfFailures) <> "/4 passed"
  log $ "Waffle: " <> show (4 - waffleFailures) <> "/4 passed"
  log $ "Stacked: " <> show (4 - stackedFailures) <> "/4 passed"
  log $ "Waterfall: " <> show (4 - waterfallFailures) <> "/4 passed"
  log $ "Justified: " <> show (4 - justifiedFailures) <> "/4 passed"
  log $ "BinPack: " <> show (4 - binpackFailures) <> "/4 passed"
  log $ "CalendarGrid: " <> show (4 - calendarFailures) <> "/4 passed"
  log $ "Swimlane: " <> show (4 - swimlaneFailures) <> "/4 passed"
  log $ "Adapters: " <> show (4 - adaptersFailures) <> "/4 passed"
  log $ "Placed: " <> show (11 - placedFailures) <> "/11 passed"
  log $ "Tree (natural): " <> show (treeSizedNaturalTestCount - treeNaturalFailures) <> "/" <> show treeSizedNaturalTestCount <> " passed"

  if totalFailures == 0 then do
    log "\nAll tests passed!"
    log ""
  else do
    log $ "\nFAILURES: " <> show totalFailures <> " test(s) failed"
    log ""
    -- A failing golden comparison must fail the run, or `spago test` reports
    -- success whatever the layouts do.
    Process.setExitCode 1
