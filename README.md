# purescript-hylograph-layout

Pure PureScript implementations of layout algorithms for hierarchies and flow diagrams.

**Live demo: the [Layout Gallery](https://afcondon.github.io/purescript-hylograph-demos/layout/)**, every layout in this library drawn interactively. It is one of the [suite of Hylograph library demos](https://afcondon.github.io/purescript-hylograph-demos/).

[![Layout Gallery Demo](https://afcondon.github.io/purescript-hylograph-demos/thumbnails/layout.jpg)](https://afcondon.github.io/purescript-hylograph-demos/layout/)

## Overview

Layout algorithms for hierarchical and graph data, implemented in pure PureScript. Many of these layouts are familiar to users of D3 but here they are implemented without FFI dependencies using FP implementations in 100% PureScript. The hierarchical ones work with the rose-tree data structure from `purescript-tree-rose`.

## Installation

```bash
spago install hylograph-layout
```

## Available Layouts

### Hierarchical Layouts

- **Tree** - Tidy tree layout (Reingold-Tilford algorithm)
- **Pack** - Circle packing for hierarchical data
- **Partition** - Sunburst/icicle partition layout
- **Treemap** - Multiple tiling algorithms: squarify (default), slice, dice, sliceDice, binary
- **Cluster** - Dendrogram layout

### Graph Layouts

- **Sankey** - Flow diagram layout, d3-sankey's algorithm; a graph with cycles has the links that close them set aside as back-edges (depth-first, in the order the rows name the nodes) and routed under the chart. Beyond D3: a column by node, a fixed order within columns, a least height by node, a fixed scale. Hundreds of links with lanes lay out in well under a second.
- **EdgeBundle** - Hierarchical edge bundling
- **Chord** - Chord diagram layout
- **Adjacency** - Adjacency matrix layout

## Example

```purescript
import DataViz.Layout.Hierarchy.Tree (tree, defaultTreeConfig)
import Data.Tree (mkTree)

myTree = mkTree "root" [mkTree "a" [], mkTree "b" []]
config = defaultTreeConfig { size = { width: 400.0, height: 300.0 } }
positioned = tree config myTree
-- Each node now has x, y coordinates
```

## Modules

- `DataViz.Layout.Hierarchy.Tree` - Tree layout
- `DataViz.Layout.Hierarchy.Pack` - Circle packing
- `DataViz.Layout.Hierarchy.Partition` - Partition/sunburst
- `DataViz.Layout.Hierarchy.Treemap` - Treemap
- `DataViz.Layout.Hierarchy.Cluster` - Dendrogram
- `DataViz.Layout.Hierarchy.EdgeBundle` - Edge bundling
- `DataViz.Layout.Sankey.Compute` - Sankey diagrams
- `DataViz.Layout.Sankey.Lanes` - lanes for links that span more than one column
- `DataViz.Layout.Sankey.BackEdge` - the links that close a cycle (a link from a node to itself among them): which they are, where they stand on their nodes, a route under the chart
- `DataViz.Layout.Sankey.Whole` - the chart with its back-edges routed and the nodes no link mentions on a shelf; optionally at a fixed scale
- `DataViz.Layout.Chord` - Chord diagrams
- `DataViz.Layout.Adjacency` - Adjacency matrix

## Part of Hylograph

- **hylograph-layout** - Layout algorithms (this package)
- **hylograph-graph** - Graph algorithms and DAG support
- **hylograph-selection** - D3 selection library
- **hylograph-simulation** - Force simulation

Uses `tree-rose` for rose tree data structures.

## License

MIT
