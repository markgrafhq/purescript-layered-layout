module Test.UsageSpec (usageSpec) where

import Prelude

import Data.Array as A
import Data.Map as M
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import LayeredLayout (Config, defaultConfig, fromRouting, full, layout)
import LayeredLayout.EdgeLabels (LabelPlacement(..))
import LayeredLayout.EdgeRouting (scaleFactor)
import LayeredLayout.Graph (EdgeId(..), Graph, Label(..), NodeId(..), Shape(..))
import LayeredLayout.Grid (GridSize(..), gridY)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

usageSpec :: Spec Unit
usageSpec = describe "README usage" do
  it "lays out a labelled edge between two nodes" do
    let result = layout config graph
    (result.nodes <#> _.node) `shouldEqual` [ NodeId "source", NodeId "target" ]
    (result.edgeLabels <#> _.edge) `shouldEqual` [ EdgeId "connection" ]
    result.metrics.nodeOverlapCount `shouldEqual` 0
    nodeY "target" result `shouldSatisfy` (_ > nodeY "source" result)

  it "reroutes edges from a cached pipeline" do
    let output = full config graph
    let rerouted = fromRouting config graph output.pipeline
    rerouted `shouldEqual` output.result

  it "uses four fine units per coarse unit" do
    scaleFactor `shouldEqual` 4
  where
  nodeY id result = A.find (_.node >>> eq (NodeId id)) result.nodes <#> _.position >>> gridY

graph :: Graph
graph =
  { nodes: [ box "source" (8.0 /\ 4.0) Cylinder, box "target" (6.0 /\ 3.0) Rectangle ]
  , edges: [ { id: EdgeId "connection", from: endpoint "source", to: endpoint "target", label: Just (Label "reads") } ]
  , constraints: []
  }
  where
  box id size shape = { id: NodeId id, size: GridSize size, ports: [], label: Just id, shape }
  endpoint id = { node: NodeId id, port: Nothing }

config :: Config
config = defaultConfig
  { layerGap = 3
  , edgeLabels = M.singleton (EdgeId "connection") { size: GridSize (5.0 /\ 2.0), placement: Center }
  }
