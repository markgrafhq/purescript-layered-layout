-- | Compound layout against ELK Layered with hierarchyHandling INCLUDE_CHILDREN.
-- |
-- | The reference coordinates come from elkjs 0.11.1 given these graphs with
-- | the options d2 uses (direction DOWN, orthogonal routing, nodeNode 12,
-- | nodeNodeBetweenLayers 8, edgeNodeBetweenLayers 4, GREEDY_MODEL_ORDER
-- | cycle breaking, NODES_AND_EDGES model order, BALANCED placement,
-- | thoroughness 8, EDGE_LENGTH post-compaction) set on the root and on every
-- | compound node. elkjs 0.11.1 only records the largest model order on the
-- | root graph and throws inside compounds that need it; the reference run
-- | supplies it to every compound. Coordinates are in ELK pixels, shifted so
-- | the smallest x and y are zero; nodes of 40 by 24 pixels are 10 by 6
-- | coarse cells.
module Test.CompoundSpec (compoundSpec) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Map as M
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Data.Number as Number
import Data.Tuple.Nested (type (/\), (/\))
import LayeredLayout (defaultConfig)
import LayeredLayout.Compound (CompoundGraph, ContentAlignment(..), defaultCompound, layoutCompound)
import LayeredLayout.Graph (Edge, EdgeId(..), Node, NodeId(..), Shape(..))
import LayeredLayout.Grid (GridPos, GridSize(..), gridX, gridY, sizeH, sizeW)
import LayeredLayout.Result (LayoutResult)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

compoundSpec :: Spec Unit
compoundSpec = describe "Compound layout" do
  it "keeps a compound at its minimum size with its inside centred across it" do
    let graph = (compoundGraph [ leaf "a", compound "box", leaf "b" ] [ edge "ab" "a" "b" ] [ "b" /\ "box" ]) { compounds = M.singleton (NodeId "box") (defaultCompound { minimumSize = { width: 200.0, height: 0.0 }, alignment = ContentCentre }) }
    let laid = layoutCompound defaultConfig graph
    let box = A.find (\node -> node.node == NodeId "box") laid.nodes
    let held = A.find (\node -> node.node == NodeId "b") laid.nodes
    (box <#> \node -> 4.0 * sizeW node.size) `shouldEqual` Just 200.0
    ((\outer inner -> 4.0 * (gridX inner.position - gridX outer.position)) <$> box <*> held) `shouldEqual` Just 80.0
    (A.find (\path -> path.edge == EdgeId "ab") laid.edges >>= A.last <<< _.segments <#> gridX <<< _.end) `shouldEqual` ((\inner -> 4.0 * gridX inner.position + 20.0) <$> held)

  describe "matches ELK Layered laying out compound nodes with their children" do
    for_ parityCases \parity -> it parity.name do
      offsFromElk (geometry (layoutCompound defaultConfig parity.graph)) parity.elk `shouldEqual` []

type Parity = { name :: String, graph :: CompoundGraph, elk :: Array (String /\ (Number /\ Number)) }

-- | Every tagged point the two layouts do not share within a hundredth of a
-- | pixel, with both values.
offsFromElk :: Array (String /\ (Number /\ Number)) -> Array (String /\ (Number /\ Number)) -> Array String
offsFromElk ours elk = A.mapMaybe differing (A.nub ((ours <#> fst) <> (elk <#> fst)))
  where
  fst (tag /\ _) = tag
  lookup tag points = (\(_ /\ point) -> point) <$> A.find (\(t /\ _) -> t == tag) points
  differing tag = case lookup tag ours, lookup tag elk of
    Just a, Just b | close a b -> Nothing
    a, b -> Just (tag <> ": ours " <> show a <> ", ELK " <> show b)
  close (ax /\ ay) (bx /\ by) = Number.abs (ax - bx) < 0.01 && Number.abs (ay - by) < 0.01

-- | Node corners, node sizes and route points in ELK pixels, every point
-- | shifted so the smallest x and y over corners and route points are zero.
geometry :: LayoutResult -> Array (String /\ (Number /\ Number))
geometry result = (points <#> shifted) <> sizes
  where
  corners = result.nodes <#> \node -> un NodeId node.node /\ (4.0 * gridX node.position /\ 4.0 * gridY node.position)
  routes = A.concatMap route result.edges
  route path = A.mapWithIndex (\index point -> (un EdgeId path.edge <> "[" <> show index <> "]") /\ pixel point) (routePoints path.segments)
  routePoints segments = case A.head segments of
    Nothing -> []
    Just first -> A.cons first.start (segments <#> _.end)

  pixel :: GridPos -> Number /\ Number
  pixel point = gridX point /\ gridY point
  points = corners <> routes
  minX = A.foldl min 1.0e9 (points <#> \(_ /\ (x /\ _)) -> x)
  minY = A.foldl min 1.0e9 (points <#> \(_ /\ (_ /\ y)) -> y)
  shifted (tag /\ (x /\ y)) = tag /\ ((x - minX) /\ (y - minY))
  sizes = result.nodes <#> \node -> (un NodeId node.node <> ".size") /\ (4.0 * sizeW node.size /\ 4.0 * sizeH node.size)

leaf :: String -> Node
leaf id = { id: NodeId id, size: GridSize (10.0 /\ 6.0), ports: [], label: Nothing, shape: Rectangle }

-- | 48 by 16 pixels.
wide :: String -> Node
wide id = { id: NodeId id, size: GridSize (12.0 /\ 4.0), ports: [], label: Nothing, shape: Rectangle }

-- | A compound takes the size of what it holds; its own size is ignored.
compound :: String -> Node
compound id = { id: NodeId id, size: GridSize (1.0 /\ 1.0), ports: [], label: Nothing, shape: Rectangle }

edge :: String -> String -> String -> Edge
edge id from to = { id: EdgeId id, from: { node: NodeId from, port: Nothing }, to: { node: NodeId to, port: Nothing }, label: Nothing }

compoundGraph :: Array Node -> Array Edge -> Array (String /\ String) -> CompoundGraph
compoundGraph nodes edges held =
  { graph: { nodes, edges, constraints: [] }
  , parents: M.fromFoldable (held <#> \(child /\ parent) -> NodeId child /\ NodeId parent)
  , compounds: M.empty
  }

parityCases :: Array Parity
parityCases =
  [ oneLevel
  , twoLevels
  , deepToOutside
  , siblingCompounds
  , fanThroughCompound
  , edgeToCompound
  , unconnectedNodes
  , portsCloserThanDummies
  ]

oneLevel :: Parity
oneLevel =
  { name: "one level of nesting"
  , graph: compoundGraph
      [ leaf "a", compound "box", leaf "b", leaf "c", leaf "d" ]
      [ edge "ab" "a" "b", edge "bc" "b" "c", edge "cd" "c" "d" ]
      [ "b" /\ "box", "c" /\ "box" ]
  , elk:
      [ "a" /\ (12.0 /\ 0.0)
      , "a.size" /\ (40.0 /\ 24.0)
      , "ab[0]" /\ (32.0 /\ 24.0)
      , "ab[1]" /\ (32.0 /\ 49.0)
      , "b" /\ (12.0 /\ 49.0)
      , "b.size" /\ (40.0 /\ 24.0)
      , "bc[0]" /\ (32.0 /\ 73.0)
      , "bc[1]" /\ (32.0 /\ 81.0)
      , "box" /\ (0.0 /\ 37.0)
      , "box.size" /\ (64.0 /\ 80.0)
      , "c" /\ (12.0 /\ 81.0)
      , "c.size" /\ (40.0 /\ 24.0)
      , "cd[0]" /\ (32.0 /\ 105.0)
      , "cd[1]" /\ (32.0 /\ 130.0)
      , "d" /\ (12.0 /\ 130.0)
      , "d.size" /\ (40.0 /\ 24.0)
      ]
  }

twoLevels :: Parity
twoLevels =
  { name: "two levels of nesting"
  , graph: compoundGraph
      [ leaf "a", compound "outer", compound "inner", leaf "b", leaf "c", leaf "d" ]
      [ edge "ab" "a" "b", edge "bc" "b" "c", edge "cd" "c" "d" ]
      [ "inner" /\ "outer", "b" /\ "inner", "c" /\ "inner" ]
  , elk:
      [ "a" /\ (24.0 /\ 0.0)
      , "a.size" /\ (40.0 /\ 24.0)
      , "ab[0]" /\ (44.0 /\ 24.0)
      , "ab[1]" /\ (44.0 /\ 66.0)
      , "b" /\ (24.0 /\ 66.0)
      , "b.size" /\ (40.0 /\ 24.0)
      , "bc[0]" /\ (44.0 /\ 90.0)
      , "bc[1]" /\ (44.0 /\ 98.0)
      , "c" /\ (24.0 /\ 98.0)
      , "c.size" /\ (40.0 /\ 24.0)
      , "cd[0]" /\ (44.0 /\ 122.0)
      , "cd[1]" /\ (44.0 /\ 164.0)
      , "d" /\ (24.0 /\ 164.0)
      , "d.size" /\ (40.0 /\ 24.0)
      , "inner" /\ (12.0 /\ 54.0)
      , "inner.size" /\ (64.0 /\ 80.0)
      , "outer" /\ (0.0 /\ 37.0)
      , "outer.size" /\ (88.0 /\ 114.0)
      ]
  }

deepToOutside :: Parity
deepToOutside =
  { name: "an edge from two compounds deep to outside its outer compound"
  , graph: compoundGraph
      [ compound "outer", compound "inner", leaf "x", leaf "y", leaf "z" ]
      [ edge "xz" "x" "z", edge "xy" "x" "y" ]
      [ "inner" /\ "outer", "x" /\ "inner", "y" /\ "outer" ]
  , elk:
      [ "inner" /\ (12.0 /\ 12.0)
      , "inner.size" /\ (64.0 /\ 48.0)
      , "outer" /\ (0.0 /\ 0.0)
      , "outer.size" /\ (91.5 /\ 109.0)
      , "x" /\ (24.0 /\ 24.0)
      , "x.size" /\ (40.0 /\ 24.0)
      , "xy[0]" /\ (50.67 /\ 48.0)
      , "xy[1]" /\ (50.67 /\ 69.0)
      , "xy[2]" /\ (59.5 /\ 69.0)
      , "xy[3]" /\ (59.5 /\ 73.0)
      , "xz[0]" /\ (37.33 /\ 48.0)
      , "xz[1]" /\ (37.33 /\ 69.0)
      , "xz[2]" /\ (28.5 /\ 69.0)
      , "xz[3]" /\ (28.5 /\ 122.0)
      , "y" /\ (39.5 /\ 73.0)
      , "y.size" /\ (40.0 /\ 24.0)
      , "z" /\ (8.5 /\ 122.0)
      , "z.size" /\ (40.0 /\ 24.0)
      ]
  }

siblingCompounds :: Parity
siblingCompounds =
  { name: "edges between siblings in different compounds"
  , graph: compoundGraph
      [ compound "left", leaf "p", leaf "p2", compound "right", leaf "q" ]
      [ edge "pq" "p" "q", edge "pp2" "p" "p2" ]
      [ "p" /\ "left", "p2" /\ "left", "q" /\ "right" ]
  , elk:
      [ "left" /\ (15.5 /\ 0.0)
      , "left.size" /\ (79.5 /\ 80.0)
      , "p" /\ (27.5 /\ 12.0)
      , "p.size" /\ (40.0 /\ 24.0)
      , "p2" /\ (43.0 /\ 44.0)
      , "p2.size" /\ (40.0 /\ 24.0)
      , "pp2[0]" /\ (54.17 /\ 36.0)
      , "pp2[1]" /\ (54.17 /\ 40.0)
      , "pp2[2]" /\ (63.0 /\ 40.0)
      , "pp2[3]" /\ (63.0 /\ 44.0)
      , "pq[0]" /\ (40.83 /\ 36.0)
      , "pq[1]" /\ (40.83 /\ 40.0)
      , "pq[2]" /\ (32.0 /\ 40.0)
      , "pq[3]" /\ (32.0 /\ 110.0)
      , "q" /\ (12.0 /\ 110.0)
      , "q.size" /\ (40.0 /\ 24.0)
      , "right" /\ (0.0 /\ 98.0)
      , "right.size" /\ (64.0 /\ 48.0)
      ]
  }

fanThroughCompound :: Parity
fanThroughCompound =
  { name: "edges fanning out of and into a compound"
  , graph: compoundGraph
      [ leaf "src", compound "svc", leaf "api", leaf "db", leaf "cache", leaf "log", leaf "mon" ]
      [ edge "e1" "src" "api", edge "e2" "api" "db", edge "e3" "api" "cache", edge "e4" "db" "log", edge "e5" "cache" "log", edge "e6" "cache" "mon", edge "e7" "src" "mon" ]
      [ "api" /\ "svc", "db" /\ "svc", "cache" /\ "svc" ]
  , elk:
      [ "api" /\ (38.0 /\ 49.0)
      , "api.size" /\ (40.0 /\ 24.0)
      , "cache" /\ (64.0 /\ 81.0)
      , "cache.size" /\ (40.0 /\ 24.0)
      , "db" /\ (12.0 /\ 81.0)
      , "db.size" /\ (40.0 /\ 24.0)
      , "e1[0]" /\ (85.33 /\ 24.0)
      , "e1[1]" /\ (85.33 /\ 28.0)
      , "e1[2]" /\ (58.0 /\ 28.0)
      , "e1[3]" /\ (58.0 /\ 49.0)
      , "e2[0]" /\ (51.33 /\ 73.0)
      , "e2[1]" /\ (51.33 /\ 77.0)
      , "e2[2]" /\ (32.0 /\ 77.0)
      , "e2[3]" /\ (32.0 /\ 81.0)
      , "e3[0]" /\ (64.67 /\ 73.0)
      , "e3[1]" /\ (64.67 /\ 77.0)
      , "e3[2]" /\ (84.0 /\ 77.0)
      , "e3[3]" /\ (84.0 /\ 81.0)
      , "e4[0]" /\ (32.0 /\ 105.0)
      , "e4[1]" /\ (32.0 /\ 126.0)
      , "e4[2]" /\ (46.33 /\ 126.0)
      , "e4[3]" /\ (46.33 /\ 130.0)
      , "e5[0]" /\ (77.33 /\ 105.0)
      , "e5[1]" /\ (77.33 /\ 126.0)
      , "e5[2]" /\ (59.67 /\ 126.0)
      , "e5[3]" /\ (59.67 /\ 130.0)
      , "e6[0]" /\ (90.67 /\ 105.0)
      , "e6[1]" /\ (90.67 /\ 126.0)
      , "e6[2]" /\ (112.67 /\ 126.0)
      , "e6[3]" /\ (112.67 /\ 130.0)
      , "e7[0]" /\ (98.67 /\ 24.0)
      , "e7[1]" /\ (98.67 /\ 28.0)
      , "e7[2]" /\ (126.0 /\ 28.0)
      , "e7[3]" /\ (126.0 /\ 130.0)
      , "log" /\ (33.0 /\ 130.0)
      , "log.size" /\ (40.0 /\ 24.0)
      , "mon" /\ (99.33 /\ 130.0)
      , "mon.size" /\ (40.0 /\ 24.0)
      , "src" /\ (72.0 /\ 0.0)
      , "src.size" /\ (40.0 /\ 24.0)
      , "svc" /\ (0.0 /\ 37.0)
      , "svc.size" /\ (116.0 /\ 80.0)
      ]
  }

edgeToCompound :: Parity
edgeToCompound =
  { name: "an edge ending at a compound itself"
  , graph: compoundGraph
      [ leaf "a", compound "box", leaf "b", leaf "c", leaf "d" ]
      [ edge "abox" "a" "box", edge "bc" "b" "c", edge "cd" "c" "d" ]
      [ "b" /\ "box", "c" /\ "box" ]
  , elk:
      [ "a" /\ (0.0 /\ 0.0)
      , "a.size" /\ (40.0 /\ 24.0)
      , "abox[0]" /\ (20.0 /\ 24.0)
      , "abox[1]" /\ (20.0 /\ 32.0)
      , "b" /\ (20.0 /\ 44.0)
      , "b.size" /\ (40.0 /\ 24.0)
      , "bc[0]" /\ (40.0 /\ 68.0)
      , "bc[1]" /\ (40.0 /\ 76.0)
      , "box" /\ (8.0 /\ 32.0)
      , "box.size" /\ (64.0 /\ 80.0)
      , "c" /\ (20.0 /\ 76.0)
      , "c.size" /\ (40.0 /\ 24.0)
      , "cd[0]" /\ (40.0 /\ 100.0)
      , "cd[1]" /\ (40.0 /\ 125.0)
      , "d" /\ (20.0 /\ 125.0)
      , "d.size" /\ (40.0 /\ 24.0)
      ]
  }

unconnectedNodes :: Parity
unconnectedNodes =
  { name: "nodes left unconnected inside and outside a compound"
  , graph: compoundGraph
      [ leaf "a", leaf "lone", compound "box", leaf "b", leaf "c", leaf "solo" ]
      [ edge "ab" "a" "b", edge "bc" "b" "c" ]
      [ "b" /\ "box", "c" /\ "box", "solo" /\ "box" ]
  , elk:
      [ "a" /\ (12.0 /\ 0.0)
      , "a.size" /\ (40.0 /\ 24.0)
      , "ab[0]" /\ (32.0 /\ 24.0)
      , "ab[1]" /\ (32.0 /\ 49.0)
      , "b" /\ (12.0 /\ 49.0)
      , "b.size" /\ (40.0 /\ 24.0)
      , "bc[0]" /\ (32.0 /\ 73.0)
      , "bc[1]" /\ (32.0 /\ 81.0)
      , "box" /\ (0.0 /\ 37.0)
      , "box.size" /\ (116.0 /\ 80.0)
      , "c" /\ (12.0 /\ 81.0)
      , "c.size" /\ (40.0 /\ 24.0)
      , "lone" /\ (64.0 /\ 0.0)
      , "lone.size" /\ (40.0 /\ 24.0)
      , "solo" /\ (64.0 /\ 49.0)
      , "solo.size" /\ (40.0 /\ 24.0)
      ]
  }

portsCloserThanDummies :: Parity
portsCloserThanDummies =
  { name: "edges leaving one node through ports closer together than its compound's ports"
  , graph: compoundGraph
      [ compound "box", wide "r", wide "t1", wide "t2", wide "t3", wide "t4" ]
      [ edge "e1" "r" "t1", edge "e2" "r" "t2", edge "e3" "r" "t3", edge "e4" "r" "t4" ]
      [ "r" /\ "box" ]
  , elk:
      [ "box" /\ (78.0 /\ 0.0)
      , "box.size" /\ (72.0 /\ 44.0)
      , "e1[0]" /\ (99.6 /\ 28.0)
      , "e1[1]" /\ (99.6 /\ 32.0)
      , "e1[2]" /\ (99.0 /\ 32.0)
      , "e1[3]" /\ (99.0 /\ 53.0)
      , "e1[4]" /\ (24.0 /\ 53.0)
      , "e1[5]" /\ (24.0 /\ 57.0)
      , "e2[0]" /\ (109.2 /\ 28.0)
      , "e2[1]" /\ (109.2 /\ 32.0)
      , "e2[2]" /\ (109.0 /\ 32.0)
      , "e2[3]" /\ (109.0 /\ 63.0)
      , "e2[4]" /\ (84.0 /\ 63.0)
      , "e2[5]" /\ (84.0 /\ 67.0)
      , "e3[0]" /\ (118.8 /\ 28.0)
      , "e3[1]" /\ (118.8 /\ 32.0)
      , "e3[2]" /\ (119.0 /\ 32.0)
      , "e3[3]" /\ (119.0 /\ 63.0)
      , "e3[4]" /\ (144.0 /\ 63.0)
      , "e3[5]" /\ (144.0 /\ 67.0)
      , "e4[0]" /\ (128.4 /\ 28.0)
      , "e4[1]" /\ (128.4 /\ 32.0)
      , "e4[2]" /\ (129.0 /\ 32.0)
      , "e4[3]" /\ (129.0 /\ 53.0)
      , "e4[4]" /\ (204.0 /\ 53.0)
      , "e4[5]" /\ (204.0 /\ 57.0)
      , "r" /\ (90.0 /\ 12.0)
      , "r.size" /\ (48.0 /\ 16.0)
      , "t1" /\ (0.0 /\ 57.0)
      , "t1.size" /\ (48.0 /\ 16.0)
      , "t2" /\ (60.0 /\ 67.0)
      , "t2.size" /\ (48.0 /\ 16.0)
      , "t3" /\ (120.0 /\ 67.0)
      , "t3.size" /\ (48.0 /\ 16.0)
      , "t4" /\ (180.0 /\ 57.0)
      , "t4.size" /\ (48.0 /\ 16.0)
      ]
  }
