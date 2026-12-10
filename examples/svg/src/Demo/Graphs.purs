module Demo.Graphs
  ( Demo
  , DemoNode
  , Tone(..)
  , demos
  , graphOf
  , measuredLabels
  , pxPerCoarse
  , textWidth
  ) where

import Prelude

import Data.Array as A
import Data.Int as Int
import Data.Map (Map)
import Data.Map as M
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Data.String as S
import Data.String.CodeUnits (toCharArray)
import Data.Tuple.Nested (type (/\), (/\))
import LayeredLayout.EdgeLabels (EdgeLabelSpec, LabelPlacement(..))
import LayeredLayout.EdgeRouting (scaleFactor)
import LayeredLayout.Graph (Edge, EdgeId(..), Graph, Label(..), Node, NodeId(..), PortId(..), Shape(..), Side(..))
import LayeredLayout.Grid (GridSize(..))

type Demo =
  { file :: String
  , title :: String
  , nodes :: Array DemoNode
  , edges :: Array Edge
  }

type DemoNode = { node :: Node, tone :: Tone }

data Tone = Plain | External | Store | Queue | Decision | Doc

demos :: Array Demo
demos = [ architecture, ports, stateMachine, dependencies ]

graphOf :: Demo -> Graph
graphOf demo = { nodes: demo.nodes <#> _.node, edges: demo.edges, constraints: [] }

-- | The engine doesn't measure text, so estimate each label's box from its length.
measuredLabels :: Demo -> Map EdgeId EdgeLabelSpec
measuredLabels demo = M.fromFoldable (A.mapMaybe measure demo.edges)
  where
  measure authored = authored.label <#> \label -> authored.id /\ { size: GridSize (width label /\ (labelHeight / pxPerCoarse)), placement: Center }
  width label = (textWidth labelFontSize (un Label label) + 2.0 * labelPadding) / pxPerCoarse

labelFontSize :: Number
labelFontSize = 11.0

labelHeight :: Number
labelHeight = 20.0

labelPadding :: Number
labelPadding = 9.0

-- | Width of a sans-serif string from Helvetica's advance widths (per 1000 em),
-- | a touch wider for the medium weight the labels use.
textWidth :: Number -> String -> Number
textWidth fontSize text = fontSize * 1.04 * sum (advance <$> toCharArray text) / 1000.0
  where
  advance c = fromMaybe 556.0 (M.lookup c advances)
  advances = M.fromFoldable (A.zip (toCharArray "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ ?.-") widths)
  widths =
    [ 556.0, 556.0, 500.0, 556.0, 556.0, 278.0, 556.0, 556.0, 222.0, 222.0, 500.0, 222.0, 833.0, 556.0, 556.0, 556.0, 556.0, 333.0, 500.0, 278.0, 556.0, 500.0, 722.0, 500.0, 500.0, 500.0
    , 667.0, 667.0, 722.0, 722.0, 667.0, 611.0, 778.0, 722.0, 278.0, 500.0, 667.0, 556.0, 833.0, 722.0, 778.0, 667.0, 778.0, 722.0, 667.0, 611.0, 722.0, 667.0, 944.0, 667.0, 667.0, 611.0
    , 278.0, 556.0, 278.0, 333.0
    ]

pxPerCoarse :: Number
pxPerCoarse = 4.0 * Int.toNumber scaleFactor

architecture :: Demo
architecture =
  { file: "architecture"
  , title: "Shapes, measured edge labels and a feedback edge"
  , nodes:
      [ node "browser" "Browser" 8.0 3.0 Ellipse External
      , node "cdn" "CDN" 8.0 4.0 Cloud External
      , node "gateway" "API Gateway" 10.0 3.0 Rectangle Plain
      , node "auth" "Auth" 7.0 3.0 Rectangle Plain
      , node "orders" "Orders" 8.0 3.0 Rectangle Plain
      , node "billing" "Billing" 8.0 3.0 Rectangle Plain
      , node "valid" "Valid?" 7.0 4.0 Diamond Decision
      , node "queue" "Events" 9.0 3.0 Drum Queue
      , node "users" "Users DB" 8.0 4.0 Cylinder Store
      , node "ordersDb" "Orders DB" 8.0 4.0 Cylinder Store
      , node "invoice" "Invoice" 8.0 4.0 Document Doc
      ]
  , edges:
      [ labelled "browser" "cdn" "assets"
      , labelled "browser" "gateway" "HTTPS"
      , edge "gateway" "auth"
      , edge "gateway" "orders"
      , edge "auth" "users"
      , edge "orders" "valid"
      , labelled "valid" "ordersDb" "yes"
      , labelled "valid" "gateway" "retry"
      , labelled "orders" "queue" "publish"
      , edge "queue" "billing"
      , edge "billing" "invoice"
      ]
  }

ports :: Demo
ports =
  { file: "ports"
  , title: "Ports on every side with hyperedge routing"
  , nodes:
      [ node "mic" "Mic" 6.0 3.0 Rectangle External # withPorts [ "out" /\ South /\ 3.0 ]
      , node "file" "File" 6.0 3.0 Document Doc # withPorts [ "out" /\ South /\ 3.0 ]
      , node "mixer" "Mixer" 14.0 4.0 Rectangle Plain # withPorts [ "in1" /\ North /\ 3.0, "in2" /\ North /\ 7.0, "in3" /\ North /\ 11.0, "out" /\ South /\ 7.0 ]
      , node "osc" "Osc" 6.0 3.0 Rectangle External # withPorts [ "out" /\ South /\ 3.0 ]
      , node "split" "Split" 12.0 3.0 Rectangle Plain # withPorts [ "in" /\ North /\ 6.0, "l" /\ South /\ 3.0, "r" /\ South /\ 9.0, "mon" /\ East /\ 1.0 ]
      , node "left" "Left" 6.0 3.0 Rectangle Store # withPorts [ "in" /\ North /\ 3.0 ]
      , node "right" "Right" 6.0 3.0 Rectangle Store # withPorts [ "in" /\ North /\ 3.0 ]
      , node "meter" "Meter" 6.0 3.0 Rectangle Queue # withPorts [ "in" /\ West /\ 1.0 ]
      , node "rec" "Recorder" 8.0 4.0 Cylinder Store # withPorts [ "in" /\ North /\ 4.0 ]
      ]
  , edges:
      [ portEdge "mic" "out" "mixer" "in1"
      , portEdge "file" "out" "mixer" "in2"
      , portEdge "osc" "out" "mixer" "in3"
      , portEdge "mixer" "out" "split" "in"
      , portEdge "split" "l" "left" "in"
      , portEdge "split" "r" "right" "in"
      , portEdge "split" "mon" "meter" "in"
      , portEdge "split" "l" "rec" "in"
      , portEdge "split" "r" "rec" "in"
      ]
  }

stateMachine :: Demo
stateMachine =
  { file: "state-machine"
  , title: "Cycles and self-loops"
  , nodes:
      [ node "new" "New" 7.0 3.0 Ellipse External
      , node "pending" "Pending" 8.0 3.0 Rectangle Plain
      , node "paid" "Paid" 7.0 3.0 Rectangle Plain
      , node "shipped" "Shipped" 8.0 3.0 Rectangle Plain
      , node "delivered" "Delivered" 9.0 3.0 Ellipse Queue
      , node "cancelled" "Cancelled" 9.0 3.0 Ellipse Decision
      , node "refunded" "Refunded" 9.0 3.0 Rectangle Plain
      ]
  , edges:
      [ labelled "new" "pending" "submit"
      , labelled "pending" "paid" "pay"
      , labelled "pending" "pending" "remind"
      , labelled "pending" "cancelled" "timeout"
      , labelled "paid" "shipped" "ship"
      , labelled "shipped" "delivered" "arrive"
      , labelled "shipped" "paid" "return"
      , labelled "paid" "refunded" "refund"
      , labelled "refunded" "new" "reorder"
      ]
  }

dependencies :: Demo
dependencies =
  { file: "dependencies"
  , title: "Crossing minimisation and line jumps on a dense DAG"
  , nodes: modules <#> \name -> node name name (max 5.0 (Int.toNumber (S.length name) * 0.62 + 2.5)) 3.0 Rectangle Plain
  , edges: imports <#> \(from /\ to) -> edge from to
  }
  where
  modules = [ "app", "cli", "web", "api", "core", "parse", "eval", "print", "ast", "lexer", "types", "util", "log", "json" ]
  imports =
    [ "app" /\ "cli", "app" /\ "web", "cli" /\ "core", "cli" /\ "print", "web" /\ "api"
    , "api" /\ "core", "api" /\ "json", "core" /\ "parse", "core" /\ "eval", "core" /\ "print"
    , "parse" /\ "lexer", "parse" /\ "ast", "eval" /\ "ast", "eval" /\ "types", "print" /\ "ast"
    , "lexer" /\ "util", "ast" /\ "util", "types" /\ "util", "eval" /\ "log", "api" /\ "log"
    , "json" /\ "util", "cli" /\ "log", "web" /\ "json"
    ]

node :: String -> String -> Number -> Number -> Shape -> Tone -> DemoNode
node id label w h shape tone = { node: { id: NodeId id, size: GridSize (w /\ h), ports: [], label: Just label, shape }, tone }

withPorts :: Array (String /\ Side /\ Number) -> DemoNode -> DemoNode
withPorts specs demoNode = demoNode { node = demoNode.node { ports = specs <#> port } }
  where
  port (id /\ side /\ offset) = { id: PortId id, side, offset, label: Nothing }

edge :: String -> String -> Edge
edge from to = { id: EdgeId (from <> "->" <> to), from: { node: NodeId from, port: Nothing }, to: { node: NodeId to, port: Nothing }, label: Nothing }

labelled :: String -> String -> String -> Edge
labelled from to text = (edge from to) { label = Just (Label text) }

portEdge :: String -> String -> String -> String -> Edge
portEdge from fromPort to toPort =
  { id: EdgeId (from <> "." <> fromPort <> "->" <> to <> "." <> toPort)
  , from: { node: NodeId from, port: Just (PortId fromPort) }
  , to: { node: NodeId to, port: Just (PortId toPort) }
  , label: Nothing
  }
