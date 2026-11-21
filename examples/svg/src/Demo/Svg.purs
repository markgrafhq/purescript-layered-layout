module Demo.Svg (render, toneColours) where

import Prelude

import Data.Array as A
import Data.Foldable (any, foldMap)
import Data.Int as Int
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (un)
import Data.String (joinWith)
import Data.Tuple.Nested (type (/\), (/\))
import Demo.Geometry (Box, Point)
import Demo.Graphs (Demo, DemoNode, Tone(..), pxPerCoarse)
import Demo.Outline (Rim(..), cloudBody, cloudCircles, cloudCorner, cylinderCap, documentWave, outlineY, pillRadius, touchOutlines, upperIntersection)
import Demo.Route (routePath)
import LayeredLayout.EdgeRouting (scaleFactor)
import LayeredLayout.Graph (Label(..), Port, Shape(..), Side(..))
import LayeredLayout.Grid (GridPos, GridSize, gridX, gridY, sizeH, sizeW)
import LayeredLayout.Result (LayoutResult)

-- | A self-contained SVG of a demo and its layout, in the cinnapres palette.
render :: Demo -> LayoutResult -> String
render demo result = joinWith "\n"
  [ element "svg" [ "xmlns" /\ "http://www.w3.org/2000/svg", "width" /\ show width, "height" /\ show height, "viewBox" /\ joinWith " " (show <$> [ left, top, width, height ]) ] $ joinWith "\n"
      [ element "title" [] demo.title
      , element "style" [] stylesheet
      , element "defs" [] arrowhead
      , element "rect" [ "x" /\ show (left + 0.5), "y" /\ show (top + 0.5), "width" /\ show (width - 1.0), "height" /\ show (height - 1.0), "rx" /\ "12", "class" /\ "card" ] ""
      , foldMap edgePath result.edges
      , foldMap nodeGroup result.nodes
      , foldMap labelPill result.edgeLabels
      ]
  , ""
  ]
  where
  left = coarse (gridX result.boundingBox.pos) - padding
  top = coarse (gridY result.boundingBox.pos) - padding
  width = Int.toNumber (ceil' (coarse (sizeW result.boundingBox.size) + 2.0 * padding))
  height = Int.toNumber (ceil' (coarse (sizeH result.boundingBox.size) + 2.0 * padding))

  demoNodes = M.fromFoldable (demo.nodes <#> \demoNode -> demoNode.node.id /\ demoNode)
  boxes = M.fromFoldable (result.nodes <#> \placement -> placement.node /\ boxOf placement.position placement.size (M.lookup placement.node demoNodes))
  authored = M.fromFoldable (demo.edges <#> \edge -> edge.id /\ edge)

  edgePath path = fromMaybe "" do
    edge <- M.lookup path.edge authored
    from <- M.lookup edge.from.node boxes
    to <- M.lookup edge.to.node boxes
    let route = touchOutlines from to (routePoints path.segments)
    let jumps = path.jumps # A.filter (\jump -> not (sameNet edge jump.crossingEdge)) <#> (_.position >>> finePoint)
    pure (element "path" [ "d" /\ routePath route jumps, "class" /\ "edge", "marker-end" /\ "url(#arrow)" ] "")

  -- Overlapping branches of a hyperedge share a port; hopping over them looks like noise.
  sameNet edge other = maybe false (\o -> any (\e -> e == o.from || e == o.to) [ edge.from, edge.to ]) (M.lookup other authored)

  routePoints segments = (A.take 1 segments <#> _.start >>> finePoint) <> (segments <#> _.end >>> finePoint)

  nodeGroup placement = fromMaybe "" do
    demoNode <- M.lookup placement.node demoNodes
    box <- M.lookup placement.node boxes
    let colours = toneColours demoNode.tone
    pure $ element "g" [ "fill" /\ colours.fill, "stroke" /\ colours.stroke ] $
      shapeOf box
        <> element "text" [ "x" /\ show (box.x + box.w / 2.0), "y" /\ show (box.y + box.h / 2.0 + textNudge box), "class" /\ "node-text" ] (fromMaybe "" demoNode.node.label)
        <> foldMap (portMark box) demoNode.node.ports

  labelPill placement = do
    let (x /\ y) = finePoint placement.position
    let w = fine (sizeW placement.size)
    let h = fine (sizeH placement.size)
    let text = fromMaybe "" (M.lookup placement.edge authored >>= _.label <#> un Label)
    element "rect" [ "x" /\ show x, "y" /\ show y, "width" /\ show w, "height" /\ show h, "rx" /\ show (h / 2.0), "class" /\ "label" ] ""
      <> element "text" [ "x" /\ show (x + w / 2.0), "y" /\ show (y + h / 2.0), "class" /\ "label-text" ] text

  ceil' n = Int.ceil n

boxOf :: GridPos -> GridSize -> Maybe DemoNode -> Box
boxOf position size demoNode =
  { shape: maybe Rectangle _.node.shape demoNode
  , x: coarse (gridX position)
  , y: coarse (gridY position)
  , w: coarse (sizeW size)
  , h: coarse (sizeH size)
  }

shapeOf :: Box -> String
shapeOf box@{ shape, x, y, w, h } = case shape of
  Ellipse -> element "rect" [ "x" /\ show x, "y" /\ show y, "width" /\ show w, "height" /\ show h, "rx" /\ show (pillRadius box), "class" /\ "shape" ] ""
  Diamond -> path [ "M", pt (cx /\ y), "L", pt ((x + w) /\ cy), "L", pt (cx /\ (y + h)), "L", pt (x /\ cy), "Z" ]
  Parallelogram -> do
    let slant = min (w * 0.2) (h * 0.5)
    path [ "M", pt ((x + slant) /\ y), "L", pt ((x + w) /\ y), "L", pt ((x + w - slant) /\ (y + h)), "L", pt (x /\ (y + h)), "Z" ]
  Cylinder -> do
    let r = cylinderCap h
    path [ "M", pt (x /\ (y + r)), arc (w / 2.0) r "1" ((x + w) /\ (y + r)), "L", pt ((x + w) /\ (y + h - r)), arc (w / 2.0) r "1" (x /\ (y + h - r)), "Z" ]
      <> rim [ "M", pt (x /\ (y + r)), arc (w / 2.0) r "0" ((x + w) /\ (y + r)) ]
  Drum -> do
    let r = min (w * 0.1) 12.0
    path [ "M", pt ((x + r) /\ y), "L", pt ((x + w - r) /\ y), arc r (h / 2.0) "1" ((x + w - r) /\ (y + h)), "L", pt ((x + r) /\ (y + h)), arc r (h / 2.0) "1" ((x + r) /\ y), "Z" ]
      <> rim [ "M", pt ((x + w - r) /\ y), arc r (h / 2.0) "0" ((x + w - r) /\ (y + h)) ]
  Document -> case documentWave box of
    [ p0, p1, p2, p3 ] -> path [ "M", pt (x /\ y), "L", pt ((x + w) /\ y), "L", pt p0, "C", pt p1, pt p2, pt p3, "Z" ]
    _ -> rectangle
  Cloud -> path (cloudOutline box)
  _ -> rectangle
  where
  cx = x + w / 2.0
  cy = y + h / 2.0
  rectangle = element "rect" [ "x" /\ show x, "y" /\ show y, "width" /\ show w, "height" /\ show h, "rx" /\ "6", "class" /\ "shape" ] ""
  path parts = element "path" [ "d" /\ joinWith " " parts, "class" /\ "shape" ] ""
  rim parts = element "path" [ "d" /\ joinWith " " parts, "class" /\ "rim" ] ""
  arc rx ry sweep to = "A" <> show rx <> "," <> show ry <> " 0 0 " <> sweep <> " " <> pt to

-- | Bumps arc from one meeting point to the next, then the body's rounded bottom closes the cloud.
cloudOutline :: Box -> Array String
cloudOutline box = case A.head circles of
  Just first -> do
    let body = cloudBody box
    let bottom = body.y + body.h
    let right = body.x + body.w
    [ "M", pt ((first.cx - first.r) /\ body.y) ]
      <> A.concat (A.mapWithIndex bumpArc circles)
      <> [ "L", pt (right /\ (bottom - cloudCorner)), "Q", pt (right /\ bottom), pt ((right - cloudCorner) /\ bottom) ]
      <> [ "L", pt ((body.x + cloudCorner) /\ bottom), "Q", pt (body.x /\ bottom), pt (body.x /\ (bottom - cloudCorner)), "Z" ]
  Nothing -> []
  where
  circles = cloudCircles box
  bumpArc i c = [ "A" <> show c.r <> "," <> show c.r <> " 0 0 1 " <> pt (meetsNext i c) ]
  meetsNext i c = case A.index circles (i + 1) of
    Just next -> upperIntersection c next
    Nothing -> (c.cx + c.r) /\ (cloudBody box).y

portMark :: Box -> Port -> String
portMark box@{ x, y, w } port = element "rect" [ "x" /\ show (px - 3.5), "y" /\ show (py - 3.5), "width" /\ "7", "height" /\ "7", "rx" /\ "1.5", "class" /\ "port" ] ""
  where
  offset = coarse (Int.toNumber port.offset)
  (px /\ py) = case port.side of
    North -> (x + offset) /\ outlineY box (x + offset) Top
    South -> (x + offset) /\ outlineY box (x + offset) Bottom
    West -> x /\ (y + offset)
    East -> (x + w) /\ (y + offset)

textNudge :: Box -> Number
textNudge box@{ shape, h } = case shape of
  Cloud -> ((cloudBody box).y - box.y) / 2.0
  Cylinder -> h * 0.08
  Document -> -h * 0.06
  _ -> 0.0

-- | Each tone is a cinnapres accent: a bright stroke over a dark tint of itself.
toneColours :: Tone -> { fill :: String, stroke :: String }
toneColours = case _ of
  Plain -> { fill: "#252f37", stroke: "#71AAC8" }
  External -> { fill: "#322f3e", stroke: "#C8AAF3" }
  Store -> { fill: "#233336", stroke: "#66BEC3" }
  Queue -> { fill: "#2d3426", stroke: "#A8C662" }
  Decision -> { fill: "#34202a", stroke: "#D2477A" }
  Doc -> { fill: "#332723", stroke: "#C9784F" }

stylesheet :: String
stylesheet = joinWith "\n"
  [ ".card { fill: #101113; stroke: #2c3235; }"
  , ".edge { fill: none; stroke: #8e8e9e; stroke-width: 1.6; stroke-linejoin: round; }"
  , ".shape, .shape ellipse { stroke-width: 1.5; }"
  , ".rim { fill: none; stroke-width: 1.5; }"
  , ".node-text { stroke: none; font: 600 13px Manrope, system-ui, -apple-system, 'Segoe UI', sans-serif; fill: #e3e9f2; text-anchor: middle; dominant-baseline: central; }"
  , ".label { fill: #061726; stroke: #2c3235; }"
  , ".label-text { font: 500 11px Manrope, system-ui, -apple-system, 'Segoe UI', sans-serif; fill: #E3EA5E; text-anchor: middle; dominant-baseline: central; }"
  , ".port { fill: #E3EA5E; stroke: #101113; stroke-width: 1; }"
  ]

arrowhead :: String
arrowhead = element "marker" [ "id" /\ "arrow", "viewBox" /\ "0 0 10 10", "refX" /\ "9", "refY" /\ "5", "markerWidth" /\ "7", "markerHeight" /\ "7", "orient" /\ "auto-start-reverse" ] $
  element "path" [ "d" /\ "M0,1 L9,5 L0,9 z", "fill" /\ "#8e8e9e" ] ""

element :: String -> Array (String /\ String) -> String -> String
element name attributes children = "<" <> name <> foldMap attribute attributes <> ">" <> children <> "</" <> name <> ">"
  where
  attribute (key /\ value) = " " <> key <> "=\"" <> value <> "\""

pt :: Point -> String
pt (x /\ y) = show x <> "," <> show y

finePoint :: GridPos -> Point
finePoint position = fine (gridX position) /\ fine (gridY position)

coarse :: Number -> Number
coarse = (_ * pxPerCoarse)

fine :: Number -> Number
fine = (_ * (pxPerCoarse / Int.toNumber scaleFactor))

padding :: Number
padding = 24.0
