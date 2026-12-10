-- Copyright (c) 2010, 2015, 2016 Kiel University and others.
-- SPDX-License-Identifier: EPL-2.0
-- | Compound graphs: boxes drawn around the boxes they hold, laid out as ELK
-- | Layered lays them out with hierarchyHandling = INCLUDE_CHILDREN.
-- |
-- | Every compound node's inside is laid out on its own, innermost first, and
-- | the compound takes the size of its inside plus its padding. An edge that
-- | crosses compound walls is cut at every wall it crosses: each piece runs
-- | inside one graph, between the nodes there and the dummies that stand for
-- | the compound's ports. The compound keeps a port where each piece meets
-- | its wall, placed where the dummy ended up, so the graph around it routes
-- | to the same spot. Last, the pieces are joined into one route again.
-- |
-- | Port of ELK's CompoundGraphPreprocessor, HierarchicalNodeResizingProcessor
-- | and CompoundGraphPostprocessor, with compound port constraints FREE and
-- | ELK's default mergeHierarchyEdges.
module LayeredLayout.Compound
  ( CompoundGraph
  , Compound
  , ContentAlignment(..)
  , Padding
  , defaultCompound
  , defaultPadding
  , layoutCompound
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (un)
import Data.Number (abs)
import Data.Set as S
import Data.Tuple.Nested (type (/\), (/\))
import LayeredLayout (Config, fullConnected)
import LayeredLayout.Components as Components
import LayeredLayout.CrossingMin (GreedySwitch(..))
import LayeredLayout.DummyNodes (isExternalPort)
import LayeredLayout.EdgeLabels (EdgeLabelSpec, LabelPlacement(..))
import LayeredLayout.EdgeRouting.Orthogonal (mergeCollinear, removeZeroLength)
import LayeredLayout.Graph (Constraints(..), Edge, EdgeId(..), Endpoint, Graph, LayerPin(..), Node, NodeId(..), Port, PortId(..), Shape(..), Side(..))
import LayeredLayout.Grid (GridPos(..), GridSize(..), gridX, gridY, sizeH, sizeW)
import LayeredLayout.JavaRandom (mkRandom)
import LayeredLayout.Result (Direction(..), EdgePath, LayoutResult, NodePlacement)
import LayeredLayout.Aesthetics (allMetrics)

-- | The room between a compound's wall and the boxes it holds, in fine units.
type Padding = { top :: Number, right :: Number, bottom :: Number, left :: Number }

-- | Every node at every depth and every edge, wherever its ends sit. A node
-- | listed in `parents` sits inside that compound node; the others sit at the
-- | top level. A compound without options of its own gets `defaultCompound`.
type CompoundGraph =
  { graph :: Graph
  , parents :: Map NodeId NodeId
  , compounds :: Map NodeId Compound
  }

-- | How a compound wraps its inside: the padding around it, the size it
-- | keeps however small its inside (fine units), and where a narrower inside
-- | sits across it. Insides always sit at the top.
type Compound =
  { padding :: Padding
  , minimumSize :: { width :: Number, height :: Number }
  , alignment :: ContentAlignment
  }

-- | ELK's contentAlignment across the compound.
data ContentAlignment = ContentLeft | ContentCentre | ContentRight

derive instance Eq ContentAlignment

-- | ELK's defaults: padding 12 on every side, no minimum size, contents at
-- | the top left.
defaultCompound :: Compound
defaultCompound = { padding: defaultPadding, minimumSize: { width: 0.0, height: 0.0 }, alignment: ContentLeft }

defaultPadding :: Padding
defaultPadding = { top: 12.0, right: 12.0, bottom: 12.0, left: 12.0 }

-- | Lay out a compound graph. Without compound nodes it is the flat layout.
layoutCompound :: Config -> CompoundGraph -> LayoutResult
layoutCompound cfg compound =
  if M.isEmpty compound.parents then (fullConnected (mkRandom 1.0) cfg compound.graph).result
  else joinPieces hierarchy split (placeLevels cfg hierarchy split)
  where
  hierarchy = hierarchyOf compound
  split = splitCrossHierarchyEdges hierarchy

-- ══════════════════════════════════════════════════════════════════
--  The hierarchy
-- ══════════════════════════════════════════════════════════════════

-- | The graph a node sits in: the top level, or the inside of a compound.
data Level = Top | Inside NodeId

derive instance Eq Level
derive instance Ord Level

type Hierarchy =
  { graph :: Graph
  , parents :: Map NodeId NodeId
  , options :: Map NodeId Compound
  , compounds :: S.Set NodeId
  , edgeOrder :: Map EdgeId Int
  }

hierarchyOf :: CompoundGraph -> Hierarchy
hierarchyOf compound =
  { graph: compound.graph
  , parents: compound.parents
  , options: compound.compounds
  , compounds: S.fromFoldable (M.values compound.parents)
  , edgeOrder: M.fromFoldable (A.mapWithIndex (\index edge -> edge.id /\ index) compound.graph.edges)
  }

levelOf :: Hierarchy -> NodeId -> Level
levelOf hierarchy node = maybe Top Inside (M.lookup node hierarchy.parents)

isCompound :: Hierarchy -> NodeId -> Boolean
isCompound hierarchy node = S.member node hierarchy.compounds

-- | Whether `ancestor` holds `node`, however deep. A node does not hold
-- | itself (LGraphUtil.isDescendant).
holds :: Hierarchy -> NodeId -> NodeId -> Boolean
holds hierarchy ancestor node = case M.lookup node hierarchy.parents of
  Nothing -> false
  Just parent -> parent == ancestor || holds hierarchy ancestor parent

childrenOf :: Hierarchy -> Level -> Array Node
childrenOf hierarchy level = A.filter (\node -> levelOf hierarchy node.id == level) hierarchy.graph.nodes

optionsOf :: Hierarchy -> NodeId -> Compound
optionsOf hierarchy node = fromMaybe defaultCompound (M.lookup node hierarchy.options)

paddingOf :: Hierarchy -> NodeId -> Padding
paddingOf hierarchy node = (optionsOf hierarchy node).padding

-- | Every compound's inside before the graph holding the compound, the top
-- | level last (ElkLayered.collectAllGraphsBottomUp).
levelsBottomUp :: Hierarchy -> Array Level
levelsBottomUp hierarchy = A.reverse (go [ Top ] [ Top ])
  where
  go collected pending = case A.uncons pending of
    Nothing -> collected
    Just { head, tail } -> do
      let nested = A.mapMaybe (\node -> if isCompound hierarchy node.id then Just (Inside node.id) else Nothing) (childrenOf hierarchy head)
      go (collected <> nested) (A.reverse nested <> tail)

-- ══════════════════════════════════════════════════════════════════
--  Cutting edges at compound walls (CompoundGraphPreprocessor)
-- ══════════════════════════════════════════════════════════════════

-- | Whether a piece of an edge runs into a compound or out of it.
data Flow = Inward | Outward

derive instance Eq Flow

-- | Which end of an edge.
data End = TailEnd | HeadEnd

derive instance Eq End
derive instance Ord End

-- | A port as ELK sees it: one a node declares, or the one ELK makes for an
-- | edge end that names no port, or one made on a compound for a piece of an
-- | edge leaving it.
data PortKey
  = Declared NodeId PortId
  | EdgeEnd NodeId EdgeId End
  | Made NodeId PortId

derive instance Eq PortKey
derive instance Ord PortKey

portOwner :: PortKey -> NodeId
portOwner = case _ of
  Declared node _ -> node
  EdgeEnd node _ _ -> node
  Made node _ -> node

-- | The library port id a compound's port gets once it has a position.
portIdOf :: PortKey -> PortId
portIdOf = case _ of
  Declared _ port -> port
  EdgeEnd _ (EdgeId edge) TailEnd -> PortId ("$xport:" <> edge <> ":tail")
  EdgeEnd _ (EdgeId edge) HeadEnd -> PortId ("$xport:" <> edge <> ":head")
  Made _ port -> port

-- | Where a piece of an edge attaches: a port, or the port of a dummy.
data Attach = AtPort PortKey | AtDummy NodeId

derive instance Eq Attach

tailKey :: Edge -> PortKey
tailKey edge = maybe (EdgeEnd edge.from.node edge.id TailEnd) (Declared edge.from.node) edge.from.port

headKey :: Edge -> PortKey
headKey edge = maybe (EdgeEnd edge.to.node edge.id HeadEnd) (Declared edge.to.node) edge.to.port

-- | A dummy standing for a compound's port inside the compound.
type Dummy =
  { id :: NodeId
  , level :: Level
  , flow :: Flow
  , origin :: PortKey
  -- | Ports made for edges leaving to the world outside sit half an edge
  -- | spacing outside the wall; the compound's own ports sit on it.
  , borderOffset :: Number
  }

-- | One graph's piece of an edge, between two attachments in that graph. A
-- | piece may carry several merged edges.
type Piece =
  { id :: EdgeId
  , level :: Level
  , from :: Attach
  , to :: Attach
  , order :: Int
  }

-- | Which piece carries an edge through which graph.
type Crossing =
  { original :: EdgeId
  , piece :: EdgeId
  , level :: Level
  , flow :: Flow
  }

type Split =
  { pieces :: Array Piece
  , crossings :: Array Crossing
  , dummies :: Array Dummy
  , dummyOf :: Map PortKey NodeId
  , madePorts :: Map NodeId (Array PortKey)
  , fresh :: Int
  }

-- | A compound's port with the dummy behind it, as handed up to the graph
-- | around the compound.
type ExternalPort =
  { originals :: Array EdgeId
  , piece :: EdgeId
  , dummy :: NodeId
  , port :: PortKey
  , flow :: Flow
  , exported :: Boolean
  }

emptySplit :: Split
emptySplit = { pieces: [], crossings: [], dummies: [], dummyOf: M.empty, madePorts: M.empty, fresh: 0 }

splitCrossHierarchyEdges :: Hierarchy -> Split
splitCrossHierarchyEdges hierarchy = (transformLevel hierarchy Top emptySplit).split

-- | CompoundGraphPreprocessor.transformHierarchyEdges: the insides of the
-- | level's compounds first, then the edges coming out of them, then the
-- | edges leaving this level through its own compound's wall.
transformLevel :: Hierarchy -> Level -> Split -> { exported :: Array ExternalPort, split :: Split }
transformLevel hierarchy level split0 = case level of
  Top -> { exported: inner.exported, split: inner.split }
  Inside owner -> processOuterSegments hierarchy level owner inner
  where
  nested = foldl descend { contained: [], split: split0 } (childrenOf hierarchy level)
  descend acc node
    | isCompound hierarchy node.id = do
        let child = transformLevel hierarchy (Inside node.id) acc.split
        { contained: acc.contained <> child.exported
        , split: dummiesForEveryPort hierarchy node.id child.split
        }
    | otherwise = acc
  inner = processInnerSegments hierarchy level nested.contained nested.split

-- | Once a compound has external ports, every port of it gets a dummy inside,
-- | so even ports of edges that stay outside take their place from the inside.
dummiesForEveryPort :: Hierarchy -> NodeId -> Split -> Split
dummiesForEveryPort hierarchy compound split =
  if A.any (\dummy -> dummy.level == Inside compound) split.dummies then foldl ensure split (portsOf hierarchy split compound)
  else split
  where
  ensure acc key
    | M.member key acc.dummyOf = acc
    | otherwise = (addDummy (Inside compound) (sideOfFlow (outgoingMinusIncoming key)) key 0.0 acc).split
  outgoingMinusIncoming key = A.length (A.filter (\edge -> tailKey edge == key) hierarchy.graph.edges)
    - A.length (A.filter (\edge -> headKey edge == key) hierarchy.graph.edges)

-- | A dummy's side follows the net flow of its port: more edges out than in
-- | puts it at the bottom (LGraphUtil.createExternalPortDummy, FREE ports).
sideOfFlow :: Int -> Flow
sideOfFlow flow = if flow >= 0 then Outward else Inward

-- | A node's ports in ELK's order: declared ones, then one per edge end that
-- | names no port, then those made for edges leaving a compound.
portsOf :: Hierarchy -> Split -> NodeId -> Array PortKey
portsOf hierarchy split node = declared <> ownPorts <> fromMaybe [] (M.lookup node split.madePorts)
  where
  declared = maybe [] (\n -> n.ports <#> \port -> Declared node port.id) (A.find (\n -> n.id == node) hierarchy.graph.nodes)
  ownPorts = A.concatMap ends hierarchy.graph.edges
  ends edge =
    (if edge.from.node == node && edge.from.port == Nothing then [ EdgeEnd node edge.id TailEnd ] else [])
      <> (if edge.to.node == node && edge.to.port == Nothing then [ EdgeEnd node edge.id HeadEnd ] else [])

-- | processInnerHierarchicalEdgeSegments: edges coming out of the compounds
-- | of this level end at a child, run on into a sibling compound, or leave
-- | this level too.
processInnerSegments :: Hierarchy -> Level -> Array ExternalPort -> Split -> { exported :: Array ExternalPort, split :: Split }
processInnerSegments hierarchy level contained split0 = collect (foldl perPort { created: [], split: split0 } contained)
  where
  owner = case level of
    Top -> Nothing
    Inside node -> Just node
  inThisLevel node = levelOf hierarchy node == level
  underOwner node = maybe true (\o -> holds hierarchy o node) owner
  perPort acc external = do
    let done = foldl (perEdge external) { current: Nothing, created: acc.created, split: acc.split } external.originals
    { created: done.created, split: done.split }
  perEdge external state original = case originalEdge hierarchy original of
    Nothing -> state
    Just edge -> case external.flow of
      Outward
        | inThisLevel edge.to.node -> state { split = connect external.flow original (AtPort external.port) (AtPort (headKey edge)) state.split }
        | underOwner edge.to.node -> state { split = connectSiblings level external contained edge state.split }
        | otherwise -> introduce state edge (AtPort external.port) Outward
      Inward
        | inThisLevel edge.from.node -> state { split = connect external.flow original (AtPort (tailKey edge)) (AtPort external.port) state.split }
        | underOwner edge.from.node -> state
        | otherwise -> introduce state edge (AtPort external.port) Inward
  connect flow original from to split = addPiece level flow original from to split
  introduce state edge opposite flow = case owner of
    Nothing -> state
    Just compound -> do
      let made = introduceSegment hierarchy level compound edge opposite flow state.current state.split
      state
        { split = made.split
        , created = if made.new then A.snoc state.created made.external else state.created
        , current = if made.external.exported then Just made.external else state.current
        }
  collect acc = { exported: A.filter _.exported acc.created, split: acc.split }

-- | connectSiblings: an edge leaving one compound of this level for another
-- | runs from the one's port straight to the other's.
connectSiblings :: Level -> ExternalPort -> Array ExternalPort -> Edge -> Split -> Split
connectSiblings level external contained edge split = case A.find (\other -> other.piece /= external.piece && A.elem edge.id other.originals) contained of
  Nothing -> split
  Just target -> addPiece level Outward edge.id (AtPort external.port) (AtPort target.port) split

-- | processOuterHierarchicalEdgeSegments: edges of this level's own nodes
-- | that leave through the wall of the compound holding the level.
processOuterSegments :: Hierarchy -> Level -> NodeId -> { exported :: Array ExternalPort, split :: Split } -> { exported :: Array ExternalPort, split :: Split }
processOuterSegments hierarchy level owner inner = { exported: inner.exported <> A.filter _.exported done.created, split: done.split }
  where
  done = foldl perNode { created: [], split: inner.split } (childrenOf hierarchy level)
  perNode acc node = foldl perPort acc (portsOf hierarchy acc.split node.id)
  perPort acc key = do
    let outgoing = A.filter (\edge -> tailKey edge == key && leaves edge.to.node) hierarchy.graph.edges
    let incoming = A.filter (\edge -> headKey edge == key && leaves edge.from.node) hierarchy.graph.edges
    let afterOut = foldl (step Outward key) { current: Nothing, created: acc.created, split: acc.split } outgoing
    let afterIn = foldl (step Inward key) { current: Nothing, created: afterOut.created, split: afterOut.split } incoming
    { created: afterIn.created, split: afterIn.split }
  leaves other = not (holds hierarchy owner other)
  step flow key state edge = do
    let made = introduceSegment hierarchy level owner edge (AtPort key) flow state.current state.split
    state
      { split = made.split
      , created = if made.new then A.snoc state.created made.external else state.created
      , current = if made.external.exported then Just made.external else state.current
      }

-- | introduceHierarchicalEdgeSegment: a dummy for the compound's port inside
-- | the compound, and the piece between it and the opposite end. Edges
-- | leaving through the same port share the dummy and the piece.
introduceSegment
  :: Hierarchy
  -> Level
  -> NodeId
  -> Edge
  -> Attach
  -> Flow
  -> Maybe ExternalPort
  -> Split
  -> { external :: ExternalPort, new :: Boolean, split :: Split }
introduceSegment hierarchy level compound edge opposite flow current split = case current of
  Just external | not endsAtCompound ->
    { external: external { originals = A.snoc external.originals edge.id }
    , new: false
    , split: split { crossings = A.snoc split.crossings { original: edge.id, piece: external.piece, level, flow } }
    }
  _ -> do
    let withDummy = externalPortDummy hierarchy level compound edge flow split
    let dummy = withDummy.dummy
    let
      from /\ to = case flow of
        Inward -> AtDummy dummy.id /\ opposite
        Outward -> opposite /\ AtDummy dummy.id
    let withPiece = addPiece level flow edge.id from to withDummy.split
    { external:
        { originals: [ edge.id ]
        , piece: (pieceId withDummy.split edge.id)
        , dummy: dummy.id
        , port: dummy.origin
        , flow
        , exported: not endsAtCompound
        }
    , new: true
    , split: withPiece
    }
  where
  endsAtCompound = case flow of
    Inward -> edge.from.node == compound
    Outward -> edge.to.node == compound

-- | createExternalPortDummy: the compound's own port when the edge ends at
-- | the compound, else a port made for the edge on its wall.
externalPortDummy :: Hierarchy -> Level -> NodeId -> Edge -> Flow -> Split -> { dummy :: Dummy, split :: Split }
externalPortDummy hierarchy level compound edge flow split =
  if portOwner outsidePort == compound then ownPort else madePort
  where
  ownPort = case M.lookup outsidePort split.dummyOf >>= \id -> A.find (\d -> d.id == id) split.dummies of
    Just dummy -> { dummy, split }
    Nothing -> addDummy level (sideOfFlow (netFlow hierarchy compound outsidePort)) outsidePort 0.0 split
  madePort = do
    let port = Made compound (PortId ("$xport:" <> show split.fresh))
    let withPort = split { fresh = split.fresh + 1, madePorts = M.insertWith (flip (<>)) compound [ port ] split.madePorts }
    addDummy level flow port edgeEdgeHalf withPort
  outsidePort = case flow of
    Inward -> tailKey edge
    Outward -> headKey edge
  -- CompoundGraphPreprocessor.createExternalPortProperties: half the
  -- edge-edge spacing, 10 by default.
  edgeEdgeHalf = 5.0

-- | calculateNetFlow: edges between the compound's port and its own inside
-- | count the other way round.
netFlow :: Hierarchy -> NodeId -> PortKey -> Int
netFlow hierarchy compound key = outVotes - inVotes
  where
  outgoing = A.filter (\edge -> tailKey edge == key && edge.from.node /= edge.to.node) hierarchy.graph.edges
  incoming = A.filter (\edge -> headKey edge == key && edge.from.node /= edge.to.node) hierarchy.graph.edges
  directChild node = M.lookup node hierarchy.parents == Just compound
  outVotes = A.length (A.filter (not <<< directChild <<< _.to.node) outgoing) + A.length (A.filter (directChild <<< _.from.node) incoming)
  inVotes = A.length (A.filter (directChild <<< _.to.node) outgoing) + A.length (A.filter (not <<< directChild <<< _.from.node) incoming)

addDummy :: Level -> Flow -> PortKey -> Number -> Split -> { dummy :: Dummy, split :: Split }
addDummy level flow origin borderOffset split =
  { dummy
  , split: split
      { fresh = split.fresh + 1
      , dummies = A.snoc split.dummies dummy
      , dummyOf = M.insert origin dummy.id split.dummyOf
      }
  }
  where
  dummy = { id: NodeId ("$xport:" <> side <> ":" <> show split.fresh <> ":" <> un PortId (portIdOf origin)), level, flow, origin, borderOffset }
  side = case flow of
    Inward -> "in"
    Outward -> "out"

pieceId :: Split -> EdgeId -> EdgeId
pieceId split (EdgeId original) = EdgeId (original <> "#" <> show split.fresh)

addPiece :: Level -> Flow -> EdgeId -> Attach -> Attach -> Split -> Split
addPiece level flow original from to split = split
  { fresh = split.fresh + 1
  , pieces = A.snoc split.pieces { id, level, from, to, order: 0 }
  , crossings = A.snoc split.crossings { original, piece: id, level, flow }
  }
  where
  id = pieceId split original

originalEdge :: Hierarchy -> EdgeId -> Maybe Edge
originalEdge hierarchy id = A.find (\edge -> edge.id == id) hierarchy.graph.edges

-- ══════════════════════════════════════════════════════════════════
--  Laying out every graph, innermost first
-- ══════════════════════════════════════════════════════════════════

type Margin = { top :: Number, right :: Number, bottom :: Number, left :: Number }

-- | A laid-out compound as the graph around it sees it: its size, its ports
-- | where its dummies ended up, and how far those ports sit outside its wall.
type Exterior = { size :: GridSize, ports :: Array Port, margin :: Margin }

-- | A laid-out graph, in its own coordinates, and the top left corner of the
-- | box its nodes fill, margins included, in fine units.
type PlacedLevel = { result :: LayoutResult, origin :: { x :: Number, y :: Number } }

type Placed = { levels :: Map Level PlacedLevel, shapes :: Map NodeId Exterior }

placeLevels :: Config -> Hierarchy -> Split -> Placed
placeLevels cfg hierarchy split = foldl place { levels: M.empty, shapes: M.empty } (levelsBottomUp hierarchy)
  where
  place placed level = do
    let graph = levelGraph hierarchy split placed.shapes level
    let margins = levelMargins cfg placed.shapes
    let config = cfg { nodeVisualMargins = margins, edgeLabels = levelLabels cfg hierarchy split graph, greedySwitch = NoGreedySwitch }
    let result = (fullConnected (mkRandom 1.0) config graph).result
    let content = contentBox margins result
    case level of
      Top ->
        { levels: M.insert level { result, origin: { x: content.x, y: content.y } } placed.levels
        , shapes: placed.shapes
        }
      Inside compound -> do
        let wrapped = wrap (optionsOf hierarchy compound) content
        { levels: M.insert level { result, origin: wrapped.origin } placed.levels
        , shapes: M.insert compound (shapeOf hierarchy split compound wrapped result) placed.shapes
        }

-- | HierarchicalNodeResizingProcessor.resizeGraph: the compound is its inside
-- | plus its padding, at least its minimum size; a narrower inside moves
-- | across by the compound's content alignment.
type Wrapped = { size :: { width :: Number, height :: Number }, origin :: { x :: Number, y :: Number } }

wrap :: Compound -> { x :: Number, y :: Number, w :: Number, h :: Number } -> Wrapped
wrap options content = { size: { width, height }, origin: { x: content.x - shift, y: content.y } }
  where
  natural = content.w + options.padding.left + options.padding.right
  width = max natural options.minimumSize.width
  height = max (content.h + options.padding.top + options.padding.bottom) options.minimumSize.height
  shift = case options.alignment of
    ContentLeft -> 0.0
    ContentCentre -> (width - natural) / 2.0
    ContentRight -> width - natural

-- | The graph of one level: its own nodes, compounds at the size of their
-- | insides, the dummies of its compound's ports, and the edges and edge
-- | pieces running in it, in the order of the edges they belong to.
levelGraph :: Hierarchy -> Split -> Map NodeId Exterior -> Level -> Graph
levelGraph hierarchy split shapes level =
  { nodes: (childrenOf hierarchy level <#> withShape) <> (levelDummies <#> dummyNode)
  , edges: map _.edge (A.sortWith _.order (plainEdges <> pieceEdges))
  , constraints: ownConstraints <> (levelDummies <#> pin)
  }
  where
  levelDummies = A.filter (\dummy -> dummy.level == level) split.dummies
  members = S.fromFoldable ((childrenOf hierarchy level <#> _.id) <> (levelDummies <#> _.id))
  withShape node = case M.lookup node.id shapes of
    Just shape -> node { size = shape.size, ports = shape.ports }
    Nothing -> node
  dummyNode dummy = { id: dummy.id, size: GridSize (0.0 /\ 0.0), ports: [], label: Nothing, shape: Rectangle }
  pin dummy = LayerConstraint
    { node: dummy.id
    , pin: case dummy.flow of
        Inward -> FirstSeparateLayer
        Outward -> LastSeparateLayer
    }
  plainEdges = A.mapMaybe plain hierarchy.graph.edges
  plain edge
    | levelOf hierarchy edge.from.node == level && levelOf hierarchy edge.to.node == level =
        Just
          { order: edgeIndex hierarchy edge.id
          , edge: edge
              { from = endpointOf split (AtPort (tailKey edge)) edge.from
              , to = endpointOf split (AtPort (headKey edge)) edge.to
              }
          }
    | otherwise = Nothing
  pieceEdges = A.filter (\piece -> piece.level == level) split.pieces <#> \piece ->
    { order: pieceOrder hierarchy split piece.id
    , edge:
        { id: piece.id
        , from: endpointOf split piece.from (fallback piece.from)
        , to: endpointOf split piece.to (fallback piece.to)
        , label: Nothing
        }
    }
  fallback attach = { node: attachNode attach, port: Nothing }
  ownConstraints = A.filter (A.all (flip S.member members) <<< constraintNodes) hierarchy.graph.constraints

-- | Where an edge piece meets a node in the level's graph. A compound's port
-- | that has a dummy inside has a position, so the piece names it.
endpointOf :: Split -> Attach -> Endpoint -> Endpoint
endpointOf split attach original = case attach of
  AtDummy dummy -> { node: dummy, port: Nothing }
  AtPort key@(Made node _) -> { node, port: Just (portIdOf key) }
  AtPort key@(Declared node _) -> { node, port: Just (portIdOf key) }
  AtPort key@(EdgeEnd node _ _)
    | M.member key split.dummyOf -> { node, port: Just (portIdOf key) }
    | otherwise -> original { node = node }

attachNode :: Attach -> NodeId
attachNode = case _ of
  AtDummy dummy -> dummy
  AtPort key -> portOwner key

edgeIndex :: Hierarchy -> EdgeId -> Int
edgeIndex hierarchy id = fromMaybe 0 (M.lookup id hierarchy.edgeOrder)

-- | A piece keeps the model order of the first edge it carries, as ELK copies
-- | the edge's properties onto its dummy edges.
pieceOrder :: Hierarchy -> Split -> EdgeId -> Int
pieceOrder hierarchy split piece = fromMaybe 0 (A.head (A.sort (A.mapMaybe carried split.crossings)))
  where
  carried crossing = if crossing.piece == piece then Just (edgeIndex hierarchy crossing.original) else Nothing

constraintNodes :: Constraints -> Array NodeId
constraintNodes = case _ of
  AlignGroup { nodes } -> nodes
  SameLayer { nodes } -> nodes
  LayerConstraint { node } -> [ node ]
  OrderConstraint { before, after } -> [ before, after ]
  RelativePosition { anchor, target } -> [ anchor, target ]

-- | The ports a compound grew stick out of its wall; they reserve that room
-- | around it as ELK's node margins do.
levelMargins :: Config -> Map NodeId Exterior -> Map NodeId Margin
levelMargins cfg shapes = M.unionWith widest cfg.nodeVisualMargins (map _.margin shapes)
  where
  widest a b = { top: max a.top b.top, right: max a.right b.right, bottom: max a.bottom b.bottom, left: max a.left b.left }

-- | An edge's label goes with one of its pieces: a tail label with the first,
-- | a centre label with the shallowest (moveLabelsAndRemoveOriginalEdges).
levelLabels :: Config -> Hierarchy -> Split -> Graph -> Map EdgeId EdgeLabelSpec
levelLabels cfg hierarchy split graph = M.fromFoldable (A.mapMaybe labelled graph.edges)
  where
  labelled edge = (edge.id /\ _) <$> M.lookup (labelOwner edge.id) cfg.edgeLabels
  labelOwner id = fromMaybe id (M.lookup id pieceLabels)
  pieceLabels = M.fromFoldable (A.mapMaybe labelPiece (A.fromFoldable (M.keys cfg.edgeLabels)))
  labelPiece original = do
    spec <- M.lookup original cfg.edgeLabels
    let pieces = sortedCrossings hierarchy split original
    chosen <- case spec.placement of
      Center -> A.index pieces (shallowestPiece pieces)
      _ -> A.head pieces
    pure (chosen.piece /\ original)

-- | getShallowestEdgeSegment: the last piece going up, or the one before the
-- | first piece going down.
shallowestPiece :: Array Crossing -> Int
shallowestPiece pieces = case A.findIndex (\crossing -> crossing.flow == Inward) pieces of
  Just 0 -> 0
  Just index -> index - 1
  Nothing -> A.length pieces - 1

-- | The box a level's nodes fill, margins included, in fine units.
contentBox :: Map NodeId Margin -> LayoutResult -> { x :: Number, y :: Number, w :: Number, h :: Number }
contentBox margins result = case A.uncons (result.nodes <#> box) of
  Nothing -> { x: 0.0, y: 0.0, w: 0.0, h: 0.0 }
  Just { head, tail } -> do
    let extent = foldl (\a b -> { left: min a.left b.left, top: min a.top b.top, right: max a.right b.right, bottom: max a.bottom b.bottom }) head tail
    { x: extent.left, y: extent.top, w: extent.right - extent.left, h: extent.bottom - extent.top }
  where
  box placement = do
    let m = fromMaybe noMargin (M.lookup placement.node margins)
    { left: fine (gridX placement.position) - m.left
    , top: fine (gridY placement.position) - m.top
    , right: fine (gridX placement.position + sizeW placement.size) + m.right
    , bottom: fine (gridY placement.position + sizeH placement.size) + m.bottom
    }

noMargin :: Margin
noMargin = { top: 0.0, right: 0.0, bottom: 0.0, left: 0.0 }

-- | graphLayoutToNode: the compound at its wrapped size, with a port where
-- | each of its dummies ended up.
shapeOf :: Hierarchy -> Split -> NodeId -> Wrapped -> LayoutResult -> Exterior
shapeOf hierarchy split compound wrapped result =
  { size: GridSize (coarse wrapped.size.width /\ coarse wrapped.size.height)
  , ports: A.mapMaybe portOf dummies
  , margin: noMargin
      { top = foldl max 0.0 (map _.borderOffset (A.filter (\d -> d.flow == Inward) dummies))
      , bottom = foldl max 0.0 (map _.borderOffset (A.filter (\d -> d.flow == Outward) dummies))
      }
  }
  where
  padding = paddingOf hierarchy compound
  dummies = A.filter (\dummy -> dummy.level == Inside compound) split.dummies
  portOf dummy = A.find (\placement -> placement.node == dummy.id) result.nodes <#> \placement ->
    { id: portIdOf dummy.origin
    , side: case dummy.flow of
        Inward -> North
        Outward -> South
    , offset: coarse (fine (gridX placement.position) + fine (sizeW placement.size) / 2.0 - wrapped.origin.x + padding.left)
    , label: Nothing
    }

fine :: Number -> Number
fine coarseUnits = coarseUnits * 4.0

coarse :: Number -> Number
coarse fineUnits = fineUnits / 4.0

-- ══════════════════════════════════════════════════════════════════
--  Joining the pieces again (CompoundGraphPostprocessor)
-- ══════════════════════════════════════════════════════════════════

type Offset = { x :: Number, y :: Number }

joinPieces :: Hierarchy -> Split -> Placed -> LayoutResult
joinPieces hierarchy split placed =
  { nodes
  , edges
  , edgeLabels
  , boundingBox: Components.bounds { nodes, edges, edgeLabels }
  , metrics: (allMetrics nodes edges 0) { nodeOverlapCount = siblingOverlaps }
  }
  where
  offsets = levelOffsets hierarchy placed
  levels = M.toUnfoldable placed.levels :: Array (Level /\ PlacedLevel)
  nodes = A.concatMap (\(level /\ laid) -> A.filter (not <<< isExternalPort <<< _.node) laid.result.nodes <#> moveNode (offsetOf level)) levels
  siblingOverlaps = foldl (\count (_ /\ laid) -> count + laid.result.metrics.nodeOverlapCount) 0 levels
  offsetOf level = fromMaybe { x: 0.0, y: 0.0 } (M.lookup level offsets)
  edges = A.mapMaybe (joinedEdge hierarchy split placed offsetOf) hierarchy.graph.edges
  edgeLabels = A.concatMap (\(level /\ laid) -> laid.result.edgeLabels <#> relabel (offsetOf level)) levels
  relabel offset label = label
    { edge = originalOfPiece split label.edge
    , position = movePoint offset label.position
    }

originalOfPiece :: Split -> EdgeId -> EdgeId
originalOfPiece split piece = maybe piece _.original (A.find (\crossing -> crossing.piece == piece) split.crossings)

-- | Where each level's own coordinates sit in the top level's: a compound's
-- | inside starts at the compound's corner plus its padding.
levelOffsets :: Hierarchy -> Placed -> Map Level Offset
levelOffsets hierarchy placed = foldl addLevel (M.singleton Top { x: 0.0, y: 0.0 }) (A.reverse (levelsBottomUp hierarchy))
  where
  addLevel offsets = case _ of
    Top -> offsets
    Inside compound -> fromMaybe offsets do
      let around = levelOf hierarchy compound
      outer <- M.lookup around offsets
      laidAround <- M.lookup around placed.levels
      placement <- A.find (\p -> p.node == compound) laidAround.result.nodes
      inside <- M.lookup (Inside compound) placed.levels
      let padding = paddingOf hierarchy compound
      pure $ M.insert (Inside compound)
        { x: outer.x + fine (gridX placement.position) + padding.left - inside.origin.x
        , y: outer.y + fine (gridY placement.position) + padding.top - inside.origin.y
        }
        offsets

moveNode :: Offset -> NodePlacement -> NodePlacement
moveNode offset placement = placement
  { position = GridPos ((gridX placement.position + coarse offset.x) /\ (gridY placement.position + coarse offset.y)) }

movePoint :: Offset -> GridPos -> GridPos
movePoint offset p = GridPos ((gridX p + offset.x) /\ (gridY p + offset.y))

-- | An edge's pieces, from its tail out through every wall it leaves, then in
-- | through every wall it enters (CrossHierarchyEdgeComparator).
sortedCrossings :: Hierarchy -> Split -> EdgeId -> Array Crossing
sortedCrossings hierarchy split original = outward <> inward
  where
  own = A.filter (\crossing -> crossing.original == original) split.crossings
  outward = A.sortBy (comparing (negate <<< depth hierarchy <<< _.level)) (A.filter (\c -> c.flow == Outward) own)
  inward = A.sortBy (comparing (depth hierarchy <<< _.level)) (A.filter (\c -> c.flow == Inward) own)

depth :: Hierarchy -> Level -> Int
depth hierarchy = case _ of
  Top -> 0
  Inside compound -> 1 + depth hierarchy (levelOf hierarchy compound)

joinedEdge :: Hierarchy -> Split -> Placed -> (Level -> Offset) -> Edge -> Maybe EdgePath
joinedEdge hierarchy split placed offsetOf edge = case sortedCrossings hierarchy split edge.id of
  [] -> do
    let level = levelOf hierarchy edge.from.node
    path <- pathIn level edge.id
    pure (movePath (offsetOf level) path)
  crossings -> do
    paths <- traverseMaybe piecePoints crossings
    pure (pathThrough edge.id (joinPoints paths))
  where
  pathIn level id = M.lookup level placed.levels >>= \laid -> A.find (\path -> path.edge == id) laid.result.edges
  piecePoints crossing = do
    path <- pathIn crossing.level crossing.piece
    piece <- A.find (\p -> p.id == crossing.piece) split.pieces
    let routed = pointsOf (movePath (offsetOf crossing.level) path)
    points <- if A.null routed then collapsedPiece crossing else pure routed
    pure (throughWalls piece points)
  -- A dummy stands for its compound's port only while the inside is laid
  -- out; the piece runs on to the port on the wall, as the dummy then moves
  -- there (LGraphUtil.getExternalPortPosition).
  throughWalls piece points = case crossing piece.from, crossing piece.to of
    Just top, _ -> A.cons (onWall top.y (A.head points)) points
    _, Just bottom -> A.snoc points (onWall (bottom.y + bottom.h) (A.last points))
    _, _ -> points
    where
    crossing = case _ of
      AtDummy dummy -> A.find (\d -> d.id == dummy) split.dummies >>= \d -> case d.level of
        Inside compound -> wallsOf compound
        Top -> Nothing
      AtPort _ -> Nothing
    onWall y point = GridPos ((maybe 0.0 gridX point) /\ y)
  wallsOf compound = do
    let around = levelOf hierarchy compound
    laid <- M.lookup around placed.levels
    placement <- A.find (\p -> p.node == compound) laid.result.nodes
    let corner = movePoint (offsetOf around) (GridPos (fine (gridX placement.position) /\ fine (gridY placement.position)))
    pure { y: gridY corner, h: fine (sizeH placement.size) }
  -- A piece between a dummy and the node right beside it has no length
  -- inside its graph; it is the dummy's own spot.
  collapsedPiece crossing = do
    piece <- A.find (\p -> p.id == crossing.piece) split.pieces
    dummy <- dummyEnd piece
    laid <- M.lookup crossing.level placed.levels
    placement <- A.find (\p -> p.node == dummy) laid.result.nodes
    let spot = movePoint (offsetOf crossing.level) (GridPos (fine (gridX placement.position) /\ fine (gridY placement.position)))
    pure [ spot, spot ]
  dummyEnd piece = case piece.from, piece.to of
    AtDummy dummy, _ -> Just dummy
    _, AtDummy dummy -> Just dummy
    _, _ -> Nothing

traverseMaybe :: forall a b. (a -> Maybe b) -> Array a -> Maybe (Array b)
traverseMaybe f = foldl (\acc a -> A.snoc <$> acc <*> f a) (Just [])

movePath :: Offset -> EdgePath -> EdgePath
movePath offset path = path
  { segments = path.segments <#> \s -> s { start = movePoint offset s.start, end = movePoint offset s.end }
  , bends = map (movePoint offset) path.bends
  , jumps = path.jumps <#> \j -> j { position = movePoint offset j.position }
  }

pointsOf :: EdgePath -> Array GridPos
pointsOf path = case A.head path.segments of
  Nothing -> []
  Just first -> A.cons first.start (path.segments <#> _.end)

-- | The tail of the first piece, every piece's bends, and the head of the
-- | last. Where two pieces meet off both axes, the later piece's start is
-- | kept as a bend too.
joinPoints :: Array (Array GridPos) -> Array GridPos
joinPoints pieces = case A.uncons pieces of
  Nothing -> []
  Just { head: first, tail } -> do
    let start = A.take 1 first
    let joined = foldl appendPiece { points: start <> bendsOf first, last: A.last (if A.null (bendsOf first) then start else bendsOf first) } tail
    joined.points <> fromMaybe [] (A.last pieces >>= \final -> A.last final <#> A.singleton)
  where
  bendsOf piece = A.slice 1 (A.length piece - 1) piece
  appendPiece acc piece = do
    let bends = bendsOf piece
    let source = A.head piece
    let
      next = case A.head bends of
        Just bend -> Just bend
        Nothing -> A.last piece
    let
      junction = case acc.last, next, source of
        Just lastPoint, Just nextPoint, Just s | offAxis lastPoint nextPoint -> [ s ]
        _, _, _ -> []
    { points: acc.points <> junction <> bends
    , last: if A.null bends then source else A.last bends
    }
  offAxis a b = abs (gridX a - gridX b) > tolerance && abs (gridY a - gridY b) > tolerance
  tolerance = 1.0e-3

pathThrough :: EdgeId -> Array GridPos -> EdgePath
pathThrough id points =
  { edge: id
  , segments
  , bends: A.zipWith (\s _ -> s.end) segments (A.drop 1 segments)
  , bendType: []
  , jumps: []
  , reversed: false
  }
  where
  segments = mergeCollinear (removeZeroLength (A.zipWith segment points (A.drop 1 points)))
  segment a b = { start: a, end: b, direction: if abs (gridY a - gridY b) < 1.0e-6 then H else V }
