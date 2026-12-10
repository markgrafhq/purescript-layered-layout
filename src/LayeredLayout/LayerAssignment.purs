module LayeredLayout.LayerAssignment
  ( assignLayers
  , assignLayersWith
  , LayeredGraph
  , LayererStrategy(..)
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import LayeredLayout.Graph (Constraints(..), Edge, LayerPin(..), NodeId)
import LayeredLayout.LayerAssignment.NetworkSimplex (networkSimplex)

type LayeredGraph =
  { layers :: Array (Array NodeId)
  , nodeLayer :: Map NodeId Int
  }

data LayererStrategy = LongestPath | NetworkSimplex

derive instance Eq LayererStrategy

assignLayers :: Array Constraints -> Array Edge -> Array NodeId -> LayeredGraph
assignLayers = assignLayersWith LongestPath

-- | Nodes pinned to a separate first or last layer are hidden while the rest
-- | is layered, then each side gets one layer of its own. A node left without
-- | edges by the hiding follows the hidden nodes it was connected to into the
-- | first or last layer. Port of ELK's LayerConstraintPreprocessor and
-- | LayerConstraintPostprocessor.
assignLayersWith :: LayererStrategy -> Array Constraints -> Array Edge -> Array NodeId -> LayeredGraph
assignLayersWith strat constraints edges allNodeIds =
  if M.isEmpty separate then layerVisible strat constraints edges allNodeIds
  else withSeparateLayers allNodeIds separate (withEndNodes ends (layerVisible strat constraints visibleEdges visibleIds))
  where
  separate = separatePins constraints
  hidden node = M.member node separate
  visibleIds = A.filter (not <<< hidden) allNodeIds
  visibleEdges = A.filter (\e -> not (hidden e.from.node || hidden e.to.node)) edges
  ends = endConstraints constraints separate edges visibleEdges visibleIds

layerVisible :: LayererStrategy -> Array Constraints -> Array Edge -> Array NodeId -> LayeredGraph
layerVisible strat constraints edges allNodeIds = do
  let adj = buildAdj edges
  let revAdj = buildRevAdj edges
  let pinned = layerPins constraints
  let
    ranks = case strat of
      LongestPath -> longestPath adj revAdj allNodeIds pinned
      NetworkSimplex -> networkSimplexRanks edges allNodeIds pinned
  let sameGroups = sameLayerGroups constraints
  let ranks' = unifySameLayers sameGroups ranks
  toLayers allNodeIds ranks'

networkSimplexRanks :: Array Edge -> Array NodeId -> Map NodeId Int -> Map NodeId Int
networkSimplexRanks edges allNodeIds pinned = applyPins (networkSimplex allNodeIds rawEdges)
  where
  knownNodes = foldl (\s n -> M.insert n true s) M.empty allNodeIds
  rawEdges = A.mapMaybe filterEdge edges
  filterEdge e = do
    let s = e.from.node
    let t = e.to.node
    if s == t then Nothing
    else if not (fromMaybe false (M.lookup s knownNodes)) then Nothing
    else if not (fromMaybe false (M.lookup t knownNodes)) then Nothing
    else Just { src: s, tgt: t }
  applyPins r = foldl (\m (node /\ layer) -> M.insert node layer m) r
    (M.toUnfoldable pinned :: Array (NodeId /\ Int))

longestPath :: Map NodeId (Array NodeId) -> Map NodeId (Array NodeId) -> Array NodeId -> Map NodeId Int -> Map NodeId Int
longestPath adj _revAdj allNodes pinned = applyPins ranks
  where
  heights = foldl visit M.empty allNodes

  visit :: Map NodeId Int -> NodeId -> Map NodeId Int
  visit acc node = case M.lookup node acc of
    Just _ -> acc
    Nothing -> do
      let children = A.filter (_ /= node) (fromMaybe [] (M.lookup node adj))
      let acc' = foldl visit acc children
      let childHeights = A.mapMaybe (\c -> M.lookup c acc') children
      let h = 1 + foldl max 0 childHeights
      M.insert node h acc'

  totalLayers = foldl max 1 (M.values heights)

  ranks = map (\h -> totalLayers - h) heights

  applyPins r = foldl (\m (node /\ layer) -> M.insert node layer m) r
    (M.toUnfoldable pinned :: Array (NodeId /\ Int))

data Separate = SeparateFirst | SeparateLast

derive instance Eq Separate

data End = AtFirst | AtLast

derive instance Eq End

separatePins :: Array Constraints -> Map NodeId Separate
separatePins = foldl pin M.empty
  where
  pin acc = case _ of
    LayerConstraint { node, pin: FirstSeparateLayer } -> M.insert node SeparateFirst acc
    LayerConstraint { node, pin: LastSeparateLayer } -> M.insert node SeparateLast acc
    _ -> acc

-- | A visible node whose every edge leads to hidden nodes of one side goes to
-- | the first or last layer, unless it carries a layer constraint already.
endConstraints :: Array Constraints -> Map NodeId Separate -> Array Edge -> Array Edge -> Array NodeId -> Map NodeId End
endConstraints constraints separate edges visibleEdges visibleIds = M.fromFoldable (A.mapMaybe endOf visibleIds)
  where
  constrained = foldl
    ( \acc c -> case c of
        LayerConstraint { node } -> M.insert node unit acc
        _ -> acc
    )
    M.empty
    constraints
  connected = foldl (\acc e -> M.insert e.from.node unit (M.insert e.to.node unit acc)) M.empty visibleEdges
  hiddenSides = foldl addHidden M.empty edges
  addHidden acc e = case M.lookup e.from.node separate, M.lookup e.to.node separate of
    Just side, Nothing -> M.insertWith (<>) e.to.node [ side ] acc
    Nothing, Just side -> M.insertWith (<>) e.from.node [ side ] acc
    _, _ -> acc
  endOf node
    | M.member node constrained || M.member node connected = Nothing
    | otherwise = case M.lookup node hiddenSides of
        Just sides | A.all (_ == SeparateFirst) sides -> Just (node /\ AtFirst)
        Just sides | A.all (_ == SeparateLast) sides -> Just (node /\ AtLast)
        _ -> Nothing

-- | Move first and last nodes to the ends of the first and last layer, then
-- | drop the layers left empty.
withEndNodes :: Map NodeId End -> LayeredGraph -> LayeredGraph
withEndNodes ends layered =
  if M.isEmpty ends then layered
  else fromLayers (A.filter (not <<< A.null) moved)
  where
  lastIndex = A.length layered.layers - 1
  movedNodes = A.concatMap (A.filter (flip M.member ends)) layered.layers
  stay = map (A.filter (not <<< flip M.member ends)) layered.layers
  moved = A.mapWithIndex appendEnds stay
  appendEnds index layer =
    layer
      <> (if index == 0 then A.filter (\n -> M.lookup n ends == Just AtFirst) movedNodes else [])
      <> (if index == lastIndex then A.filter (\n -> M.lookup n ends == Just AtLast) movedNodes else [])

-- | The hidden nodes, in model order, each side in a layer of its own.
withSeparateLayers :: Array NodeId -> Map NodeId Separate -> LayeredGraph -> LayeredGraph
withSeparateLayers allNodeIds separate layered = fromLayers (ownLayer SeparateFirst <> layered.layers <> ownLayer SeparateLast)
  where
  ownLayer side = case A.filter (\n -> M.lookup n separate == Just side) allNodeIds of
    [] -> []
    nodes -> [ nodes ]

fromLayers :: Array (Array NodeId) -> LayeredGraph
fromLayers layers =
  { layers
  , nodeLayer: M.fromFoldable (A.concat (A.mapWithIndex (\index layer -> layer <#> \node -> node /\ index) layers))
  }

toLayers :: Array NodeId -> Map NodeId Int -> LayeredGraph
toLayers inputOrder ranks = do
  let maxLayer = foldl max 0 (M.values ranks)
  let
    layers = A.range 0 maxLayer <#> \l ->
      A.filter (\n -> M.lookup n ranks == Just l) inputOrder
  { layers, nodeLayer: ranks }

buildAdj :: Array Edge -> Map NodeId (Array NodeId)
buildAdj = foldl (\m e -> M.insertWith (<>) e.from.node [ e.to.node ] m) M.empty

buildRevAdj :: Array Edge -> Map NodeId (Array NodeId)
buildRevAdj = foldl (\m e -> M.insertWith (<>) e.to.node [ e.from.node ] m) M.empty

layerPins :: Array Constraints -> Map NodeId Int
layerPins = foldl go M.empty
  where
  go acc = case _ of
    LayerConstraint { node, pin: SpecificLayer n } -> M.insert node n acc
    LayerConstraint { node, pin: FirstLayer } -> M.insert node 0 acc
    _ -> acc

sameLayerGroups :: Array Constraints -> Array (Array NodeId)
sameLayerGroups = A.mapMaybe case _ of
  SameLayer { nodes } -> Just nodes
  _ -> Nothing

unifySameLayers :: Array (Array NodeId) -> Map NodeId Int -> Map NodeId Int
unifySameLayers groups ranks = foldl unifyGroup ranks groups
  where
  unifyGroup :: Map NodeId Int -> Array NodeId -> Map NodeId Int
  unifyGroup r group = do
    let layers = A.mapMaybe (\n -> M.lookup n r) group
    let targetLayer = foldl max 0 layers
    foldl (\r' n -> M.insert n targetLayer r') r group
