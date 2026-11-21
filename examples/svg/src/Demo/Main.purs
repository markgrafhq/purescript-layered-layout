-- | Renders the README demo images from real layout output.
module Demo.Main (main) where

import Prelude

import Data.Foldable (for_)
import Demo.Graphs (demos, graphOf, measuredLabels)
import Demo.Svg (render)
import Effect (Effect)
import Effect.Console (log)
import LayeredLayout (defaultConfig, layout)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (writeTextFile)

main :: Effect Unit
main = for_ demos \demo -> do
  let config = defaultConfig { nodeGap = 3, layerGap = 3, edgeLabels = measuredLabels demo }
  let result = layout config (graphOf demo)
  writeTextFile UTF8 ("docs/images/" <> demo.file <> ".svg") (render demo result)
  log (demo.file <> ": " <> show result.metrics.crossingCount <> " crossings, " <> show result.metrics.bendCount <> " bends")
