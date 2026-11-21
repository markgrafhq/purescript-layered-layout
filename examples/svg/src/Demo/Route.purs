module Demo.Route (routePath) where

import Prelude

import Data.Array as A
import Data.Foldable (fold, foldMap, minimum)
import Data.FoldableWithIndex (foldMapWithIndex)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Tuple.Nested ((/\))
import Demo.Geometry (Point, cross, direction, distance, dot, minus, plus, scale)

-- | SVG path data for an orthogonal route: rounded bends, plus a small hop
-- | wherever the engine placed a line jump.
routePath :: Array Point -> Array Point -> String
routePath points jumps = fold (A.take 1 points <#> \start -> "M" <> point start) <> foldMapWithIndex run runs
  where
  runs = A.zip points (A.drop 1 points)
  lastRun = A.length runs - 1

  run i (from /\ to)
    | distance from to == 0.0 = ""
    | otherwise = do
        let heading = direction from to
        let cut = if i == lastRun then 0.0 else cornerCut i from to
        foldMap (hop from heading) (jumpsAlong from to heading) <> " L" <> point (to `minus` scale cut heading) <> corner i to cut

  cornerCut i from to = fromMaybe 0.0 (minimum [ bendRadius, distance from to / 2.0, nextLength i / 2.0 ])

  nextLength i = fromMaybe 0.0 (A.index runs (i + 1) <#> \(from /\ to) -> distance from to)

  corner i bend cut = case A.index runs (i + 1) of
    Just (_ /\ next) | cut > 0.0 -> " Q" <> point bend <> " " <> point (bend `plus` scale cut (direction bend next))
    _ -> ""

  jumpsAlong from to heading = jumps
    # A.filter (\jump -> abs (cross (jump `minus` from) heading) < 0.5)
    <#> (\jump -> dot (jump `minus` from) heading)
    # A.filter (\t -> t > hopRadius && t < distance from to - hopRadius)
    # A.sort

  hop from heading t = do
    let before = from `plus` scale (t - hopRadius) heading
    let after = from `plus` scale (t + hopRadius) heading
    " L" <> point before <> " A" <> show hopRadius <> "," <> show hopRadius <> " 0 0 " <> sweep heading <> " " <> point after

  sweep (dx /\ dy) = if dx + dy > 0.0 then "1" else "0"

point :: Point -> String
point (x /\ y) = show x <> "," <> show y

bendRadius :: Number
bendRadius = 6.0

hopRadius :: Number
hopRadius = 5.0
