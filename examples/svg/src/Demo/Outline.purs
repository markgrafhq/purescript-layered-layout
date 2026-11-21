module Demo.Outline
  ( Rim(..)
  , outlineY
  , touchOutlines
  , cylinderCap
  , documentWave
  , Circle
  , cloudCircles
  , cloudBody
  , cloudCorner
  , pillRadius
  , upperIntersection
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as A
import Data.Int as Int
import Data.Foldable (minimum)

import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (fst, snd)
import Data.Number (abs, sqrt)
import Data.Tuple.Nested ((/\))
import Demo.Geometry (Box, Point, plus, scale)
import LayeredLayout.Graph (Shape(..))

-- | The top or bottom edge of a node, where vertical route ends arrive.
data Rim = Top | Bottom

derive instance Eq Rim

-- | The engine routes to each node's bounding box. Painted shapes are
-- | rounder than that, so vertical route ends are stretched to the outline.
touchOutlines :: Box -> Box -> Array Point -> Array Point
touchOutlines from to points = do
  let lastIndex = A.length points - 1
  points
    # touchEnd from 0 1
    # touchEnd to lastIndex (lastIndex - 1)

touchEnd :: Box -> Int -> Int -> Array Point -> Array Point
touchEnd box end neighbour points = fromMaybe points do
  (x /\ y) <- A.index points end
  (nx /\ _) <- A.index points neighbour
  guard (abs (nx - x) < 0.01)
  rim <- rimAt y
  A.updateAt end (x /\ outlineY box x rim) points
  where
  rimAt y
    | abs (y - box.y) < 1.0 = Just Top
    | abs (y - (box.y + box.h)) < 1.0 = Just Bottom
    | otherwise = Nothing

-- | Where a vertical line at `column` meets the painted outline.
outlineY :: Box -> Number -> Rim -> Number
outlineY box@{ shape, x, y, w, h } column rim = case shape of
  Ellipse -> do
    let r = pillRadius box
    let capCentre = clamp (x + r) (x + w - r) column
    y + r + outward * r * arc capCentre r
  Diamond -> if rim == Top then y + diamondInset else y + h - diamondInset
  Cylinder -> do
    let r = cylinderCap h
    if rim == Top then y + r - r * arc (x + w / 2.0) (w / 2.0) else y + h - r + r * arc (x + w / 2.0) (w / 2.0)
  Document -> if rim == Top then y else documentWaveY box column
  Cloud -> cloudRim
  _ -> boxRim
  where
  outward = if rim == Top then -1.0 else 1.0
  boxRim = if rim == Top then y else y + h
  arc centre half = sqrt (max 0.0 (1.0 - ((column - centre) / half) * ((column - centre) / half)))
  diamondInset = (h / 2.0) * min 1.0 (abs (column - (x + w / 2.0)) / (w / 2.0))
  -- The bumps rise above the body; below them the body's flat bottom closes the cloud.
  cloudRim
    | rim == Bottom = y + h
    | otherwise = cloudCircles box
        # A.filter (\c -> abs (column - c.cx) < c.r)
        <#> (\c -> c.cy - c.r * arc c.cx c.r)
        # minimum
        # fromMaybe (cloudBody box).y

cylinderCap :: Number -> Number
cylinderCap h = min (h * 0.14) 10.0

-- | The wavy bottom edge of a document as cubic Bézier control points, right to left.
documentWave :: Box -> Array Point
documentWave { x, y, w, h } =
  [ (x + w) /\ (y + h - wave)
  , (x + w * 0.75) /\ (y + h - wave * 3.0)
  , (x + w * 0.25) /\ (y + h + wave)
  , x /\ (y + h - wave)
  ]
  where
  wave = h * 0.12

documentWaveY :: Box -> Number -> Number
documentWaveY box column = snd (curveAt (bisect 0.0 1.0 40))
  where
  -- The wave runs right to left, so x falls as t grows.
  bisect lo hi steps
    | steps == 0 = lo
    | fst (curveAt ((lo + hi) / 2.0)) > column = bisect ((lo + hi) / 2.0) hi (steps - 1)
    | otherwise = bisect lo ((lo + hi) / 2.0) (steps - 1)
  curveAt t = A.foldl plus (0.0 /\ 0.0) (A.zipWith scale (bernstein t) (documentWave box))
  bernstein t = [ (1.0 - t) * (1.0 - t) * (1.0 - t), 3.0 * (1.0 - t) * (1.0 - t) * t, 3.0 * (1.0 - t) * t * t, t * t * t ]

-- | A stadium: straight sides and perfect half-circle caps on the short axis.
pillRadius :: Box -> Number
pillRadius { w, h } = min w h / 2.0

type Circle = { cx :: Number, cy :: Number, r :: Number }

-- | Markgraf's cloud: a rounded body under a hat of overlapping bumps. The
-- | whole silhouette stays inside the node's box, so the layout's spacing holds.
cloudBody :: Box -> { x :: Number, y :: Number, w :: Number, h :: Number }
cloudBody { x, y, w, h } = { x, y: y + hat, w, h: h - hat }
  where
  hat = h * hatRatio

cloudCorner :: Number
cloudCorner = 6.0

-- | Bumps sit on the body's top edge. The ends rest on it; interior bumps get
-- | a fixed jitter, with one tall hero bump right of centre and a small one left of it.
cloudCircles :: Box -> Array Circle
cloudCircles box = A.range 0 (count - 1) <#> bump
  where
  body = cloudBody box
  hatHeight = body.y - box.y
  -- The hero bump, lifted as far as jitter allows, still has to fit in the hat.
  baseR = min ((1.0 - 0.2) * hatHeight / heroScale) (box.w / (2.0 * (1.0 + 2.0 * 0.7)))
  span = box.w - 2.0 * baseR
  count = max 3 (Int.round (span / (2.0 * baseR * 0.7)) + 1)
  step = span / Int.toNumber (count - 1)
  hero = count - 2
  small = 1
  bump i
    | i == 0 || i == count - 1 = { cx: box.x + baseR + Int.toNumber i * step, cy: body.y, r: baseR }
    | otherwise = do
        let r = baseR * (if i == hero then heroScale else if i == small then 0.85 else 1.0 + 0.35 * jitter i)
        let lift = 0.2 * hatHeight * jitter (i + 3)
        let shift = if i == hero then 0.2 * step else if i == small then -0.15 * step else 0.2 * step * (2.0 * jitter (i + 5) - 1.0)
        { cx: clamp (box.x + r) (box.x + box.w - r) (box.x + baseR + Int.toNumber i * step + shift), cy: body.y - lift, r }
  jitter i = fromMaybe 0.5 (A.index [ 0.62, 0.18, 0.83, 0.41, 0.27, 0.71, 0.55, 0.09, 0.36, 0.94 ] (i `mod` 10))

-- | Where two neighbouring bumps meet on top.
upperIntersection :: Circle -> Circle -> Point
upperIntersection c0 c1 = if d == 0.0 || d > c0.r + c1.r then ((c0.cx + c1.cx) / 2.0) /\ c0.cy else higher
  where
  higher = if snd p1 < snd p2 then p1 else p2
  dx = c1.cx - c0.cx
  dy = c1.cy - c0.cy
  d = sqrt (dx * dx + dy * dy)
  a = (c0.r * c0.r - c1.r * c1.r + d * d) / (2.0 * d)
  hh = sqrt (max 0.0 (c0.r * c0.r - a * a))
  mx = c0.cx + a * dx / d
  my = c0.cy + a * dy / d
  p1 = (mx - hh * dy / d) /\ (my + hh * dx / d)
  p2 = (mx + hh * dy / d) /\ (my - hh * dx / d)

hatRatio :: Number
hatRatio = 0.38

heroScale :: Number
heroScale = 1.35
