module Demo.Geometry
  ( Point
  , Box
  , plus
  , minus
  , scale
  , distance
  , direction
  , dot
  , cross
  ) where

import Prelude

import Data.Number (sqrt)
import Data.Tuple.Nested (type (/\), (/\))
import LayeredLayout.Graph (Shape)

-- | A point or vector in SVG pixels.
type Point = Number /\ Number

-- | A node's painted rectangle in SVG pixels.
type Box = { shape :: Shape, x :: Number, y :: Number, w :: Number, h :: Number }

plus :: Point -> Point -> Point
plus (ax /\ ay) (bx /\ by) = (ax + bx) /\ (ay + by)

minus :: Point -> Point -> Point
minus (ax /\ ay) (bx /\ by) = (ax - bx) /\ (ay - by)

scale :: Number -> Point -> Point
scale k (x /\ y) = (k * x) /\ (k * y)

distance :: Point -> Point -> Number
distance a b = do
  let (x /\ y) = b `minus` a
  sqrt (x * x + y * y)

-- | The unit vector from `a` towards `b`.
direction :: Point -> Point -> Point
direction a b = scale (1.0 / distance a b) (b `minus` a)

dot :: Point -> Point -> Number
dot (ax /\ ay) (bx /\ by) = ax * bx + ay * by

cross :: Point -> Point -> Number
cross (ax /\ ay) (bx /\ by) = ax * by - ay * bx
