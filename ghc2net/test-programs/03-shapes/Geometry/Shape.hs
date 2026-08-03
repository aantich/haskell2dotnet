module Geometry.Shape
    ( Shape(..)
    , area
    , perimeter
    , centroid
    , boundingBox
    , BBox(..)
    , contains
    , translate
    , scale
    ) where

import Geometry.Vec2

data Shape
    = Circle Vec2 Double          -- center, radius
    | Rect Vec2 Vec2              -- min corner, max corner
    | Triangle Vec2 Vec2 Vec2     -- three vertices
    | Polygon [Vec2]              -- vertex list (closed)
    deriving (Show, Eq)

data BBox = BBox { bMin :: Vec2, bMax :: Vec2 }
    deriving (Show, Eq)

area :: Shape -> Double
area (Circle _ r) = pi * r * r
area (Rect (Vec2 x1 y1) (Vec2 x2 y2)) = abs (x2-x1) * abs (y2-y1)
area (Triangle a b c) = abs (cross (vsub b a) (vsub c a)) / 2
  where cross (Vec2 ux uy) (Vec2 vxx vy) = ux * vy - uy * vxx
area (Polygon vs) = abs (sum (zipWith crossTerm vs (drop 1 (cycle vs)))) / 2
  where crossTerm (Vec2 x1 y1) (Vec2 x2 y2) = x1*y2 - x2*y1

perimeter :: Shape -> Double
perimeter (Circle _ r) = 2 * pi * r
perimeter (Rect (Vec2 x1 y1) (Vec2 x2 y2)) = 2 * (abs (x2-x1) + abs (y2-y1))
perimeter (Triangle a b c) = vdist a b + vdist b c + vdist c a
perimeter (Polygon vs) = sum (zipWith vdist vs (drop 1 (cycle vs) `take'` length vs))
  where take' xs n = take n xs

centroid :: Shape -> Vec2
centroid (Circle c _) = c
centroid (Rect (Vec2 x1 y1) (Vec2 x2 y2)) = Vec2 ((x1+x2)/2) ((y1+y2)/2)
centroid (Triangle a b c) = vscale (1/3) (vadd a (vadd b c))
centroid (Polygon vs) = vscale (1 / fromIntegral (length vs)) (foldl1 vadd vs)

boundingBox :: Shape -> BBox
boundingBox (Circle (Vec2 cx cy) r) = BBox (Vec2 (cx-r) (cy-r)) (Vec2 (cx+r) (cy+r))
boundingBox (Rect a b) = BBox a b
boundingBox (Triangle a b c) = pointsBBox [a, b, c]
boundingBox (Polygon vs) = pointsBBox vs

pointsBBox :: [Vec2] -> BBox
pointsBBox [] = BBox (Vec2 0 0) (Vec2 0 0)
pointsBBox vs = BBox
    (Vec2 (minimum (map vx vs)) (minimum (map vy vs)))
    (Vec2 (maximum (map vx vs)) (maximum (map vy vs)))

contains :: Shape -> Vec2 -> Bool
contains (Circle c r) p = vdist c p <= r
contains (Rect (Vec2 x1 y1) (Vec2 x2 y2)) (Vec2 px py) =
    px >= x1 && px <= x2 && py >= y1 && py <= y2
contains _ _ = False  -- simplified

translate :: Vec2 -> Shape -> Shape
translate d (Circle c r) = Circle (vadd c d) r
translate d (Rect a b) = Rect (vadd a d) (vadd b d)
translate d (Triangle a b c) = Triangle (vadd a d) (vadd b d) (vadd c d)
translate d (Polygon vs) = Polygon (map (vadd d) vs)

scale :: Double -> Shape -> Shape
scale s (Circle c r) = Circle c (r * s)
scale s (Rect (Vec2 x1 y1) (Vec2 x2 y2)) =
    let cx = (x1+x2)/2; cy = (y1+y2)/2
        hw = abs (x2-x1)/2 * s; hh = abs (y2-y1)/2 * s
    in Rect (Vec2 (cx-hw) (cy-hh)) (Vec2 (cx+hw) (cy+hh))
scale s (Triangle a b c) =
    let cen = centroid (Triangle a b c)
        sc v = vadd cen (vscale s (vsub v cen))
    in Triangle (sc a) (sc b) (sc c)
scale s (Polygon vs) =
    let cen = centroid (Polygon vs)
        sc v = vadd cen (vscale s (vsub v cen))
    in Polygon (map sc vs)
