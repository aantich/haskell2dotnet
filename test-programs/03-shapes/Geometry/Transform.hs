module Geometry.Transform
    ( Transform(..)
    , identity
    , translateT
    , scaleT
    , rotateT
    , applyTransform
    , compose
    ) where

import Geometry.Vec2

-- 2D affine transform as 3x3 matrix (stored as 6 values: a b c d tx ty)
-- | a  b  tx |
-- | c  d  ty |
-- | 0  0  1  |
data Transform = Transform
    { ta :: Double, tb :: Double
    , tc :: Double, td :: Double
    , ttx :: Double, tty :: Double
    } deriving (Show, Eq)

identity :: Transform
identity = Transform 1 0 0 1 0 0

translateT :: Double -> Double -> Transform
translateT dx dy = Transform 1 0 0 1 dx dy

scaleT :: Double -> Double -> Transform
scaleT sx sy = Transform sx 0 0 sy 0 0

rotateT :: Double -> Transform
rotateT theta = Transform (cos theta) (-sin theta) (sin theta) (cos theta) 0 0

applyTransform :: Transform -> Vec2 -> Vec2
applyTransform (Transform a b c d tx ty) (Vec2 x y) =
    Vec2 (a*x + b*y + tx) (c*x + d*y + ty)

compose :: Transform -> Transform -> Transform
compose (Transform a1 b1 c1 d1 tx1 ty1) (Transform a2 b2 c2 d2 tx2 ty2) =
    Transform
        (a1*a2 + b1*c2) (a1*b2 + b1*d2)
        (c1*a2 + d1*c2) (c1*b2 + d1*d2)
        (a1*tx2 + b1*ty2 + tx1) (c1*tx2 + d1*ty2 + ty1)
