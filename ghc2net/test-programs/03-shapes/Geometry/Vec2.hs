module Geometry.Vec2
    ( Vec2(..)
    , vadd, vsub, vscale, vdot, vmag, vnorm, vdist
    , vlerp, vangle
    ) where

data Vec2 = Vec2 { vx :: Double, vy :: Double }
    deriving (Eq)

instance Show Vec2 where
    show (Vec2 x y) = "(" ++ showD x ++ ", " ++ showD y ++ ")"
      where showD d = if d == fromIntegral (round d) then show (round d :: Int) else show d

vadd :: Vec2 -> Vec2 -> Vec2
vadd (Vec2 x1 y1) (Vec2 x2 y2) = Vec2 (x1+x2) (y1+y2)

vsub :: Vec2 -> Vec2 -> Vec2
vsub (Vec2 x1 y1) (Vec2 x2 y2) = Vec2 (x1-x2) (y1-y2)

vscale :: Double -> Vec2 -> Vec2
vscale s (Vec2 x y) = Vec2 (s*x) (s*y)

vdot :: Vec2 -> Vec2 -> Double
vdot (Vec2 x1 y1) (Vec2 x2 y2) = x1*x2 + y1*y2

vmag :: Vec2 -> Double
vmag v = sqrt (vdot v v)

vnorm :: Vec2 -> Vec2
vnorm v = let m = vmag v in if m == 0 then v else vscale (1/m) v

vdist :: Vec2 -> Vec2 -> Double
vdist a b = vmag (vsub a b)

vlerp :: Double -> Vec2 -> Vec2 -> Vec2
vlerp t a b = vadd (vscale (1-t) a) (vscale t b)

vangle :: Vec2 -> Vec2 -> Double
vangle a b = acos (vdot a b / (vmag a * vmag b))
