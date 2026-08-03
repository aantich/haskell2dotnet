module Main where

import Geometry.Vec2
import Geometry.Shape
import Geometry.Transform
import Render.Ascii

main :: IO ()
main = do
    putStrLn "=== Vec2 Operations ==="
    let a = Vec2 3 4
    let b = Vec2 1 2
    putStrLn ("a = " ++ show a)
    putStrLn ("b = " ++ show b)
    putStrLn ("a + b = " ++ show (vadd a b))
    putStrLn ("|a| = " ++ show (vmag a))
    putStrLn ("norm(a) = " ++ show (vnorm a))
    putStrLn ("a . b = " ++ show (vdot a b))
    putStrLn ("dist(a, b) = " ++ show (vdist a b))
    putStrLn ("lerp(0.5, a, b) = " ++ show (vlerp 0.5 a b))

    putStrLn "\n=== Shapes ==="
    let circ = Circle (Vec2 10 10) 5
    let rect = Rect (Vec2 0 0) (Vec2 8 6)
    let tri  = Triangle (Vec2 0 0) (Vec2 10 0) (Vec2 5 8)

    mapM_ (\(name, s) -> do
        putStrLn (name ++ ":")
        putStrLn ("  area = " ++ show (area s))
        putStrLn ("  perimeter = " ++ show (perimeter s))
        putStrLn ("  centroid = " ++ show (centroid s))
        putStrLn ("  bbox = " ++ show (boundingBox s))
        ) [("Circle", circ), ("Rect", rect), ("Triangle", tri)]

    putStrLn "\n=== Point Containment ==="
    putStrLn ("Circle contains (10,10)? " ++ show (contains circ (Vec2 10 10)))
    putStrLn ("Circle contains (20,20)? " ++ show (contains circ (Vec2 20 20)))
    putStrLn ("Rect contains (4,3)? " ++ show (contains rect (Vec2 4 3)))
    putStrLn ("Rect contains (9,3)? " ++ show (contains rect (Vec2 9 3)))

    putStrLn "\n=== Transforms ==="
    let p = Vec2 1 0
    let rot90 = rotateT (pi/2)
    putStrLn ("rotate(90°, (1,0)) = " ++ show (applyTransform rot90 p))
    let trs = compose (translateT 5 5) (scaleT 2 2)
    putStrLn ("translate(5,5) ∘ scale(2,2) on (1,1) = " ++ show (applyTransform trs (Vec2 1 1)))

    putStrLn "\n=== Scale Shape ==="
    let bigCirc = Geometry.Shape.scale 2 circ
    putStrLn ("Original circle area: " ++ show (area circ))
    putStrLn ("Scaled 2x circle area: " ++ show (area bigCirc))

    putStrLn "\n=== ASCII Render ==="
    let c1 = Circle (Vec2 10 10) 8
    let r1 = Rect (Vec2 22 2) (Vec2 38 18)
    putStrLn (renderShapes 40 20 1.0 [(c1, 'O'), (r1, '#')])
