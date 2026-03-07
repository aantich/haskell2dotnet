module Render.Ascii
    ( renderShape
    , renderShapes
    , Canvas
    , newCanvas
    , drawPoint
    , showCanvas
    ) where

import Geometry.Vec2
import Geometry.Shape
import Data.Array

type Canvas = Array (Int, Int) Char

newCanvas :: Int -> Int -> Canvas
newCanvas w h = array ((0,0), (h-1, w-1)) [((r,c), '.') | r <- [0..h-1], c <- [0..w-1]]

drawPoint :: Char -> (Int, Int) -> Canvas -> Canvas
drawPoint ch pos canvas
    | inRange (bounds canvas) pos = canvas // [(pos, ch)]
    | otherwise = canvas

showCanvas :: Canvas -> String
showCanvas canvas =
    let ((r0,_), (r1,c1)) = bounds canvas
    in unlines [[ canvas ! (r,c) | c <- [0..c1]] | r <- [r0..r1]]

renderShape :: Int -> Int -> Double -> Shape -> String
renderShape w h pixScale shape =
    let canvas = newCanvas w h
        points = [(r, c) | r <- [0..h-1], c <- [0..w-1]
                          , let worldPos = Vec2 (fromIntegral c * pixScale) (fromIntegral (h-1-r) * pixScale)
                          , contains shape worldPos]
        filled = foldl (\cv p -> drawPoint '#' p cv) canvas points
    in showCanvas filled

renderShapes :: Int -> Int -> Double -> [(Shape, Char)] -> String
renderShapes w h pixScale shapes =
    let canvas = newCanvas w h
        points = [(ch, r, c) | (shape, ch) <- shapes
                              , r <- [0..h-1], c <- [0..w-1]
                              , let worldPos = Vec2 (fromIntegral c * pixScale) (fromIntegral (h-1-r) * pixScale)
                              , contains shape worldPos]
        filled = foldl (\cv (ch, r, c) -> drawPoint ch (r, c) cv) canvas points
    in showCanvas filled
