{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
import DotNet
import qualified Avalonia.Controls.Window as Win
import qualified Avalonia.Controls.Button as Btn
import qualified Avalonia.Controls.TextBlock as Txt
import qualified Avalonia.Controls.StackPanel as SP

-- Simple primop usage
add :: Int -> Int -> Int
add (I# x) (I# y) = I# (x +# y)

-- Custom list type
data List a = Nil | Cons a (List a)

-- Map over our list
mapL :: (a -> b) -> List a -> List b
mapL _ Nil = Nil
mapL f (Cons x xs) = Cons (f x) (mapL f xs)

-- Length with accumulator
lengthL :: List a -> Int
lengthL Nil = I# 0#
lengthL (Cons _ xs) = add (I# 1#) (lengthL xs)

-- Constructor test
testList :: List Int
testList = Cons (I# 1#) (Cons (I# 2#) (Cons (I# 3#) Nil))

-- Let binding test
letTest :: Int -> Int
letTest n = let x = add n (I# 2#)
                y = add n n
            in add x y

-- Test: case on primitive (PrimAlt) — double an Int by unboxing
double :: Int -> Int
double (I# x) = I# (x +# x)

-- Test: Bool via tagToEnum#
isZero :: Int -> Bool
isZero (I# x) = tagToEnum# (x ==# 0#)

-- Test: typeclasses
class MyEq a where
  myEq :: a -> a -> Bool

instance MyEq Int where
  myEq (I# x) (I# y) = tagToEnum# (x ==# y)

-- This should compile to dictionary-passing style
testEq :: MyEq a => a -> a -> Bool
testEq x y = myEq x y

-- Concrete usage (dictionary should be resolved statically)
testEqInts :: Int -> Int -> Bool
testEqInts = testEq

-- ============================================================
-- Main: Avalonia Desktop App Demo (V2 API)
-- ============================================================
main :: IO ()
main =
    putStrLn "Starting Avalonia app..." `thenIO`
    runDotNet (
        runAvalonia (\app ->
            Win.create `bindDN` \win ->
            win . Win.title .= "Haskell Avalonia App" `thenDN`
            win . Win.width .= (I# 500#) `thenDN`
            win . Win.height .= (I# 350#) `thenDN`

            SP.create `bindDN` \panel ->
            Txt.create `bindDN` \label ->
            label . Txt.text .= "Hello from Haskell!" `thenDN`

            Btn.create `bindDN` \btn ->
            btn . Btn.content .= "Click Me!" `thenDN`

            btn . Btn.click += (\_ ->
                btn . Btn.content .= "Clicked from Haskell!"
            ) `thenDN`

            addChild panel label `thenDN`
            addChild panel btn `thenDN`
            win . Win.content .= panel `thenDN`

            runApp app win
        )
    )
