{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module ExampleJS where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
import DotNet (putStrLn, putStr, appendString, bindIO, thenIO, returnIO)

-- Simple primop usage
add :: Int -> Int -> Int
add (I# x) (I# y) = I# (x +# y)

-- Custom list type
data List a = Nil | Cons a (List a)

-- Length with accumulator
lengthL :: List a -> Int
lengthL Nil = I# 0#
lengthL (Cons _ xs) = add (I# 1#) (lengthL xs)

-- Constructor test
testList :: List Int
testList = Cons (I# 1#) (Cons (I# 2#) (Cons (I# 3#) Nil))

-- Test: double an Int
double :: Int -> Int
double (I# x) = I# (x +# x)

-- Main: Hello World + arithmetic
main :: IO ()
main =
    putStrLn "Hello from Haskell (JS backend)!" `thenIO`
    putStrLn (appendString "add 3 4 = " (showInt (add (I# 3#) (I# 4#)))) `thenIO`
    putStrLn (appendString "double 5 = " (showInt (double (I# 5#)))) `thenIO`
    putStrLn (appendString "lengthL testList = " (showInt (lengthL testList)))

-- Minimal Int->String (just for testing)
showInt :: Int -> [Char]
showInt (I# x) = showIntHash x

showIntHash :: Int# -> [Char]
showIntHash x = case x <# 0# of
    1# -> '-' : showIntHash (negateInt# x)
    _  -> showPosInt x

showPosInt :: Int# -> [Char]
showPosInt x = case x <# 10# of
    1# -> digitToChar x : []
    _  -> appendString (showPosInt (quotInt# x 10#)) (digitToChar (remInt# x 10#) : [])

digitToChar :: Int# -> Char
digitToChar x = C# (chr# (x +# 48#))
