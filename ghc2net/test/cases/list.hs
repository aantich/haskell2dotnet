{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))

-- Custom list type
data List a = Nil | Cons a (List a)

add :: Int -> Int -> Int
add (I# x) (I# y) = I# (x +# y)

-- Length with accumulator
lengthL :: List a -> Int
lengthL Nil = I# 0#
lengthL (Cons _ xs) = add (I# 1#) (lengthL xs)

testList :: List Int
testList = Cons (I# 1#) (Cons (I# 2#) (Cons (I# 3#) Nil))

showInt :: Int -> [Char]
showInt (I# n) = showIntHash n

showIntHash :: Int# -> [Char]
showIntHash n
    | isTrue# (n <# 0#) = '-' : showIntHash (negateInt# n)
    | isTrue# (n <# 10#) = [digitToChar n]
    | otherwise = showIntHash (quotInt# n 10#) ++ [digitToChar (remInt# n 10#)]

digitToChar :: Int# -> Char
digitToChar n = C# (chr# (n +# 48#))

{-# NOINLINE putStrLn #-}
putStrLn :: [Char] -> IO ()
putStrLn s = IO (\st -> (# st, () #))

{-# NOINLINE appendString #-}
appendString :: [Char] -> [Char] -> [Char]
appendString xs ys = ys

main :: IO ()
main = putStrLn (appendString "lengthL [1,2,3] = " (showInt (lengthL testList)))
