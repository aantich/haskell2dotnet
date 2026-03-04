{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
import DotNet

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
-- IO support
-- ============================================================

-- putStrLn: compiler recognizes calls and emits PRIMOPS.putStrLnHash_IO
{-# NOINLINE putStrLn #-}
putStrLn :: [Char] -> IO ()
putStrLn s = IO (\st -> (# st, () #))

-- putStr: compiler recognizes calls and emits PRIMOPS.putStrHash_IO
{-# NOINLINE putStr #-}
putStr :: [Char] -> IO ()
putStr s = IO (\st -> (# st, () #))

-- String concatenation: compiler recognizes and emits PRIMOPS.appendStringHash
{-# NOINLINE appendString #-}
appendString :: [Char] -> [Char] -> [Char]
appendString xs ys = ys  -- stub, compiler replaces calls

-- IO bind (>>=) — for chaining IO actions
bindIO :: IO a -> (a -> IO b) -> IO b
bindIO (IO m) k = IO (\s ->
    case m s of
        (# s', a #) -> case k a of
            IO kb -> kb s')

-- IO return
returnIO :: a -> IO a
returnIO a = IO (\s -> (# s, a #))

-- IO sequence (>>)
thenIO :: IO a -> IO b -> IO b
thenIO (IO m) k = IO (\s ->
    case m s of
        (# s', _ #) -> case k of
            IO kb -> kb s')

-- ============================================================
-- Main: Avalonia Desktop App Demo
-- ============================================================
main :: IO ()
main =
    putStrLn "Starting Avalonia app..." `thenIO`
    dotnetRunAvalonia (\app ->
        -- Create window
        dotnetNew "Avalonia.Controls.Window" `bindIO` \win ->
        dotnetSetStr win "Title" "Haskell Avalonia App" `thenIO`
        dotnetSetInt win "Width" (I# 500#) `thenIO`
        dotnetSetInt win "Height" (I# 350#) `thenIO`

        -- Create a stack panel for layout
        dotnetNew "Avalonia.Controls.StackPanel" `bindIO` \panel ->

        -- Create label
        dotnetNew "Avalonia.Controls.TextBlock" `bindIO` \label ->
        dotnetSetStr label "Text" "Hello from Haskell!" `thenIO`

        -- Create button
        dotnetNew "Avalonia.Controls.Button" `bindIO` \btn ->
        dotnetSetStr btn "Content" "Click Me!" `thenIO`

        -- Event handler: clicking changes button text
        dotnetOn btn "Click" (\_ ->
            dotnetSetStr btn "Content" "Clicked from Haskell!"
        ) `thenIO`

        -- Layout: add controls to panel, panel to window
        dotnetAddChild panel label `thenIO`
        dotnetAddChild panel btn `thenIO`
        dotnetSet win "Content" panel `thenIO`

        -- Run the app
        dotnetRunApp app win
    )
