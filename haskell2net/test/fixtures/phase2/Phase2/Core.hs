{-# LANGUAGE MagicHash #-}

module Phase2.Core
  ( Choice (..)
  , Described (..)
  , applyOne
  , captured
  , charCode
  , choose
  , dictionaryUse
  , literal
  , partial
  , primitiveAdd
  , recursive
  ) where

import GHC.Exts (Char#, Int#, ord#, (+#))

data Choice = First Int | Second Int

literal :: Int
literal = 41

primitiveAdd :: Int# -> Int# -> Int#
primitiveAdd left right = left +# right

charCode :: Char# -> Int#
charCode value = ord# value

captured :: Int -> Int -> Int
captured left = add
  where
    add right = left + right

applyOne :: (Int -> Int) -> Int
applyOne function = function 1

partial :: Int -> Int
partial = captured 1

choose :: Choice -> Int
choose value = case value of
  First number -> number
  Second number -> number + literal

recursive :: Int -> Int
recursive 0 = 0
recursive number = recursive (number - 1)

class Described value where
  describe :: value -> Int

instance Described Choice where
  describe = choose

dictionaryUse :: Described value => value -> Int
dictionaryUse = describe
