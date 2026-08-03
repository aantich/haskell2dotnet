{-# LANGUAGE MagicHash #-}

module Single (Box (..), addIntHash) where

import GHC.Exts (Int#, (+#))

data Box a = Box a

addIntHash :: Int# -> Int# -> Int#
addIntHash left right = left +# right
