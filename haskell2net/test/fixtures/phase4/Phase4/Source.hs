{-# LANGUAGE MagicHash #-}

module Phase4.Source (answer) where

import GHC.Exts (Int#, (+#))

answer :: Int# -> Int# -> Int#
answer left right = left +# right
