{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))

{-# NOINLINE putStrLn #-}
putStrLn :: [Char] -> IO ()
putStrLn s = IO (\st -> (# st, () #))

main :: IO ()
main = putStrLn "Hello World!"
