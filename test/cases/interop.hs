{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
import DotNet

main :: IO ()
main =
    dotnetNew "System.Text.StringBuilder" `bindIO` \sb ->
    dotnetCallStr sb "Append" "Hello from .NET!" `bindIO` \_ ->
    dotnetToString sb `bindIO` \result ->
    putStrLn result
