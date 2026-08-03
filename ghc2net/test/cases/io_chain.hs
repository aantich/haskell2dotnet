{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))

{-# NOINLINE putStrLn #-}
putStrLn :: [Char] -> IO ()
putStrLn s = IO (\st -> (# st, () #))

thenIO :: IO a -> IO b -> IO b
thenIO (IO m) k = IO (\s ->
    case m s of
        (# s', _ #) -> case k of
            IO kb -> kb s')

main :: IO ()
main =
    putStrLn "one" `thenIO`
    putStrLn "two" `thenIO`
    putStrLn "three" `thenIO`
    putStrLn "four"
