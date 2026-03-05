{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module Example where

import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))

add :: Int -> Int -> Int
add (I# x) (I# y) = I# (x +# y)

double :: Int -> Int
double (I# x) = I# (x +# x)

-- Show Int as string (manual, since we don't have Prelude.show)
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

bindIO :: IO a -> (a -> IO b) -> IO b
bindIO (IO m) k = IO (\s ->
    case m s of
        (# s', a #) -> case k a of
            IO kb -> kb s')

thenIO :: IO a -> IO b -> IO b
thenIO (IO m) k = IO (\s ->
    case m s of
        (# s', _ #) -> case k of
            IO kb -> kb s')

main :: IO ()
main =
    putStrLn (appendString "add 3 4 = " (showInt (add (I# 3#) (I# 4#)))) `thenIO`
    putStrLn (appendString "double 5 = " (showInt (double (I# 5#))))
