module Main where

main :: IO ()
main = do
    putStrLn "Hello, World!"
    putStrLn ("The answer is: " ++ show (3 + 4 :: Int))
