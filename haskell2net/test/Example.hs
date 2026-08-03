module Example (main, factorial, Tree(..)) where

import Data.List (sort, nub)
import qualified Data.Map as Map

data Tree a = Leaf | Node (Tree a) a (Tree a)
  deriving (Show, Eq)

class Container f where
  empty :: f a
  insert :: a -> f a -> f a

instance Container Tree where
  empty = Leaf
  insert x Leaf = Node Leaf x Leaf
  insert x (Node l v r) = Node (insert x l) v r

type Name = String

factorial :: Integer -> Integer
factorial 0 = 1
factorial n = n * factorial (n - 1)

main :: IO ()
main = do
  let x = factorial 5
  putStrLn ("Result: " ++ show x)
