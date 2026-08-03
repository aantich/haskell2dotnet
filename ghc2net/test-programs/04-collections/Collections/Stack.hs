module Collections.Stack
    ( Stack
    , push
    , pop
    , peek
    ) where

import Collections.Class

newtype Stack a = Stack [a]
    deriving (Show, Eq)

push :: a -> Stack a -> Stack a
push x (Stack xs) = Stack (x : xs)

pop :: Stack a -> (Maybe a, Stack a)
pop (Stack [])     = (Nothing, Stack [])
pop (Stack (x:xs)) = (Just x, Stack xs)

peek :: Stack a -> Maybe a
peek (Stack [])    = Nothing
peek (Stack (x:_)) = Just x

instance Collection Stack where
    empty = Stack []
    insert = push
    toList (Stack xs) = xs
    size (Stack xs) = length xs
    isEmpty (Stack xs) = null xs

instance Indexable Stack where
    index (Stack xs) i
        | i >= 0 && i < length xs = Just (xs !! i)
        | otherwise = Nothing
    tailC (Stack []) = Stack []
    tailC (Stack (_:xs)) = Stack xs

instance Mappable Stack where
    cmap f (Stack xs) = Stack (map f xs)
    cfilter p (Stack xs) = Stack (filter p xs)
    cfoldl f z (Stack xs) = foldl f z xs
    cfoldr f z (Stack xs) = foldr f z xs
