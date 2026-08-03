module Collections.Class
    ( Collection(..)
    , Indexable(..)
    , Sortable(..)
    , Mappable(..)
    ) where

-- Core collection typeclass hierarchy
class Collection f where
    empty   :: f a
    insert  :: a -> f a -> f a
    toList  :: f a -> [a]
    size    :: f a -> Int
    size = length . toList
    isEmpty :: f a -> Bool
    isEmpty = null . toList
    fromList :: [a] -> f a
    fromList = foldr insert empty

class Collection f => Indexable f where
    index :: f a -> Int -> Maybe a
    headC :: f a -> Maybe a
    headC c = index c 0
    tailC :: f a -> f a

class Ord a => Sortable f a where
    sort :: f a -> f a
    minimum' :: f a -> Maybe a
    maximum' :: f a -> Maybe a

class Mappable f where
    cmap    :: (a -> b) -> f a -> f b
    cfilter :: (a -> Bool) -> f a -> f a
    cfoldl  :: (b -> a -> b) -> b -> f a -> b
    cfoldr  :: (a -> b -> b) -> b -> f a -> b
