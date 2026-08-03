module Collections.SortedSet
    ( SortedSet
    , ssEmpty
    , ssInsert
    , ssToList
    , ssFromList
    , ssSize
    , ssIsEmpty
    , member
    , delete
    , union
    , intersection
    , difference
    , ssMinimum
    , ssMaximum
    ) where

import Collections.Internal.BST

newtype SortedSet a = SortedSet (BST a)
    deriving (Eq)

instance Show a => Show (SortedSet a) where
    show (SortedSet t) = "SortedSet " ++ show (bstToList t)

ssEmpty :: SortedSet a
ssEmpty = SortedSet BSTLeaf

ssInsert :: Ord a => a -> SortedSet a -> SortedSet a
ssInsert x (SortedSet t) = SortedSet (bstInsert x t)

ssToList :: SortedSet a -> [a]
ssToList (SortedSet t) = bstToList t

ssFromList :: Ord a => [a] -> SortedSet a
ssFromList = foldr ssInsert ssEmpty

ssSize :: SortedSet a -> Int
ssSize (SortedSet t) = bstSize t

ssIsEmpty :: SortedSet a -> Bool
ssIsEmpty (SortedSet BSTLeaf) = True
ssIsEmpty _ = False

member :: Ord a => a -> SortedSet a -> Bool
member x (SortedSet t) = bstMember x t

delete :: Ord a => a -> SortedSet a -> SortedSet a
delete x (SortedSet t) = SortedSet (bstDelete x t)

union :: Ord a => SortedSet a -> SortedSet a -> SortedSet a
union a b = ssFromList (ssToList a ++ ssToList b)

intersection :: Ord a => SortedSet a -> SortedSet a -> SortedSet a
intersection a b = SortedSet (bstFromList [x | x <- ssToList a, member x b])

difference :: Ord a => SortedSet a -> SortedSet a -> SortedSet a
difference a b = SortedSet (bstFromList [x | x <- ssToList a, not (member x b)])

ssMinimum :: SortedSet a -> Maybe a
ssMinimum (SortedSet t) = bstMin t

ssMaximum :: SortedSet a -> Maybe a
ssMaximum (SortedSet t) = bstMax t
