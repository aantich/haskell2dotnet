module Collections.Internal.BST
    ( BST(..)
    , bstInsert
    , bstMember
    , bstToList
    , bstFromList
    , bstDepth
    , bstSize
    , bstMin
    , bstMax
    , bstDelete
    ) where

data BST a = BSTLeaf | BSTNode (BST a) a (BST a)
    deriving (Eq)

instance Show a => Show (BST a) where
    show BSTLeaf = "."
    show (BSTNode l v r) = "(" ++ show l ++ " " ++ show v ++ " " ++ show r ++ ")"

bstInsert :: Ord a => a -> BST a -> BST a
bstInsert x BSTLeaf = BSTNode BSTLeaf x BSTLeaf
bstInsert x (BSTNode l v r)
    | x < v    = BSTNode (bstInsert x l) v r
    | x > v    = BSTNode l v (bstInsert x r)
    | otherwise = BSTNode l v r

bstMember :: Ord a => a -> BST a -> Bool
bstMember _ BSTLeaf = False
bstMember x (BSTNode l v r)
    | x < v    = bstMember x l
    | x > v    = bstMember x r
    | otherwise = True

bstToList :: BST a -> [a]
bstToList BSTLeaf = []
bstToList (BSTNode l v r) = bstToList l ++ [v] ++ bstToList r

bstFromList :: Ord a => [a] -> BST a
bstFromList = foldl (flip bstInsert) BSTLeaf

bstDepth :: BST a -> Int
bstDepth BSTLeaf = 0
bstDepth (BSTNode l _ r) = 1 + max (bstDepth l) (bstDepth r)

bstSize :: BST a -> Int
bstSize BSTLeaf = 0
bstSize (BSTNode l _ r) = 1 + bstSize l + bstSize r

bstMin :: BST a -> Maybe a
bstMin BSTLeaf = Nothing
bstMin (BSTNode BSTLeaf v _) = Just v
bstMin (BSTNode l _ _) = bstMin l

bstMax :: BST a -> Maybe a
bstMax BSTLeaf = Nothing
bstMax (BSTNode _ v BSTLeaf) = Just v
bstMax (BSTNode _ _ r) = bstMax r

bstDelete :: Ord a => a -> BST a -> BST a
bstDelete _ BSTLeaf = BSTLeaf
bstDelete x (BSTNode l v r)
    | x < v    = BSTNode (bstDelete x l) v r
    | x > v    = BSTNode l v (bstDelete x r)
    | otherwise = case (l, r) of
        (BSTLeaf, _) -> r
        (_, BSTLeaf) -> l
        _ -> case bstMin r of
            Just successor -> BSTNode l successor (bstDelete successor r)
            Nothing -> l
