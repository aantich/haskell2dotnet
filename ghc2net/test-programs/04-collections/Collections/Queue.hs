module Collections.Queue
    ( Queue
    , enqueue
    , dequeue
    , front
    ) where

import Collections.Class

-- Banker's queue: two lists for amortized O(1) enqueue/dequeue
data Queue a = Queue [a] [a]
    deriving (Eq)

instance Show a => Show (Queue a) where
    show q = "Queue " ++ show (toList q)

enqueue :: a -> Queue a -> Queue a
enqueue x (Queue front' back) = Queue front' (x : back)

dequeue :: Queue a -> (Maybe a, Queue a)
dequeue (Queue [] [])     = (Nothing, Queue [] [])
dequeue (Queue [] back)   = dequeue (Queue (reverse back) [])
dequeue (Queue (x:xs) back) = (Just x, Queue xs back)

front :: Queue a -> Maybe a
front (Queue [] [])   = Nothing
front (Queue [] back) = Just (last back)  -- fallback
front (Queue (x:_) _) = Just x

instance Collection Queue where
    empty = Queue [] []
    insert = enqueue
    toList (Queue f b) = f ++ reverse b
    isEmpty (Queue [] []) = True
    isEmpty _ = False

instance Indexable Queue where
    index q i = let xs = toList q
                in if i >= 0 && i < length xs then Just (xs !! i) else Nothing
    tailC (Queue [] []) = Queue [] []
    tailC q = snd (dequeue q)

instance Mappable Queue where
    cmap f (Queue front' back) = Queue (map f front') (map f back)
    cfilter p q = fromList (filter p (toList q))
    cfoldl f z q = foldl f z (toList q)
    cfoldr f z q = foldr f z (toList q)
