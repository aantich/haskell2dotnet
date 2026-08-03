module CSV.Query.Operations
    ( select
    , filterRows
    , sortBy'
    , groupBy'
    , aggregate
    , join
    , distinct
    , limit
    , columnIndex
    , getColumn
    , Predicate(..)
    , evalPredicate
    , AggFunc(..)
    ) where

import CSV.Types
import Data.List (sortBy, groupBy, nubBy, intercalate)
import Data.Ord (comparing)

-- Column index lookup
columnIndex :: Header -> Column -> Either CsvError Int
columnIndex hdr col = case lookup col (zip hdr [0..]) of
    Just i  -> Right i
    Nothing -> Left (ColumnNotFound col)

getColumn :: Header -> Row -> Column -> Either CsvError String
getColumn hdr row col = do
    i <- columnIndex hdr col
    if i < length row then Right (row !! i) else Left (ColumnNotFound col)

-- SELECT: pick columns
select :: [Column] -> Table -> Either CsvError Table
select cols (Table hdr rows) = do
    indices <- mapM (columnIndex hdr) cols
    let newRows = map (\r -> [r !! i | i <- indices, i < length r]) rows
    Right (Table cols newRows)

-- Predicates for WHERE
data Predicate
    = Equals Column String
    | NotEquals Column String
    | GreaterThan Column String
    | LessThan Column String
    | Contains Column String
    deriving (Show)

evalPredicate :: Header -> Predicate -> Row -> Either CsvError Bool
evalPredicate hdr (Equals col val) row = do
    v <- getColumn hdr row col
    Right (v == val)
evalPredicate hdr (NotEquals col val) row = do
    v <- getColumn hdr row col
    Right (v /= val)
evalPredicate hdr (GreaterThan col val) row = do
    v <- getColumn hdr row col
    Right (v > val)
evalPredicate hdr (LessThan col val) row = do
    v <- getColumn hdr row col
    Right (v < val)
evalPredicate hdr (Contains col val) row = do
    v <- getColumn hdr row col
    Right (val `isInfixOf'` v)
  where isInfixOf' needle haystack = any (isPrefixOf' needle) (tails' haystack)
        isPrefixOf' [] _ = True
        isPrefixOf' _ [] = False
        isPrefixOf' (a:as) (b:bs) = a == b && isPrefixOf' as bs
        tails' [] = [[]]
        tails' xs@(_:xs') = xs : tails' xs'

-- WHERE: filter rows
filterRows :: Predicate -> Table -> Either CsvError Table
filterRows pred (Table hdr rows) = do
    filtered <- filterM' (evalPredicate hdr pred) rows
    Right (Table hdr filtered)
  where
    filterM' _ [] = Right []
    filterM' f (x:xs) = do
        b <- f x
        rest <- filterM' f xs
        Right (if b then x : rest else rest)

-- ORDER BY
sortBy' :: Column -> Bool -> Table -> Either CsvError Table
sortBy' col ascending (Table hdr rows) = do
    i <- columnIndex hdr col
    let sorted = sortBy (comparing (\r -> if i < length r then r !! i else "")) rows
    Right (Table hdr (if ascending then sorted else reverse sorted))

-- GROUP BY + aggregation
data AggFunc = Count | Sum | Avg | Min' | Max' | Concat
    deriving (Show)

groupBy' :: Column -> Table -> Either CsvError [(String, [Row])]
groupBy' col (Table hdr rows) = do
    i <- columnIndex hdr col
    let keyed = [(if i < length r then r !! i else "", r) | r <- rows]
    let sorted = sortBy (comparing fst) keyed
    let groups = groupBy (\a b -> fst a == fst b) sorted
    Right [(fst (head g), map snd g) | g <- groups]

aggregate :: AggFunc -> Column -> Header -> [Row] -> Either CsvError String
aggregate Count _ _ rows = Right (show (length rows))
aggregate Sum col hdr rows = do
    i <- columnIndex hdr col
    let vals = [read' (r !! i) | r <- rows, i < length r]
    Right (show (sum vals))
aggregate Avg col hdr rows = do
    i <- columnIndex hdr col
    let vals = [read' (r !! i) | r <- rows, i < length r]
    Right (show (sum vals / fromIntegral (length vals)))
aggregate Min' col hdr rows = do
    i <- columnIndex hdr col
    let vals = [r !! i | r <- rows, i < length r]
    Right (if null vals then "" else minimum vals)
aggregate Max' col hdr rows = do
    i <- columnIndex hdr col
    let vals = [r !! i | r <- rows, i < length r]
    Right (if null vals then "" else maximum vals)
aggregate Concat col hdr rows = do
    i <- columnIndex hdr col
    let vals = [r !! i | r <- rows, i < length r]
    Right (intercalate ", " vals)

read' :: String -> Double
read' s = case reads s of
    [(n, "")] -> n
    _         -> 0

-- JOIN (inner, on column equality)
join :: Column -> Column -> Table -> Table -> Either CsvError Table
join col1 col2 (Table hdr1 rows1) (Table hdr2 rows2) = do
    i1 <- columnIndex hdr1 col1
    i2 <- columnIndex hdr2 col2
    let newHdr = hdr1 ++ [h ++ "_r" | h <- hdr2]  -- suffix right table
    let matched = [ r1 ++ r2
                  | r1 <- rows1, r2 <- rows2
                  , i1 < length r1, i2 < length r2
                  , r1 !! i1 == r2 !! i2 ]
    Right (Table newHdr matched)

-- DISTINCT
distinct :: Table -> Table
distinct (Table hdr rows) = Table hdr (nubBy (==) rows)

-- LIMIT
limit :: Int -> Table -> Table
limit n (Table hdr rows) = Table hdr (take n rows)
