module JSON.Transform
  ( merge
  , mapValues
  , filterKeys
  , flatten
  , query
  ) where

import JSON.Types (JSON(..))

-- | Merge two JSON objects. Right-hand side wins on key conflicts.
-- If either value is not an object, the second value is returned.
merge :: JSON -> JSON -> JSON
merge (JObject kvs1) (JObject kvs2) = JObject (mergeKVs kvs1 kvs2)
merge _ b = b

mergeKVs :: [(String, JSON)] -> [(String, JSON)] -> [(String, JSON)]
mergeKVs [] ys = ys
mergeKVs ((k, v):xs) ys =
  case removeKey k ys of
    (Nothing, ys')  -> (k, v) : mergeKVs xs ys'
    (Just v', ys')  -> (k, merge v v') : mergeKVs xs ys'

removeKey :: String -> [(String, JSON)] -> (Maybe JSON, [(String, JSON)])
removeKey _ [] = (Nothing, [])
removeKey key ((k, v):rest)
  | key == k  = (Just v, rest)
  | otherwise =
    let (found, rest') = removeKey key rest
    in  (found, (k, v) : rest')

-- | Apply a function to all values in a JSON object.
-- For arrays, maps over elements. For other types, applies directly.
mapValues :: (JSON -> JSON) -> JSON -> JSON
mapValues f (JObject kvs) = JObject (map (\(k, v) -> (k, f v)) kvs)
mapValues f (JArray xs)   = JArray (map f xs)
mapValues f json          = f json

-- | Filter keys in a JSON object, keeping only those satisfying the predicate.
-- Recurses into nested objects.
filterKeys :: (String -> Bool) -> JSON -> JSON
filterKeys p (JObject kvs) = JObject
  [ (k, filterKeys p v) | (k, v) <- kvs, p k ]
filterKeys p (JArray xs)   = JArray (map (filterKeys p) xs)
filterKeys _ json          = json

-- | Flatten a JSON value into dot-path key-value pairs.
-- Objects are recursed with dot-separated paths.
-- Arrays are recursed with bracket notation.
flatten :: JSON -> [(String, JSON)]
flatten = flattenWith ""

flattenWith :: String -> JSON -> [(String, JSON)]
flattenWith prefix (JObject [])  = [(prefix, JObject [])]
flattenWith prefix (JObject kvs) = concatMap flattenPair kvs
  where
    flattenPair (k, v) =
      let newPrefix = if null prefix then k else prefix ++ "." ++ k
      in  flattenWith newPrefix v
flattenWith prefix (JArray xs) = concatMapIndexed flattenElem xs
  where
    flattenElem i v =
      let newPrefix = prefix ++ "[" ++ show i ++ "]"
      in  flattenWith newPrefix v
flattenWith prefix json = [(prefix, json)]

concatMapIndexed :: (Int -> a -> [b]) -> [a] -> [b]
concatMapIndexed f = go 0
  where
    go _ []     = []
    go i (x:xs) = f i x ++ go (i + 1) xs

-- | Query a JSON value using a dot-separated path.
-- Example: query "foo.bar.baz" obj
query :: String -> JSON -> Maybe JSON
query path json = go (splitPath path) json
  where
    go [] v           = Just v
    go (k:ks) (JObject kvs) =
      case lookupKey k kvs of
        Just v  -> go ks v
        Nothing -> Nothing
    go _ _ = Nothing

splitPath :: String -> [String]
splitPath [] = []
splitPath s  =
  let (segment, rest) = break (== '.') s
  in  segment : case rest of
        []     -> []
        (_:rs) -> splitPath rs

lookupKey :: String -> [(String, JSON)] -> Maybe JSON
lookupKey _ [] = Nothing
lookupKey k ((k', v):rest)
  | k == k'   = Just v
  | otherwise  = lookupKey k rest
