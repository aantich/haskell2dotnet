module JSON.Types
  ( JSON(..)
  , isNull
  , isBool
  , isNumber
  , isString
  , isArray
  , isObject
  , toBool
  , toNumber
  , toString
  , toArray
  , toObject
  , at
  , atIndex
  ) where

-- | Core JSON AST
data JSON
  = JNull
  | JBool Bool
  | JNumber Double
  | JString String
  | JArray [JSON]
  | JObject [(String, JSON)]
  deriving (Eq)

instance Show JSON where
  show JNull        = "null"
  show (JBool True) = "true"
  show (JBool False)= "false"
  show (JNumber n)
    | isInteger n   = show (round n :: Integer)
    | otherwise     = show n
    where
      isInteger x = x == fromIntegral (round x :: Integer)
  show (JString s)  = "\"" ++ escapeString s ++ "\""
  show (JArray xs)  = "[" ++ intercalate "," (map show xs) ++ "]"
  show (JObject kvs)= "{" ++ intercalate "," (map showPair kvs) ++ "}"
    where showPair (k, v) = "\"" ++ escapeString k ++ "\":" ++ show v

escapeString :: String -> String
escapeString [] = []
escapeString (c:cs) = case c of
  '"'  -> '\\' : '"'  : escapeString cs
  '\\' -> '\\' : '\\' : escapeString cs
  '\n' -> '\\' : 'n'  : escapeString cs
  '\t' -> '\\' : 't'  : escapeString cs
  '/'  -> '\\' : '/'  : escapeString cs
  _    -> c : escapeString cs

intercalate :: String -> [String] -> String
intercalate _ []     = ""
intercalate _ [x]    = x
intercalate sep (x:xs) = x ++ sep ++ intercalate sep xs

-- | Type predicates
isNull :: JSON -> Bool
isNull JNull = True
isNull _     = False

isBool :: JSON -> Bool
isBool (JBool _) = True
isBool _         = False

isNumber :: JSON -> Bool
isNumber (JNumber _) = True
isNumber _           = False

isString :: JSON -> Bool
isString (JString _) = True
isString _           = False

isArray :: JSON -> Bool
isArray (JArray _) = True
isArray _          = False

isObject :: JSON -> Bool
isObject (JObject _) = True
isObject _           = False

-- | Extraction functions
toBool :: JSON -> Maybe Bool
toBool (JBool b) = Just b
toBool _         = Nothing

toNumber :: JSON -> Maybe Double
toNumber (JNumber n) = Just n
toNumber _           = Nothing

toString :: JSON -> Maybe String
toString (JString s) = Just s
toString _           = Nothing

toArray :: JSON -> Maybe [JSON]
toArray (JArray xs) = Just xs
toArray _           = Nothing

toObject :: JSON -> Maybe [(String, JSON)]
toObject (JObject kvs) = Just kvs
toObject _             = Nothing

-- | Look up a key in a JSON object
at :: JSON -> String -> Maybe JSON
at (JObject kvs) key = lookupKey key kvs
at _ _               = Nothing

lookupKey :: String -> [(String, JSON)] -> Maybe JSON
lookupKey _ [] = Nothing
lookupKey k ((k', v):rest)
  | k == k'   = Just v
  | otherwise  = lookupKey k rest

-- | Index into a JSON array
atIndex :: JSON -> Int -> Maybe JSON
atIndex (JArray xs) i
  | i >= 0 && i < length xs = Just (xs !! i)
  | otherwise                = Nothing
atIndex _ _                  = Nothing
