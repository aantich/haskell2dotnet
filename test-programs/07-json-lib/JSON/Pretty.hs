module JSON.Pretty
  ( prettyPrint
  , compact
  , prettyPrintIO
  ) where

import JSON.Types (JSON(..))

-- | Pretty-print JSON with configurable indentation width
prettyPrint :: Int -> JSON -> String
prettyPrint indentWidth = go 0
  where
    go _ JNull        = "null"
    go _ (JBool True) = "true"
    go _ (JBool False)= "false"
    go _ (JNumber n)
      | isInteger n   = show (round n :: Integer)
      | otherwise     = show n
      where isInteger x = x == fromIntegral (round x :: Integer)
    go _ (JString s)  = "\"" ++ escapeString s ++ "\""
    go level (JArray []) = "[]"
    go level (JArray xs) =
      "[\n"
      ++ joinWith (",\n") (map (\x -> indent (level + 1) ++ go (level + 1) x) xs)
      ++ "\n" ++ indent level ++ "]"
    go level (JObject []) = "{}"
    go level (JObject kvs) =
      "{\n"
      ++ joinWith (",\n") (map (showPair (level + 1)) kvs)
      ++ "\n" ++ indent level ++ "}"

    showPair level (k, v) =
      indent level ++ "\"" ++ escapeString k ++ "\": " ++ go level v

    indent level = replicate (level * indentWidth) ' '

-- | Compact JSON output with no extra whitespace
compact :: JSON -> String
compact JNull         = "null"
compact (JBool True)  = "true"
compact (JBool False) = "false"
compact (JNumber n)
  | isInteger n       = show (round n :: Integer)
  | otherwise         = show n
  where isInteger x = x == fromIntegral (round x :: Integer)
compact (JString s)   = "\"" ++ escapeString s ++ "\""
compact (JArray xs)   = "[" ++ joinWith "," (map compact xs) ++ "]"
compact (JObject kvs) = "{" ++ joinWith "," (map compactPair kvs) ++ "}"
  where compactPair (k, v) = "\"" ++ escapeString k ++ "\":" ++ compact v

-- | Pretty-print JSON to stdout with 2-space indentation
prettyPrintIO :: JSON -> IO ()
prettyPrintIO json = putStrLn (prettyPrint 2 json)

-- | Escape special characters in a string
escapeString :: String -> String
escapeString [] = []
escapeString (c:cs) = case c of
  '"'  -> '\\' : '"'  : escapeString cs
  '\\' -> '\\' : '\\' : escapeString cs
  '\n' -> '\\' : 'n'  : escapeString cs
  '\t' -> '\\' : 't'  : escapeString cs
  '/'  -> '\\' : '/'  : escapeString cs
  _    -> c : escapeString cs

-- | Join strings with a separator
joinWith :: String -> [String] -> String
joinWith _ []     = ""
joinWith _ [x]    = x
joinWith sep (x:xs) = x ++ sep ++ joinWith sep xs
