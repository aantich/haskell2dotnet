module Web.Json
  ( JValue(..)
  , encode
  , (.=)
  , object
  ) where

data JValue
  = JStr String
  | JNum Double
  | JBool Bool
  | JNull
  | JArr [JValue]
  | JObj [(String, JValue)]
  deriving (Show, Eq)

encode :: JValue -> String
encode JNull       = "null"
encode (JBool True)  = "true"
encode (JBool False) = "false"
encode (JNum n)
  | isInteger n = show (round n :: Integer)
  | otherwise   = show n
  where
    isInteger x = x == fromIntegral (round x :: Integer)
encode (JStr s)    = "\"" ++ escapeString s ++ "\""
encode (JArr xs)   = "[" ++ commaSep (map encode xs) ++ "]"
encode (JObj kvs)  = "{" ++ commaSep (map encodeKV kvs) ++ "}"

encodeKV :: (String, JValue) -> String
encodeKV (k, v) = "\"" ++ escapeString k ++ "\":" ++ encode v

escapeString :: String -> String
escapeString [] = []
escapeString (c:cs) = case c of
  '"'  -> '\\' : '"'  : escapeString cs
  '\\' -> '\\' : '\\' : escapeString cs
  '\n' -> '\\' : 'n'  : escapeString cs
  '\t' -> '\\' : 't'  : escapeString cs
  '\r' -> '\\' : 'r'  : escapeString cs
  _    -> c : escapeString cs

commaSep :: [String] -> String
commaSep []     = ""
commaSep [x]    = x
commaSep (x:xs) = x ++ "," ++ commaSep xs

(.=) :: String -> JValue -> (String, JValue)
key .= val = (key, val)

infixr 8 .=

object :: [(String, JValue)] -> JValue
object = JObj
