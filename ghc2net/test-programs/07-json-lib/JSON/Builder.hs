module JSON.Builder
  ( object
  , array
  , string
  , number
  , bool
  , null'
  , (.=)
  ) where

import JSON.Types (JSON(..))

-- | Build a JSON object from key-value pairs
object :: [(String, JSON)] -> JSON
object = JObject

-- | Build a JSON array from a list of values
array :: [JSON] -> JSON
array = JArray

-- | Build a JSON string
string :: String -> JSON
string = JString

-- | Build a JSON number
number :: Double -> JSON
number = JNumber

-- | Build a JSON boolean
bool :: Bool -> JSON
bool = JBool

-- | JSON null value
null' :: JSON
null' = JNull

-- | Infix operator for building key-value pairs
(.=) :: String -> JSON -> (String, JSON)
key .= value = (key, value)

infixr 8 .=
