module Two.Main (unwrap) where

import Two.Value (Value (..))

unwrap :: Value -> Int
unwrap (Value value) = value
