module Cycle.Main (makeCycle) where

import Cycle.A (A (..))
import Cycle.B (B (..))

makeCycle :: A
makeCycle = value
  where
    value = A (B (Just value))
