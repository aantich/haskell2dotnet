module Cycle.B (B (..)) where

import Cycle.A (A)

data B = B (Maybe A)
