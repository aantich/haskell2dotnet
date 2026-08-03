module Cycle.A (A (..)) where

import {-# SOURCE #-} Cycle.B (B)

data A = A B
