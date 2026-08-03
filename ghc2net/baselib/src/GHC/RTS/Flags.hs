{-# LANGUAGE NoImplicitPrelude #-}
module GHC.RTS.Flags where
import GHC.Base
import GHC.Show
-- Stub: RTS flags are runtime-only, not needed for code generation
data IoSubSystem = IoPOSIX | IoNative deriving (Eq, Ord, Show)
