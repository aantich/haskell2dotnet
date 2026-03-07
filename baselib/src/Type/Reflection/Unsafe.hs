{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE Unsafe #-}

-- | Unsafe type reflection operations.
module Type.Reflection.Unsafe (
    typeRepFingerprint,
    mkTrType, mkTrCon, mkTrApp, mkTrFun,
    mkTyCon, mkTyCon#,
  ) where

import Data.Typeable.Internal
