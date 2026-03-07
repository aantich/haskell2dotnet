{-# LANGUAGE NoImplicitPrelude #-}

-- | Stub GHC.IO.Handle.Lock.Flock for hsdotnet base library.
-- Real implementation uses flock() FFI call for BSD-style file locking.
module GHC.IO.Handle.Lock.Flock (
    lockImpl,
    unlockImpl
  ) where

import GHC.Base
import GHC.IO.Handle.Types (Handle)
import GHC.IO.Handle.Lock.Common (LockMode(..))

{-# NOINLINE lockImpl #-}
lockImpl :: Handle -> String -> LockMode -> Bool -> IO Bool
lockImpl = lockImpl

{-# NOINLINE unlockImpl #-}
unlockImpl :: Handle -> IO ()
unlockImpl = unlockImpl
