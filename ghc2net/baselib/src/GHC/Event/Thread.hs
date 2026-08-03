{-# LANGUAGE NoImplicitPrelude #-}

-- | Stub GHC.Event.Thread for hsdotnet base library.
-- Real implementation manages the I/O manager event loop.
module GHC.Event.Thread (
    ensureIOManagerIsRunning,
    ioManagerCapabilitiesChanged,
    threadWaitRead,
    threadWaitWrite,
    threadWaitReadSTM,
    threadWaitWriteSTM,
    closeFdWith,
    threadDelay,
    registerDelay
  ) where

import GHC.Base
import GHC.Conc.Sync (STM, TVar)
import System.Posix.Types (Fd)

{-# NOINLINE ensureIOManagerIsRunning #-}
ensureIOManagerIsRunning :: IO ()
ensureIOManagerIsRunning = ensureIOManagerIsRunning

{-# NOINLINE ioManagerCapabilitiesChanged #-}
ioManagerCapabilitiesChanged :: IO ()
ioManagerCapabilitiesChanged = ioManagerCapabilitiesChanged

{-# NOINLINE threadWaitRead #-}
threadWaitRead :: Fd -> IO ()
threadWaitRead = threadWaitRead

{-# NOINLINE threadWaitWrite #-}
threadWaitWrite :: Fd -> IO ()
threadWaitWrite = threadWaitWrite

{-# NOINLINE threadWaitReadSTM #-}
threadWaitReadSTM :: Fd -> IO (STM (), IO ())
threadWaitReadSTM = threadWaitReadSTM

{-# NOINLINE threadWaitWriteSTM #-}
threadWaitWriteSTM :: Fd -> IO (STM (), IO ())
threadWaitWriteSTM = threadWaitWriteSTM

{-# NOINLINE closeFdWith #-}
closeFdWith :: (Fd -> IO ()) -> Fd -> IO ()
closeFdWith = closeFdWith

{-# NOINLINE threadDelay #-}
threadDelay :: Int -> IO ()
threadDelay = threadDelay

{-# NOINLINE registerDelay #-}
registerDelay :: Int -> IO (TVar Bool)
registerDelay = registerDelay
