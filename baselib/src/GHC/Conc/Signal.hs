{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE Trustworthy #-}

-- | Stub GHC.Conc.Signal for hsdotnet base library.
-- Real implementation handles POSIX signal dispatch.
module GHC.Conc.Signal (
    Signal,
    HandlerFun,
    setHandler,
    runHandlers
  ) where

import GHC.Base
import GHC.Num (fromInteger)
import Foreign.C.Types (CInt)
import Foreign.Ptr (Ptr, FunPtr)
import Data.Dynamic (Dynamic)

-- | Signal type (CInt)
type Signal = CInt

-- | Handler function type
type HandlerFun = FunPtr (Int -> IO ())

{-# NOINLINE setHandler #-}
setHandler :: Signal -> Maybe (Ptr () -> IO (), Dynamic) -> IO (Maybe (Ptr () -> IO (), Dynamic))
setHandler = setHandler

{-# NOINLINE runHandlers #-}
runHandlers :: FunPtr (Int -> IO ()) -> Signal -> IO ()
runHandlers = runHandlers
