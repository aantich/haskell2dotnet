{-# LANGUAGE NoImplicitPrelude #-}
module GHC.Stack.CCS where
import GHC.Base
import GHC.Stack.Types
-- Stub: cost-centre stacks are runtime-only
currentCallStack :: IO [String]
currentCallStack = pure []
type CostCentreStack = ()
type CostCentre = ()
{-# NOINLINE getCCSOf #-}
getCCSOf :: a -> IO CostCentreStack
getCCSOf = getCCSOf
{-# NOINLINE getCurrentCCS #-}
getCurrentCCS :: dummy -> IO CostCentreStack
getCurrentCCS = getCurrentCCS
{-# NOINLINE ccsCC #-}
ccsCC :: CostCentreStack -> CostCentre
ccsCC = ccsCC
{-# NOINLINE ccsParent #-}
ccsParent :: CostCentreStack -> CostCentreStack
ccsParent = ccsParent
{-# NOINLINE ccLabel #-}
ccLabel :: CostCentre -> String
ccLabel = ccLabel
{-# NOINLINE ccModule #-}
ccModule :: CostCentre -> String
ccModule = ccModule
{-# NOINLINE ccSrcSpan #-}
ccSrcSpan :: CostCentre -> String
ccSrcSpan = ccSrcSpan
{-# NOINLINE ccsToStrings #-}
ccsToStrings :: CostCentreStack -> IO [String]
ccsToStrings = ccsToStrings
{-# NOINLINE clearCCS #-}
clearCCS :: IO a -> IO a
clearCCS x = x
