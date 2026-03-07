{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ExplicitNamespaces #-}

-- | Type.Reflection re-exports key typeable/type-rep infrastructure.
module Type.Reflection (
    -- * Typeable
    Typeable,
    typeRep,
    typeOf,
    typeRepTyCon,
    typeRepFingerprint,
    -- * TypeRep
    TypeRep,
    SomeTypeRep(..),
    someTypeRep,
    eqTypeRep,
    typeRepKind,
    -- * TyCon
    TyCon,
    tyConName,
    tyConPackage,
    tyConModule,
    tyConFingerprint,
    -- * Pattern synonyms
    pattern App,
    pattern Con,
    pattern Con',
    pattern Fun,
    -- * Module
    Module,
    moduleName,
    modulePackage,
    -- * Fingerprint
    Fingerprint(..),
    -- * Construction
    withTypeable,
  ) where

import Data.Typeable.Internal
