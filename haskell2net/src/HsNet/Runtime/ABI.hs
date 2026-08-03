module HsNet.Runtime.ABI
  ( runtimeAssembly
  , closureTypeRef
  , closureArrayType
  , entryCodeTypeRef
  , entryCodeConstructor
  , runtimeMethod
  , runtimeFactoryMethod
  , runtimeIoMethod
  , runtimeOpsMethod
  , runtimePrimMethod
  , runtimeValuesMethod
  ) where

import Data.Text (Text)
import HsNet.CIL

runtimeAssembly :: AssemblyRef
runtimeAssembly = AssemblyRef "HsNet.Runtime" (1, 0, 0, 0) Nothing

closureTypeRef :: TypeRef
closureTypeRef = runtimeType "Closure"

closureArrayType :: CliType
closureArrayType = CliArray (CliNamed closureTypeRef)

entryCodeTypeRef :: TypeRef
entryCodeTypeRef = runtimeType "EntryCode"

entryCodeConstructor :: MethodRef
entryCodeConstructor =
  MethodRef
    entryCodeTypeRef
    ".ctor"
    (MethodSignature True 0 [CliObject, CliNativeInt] CliVoid)

runtimeFactoryMethod :: Text -> [CliType] -> CliType -> MethodRef
runtimeFactoryMethod = runtimeMethod "RuntimeFactory"

runtimeValuesMethod :: Text -> [CliType] -> CliType -> MethodRef
runtimeValuesMethod = runtimeMethod "RuntimeValues"

runtimeOpsMethod :: Text -> [CliType] -> CliType -> MethodRef
runtimeOpsMethod = runtimeMethod "RuntimeOps"

runtimePrimMethod :: Text -> [CliType] -> CliType -> MethodRef
runtimePrimMethod = runtimeMethod "RuntimePrimOps"

runtimeIoMethod :: Text -> [CliType] -> CliType -> MethodRef
runtimeIoMethod = runtimeMethod "RuntimeIo"

runtimeMethod :: Text -> Text -> [CliType] -> CliType -> MethodRef
runtimeMethod owner name parameters returnType =
  MethodRef
    (runtimeType owner)
    name
    (MethodSignature False 0 parameters returnType)

runtimeType :: Text -> TypeRef
runtimeType = TypeRef runtimeAssembly "HsNet.Runtime"
