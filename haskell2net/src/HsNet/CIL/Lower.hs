module HsNet.CIL.Lower
  ( lowerPackageMetadata
  , packageAssemblyFileName
  ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.CIL
import HsNet.IR

lowerPackageMetadata :: HsPackage -> AssemblyDef
lowerPackageMetadata package =
  AssemblyDef
    { assemblyName = unitName
    , assemblyVersion = (0, 1, 0, 0)
    , assemblyModuleName = unitName <> ".dll"
    , assemblyKind = Library
    , assemblyReferences = [systemRuntime]
    , assemblyTypes = map lowerModule (hsPackageModules package)
    }
  where
    unitName = sanitize (unHsUnitId (hsPackageUnit package))

packageAssemblyFileName :: HsPackage -> FilePath
packageAssemblyFileName package = Text.unpack (sanitize (unHsUnitId (hsPackageUnit package))) <> ".dll"

lowerModule :: HsModule -> TypeDef
lowerModule hsModule =
  TypeDef
    { typeNamespace = "HsNet.Modules"
    , typeName = sanitize (unHsModuleName (hsModuleName hsModule))
    , typeVisibility = PublicType
    , typeIsAbstract = True
    , typeIsSealed = True
    , typeBaseType = Just objectTypeRef
    , typeGenericParameters = []
    , typeInterfaces = []
    , typeFields = []
    , typeMethods = []
    , typeProperties = []
    , typeEvents = []
    }

sanitize :: Text -> Text
sanitize value =
  let cleaned = Text.map (\character -> if isAlphaNum character || character == '_' then character else '_') value
   in if Text.null cleaned then "HsNetAssembly" else cleaned
