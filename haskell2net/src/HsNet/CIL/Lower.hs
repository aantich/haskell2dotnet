module HsNet.CIL.Lower
  ( lowerPackageMetadata
  , packageAssemblyFileName
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.CIL
import HsNet.IR
import HsNet.Package.Naming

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
    unitName = packageAssemblyName (hsPackageUnit package)

packageAssemblyFileName :: HsPackage -> FilePath
packageAssemblyFileName package = Text.unpack (packageAssemblyName (hsPackageUnit package)) <> ".dll"

lowerModule :: HsModule -> TypeDef
lowerModule hsModule =
  TypeDef
    { typeNamespace = generatedModuleNamespace
    , typeName = moduleOwnerName (hsModuleName hsModule)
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
