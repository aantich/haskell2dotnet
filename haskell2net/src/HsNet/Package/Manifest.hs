{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}

module HsNet.Package.Manifest
  ( ManifestError (..)
  , ManifestClrMapping (..)
  , ManifestConstructor (..)
  , ManifestFingerprint (..)
  , ManifestModule (..)
  , ManifestSymbol (..)
  , PackageManifest (..)
  , currentManifestSchema
  , decodeManifest
  , encodeManifest
  , manifestFromPackage
  ) where

import Data.Aeson
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import HsNet.IR
import HsNet.Target (AbiVersion (..), TargetDescription (targetName), hsNetAbiVersion)

data ManifestSymbol = ManifestSymbol
  { manifestSymbolUnit :: Text
  , manifestSymbolModule :: Text
  , manifestSymbolOccurrence :: Text
  , manifestSymbolNamespace :: Text
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data ManifestModule = ManifestModule
  { manifestModuleName :: Text
  , manifestModuleSourceFingerprint :: Text
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data ManifestFingerprint = ManifestFingerprint
  { manifestFingerprintUnit :: Text
  , manifestFingerprintValue :: Text
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data ManifestConstructor = ManifestConstructor
  { manifestConstructorSymbol :: ManifestSymbol
  , manifestConstructorTag :: Int
  , manifestConstructorFieldRepresentations :: [[Text]]
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data ManifestClrMapping = ManifestClrMapping
  { manifestClrHaskellSymbol :: ManifestSymbol
  , manifestClrAssembly :: Text
  , manifestClrType :: Text
  , manifestClrMember :: Maybe Text
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data PackageManifest = PackageManifest
  { manifestSchemaVersion :: Int
  , manifestAbiMajor :: Int
  , manifestAbiMinor :: Int
  , manifestCompilerVersion :: Text
  , manifestTarget :: Text
  , manifestUnit :: Text
  , manifestModules :: [ManifestModule]
  , manifestExportedSymbols :: [ManifestSymbol]
  , manifestDependencyUnits :: [Text]
  , manifestDependencyFingerprints :: [ManifestFingerprint]
  , manifestConstructors :: [ManifestConstructor]
  , manifestRequiredPrimOps :: [Int]
  , manifestRequiredRuntimeCapabilities :: [Text]
  , manifestAssemblyReferences :: [Text]
  , manifestClrMappings :: [ManifestClrMapping]
  , manifestInitializers :: [ManifestSymbol]
  , manifestUnsupportedFeatures :: [Text]
  , manifestDynamicFeatures :: [Text]
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data ManifestError
  = ManifestDecodeError String
  | UnsupportedManifestSchema Int
  | IncompatibleAbiVersion AbiVersion AbiVersion
  deriving (Eq, Ord, Read, Show)

currentManifestSchema :: Int
currentManifestSchema = 1

encodeManifest :: PackageManifest -> LazyByteString.ByteString
encodeManifest = encode

decodeManifest :: LazyByteString.ByteString -> Either ManifestError PackageManifest
decodeManifest bytes = do
  manifest <- either (Left . ManifestDecodeError) Right (eitherDecode bytes)
  if manifestSchemaVersion manifest /= currentManifestSchema
    then Left (UnsupportedManifestSchema (manifestSchemaVersion manifest))
    else pure ()
  let actualAbi = AbiVersion (manifestAbiMajor manifest) (manifestAbiMinor manifest)
  if abiMajor actualAbi /= abiMajor hsNetAbiVersion
    then Left (IncompatibleAbiVersion hsNetAbiVersion actualAbi)
    else Right manifest

manifestFromPackage :: HsPackage -> PackageManifest
manifestFromPackage package =
  PackageManifest
    { manifestSchemaVersion = currentManifestSchema
    , manifestAbiMajor = abiMajor abi
    , manifestAbiMinor = abiMinor abi
    , manifestCompilerVersion = "0.1.0.0"
    , manifestTarget = Text.pack (targetName (hsPackageTarget package))
    , manifestUnit = unHsUnitId (hsPackageUnit package)
    , manifestModules = sort (map manifestModule modules)
    , manifestExportedSymbols = sort . nub $ map manifestSymbol exportedSymbols
    , manifestDependencyUnits =
        sort . nub $
          [ unHsUnitId (symbolUnit symbol)
          | symbol <- externalSymbols
          , symbolUnit symbol /= hsPackageUnit package
          ]
    , manifestDependencyFingerprints = []
    , manifestConstructors = sort (concatMap moduleManifestConstructors modules)
    , manifestRequiredPrimOps = sort . nub $ concatMap modulePrimOps modules
    , manifestRequiredRuntimeCapabilities = runtimeCapabilities modules
    , manifestAssemblyReferences = []
    , manifestClrMappings = []
    , manifestInitializers = sort (mapMaybeInitializer modules)
    , manifestUnsupportedFeatures = sort . nub $ concatMap moduleUnsupported modules
    , manifestDynamicFeatures = []
    }
  where
    abi = hsPackageAbiVersion package
    modules = hsPackageModules package
    exportedSymbols = concatMap hsModuleExports modules
    externalSymbols = concatMap hsModuleExternalReferences modules

manifestModule :: HsModule -> ManifestModule
manifestModule hsModule =
  ManifestModule
    { manifestModuleName = unHsModuleName (hsModuleName hsModule)
    , manifestModuleSourceFingerprint = hsModuleSourceFingerprint hsModule
    }

moduleManifestConstructors :: HsModule -> [ManifestConstructor]
moduleManifestConstructors = concatMap fromDataType . hsModuleDataTypes
  where
    fromDataType = map fromConstructor . dataTypeConstructors
    fromConstructor constructor =
      ManifestConstructor
        { manifestConstructorSymbol = manifestSymbol (constructorSymbol (declaredConstructor constructor))
        , manifestConstructorTag = constructorTag (declaredConstructor constructor)
        , manifestConstructorFieldRepresentations = map (map (Text.pack . show)) (constructorFieldReps constructor)
        }

runtimeCapabilities :: [HsModule] -> [Text]
runtimeCapabilities modules =
  sort . nub $
    ["closure-runtime" | not (null modules)]
      ++ ["primitive-runtime" | any (not . null . modulePrimOps) modules]

manifestSymbol :: HsSymbol -> ManifestSymbol
manifestSymbol symbol =
  ManifestSymbol
    { manifestSymbolUnit = unHsUnitId (symbolUnit symbol)
    , manifestSymbolModule = unHsModuleName (symbolModule symbol)
    , manifestSymbolOccurrence = unHsOccName (symbolOcc symbol)
    , manifestSymbolNamespace = Text.pack (show (symbolNamespace symbol))
    }

modulePrimOps :: HsModule -> [Int]
modulePrimOps = concatMap groupPrimOps . hsModuleBindingGroups
  where
    groupPrimOps (NonRecursive declaration) = closurePrimOps declaration
    groupPrimOps (Recursive declarations) = concatMap closurePrimOps declarations
    closurePrimOps declaration = case closureBody declaration of
      ConstructorBody {} -> []
      ExpressionBody expression -> expressionPrimOps expression

expressionPrimOps :: HsExpr -> [Int]
expressionPrimOps = \case
  PrimitiveApplication operation _ -> [unPrimOpKey (primOpKey operation)]
  Case scrutinee _ alternatives -> expressionPrimOps scrutinee ++ concatMap (expressionPrimOps . alternativeBody) alternatives
  Let group body -> groupValues group ++ expressionPrimOps body
  LetNoEscape group body -> groupValues group ++ expressionPrimOps body
  _ -> []
  where
    groupValues (NonRecursive declaration) = declarationValues declaration
    groupValues (Recursive declarations) = concatMap declarationValues declarations
    declarationValues declaration = case closureBody declaration of
      ExpressionBody expression -> expressionPrimOps expression
      ConstructorBody {} -> []

moduleUnsupported :: HsModule -> [Text]
moduleUnsupported = concatMap groupUnsupported . hsModuleBindingGroups
  where
    groupUnsupported (NonRecursive declaration) = declarationUnsupported declaration
    groupUnsupported (Recursive declarations) = concatMap declarationUnsupported declarations
    declarationUnsupported declaration = case closureBody declaration of
      ExpressionBody expression -> expressionUnsupported expression
      ConstructorBody {} -> []

expressionUnsupported :: HsExpr -> [Text]
expressionUnsupported = \case
  UnsupportedExpr unsupported -> [unsupportedKind unsupported <> ":" <> unsupportedDetail unsupported]
  Case scrutinee _ alternatives -> expressionUnsupported scrutinee ++ concatMap (expressionUnsupported . alternativeBody) alternatives
  Let group body -> groupValues group ++ expressionUnsupported body
  LetNoEscape group body -> groupValues group ++ expressionUnsupported body
  _ -> []
  where
    groupValues (NonRecursive declaration) = declarationValues declaration
    groupValues (Recursive declarations) = concatMap declarationValues declarations
    declarationValues declaration = case closureBody declaration of
      ExpressionBody expression -> expressionUnsupported expression
      ConstructorBody {} -> []

mapMaybeInitializer :: [HsModule] -> [ManifestSymbol]
mapMaybeInitializer modules =
  [ manifestSymbol symbol
  | hsModule <- modules
  , initializer <- hsModuleInitializers hsModule
  , ExternalBinder symbol <- [initializerBinder initializer]
  ]
