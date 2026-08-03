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
  , manifestFromPackageWithDependencies
  , manifestSymbol
  , validateManifestDependencies
  ) where

import Data.Aeson
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (find, nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import GHC.Fingerprint (fingerprintString)
import HsNet.IR
import HsNet.Package.Naming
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
  , manifestPackageFingerprint :: Text
  , manifestAssemblyName :: Text
  , manifestInitializerType :: Text
  , manifestInitializerMember :: Text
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
  | MissingDependencyManifest Text
  | DependencyFingerprintMismatch Text Text Text
  | DependencyTargetMismatch Text Text Text
  | DependencyAbiMismatch Text AbiVersion AbiVersion
  deriving (Eq, Ord, Read, Show)

currentManifestSchema :: Int
currentManifestSchema = 2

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
    , manifestPackageFingerprint = packageFingerprint package
    , manifestAssemblyName = packageAssemblyName (hsPackageUnit package)
    , manifestInitializerType = "HsNet.Program"
    , manifestInitializerMember = "Initialize"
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
    , manifestAssemblyReferences = ["HsNet.Runtime"]
    , manifestClrMappings = exportedClosureMappings package
    , manifestInitializers = sort (mapMaybeInitializer modules)
    , manifestUnsupportedFeatures = sort . nub $ concatMap moduleUnsupported modules
    , manifestDynamicFeatures = []
    }
  where
    abi = hsPackageAbiVersion package
    modules = hsPackageModules package
    exportedSymbols = concatMap hsModuleExports modules
    externalSymbols = concatMap hsModuleExternalReferences modules

manifestFromPackageWithDependencies :: HsPackage -> [PackageManifest] -> Either ManifestError PackageManifest
manifestFromPackageWithDependencies package dependencies = do
  let base = manifestFromPackage package
      resolved =
        [ dependency
        | dependency <- dependencies
        , manifestUnit dependency `elem` manifestDependencyUnits base
        ]
  let manifest =
        base
          { manifestDependencyUnits = sort . nub $ map manifestUnit resolved
          , manifestDependencyFingerprints =
              sort [ManifestFingerprint (manifestUnit dependency) (manifestPackageFingerprint dependency) | dependency <- resolved]
          , manifestAssemblyReferences =
              sort . nub $ "HsNet.Runtime" : map manifestAssemblyName resolved
          }
  validateManifestDependencies manifest dependencies
  pure manifest

validateManifestDependencies :: PackageManifest -> [PackageManifest] -> Either ManifestError ()
validateManifestDependencies manifest available = mapM_ validate expected
  where
    expected = manifestDependencyFingerprints manifest
    validate fingerprint = do
      dependency <- requireDependency available (manifestFingerprintUnit fingerprint)
      if manifestTarget dependency /= manifestTarget manifest
        then Left (DependencyTargetMismatch (manifestUnit dependency) (manifestTarget manifest) (manifestTarget dependency))
        else pure ()
      let expectedAbi = AbiVersion (manifestAbiMajor manifest) (manifestAbiMinor manifest)
          actualAbi = AbiVersion (manifestAbiMajor dependency) (manifestAbiMinor dependency)
      if abiMajor expectedAbi /= abiMajor actualAbi
        then Left (DependencyAbiMismatch (manifestUnit dependency) expectedAbi actualAbi)
        else pure ()
      if manifestFingerprintValue fingerprint /= manifestPackageFingerprint dependency
        then
          Left
            ( DependencyFingerprintMismatch
                (manifestUnit dependency)
                (manifestFingerprintValue fingerprint)
                (manifestPackageFingerprint dependency)
            )
        else pure ()

requireDependency :: [PackageManifest] -> Text -> Either ManifestError PackageManifest
requireDependency manifests unit =
  maybe (Left (MissingDependencyManifest unit)) Right (find ((== unit) . manifestUnit) manifests)

packageFingerprint :: HsPackage -> Text
packageFingerprint package =
  Text.pack . show . fingerprintString . show $
    ( hsPackageUnit package
    , hsPackageAbiVersion package
    , targetName (hsPackageTarget package)
    , [ (hsModuleName hsModule, hsModuleSourceFingerprint hsModule, hsModuleExports hsModule, hsModuleDataTypes hsModule)
      | hsModule <- sort (hsPackageModules package)
      ]
    )

exportedClosureMappings :: HsPackage -> [ManifestClrMapping]
exportedClosureMappings package = sort
  [ ManifestClrMapping
      { manifestClrHaskellSymbol = manifestSymbol symbol
      , manifestClrAssembly = packageAssemblyName (hsPackageUnit package)
      , manifestClrType = generatedModuleNamespace <> "." <> moduleOwnerName (symbolModule symbol)
      , manifestClrMember = Just (closureFieldName (ExternalBinder symbol))
      }
  | hsModule <- hsPackageModules package
  , symbol <- hsModuleExports hsModule
  , ExternalBinder defined <- map closureBinder (moduleDeclarations hsModule)
  , defined == symbol
  ]

moduleDeclarations :: HsModule -> [ClosureDecl]
moduleDeclarations = concatMap groupDeclarations . hsModuleBindingGroups
  where
    groupDeclarations (NonRecursive declaration) = [declaration]
    groupDeclarations (Recursive declarations) = declarations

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
