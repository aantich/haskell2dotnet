module HsNet.Package.Build
  ( PackageBuildError (..)
  , PackageBuildRequest (..)
  , buildPackageArtifact
  ) where

import qualified Data.ByteString.Lazy as LazyByteString
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.CIL.Emit
import HsNet.CIL.RuntimeLower
import HsNet.IR
import HsNet.IR.Validate
import HsNet.Package.Database
import HsNet.Package.Manifest
import HsNet.Package.Naming
import HsNet.Runtime.Build
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

data PackageBuildRequest = PackageBuildRequest
  { packageBuildPackage :: HsPackage
  , packageBuildDependencies :: [PackageArtifact]
  , packageBuildOutputRoot :: FilePath
  , packageBuildMode :: BuildMode
  , packageBuildInterfaceDirectories :: [FilePath]
  , packageBuildEntryPoint :: Maybe BinderId
  , packageBuildEntryArguments :: [HsValue]
  , packageBuildPrintResult :: Bool
  }
  deriving (Eq, Read, Show)

data PackageBuildError
  = PackageManifestFailure ManifestError
  | PackageIrValidationFailure [ValidationError]
  | PackageRuntimeLoweringFailure [RuntimeLowerError]
  | PackageCilEmissionFailure CilEmitError
  | PackageRuntimeBuildFailure RuntimeBuildError
  deriving (Eq, Read, Show)

buildPackageArtifact :: PackageBuildRequest -> IO (Either PackageBuildError PackageArtifact)
buildPackageArtifact request
  | not (null validationErrors) = pure (Left (PackageIrValidationFailure validationErrors))
  | otherwise = case manifestFromPackageWithDependencies package dependencyManifests of
      Left failure -> pure (Left (PackageManifestFailure failure))
      Right manifest -> case lowerRuntimeProgram lowerOptions package of
        Left failures -> pure (Left (PackageRuntimeLoweringFailure failures))
        Right assembly -> do
          createDirectoryIfMissing True outputDirectory
          emitted <- emitAssembly assemblyPath assembly
          case emitted of
            Left failure -> pure (Left (PackageCilEmissionFailure failure))
            Right _ -> do
              LazyByteString.writeFile manifestPath (encodeManifest manifest)
              runtimeResult <- case packageBuildEntryPoint request of
                Nothing -> pure (Right "")
                Just _ -> buildRuntimeInto (outputDirectory </> "HsNet.Runtime.dll")
              case runtimeResult of
                Left failure -> pure (Left (PackageRuntimeBuildFailure failure))
                Right _ ->
                  pure
                    ( Right
                        PackageArtifact
                          { packageArtifactManifest = manifest
                          , packageArtifactManifestPath = manifestPath
                          , packageArtifactAssemblyPath = assemblyPath
                          , packageArtifactInterfaceDirectories = packageBuildInterfaceDirectories request
                          , packageArtifactBuildMode = packageBuildMode request
                          }
                    )
  where
    package = packageBuildPackage request
    validationErrors = validatePackage package
    dependencyManifests = map packageArtifactManifest (packageBuildDependencies request)
    assemblyName = packageAssemblyName (hsPackageUnit package)
    outputDirectory = artifactDirectory (packageBuildOutputRoot request) (packageBuildMode request) (unHsUnitId (hsPackageUnit package))
    assemblyPath = outputDirectory </> Text.unpack assemblyName <> ".dll"
    manifestPath = outputDirectory </> "package.hsnet-manifest.json"
    lowerOptions =
      RuntimeLowerOptions
        { runtimeProgramAssemblyName = assemblyName
        , runtimeProgramEntryPoint = packageBuildEntryPoint request
        , runtimeProgramEntryArguments = packageBuildEntryArguments request
        , runtimeProgramPrintResult = packageBuildPrintResult request
        , runtimeProgramDependencies = dependencyManifests
        }
