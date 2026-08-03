{-# LANGUAGE DeriveAnyClass #-}

module HsNet.Package.Database
  ( BuildMode (..)
  , PackageArtifact (..)
  , PackageDatabase (..)
  , PackageDatabaseEntry (..)
  , PackageDatabaseError (..)
  , artifactDirectory
  , emptyPackageDatabase
  , installPackageArtifact
  , loadPackageDatabase
  , readPackageArtifact
  , resolvePackageArtifact
  , writePackageDatabase
  ) where

import Data.Aeson
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (find, sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import HsNet.Package.Manifest
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.FilePath (takeDirectory, (</>))

data BuildMode = DebugBuild | ReleaseBuild
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data PackageArtifact = PackageArtifact
  { packageArtifactManifest :: PackageManifest
  , packageArtifactManifestPath :: FilePath
  , packageArtifactAssemblyPath :: FilePath
  , packageArtifactInterfaceDirectories :: [FilePath]
  , packageArtifactBuildMode :: BuildMode
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data PackageDatabaseEntry = PackageDatabaseEntry
  { databaseEntryUnit :: Text
  , databaseEntryFingerprint :: Text
  , databaseEntryTarget :: Text
  , databaseEntryAbiMajor :: Int
  , databaseEntryAbiMinor :: Int
  , databaseEntryArtifact :: PackageArtifact
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data PackageDatabase = PackageDatabase
  { packageDatabaseSchemaVersion :: Int
  , packageDatabaseEntries :: [PackageDatabaseEntry]
  }
  deriving (Eq, Ord, Read, Show, Generic, ToJSON, FromJSON)

data PackageDatabaseError
  = PackageDatabaseDecodeError String
  | UnsupportedPackageDatabaseSchema Int
  | PackageArtifactManifestError ManifestError
  | PackageArtifactMissing FilePath
  | PackageNotInstalled Text BuildMode
  deriving (Eq, Ord, Read, Show)

packageDatabaseSchema :: Int
packageDatabaseSchema = 1

emptyPackageDatabase :: PackageDatabase
emptyPackageDatabase = PackageDatabase packageDatabaseSchema []

loadPackageDatabase :: FilePath -> IO (Either PackageDatabaseError PackageDatabase)
loadPackageDatabase path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right emptyPackageDatabase)
    else do
      bytes <- LazyByteString.readFile path
      pure $ do
        database <- either (Left . PackageDatabaseDecodeError) Right (eitherDecode bytes)
        if packageDatabaseSchemaVersion database /= packageDatabaseSchema
          then Left (UnsupportedPackageDatabaseSchema (packageDatabaseSchemaVersion database))
          else Right database

writePackageDatabase :: FilePath -> PackageDatabase -> IO ()
writePackageDatabase path database = do
  createDirectoryIfMissing True (takeDirectory path)
  LazyByteString.writeFile path (encode database)

installPackageArtifact :: FilePath -> PackageArtifact -> IO (Either PackageDatabaseError PackageDatabase)
installPackageArtifact databasePath artifact = do
  normalized <- normalizeArtifact artifact
  case normalized of
    Left failure -> pure (Left failure)
    Right artifact' -> do
      loaded <- loadPackageDatabase databasePath
      case loaded of
        Left failure -> pure (Left failure)
        Right database -> do
          let manifest = packageArtifactManifest artifact'
              entry =
                PackageDatabaseEntry
                  { databaseEntryUnit = manifestUnit manifest
                  , databaseEntryFingerprint = manifestPackageFingerprint manifest
                  , databaseEntryTarget = manifestTarget manifest
                  , databaseEntryAbiMajor = manifestAbiMajor manifest
                  , databaseEntryAbiMinor = manifestAbiMinor manifest
                  , databaseEntryArtifact = artifact'
                  }
              keep existing =
                databaseEntryUnit existing /= databaseEntryUnit entry
                  || packageArtifactBuildMode (databaseEntryArtifact existing) /= packageArtifactBuildMode artifact'
              database' = database {packageDatabaseEntries = sortOn entryKey (entry : filter keep (packageDatabaseEntries database))}
          writePackageDatabase databasePath database'
          pure (Right database')

resolvePackageArtifact :: PackageDatabase -> Text -> BuildMode -> Either PackageDatabaseError PackageArtifact
resolvePackageArtifact database unit mode =
  maybe (Left (PackageNotInstalled unit mode)) (Right . databaseEntryArtifact) $
    find
      (\entry -> databaseEntryUnit entry == unit && packageArtifactBuildMode (databaseEntryArtifact entry) == mode)
      (packageDatabaseEntries database)

readPackageArtifact :: FilePath -> FilePath -> [FilePath] -> BuildMode -> IO (Either PackageDatabaseError PackageArtifact)
readPackageArtifact manifestPath assemblyPath interfaceDirectories mode = do
  manifestExists <- doesFileExist manifestPath
  assemblyExists <- doesFileExist assemblyPath
  if not manifestExists
    then pure (Left (PackageArtifactMissing manifestPath))
    else if not assemblyExists
      then pure (Left (PackageArtifactMissing assemblyPath))
      else do
        decoded <- decodeManifest <$> LazyByteString.readFile manifestPath
        case decoded of
          Left failure -> pure (Left (PackageArtifactManifestError failure))
          Right manifest ->
            normalizeArtifact
              PackageArtifact
                { packageArtifactManifest = manifest
                , packageArtifactManifestPath = manifestPath
                , packageArtifactAssemblyPath = assemblyPath
                , packageArtifactInterfaceDirectories = interfaceDirectories
                , packageArtifactBuildMode = mode
                }

artifactDirectory :: FilePath -> BuildMode -> Text -> FilePath
artifactDirectory root mode unit =
  root </> modeName mode </> Text.unpack unit
  where
    modeName DebugBuild = "debug"
    modeName ReleaseBuild = "release"

normalizeArtifact :: PackageArtifact -> IO (Either PackageDatabaseError PackageArtifact)
normalizeArtifact artifact = do
  manifestExists <- doesFileExist (packageArtifactManifestPath artifact)
  assemblyExists <- doesFileExist (packageArtifactAssemblyPath artifact)
  if not manifestExists
    then pure (Left (PackageArtifactMissing (packageArtifactManifestPath artifact)))
    else if not assemblyExists
      then pure (Left (PackageArtifactMissing (packageArtifactAssemblyPath artifact)))
      else do
        manifestPath <- makeAbsolute (packageArtifactManifestPath artifact)
        assemblyPath <- makeAbsolute (packageArtifactAssemblyPath artifact)
        interfaces <- mapM makeAbsolute (packageArtifactInterfaceDirectories artifact)
        pure
          ( Right
              artifact
                { packageArtifactManifestPath = manifestPath
                , packageArtifactAssemblyPath = assemblyPath
                , packageArtifactInterfaceDirectories = interfaces
                }
          )

entryKey :: PackageDatabaseEntry -> (Text, BuildMode)
entryKey entry = (databaseEntryUnit entry, packageArtifactBuildMode (databaseEntryArtifact entry))
