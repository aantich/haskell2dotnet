{-# LANGUAGE LambdaCase #-}

module HsNet.Project
  ( ProjectBuildOptions (..)
  , ProjectError (..)
  , ProjectKind (..)
  , ProjectPackage (..)
  , ProjectWorkspace (..)
  , buildProject
  , discoverProject
  ) where

import Control.Monad (filterM, foldM, forM_, when)
import qualified Data.ByteString as ByteString
import Data.Char (toLower)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Distribution.ModuleName (toFilePath)
import Distribution.Package (Package (packageId), pkgName)
import Distribution.PackageDescription
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Types.Dependency (depPkgName)
import Distribution.Types.PackageName (unPackageName)
import Distribution.Utils.Path (getSymbolicPath)
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import HsNet.IR
import HsNet.Package.Build
import HsNet.Package.Database
import HsNet.Package.Manifest
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  )
import System.Exit (ExitCode (..))
import System.FilePath
  ( isExtensionOf
  , normalise
  , takeDirectory
  , takeFileName
  , (</>)
  )
import Text.Read (readMaybe)
import System.Process (readProcessWithExitCode)

data ProjectKind = CabalProject | StackProject
  deriving (Eq, Ord, Read, Show)

data ProjectPackage = ProjectPackage
  { projectPackageName :: Text
  , projectPackageFile :: FilePath
  , projectPackageRoot :: FilePath
  , projectPackageSourceDirectories :: [FilePath]
  , projectPackageTargets :: [FilePath]
  , projectPackageDependencies :: [Text]
  , projectPackageEntry :: Maybe Text
  , projectPackageEntryArguments :: [Integer]
  , projectPackagePrintResult :: Bool
  }
  deriving (Eq, Ord, Read, Show)

data ProjectWorkspace = ProjectWorkspace
  { projectWorkspaceKind :: ProjectKind
  , projectWorkspaceRoot :: FilePath
  , projectWorkspacePackages :: [ProjectPackage]
  }
  deriving (Eq, Ord, Read, Show)

data ProjectBuildOptions = ProjectBuildOptions
  { projectBuildPath :: FilePath
  , projectBuildMode :: BuildMode
  , projectBuildDumpHsNet :: Bool
  }
  deriving (Eq, Ord, Read, Show)

data ProjectError
  = ProjectNotFound FilePath
  | ProjectHasNoPackages FilePath
  | ProjectFileParseFailure FilePath String
  | ProjectDuplicatePackage Text [FilePath]
  | ProjectDependencyCycle [Text]
  | ProjectUnsupportedComponents FilePath String
  | ProjectSourceModuleMissing FilePath String
  | ProjectFrontendFailure Text [String]
  | ProjectEntryMissing Text Text
  | ProjectPackageBuildFailure Text PackageBuildError
  | ProjectDatabaseFailure PackageDatabaseError
  | ProjectGhcPackageDatabaseFailure String
  deriving (Eq, Read, Show)

data PackageDescriptionInfo = PackageDescriptionInfo
  { descriptionSourceDirectories :: [FilePath]
  , descriptionModuleTargets :: [String]
  , descriptionFileTargets :: [(FilePath, [FilePath])]
  , descriptionDependencies :: [Text]
  , descriptionEntry :: Maybe Text
  , descriptionEntryArguments :: [Integer]
  , descriptionPrintResult :: Bool
  }

discoverProject :: FilePath -> IO (Either ProjectError ProjectWorkspace)
discoverProject requested = do
  absolute <- makeAbsolute requested
  requestedIsFile <- doesFileExist absolute
  rootResult <-
    if requestedIsFile && ".cabal" `isExtensionOf` absolute
      then pure (Right (takeDirectory absolute, CabalProject, Just absolute))
      else findWorkspaceRoot absolute
  case rootResult of
    Left failure -> pure (Left failure)
    Right (root, kind, explicitPackage) -> do
      packageFiles <- maybe (findCabalFiles root) (pure . pure) explicitPackage
      if null packageFiles
        then pure (Left (ProjectHasNoPackages root))
        else do
          packages <- mapM parseProjectPackage (sort packageFiles)
          pure $ do
            parsed <- sequence packages
            ordered <- orderPackages parsed
            Right (ProjectWorkspace kind root ordered)

buildProject :: ProjectBuildOptions -> IO (Either ProjectError [PackageArtifact])
buildProject options = do
  discovered <- discoverProject (projectBuildPath options)
  case discovered of
    Left failure -> pure (Left failure)
    Right workspace -> buildWorkspace workspace
  where
    buildWorkspace workspace = do
      let root = projectWorkspaceRoot workspace
          outputRoot = root </> ".hsnet" </> "artifacts"
          databasePath = root </> ".hsnet" </> "package-db.json"
          ghcDatabasePath = root </> ".hsnet" </> "ghc-package-db"
      initialized <- initializeGhcPackageDatabase ghcDatabasePath
      case initialized of
        Left failure -> pure (Left failure)
        Right () ->
          foldM (buildOne outputRoot databasePath ghcDatabasePath) (Right Map.empty) (projectWorkspacePackages workspace) >>= \case
            Left failure -> pure (Left failure)
            Right artifacts -> pure (Right (Map.elems artifacts))

    buildOne _ _ _ (Left failure) _ = pure (Left failure)
    buildOne outputRoot databasePath ghcDatabasePath (Right built) projectPackage = do
      let dependencies = mapMaybe (`Map.lookup` built) (projectPackageDependencies projectPackage)
          interfaceDirectory =
            artifactDirectory outputRoot (projectBuildMode options) (projectPackageName projectPackage) </> "interfaces"
          request =
            (defaultCompileRequest (projectPackageTargets projectPackage))
              { compileOutputDir = interfaceDirectory
              , compileIncludePaths =
                  projectPackageSourceDirectories projectPackage
                    ++ concatMap packageArtifactInterfaceDirectories dependencies
              , compilePackageDatabases = [ghcDatabasePath | not (null dependencies)]
              , compilePackageNames = map (Text.unpack . manifestUnit . packageArtifactManifest) dependencies
              , compileUnitId = Just (Text.unpack (projectPackageName projectPackage))
              , compileDumpHsNet = projectBuildDumpHsNet options
              , compileForceRecomp = True
              }
      compiled <- compileWithGhc request
      case compiledPackage compiled of
        Nothing ->
          pure
            ( Left
                ( ProjectFrontendFailure
                    (projectPackageName projectPackage)
                    (map show (compileValidationErrors compiled))
                )
            )
        Just hsPackage
          | not (compileSucceeded compiled) ->
              pure
                ( Left
                    ( ProjectFrontendFailure
                        (projectPackageName projectPackage)
                        (map show (compileValidationErrors compiled))
                    )
                )
          | otherwise -> case resolveEntry (projectPackageEntry projectPackage) hsPackage of
              Left missing -> pure (Left (ProjectEntryMissing (projectPackageName projectPackage) missing))
              Right entry -> do
                artifactResult <-
                  buildPackageArtifact
                    PackageBuildRequest
                      { packageBuildPackage = hsPackage
                      , packageBuildDependencies = dependencies
                      , packageBuildOutputRoot = outputRoot
                      , packageBuildMode = projectBuildMode options
                      , packageBuildInterfaceDirectories = [interfaceDirectory]
                      , packageBuildEntryPoint = entry
                      , packageBuildEntryArguments = map intArgument (projectPackageEntryArguments projectPackage)
                      , packageBuildPrintResult = projectPackagePrintResult projectPackage
                      }
                case artifactResult of
                  Left failure -> pure (Left (ProjectPackageBuildFailure (projectPackageName projectPackage) failure))
                  Right artifact -> do
                    installed <- installPackageArtifact databasePath artifact
                    case installed of
                      Left failure -> pure (Left (ProjectDatabaseFailure failure))
                      Right _ -> do
                        registered <- registerGhcPackageArtifact ghcDatabasePath artifact dependencies
                        case registered of
                          Left failure -> pure (Left failure)
                          Right () -> do
                            stageDependencies (entry /= Nothing) artifact (Map.elems built)
                            pure (Right (Map.insert (projectPackageName projectPackage) artifact built))

    stageDependencies hasEntry artifact previous =
      when hasEntry $ do
        let destination = takeDirectory (packageArtifactAssemblyPath artifact)
        forM_ previous $ \dependency ->
          copyFile
            (packageArtifactAssemblyPath dependency)
            (destination </> takeFileName (packageArtifactAssemblyPath dependency))

findWorkspaceRoot :: FilePath -> IO (Either ProjectError (FilePath, ProjectKind, Maybe FilePath))
findWorkspaceRoot start = go (normalise start)
  where
    go directory = do
      isDirectory <- doesDirectoryExist directory
      let current = if isDirectory then directory else takeDirectory directory
      stackMarker <- doesFileExist (current </> "stack.yaml")
      cabalMarker <- doesFileExist (current </> "cabal.project")
      cabalFiles <- directCabalFiles current
      if stackMarker
        then pure (Right (current, StackProject, Nothing))
        else if cabalMarker || not (null cabalFiles)
          then pure (Right (current, CabalProject, Nothing))
          else
            let parent = takeDirectory current
             in if parent == current then pure (Left (ProjectNotFound start)) else go parent

directCabalFiles :: FilePath -> IO [FilePath]
directCabalFiles directory = do
  entries <- listDirectory directory
  filterM doesFileExist [directory </> entry | entry <- entries, ".cabal" `isExtensionOf` entry]

findCabalFiles :: FilePath -> IO [FilePath]
findCabalFiles root = go root
  where
    go directory = do
      entries <- listDirectory directory
      let visible = filter (not . ignored) entries
          paths = map (directory </>) visible
      files <- filterM doesFileExist paths
      directories <- filterM doesDirectoryExist paths
      nested <- concat <$> mapM go directories
      pure ([path | path <- files, ".cabal" `isExtensionOf` path] ++ nested)
    ignored name = name `elem` [".git", ".stack-work", ".hsnet", "dist", "dist-newstyle"] || (not (null name) && head name == '.')

parseProjectPackage :: FilePath -> IO (Either ProjectError ProjectPackage)
parseProjectPackage cabalFile = do
  bytes <- ByteString.readFile cabalFile
  case snd (runParseResult (parseGenericPackageDescription bytes)) of
    Left (_, failures) -> pure (Left (ProjectFileParseFailure cabalFile (show failures)))
    Right generic -> do
      let packageDescription = flattenPackageDescription generic
          packageRoot = takeDirectory cabalFile
      case describePackage cabalFile packageDescription of
        Left failure -> pure (Left failure)
        Right description -> do
          targets <- resolveTargets cabalFile packageRoot description
          pure $ do
            resolvedTargets <- targets
            Right
              ProjectPackage
                { projectPackageName = Text.pack (unPackageName (pkgName (packageId packageDescription)))
                , projectPackageFile = cabalFile
                , projectPackageRoot = packageRoot
                , projectPackageSourceDirectories = map (normalise . (packageRoot </>)) (descriptionSourceDirectories description)
                , projectPackageTargets = resolvedTargets
                , projectPackageDependencies = descriptionDependencies description
                , projectPackageEntry = descriptionEntry description
                , projectPackageEntryArguments = descriptionEntryArguments description
                , projectPackagePrintResult = descriptionPrintResult description
                }

describePackage :: FilePath -> PackageDescription -> Either ProjectError PackageDescriptionInfo
describePackage cabalFile packageDescription
  | length buildableExecutables > 1 = Left (ProjectUnsupportedComponents cabalFile "basic project builds support at most one executable per package")
  | otherwise =
      Right
        PackageDescriptionInfo
          { descriptionSourceDirectories = nub (concatMap sourceDirectories buildInfos)
          , descriptionModuleTargets = nub (concatMap modules libraries ++ concatMap executableModules buildableExecutables)
          , descriptionFileTargets = [(modulePath executable, sourceDirectories (buildInfo executable)) | executable <- buildableExecutables]
          , descriptionDependencies = sort . nub $ map (Text.pack . unPackageName . depPkgName) (concatMap targetBuildDepends buildInfos)
          , descriptionEntry = configuredEntry <|> inferredEntry
          , descriptionEntryArguments = configuredIntegers "x-hsnet-arg-int"
          , descriptionPrintResult = configuredBoolean "x-hsnet-print-result"
          }
  where
    libraries = filter (buildable . libBuildInfo) (catMaybes [library packageDescription] ++ subLibraries packageDescription)
    buildableExecutables = filter (buildable . buildInfo) (executables packageDescription)
    buildInfos = map libBuildInfo libraries ++ map buildInfo buildableExecutables
    modules value = map toFilePath (exposedModules value ++ otherModules (libBuildInfo value))
    executableModules value = map toFilePath (otherModules (buildInfo value))
    sourceDirectories = map getSymbolicPath . hsSourceDirs
    configuredEntry = Text.pack <$> configured "x-hsnet-entry"
    inferredEntry = if null buildableExecutables then Nothing else Just "Main.main"
    configured name = lookup name normalizedFields
    normalizedFields = [(map toLower key, value) | (key, value) <- customFieldsPD packageDescription]
    configuredIntegers name = maybe [] (mapMaybe readMaybe . words . map commaToSpace) (configured name)
    configuredBoolean name = maybe False ((`elem` ["true", "yes", "1", "on"]) . map toLower) (configured name)
    commaToSpace ',' = ' '
    commaToSpace value = value

resolveTargets :: FilePath -> FilePath -> PackageDescriptionInfo -> IO (Either ProjectError [FilePath])
resolveTargets cabalFile root description = do
  modules <- mapM (resolveModule sourceDirectories) (descriptionModuleTargets description)
  files <- mapM resolveFile (descriptionFileTargets description)
  pure (nub . concat <$> sequence (modules ++ files))
  where
    sourceDirectories = descriptionSourceDirectories description
    resolveModule directories modulePath = do
      found <- firstExisting [root </> directory </> modulePath ++ extension | directory <- directories, extension <- [".hs", ".lhs"]]
      pure $ maybe (Left (ProjectSourceModuleMissing cabalFile modulePath)) (Right . pure) found
    resolveFile (file, directories) = do
      found <- firstExisting ([root </> directory </> file | directory <- directories] ++ [root </> file])
      pure $ maybe (Left (ProjectSourceModuleMissing cabalFile file)) (Right . pure) found

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting candidates = do
  existing <- filterM doesFileExist candidates
  pure (case existing of [] -> Nothing; value : _ -> Just value)

orderPackages :: [ProjectPackage] -> Either ProjectError [ProjectPackage]
orderPackages packages = do
  case duplicatesBy projectPackageName packages of
    [] -> pure ()
    name : _ -> Left (ProjectDuplicatePackage name [projectPackageFile package | package <- packages, projectPackageName package == name])
  snd <$> foldM visit (Set.empty, []) (sort (map projectPackageName packages))
  where
    packageMap = Map.fromList [(projectPackageName package, package) | package <- packages]
    visit (complete, ordered) name = visitPath [] complete ordered name
    visitPath path complete ordered name
      | name `Set.member` complete = Right (complete, ordered)
      | name `elem` path = Left (ProjectDependencyCycle (reverse (name : path)))
      | otherwise = case Map.lookup name packageMap of
          Nothing -> Right (complete, ordered)
          Just projectPackage -> do
            let localDependencies = filter (`Map.member` packageMap) (projectPackageDependencies projectPackage)
            (complete', ordered') <- foldM (\(done, values) dependency -> visitPath (name : path) done values dependency) (complete, ordered) localDependencies
            Right (Set.insert name complete', ordered' ++ [projectPackage])

resolveEntry :: Maybe Text -> HsPackage -> Either Text (Maybe BinderId)
resolveEntry Nothing _ = Right Nothing
resolveEntry (Just requested) package = case filter (matches requested . closureBinder) (packageDeclarations package) of
  [declaration] -> Right (Just (closureBinder declaration))
  _ -> Left requested
  where
    matches name = \case
      ExternalBinder symbol -> name == unHsOccName (symbolOcc symbol) || name == unHsModuleName (symbolModule symbol) <> "." <> unHsOccName (symbolOcc symbol)
      LocalBinder local -> name == unHsOccName (localOcc local) || name == unHsModuleName (localModule local) <> "." <> unHsOccName (localOcc local)

packageDeclarations :: HsPackage -> [ClosureDecl]
packageDeclarations = concatMap (concatMap group . hsModuleBindingGroups) . hsPackageModules
  where
    group (NonRecursive declaration) = [declaration]
    group (Recursive declarations) = declarations

intArgument :: Integer -> HsValue
intArgument value = LiteralValue (SignedLiteral 64 value) [RepSigned 64]

duplicatesBy :: Ord key => (value -> key) -> [value] -> [key]
duplicatesBy key values = Map.keys (Map.filter (> 1) (Map.fromListWith (+) [(key value, 1 :: Int) | value <- values]))

initializeGhcPackageDatabase :: FilePath -> IO (Either ProjectError ())
initializeGhcPackageDatabase databasePath = do
  exists <- doesDirectoryExist databasePath
  if exists
    then pure (Right ())
    else do
      createDirectoryIfMissing True (takeDirectory databasePath)
      (exitCode, _output, errors) <- readProcessWithExitCode "ghc-pkg" ["init", databasePath] ""
      pure $ case exitCode of
        ExitSuccess -> Right ()
        ExitFailure _ -> Left (ProjectGhcPackageDatabaseFailure errors)

registerGhcPackageArtifact :: FilePath -> PackageArtifact -> [PackageArtifact] -> IO (Either ProjectError ())
registerGhcPackageArtifact databasePath artifact dependencies = do
  let manifest = packageArtifactManifest artifact
      configurationPath = takeDirectory (packageArtifactManifestPath artifact) </> "ghc-package.conf"
      modules = map (Text.unpack . manifestModuleName) (manifestModules manifest)
      interfaceDirectories = packageArtifactInterfaceDirectories artifact
      dependencyUnits = map (Text.unpack . manifestUnit . packageArtifactManifest) dependencies
      field name values = name ++ ": " ++ unwords values
      configuration =
        unlines
          [ "name: " ++ Text.unpack (manifestUnit manifest)
          , "version: 0"
          , "id: " ++ Text.unpack (manifestUnit manifest)
          , "key: " ++ Text.unpack (manifestUnit manifest)
          , "abi: " ++ Text.unpack (manifestPackageFingerprint manifest)
          , "exposed: False"
          , field "exposed-modules" modules
          , "hidden-modules:"
          , field "import-dirs" interfaceDirectories
          , "library-dirs:"
          , "dynamic-library-dirs:"
          , "hs-libraries:"
          , field "depends" dependencyUnits
          ]
  writeFile configurationPath configuration
  (exitCode, _output, errors) <-
    readProcessWithExitCode "ghc-pkg" ["--package-db", databasePath, "update", "--force", configurationPath] ""
  pure $ case exitCode of
    ExitSuccess -> Right ()
    ExitFailure _ -> Left (ProjectGhcPackageDatabaseFailure errors)

(<|>) :: Maybe value -> Maybe value -> Maybe value
Just value <|> _ = Just value
Nothing <|> fallback = fallback
