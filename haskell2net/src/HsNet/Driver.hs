module HsNet.Driver
  ( runCommandLine
  ) where

import Control.Monad (forM_)
import HsNet.CIL.Emit
import HsNet.CIL.Lower
import HsNet.CIL.Pretty (renderValidationError)
import HsNet.CIL.RuntimeLower
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import HsNet.IR
import HsNet.IR.Pretty (prettyValidationError)
import HsNet.Runtime.Build
import HsNet.Package.Database (BuildMode (..), PackageArtifact (packageArtifactAssemblyPath))
import HsNet.Project
import qualified Data.Text.IO as TextIO
import qualified Data.Text as Text
import Data.Maybe (isNothing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (dropExtension, (</>))
import Text.Read (readMaybe)

data CommandLine = CommandLine
  { commandTargets :: [FilePath]
  , commandOutputDir :: FilePath
  , commandIncludePaths :: [FilePath]
  , commandUnitId :: Maybe String
  , commandDump :: Bool
  , commandRuntimeEntry :: Maybe String
  , commandRuntimeIntArguments :: [Integer]
  , commandRuntimePrintResult :: Bool
  }

runCommandLine :: IO ()
runCommandLine = do
  arguments <- getArgs
  case arguments of
    "build" : projectArguments -> runProjectCommand projectArguments
    _ -> runSingleCommand arguments

runSingleCommand :: [String] -> IO ()
runSingleCommand arguments =
  case parseCommandLine arguments of
    Left message -> do
      putStrLn message
      putStrLn usage
      exitFailure
    Right Nothing -> putStrLn usage
    Right (Just command) -> do
      let request =
            (defaultCompileRequest (reverse (commandTargets command)))
              { compileOutputDir = commandOutputDir command
              , compileIncludePaths = reverse (commandIncludePaths command)
              , compileUnitId = commandUnitId command
              , compileDumpHsNet = commandDump command
              , compileForceRecomp = True
              }
      result <- compileWithGhc request
      forM_ (compiledModules result) $ \capture -> do
        let identity = captureIdentity capture
        putStrLn ("captured " ++ moduleUnitId identity ++ ":" ++ moduleName identity)
      forM_ (compileValidationErrors result) (TextIO.putStrLn . prettyValidationError)
      if compileSucceeded result
        then case compiledPackage result of
          Nothing -> do
            putStrLn "compiler produced no validated HsNet package"
            exitFailure
          Just package -> do
            emitted <- emitCommandPackage command package
            case emitted of
              Left (CilValidationFailed errors) -> do
                mapM_ (TextIO.putStrLn . renderValidationError) errors
                exitFailure
              Left failure -> do
                print failure
                exitFailure
              Right output -> putStrLn ("emitted " ++ emittedAssemblyPath output)
        else exitFailure

runProjectCommand :: [String] -> IO ()
runProjectCommand arguments = case parseProjectCommand arguments of
  Left message -> do
    putStrLn message
    putStrLn projectUsage
    exitFailure
  Right Nothing -> putStrLn projectUsage
  Right (Just options) -> do
    result <- buildProject options
    case result of
      Left failure -> do
        print failure
        exitFailure
      Right artifacts -> forM_ artifacts (putStrLn . ("built " ++) . packageArtifactAssemblyPath)

parseProjectCommand :: [String] -> Either String (Maybe ProjectBuildOptions)
parseProjectCommand = go (ProjectBuildOptions "." ReleaseBuild False) False
  where
    go options _ [] = Right (Just options)
    go _ _ ("--help" : _) = Right Nothing
    go options pathSet ("--debug" : rest) = go options {projectBuildMode = DebugBuild} pathSet rest
    go options pathSet ("--release" : rest) = go options {projectBuildMode = ReleaseBuild} pathSet rest
    go options pathSet ("--dump-hsnet" : rest) = go options {projectBuildDumpHsNet = True} pathSet rest
    go _ _ (argument : _) | "-" `prefixOf` argument = Left ("unknown build option: " ++ argument)
    go options False (path : rest) = go options {projectBuildPath = path} True rest
    go _ True (path : _) = Left ("only one project path may be supplied, got: " ++ path)

    prefixOf prefix value = take (length prefix) value == prefix

parseCommandLine :: [String] -> Either String (Maybe CommandLine)
parseCommandLine = go initial
  where
    initial = CommandLine [] ".hsnet" [] Nothing False Nothing [] False
    go command []
      | null (commandTargets command) = Left "at least one Haskell target is required"
      | isNothing (commandRuntimeEntry command)
          && (not (null (commandRuntimeIntArguments command)) || commandRuntimePrintResult command) =
          Left "--runtime-arg-int and --runtime-print-result require --runtime-entry"
      | otherwise = Right (Just command)
    go _ ("--help" : _) = Right Nothing
    go command ("--dump-hsnet" : rest) = go command {commandDump = True} rest
    go command ("--runtime-entry" : name : rest) = go command {commandRuntimeEntry = Just name} rest
    go _ ["--runtime-entry"] = Left "--runtime-entry requires a binder name"
    go command ("--runtime-arg-int" : value : rest) = case readMaybe value of
      Just integer -> go command {commandRuntimeIntArguments = integer : commandRuntimeIntArguments command} rest
      Nothing -> Left ("--runtime-arg-int requires a base-10 integer, got: " ++ value)
    go _ ["--runtime-arg-int"] = Left "--runtime-arg-int requires an integer"
    go command ("--runtime-print-result" : rest) = go command {commandRuntimePrintResult = True} rest
    go command ("--output" : directory : rest) = go command {commandOutputDir = directory} rest
    go _ ["--output"] = Left "--output requires a directory"
    go command ("--unit-id" : unitId : rest) = go command {commandUnitId = Just unitId} rest
    go _ ["--unit-id"] = Left "--unit-id requires an identifier"
    go command ("-i" : directory : rest) = go command {commandIncludePaths = directory : commandIncludePaths command} rest
    go _ ["-i"] = Left "-i requires a directory"
    go command (argument : rest)
      | "-i" `prefixOf` argument && length argument > 2 =
          go command {commandIncludePaths = drop 2 argument : commandIncludePaths command} rest
      | "-" `prefixOf` argument = Left ("unknown option: " ++ argument)
      | otherwise = go command {commandTargets = argument : commandTargets command} rest

    prefixOf prefix value = take (length prefix) value == prefix

usage :: String
usage = unlines
  [ "Usage: haskell2net build [PROJECT] [--debug|--release] [--dump-hsnet]"
  , "       haskell2net [OPTIONS] TARGET.hs [TARGET.hs ...]"
  , "  --dump-hsnet       write STG captures, validated package IR, and a manifest"
  , "  --output DIR       place .hi, object, stub, and capture files in DIR"
  , "  --unit-id ID       compile the targets as the specified GHC unit"
  , "  -i DIR             add a Haskell source import directory"
  , "  --runtime-entry N  emit the Phase 4 executable rooted at binder N"
  , "  --runtime-arg-int N pass a primitive Int# argument to the runtime entry"
  , "  --runtime-print-result print the entered runtime result"
  ]

projectUsage :: String
projectUsage = unlines
  [ "Usage: haskell2net build [PROJECT] [OPTIONS]"
  , "  PROJECT            directory or .cabal file; defaults to the current directory"
  , "  --debug            build into .hsnet/artifacts/debug"
  , "  --release          build into .hsnet/artifacts/release (default)"
  , "  --dump-hsnet       retain diagnostic STG and HsNet IR artifacts"
  ]

emitCommandPackage :: CommandLine -> HsPackage -> IO (Either CilEmitError CilEmitResult)
emitCommandPackage command package = case commandRuntimeEntry command of
  Nothing -> emitAssembly outputPath (lowerPackageMetadata package)
  Just requested -> case filter (matchesEntry requested . closureBinder) (packageDeclarations package) of
    [] -> do
      putStrLn ("runtime entry binder not found: " ++ requested)
      exitFailure
    [declaration] -> emitRuntimeCommand command package outputPath declaration
    _ -> do
      putStrLn ("runtime entry binder is ambiguous; use Module.name: " ++ requested)
      exitFailure
  where
    outputPath = commandOutputDir command </> packageAssemblyFileName package

emitRuntimeCommand :: CommandLine -> HsPackage -> FilePath -> ClosureDecl -> IO (Either CilEmitError CilEmitResult)
emitRuntimeCommand command package outputPath declaration = case lowerRuntimeProgram options package of
  Left failures -> do
    mapM_ print failures
    exitFailure
  Right assembly -> do
    emitted <- emitAssembly outputPath assembly
    case emitted of
      Left _ -> pure emitted
      Right _ -> do
        runtime <- buildRuntimeInto (commandOutputDir command </> "HsNet.Runtime.dll")
        case runtime of
          Left failure -> do
            print failure
            exitFailure
          Right _ -> pure emitted
  where
    options =
      RuntimeLowerOptions
        { runtimeProgramAssemblyName = Text.pack (dropExtension (packageAssemblyFileName package))
        , runtimeProgramEntryPoint = Just (closureBinder declaration)
        , runtimeProgramEntryArguments =
            [ LiteralValue (SignedLiteral 64 value) [RepSigned 64]
            | value <- reverse (commandRuntimeIntArguments command)
            ]
        , runtimeProgramPrintResult = commandRuntimePrintResult command
        , runtimeProgramDependencies = []
        }

packageDeclarations :: HsPackage -> [ClosureDecl]
packageDeclarations = concatMap (concatMap groupDeclarations . hsModuleBindingGroups) . hsPackageModules
  where
    groupDeclarations (NonRecursive declaration) = [declaration]
    groupDeclarations (Recursive declarations) = declarations

matchesEntry :: String -> BinderId -> Bool
matchesEntry requested binder = requested == occurrence || requested == qualified
  where
    (occurrence, qualified) = case binder of
      ExternalBinder symbol ->
        let name = Text.unpack (unHsOccName (symbolOcc symbol))
         in (name, Text.unpack (unHsModuleName (symbolModule symbol)) ++ "." ++ name)
      LocalBinder local ->
        let name = Text.unpack (unHsOccName (localOcc local))
         in (name, Text.unpack (unHsModuleName (localModule local)) ++ "." ++ name)
