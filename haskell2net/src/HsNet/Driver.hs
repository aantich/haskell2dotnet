module HsNet.Driver
  ( runCommandLine
  ) where

import Control.Monad (forM_)
import HsNet.CIL.Emit
import HsNet.CIL.Lower
import HsNet.CIL.Pretty (renderValidationError)
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import HsNet.IR.Pretty (prettyValidationError)
import qualified Data.Text.IO as TextIO
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))

data CommandLine = CommandLine
  { commandTargets :: [FilePath]
  , commandOutputDir :: FilePath
  , commandIncludePaths :: [FilePath]
  , commandUnitId :: Maybe String
  , commandDump :: Bool
  }

runCommandLine :: IO ()
runCommandLine = do
  arguments <- getArgs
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
            emitted <- emitAssembly (commandOutputDir command </> packageAssemblyFileName package) (lowerPackageMetadata package)
            case emitted of
              Left (CilValidationFailed errors) -> do
                mapM_ (TextIO.putStrLn . renderValidationError) errors
                exitFailure
              Left failure -> do
                print failure
                exitFailure
              Right output -> putStrLn ("emitted " ++ emittedAssemblyPath output)
        else exitFailure

parseCommandLine :: [String] -> Either String (Maybe CommandLine)
parseCommandLine = go initial
  where
    initial = CommandLine [] ".hsnet" [] Nothing False
    go command []
      | null (commandTargets command) = Left "at least one Haskell target is required"
      | otherwise = Right (Just command)
    go _ ("--help" : _) = Right Nothing
    go command ("--dump-hsnet" : rest) = go command {commandDump = True} rest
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
  [ "Usage: haskell2net [OPTIONS] TARGET.hs [TARGET.hs ...]"
  , "  --dump-hsnet       write STG captures, validated package IR, and a manifest"
  , "  --output DIR       place .hi, object, stub, and capture files in DIR"
  , "  --unit-id ID       compile the targets as the specified GHC unit"
  , "  -i DIR             add a Haskell source import directory"
  ]
