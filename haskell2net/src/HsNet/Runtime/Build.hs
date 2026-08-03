module HsNet.Runtime.Build
  ( RuntimeBuildError (..)
  , buildRuntimeInto
  ) where

import Data.List (find)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)

data RuntimeBuildError
  = RuntimeProjectNotFound [FilePath]
  | RuntimeBuildFailed ExitCode String String
  | RuntimeBinaryNotFound FilePath
  deriving (Eq, Read, Show)

buildRuntimeInto :: FilePath -> IO (Either RuntimeBuildError FilePath)
buildRuntimeInto output = do
  projectResult <- findRuntimeProject
  case projectResult of
    Left candidates -> pure (Left (RuntimeProjectNotFound candidates))
    Right project -> do
      (exitCode, stdoutText, stderrText) <-
        readProcessWithExitCode "dotnet" ["build", project, "--configuration", "Release", "--nologo"] ""
      case exitCode of
        ExitFailure _ -> pure (Left (RuntimeBuildFailed exitCode stdoutText stderrText))
        ExitSuccess -> do
          let binary = takeDirectory project </> "bin" </> "Release" </> "net10.0" </> "HsNet.Runtime.dll"
          exists <- doesFileExist binary
          if not exists
            then pure (Left (RuntimeBinaryNotFound binary))
            else do
              createDirectoryIfMissing True (takeDirectory output)
              copyFile binary output
              pure (Right output)

findRuntimeProject :: IO (Either [FilePath] FilePath)
findRuntimeProject = do
  configured <- lookupEnv "HSNET_RUNTIME_PROJECT"
  let candidates =
        maybe [] pure configured
          ++ [ "runtime" </> "HsNet.Runtime" </> "HsNet.Runtime.csproj"
             , "haskell2net" </> "runtime" </> "HsNet.Runtime" </> "HsNet.Runtime.csproj"
             ]
  existing <- mapM (\path -> do exists <- doesFileExist path; pure (path, exists)) candidates
  pure $ maybe (Left candidates) Right (fst <$> find snd existing)
