{-# LANGUAGE LambdaCase #-}

module HsNet.CIL.Emit
  ( CilEmitError (..)
  , CilEmitResult (..)
  , emitAssembly
  ) where

import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (find)
import qualified Data.Text as Text
import HsNet.CIL
import HsNet.CIL.Json (encodeValidatedAssembly)
import HsNet.CIL.Pretty (renderAssembly)
import HsNet.CIL.Validate
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeDirectory, (<.>), (</>))
import System.Process (readProcessWithExitCode)

data CilEmitError
  = CilValidationFailed [CilValidationError]
  | CilEmitterProjectNotFound [FilePath]
  | CilEmitterProcessFailed ExitCode String String
  deriving (Eq, Read, Show)

data CilEmitResult = CilEmitResult
  { emittedAssemblyPath :: FilePath
  , emittedModelPath :: FilePath
  , emittedListingPath :: FilePath
  , emittedSourceMapPath :: FilePath
  , emittedRuntimeConfigPath :: Maybe FilePath
  }
  deriving (Eq, Read, Show)

emitAssembly :: FilePath -> AssemblyDef -> IO (Either CilEmitError CilEmitResult)
emitAssembly output assembly = case validateAssembly assembly of
  Left errors -> pure (Left (CilValidationFailed errors))
  Right validated -> do
    let directory = takeDirectory output
        modelPath = output <.> "hsnet-cil.json"
        listingPath = output <.> "il.txt"
        sourceMapPath = output <.> "hsnet-map.json"
    createDirectoryIfMissing True directory
    LazyByteString.writeFile modelPath (encodeValidatedAssembly validated)
    LazyByteString.writeFile sourceMapPath (encodeSourceMap assembly)
    writeFile listingPath (Text.unpack (renderAssembly assembly))
    findEmitterProject >>= \case
      Left candidates -> pure (Left (CilEmitterProjectNotFound candidates))
      Right project -> do
        (exitCode, stdoutText, stderrText) <-
          readProcessWithExitCode
            "dotnet"
            [ "run"
            , "--project"
            , project
            , "--configuration"
            , "Release"
            , "--"
            , "emit"
            , modelPath
            , output
            ]
            ""
        case exitCode of
          ExitFailure _ -> pure (Left (CilEmitterProcessFailed exitCode stdoutText stderrText))
          ExitSuccess -> do
            runtimeConfig <- case assemblyKind assembly of
              Library -> pure Nothing
              ConsoleApplication -> do
                let path = dropExtension output <.> "runtimeconfig.json"
                LazyByteString.writeFile path runtimeConfigJson
                pure (Just path)
            pure
              ( Right
                  CilEmitResult
                    { emittedAssemblyPath = output
                    , emittedModelPath = modelPath
                    , emittedListingPath = listingPath
                    , emittedSourceMapPath = sourceMapPath
                    , emittedRuntimeConfigPath = runtimeConfig
                    }
              )

findEmitterProject :: IO (Either [FilePath] FilePath)
findEmitterProject = do
  configured <- lookupEnv "HSNET_CIL_EMITTER_PROJECT"
  let candidates =
        maybe [] pure configured
          ++ [ "tools" </> "HsNet.CilEmitter" </> "HsNet.CilEmitter.csproj"
             , "haskell2net" </> "tools" </> "HsNet.CilEmitter" </> "HsNet.CilEmitter.csproj"
             ]
  existing <- mapM (\path -> do exists <- doesFileExist path; pure (path, exists)) candidates
  pure $ maybe (Left candidates) Right (fst <$> find snd existing)

encodeSourceMap :: AssemblyDef -> LazyByteString.ByteString
encodeSourceMap assembly =
  encode
    ( object
        [ "assembly" .= assemblyName assembly
        , "methods"
            .= [ object
                   [ "type" .= (typeNamespace typeDef <> "." <> typeName typeDef)
                   , "method" .= methodName method
                   , "entries" .= map sourceEntry (methodSourceMap method)
                   ]
               | typeDef <- assemblyTypes assembly
               , method <- typeMethods typeDef
               ]
        ]
    )
  where
    sourceEntry entry =
      object
        [ "instruction" .= sourceMapInstruction entry
        , "file" .= sourceMapFile entry
        , "startLine" .= sourceMapStartLine entry
        , "startColumn" .= sourceMapStartColumn entry
        , "endLine" .= sourceMapEndLine entry
        , "endColumn" .= sourceMapEndColumn entry
        ]

runtimeConfigJson :: LazyByteString.ByteString
runtimeConfigJson =
  encode
    ( object
        [ "runtimeOptions"
            .= object
              [ "tfm" .= ("net10.0" :: String)
              , "rollForward" .= ("LatestMajor" :: String)
              , "framework"
                  .= object
                    [ "name" .= ("Microsoft.NETCore.App" :: String)
                    , "version" .= ("10.0.0" :: String)
                    ]
              ]
        ]
    )
