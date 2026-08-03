{-# LANGUAGE LambdaCase #-}

module HsNet.Frontend.GHC
  ( compileWithGhc
  ) where

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import GHC hiding (moduleName, tyConDataCons)
import qualified GHC.Core.DataCon as GhcDataCon
import GHC.Core.TyCon (TyCon)
import qualified GHC.Core.TyCon as GhcTyCon
import GHC.Driver.Env (hsc_hooks, hsc_logger, hsc_tmpfs, hsc_unit_env)
import GHC.Driver.Hooks (Hooks (stgToCmmHook))
import GHC.Driver.Session (DynFlags, initSDocContext)
import GHC.Paths (libdir)
import GHC.Stg.Syntax
import GHC.StgToCmm (codeGen)
import GHC.StgToCmm.Config (StgToCmmConfig (stgToCmmThisModule))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name
  ( isExternalName
  , nameModule_maybe
  , nameSrcSpan
  , nameStableString
  , nameUnique
  )
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Unique (getKey)
import GHC.Unit.Module (Module)
import qualified GHC.Unit.Module as GhcModule
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModSummary
  ( ModSummary
  , msHsFilePath
  , ms_hs_hash
  , ms_hsc_src
  , ms_mod
  , ms_srcimps
  , ms_textual_imps
  )
import GHC.Unit.Types (unitIdString)
import GHC.Unit.Env (ue_setUnitDbs)
import GHC.Utils.Logger (Logger)
import GHC.Utils.Outputable
  ( Outputable (ppr)
  , SDoc
  , defaultUserStyle
  , renderWithContext
  )
import HsNet.Frontend.Types
import HsNet.IR
import HsNet.IR.Lower (lowerModule, lowerTypeConstructor, symbolFromName)
import HsNet.IR.Pretty (prettyPackage)
import HsNet.IR.Validate (validatePackage)
import HsNet.Package.Manifest (encodeManifest, manifestFromPackage)
import HsNet.Target (dotNetCil64, hsNetAbiVersion)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)

data ModuleBase = ModuleBase
  { baseSourcePath :: FilePath
  , baseSourceKind :: String
  , baseSourceFingerprint :: Text.Text
  , baseDependencies :: [DependencyInfo]
  , baseIrDependencies :: [HsModuleDependency]
  }

compileWithGhc :: CompileRequest -> IO CompileResult
compileWithGhc request = do
  createDirectoryIfMissing True (compileOutputDir request)
  capturesRef <- newIORef Map.empty
  irModulesRef <- newIORef Map.empty
  basesRef <- newIORef Map.empty
  succeeded <- runGhc (Just libdir) $ do
    initialFlags <- getSessionDynFlags
    logger <- getLogger
    configuredFlags <- configureDynFlags logger request initialFlags
    initialEnv <- getSession
    let resetEnv = initialEnv {hsc_unit_env = ue_setUnitDbs Nothing (hsc_unit_env initialEnv)}
    setSession resetEnv
    _ <- setSessionDynFlags configuredFlags

    env <- getSession
    let hooks = hsc_hooks env
        hook = captureStgHook configuredFlags capturesRef irModulesRef basesRef (hsc_logger env) (hsc_tmpfs env)
    setSession env {hsc_hooks = hooks {stgToCmmHook = Just hook}}

    targets <- mapM (\target -> guessTarget target Nothing Nothing) (compileTargets request)
    setTargets targets
    graph <- depanal [] False
    liftIO $ writeIORef basesRef (moduleBases configuredFlags (mgModSummaries graph))
    loadResult <- load LoadAllTargets
    case loadResult of
      Succeeded -> forM_ (mgModSummaries graph) $ \summary -> do
        moduleInfo <- getModuleInfo (ms_mod summary)
        let exports = maybe [] (mapMaybe symbolFromName . modInfoExports) moduleInfo
            interfaceDataTypes =
              maybe
                []
                (mapMaybe (\case ATyCon tyCon -> lowerTypeConstructor dotNetCil64 configuredFlags tyCon; _ -> Nothing) . modInfoTyThings)
                moduleInfo
            identity = identityFromModule (ms_mod summary)
        liftIO $
          modifyIORef'
            irModulesRef
            ( Map.adjust
                (\hsModule -> hsModule {hsModuleExports = exports, hsModuleDataTypes = mergeDataTypes interfaceDataTypes (hsModuleDataTypes hsModule)})
                identity
            )
      Failed -> pure ()
    pure loadResult

  captures <- Map.elems <$> readIORef capturesRef
  irModules <- Map.elems <$> readIORef irModulesRef
  let hsPackage = case irModules of
        [] -> Nothing
        firstModule : _ ->
          Just
            HsPackage
              { hsPackageUnit = hsModuleUnit firstModule
              , hsPackageAbiVersion = hsNetAbiVersion
              , hsPackageTarget = dotNetCil64
              , hsPackageModules = irModules
              }
      validationErrors = maybe [] validatePackage hsPackage
  if compileDumpHsNet request
    then do
      writeCaptureArtifacts (compileOutputDir request) captures
      mapM_ (writePackageArtifacts (compileOutputDir request)) hsPackage
    else pure ()
  pure
    CompileResult
      { compileSucceeded = successFlag succeeded && null validationErrors
      , compiledModules = captures
      , compiledPackage = hsPackage
      , compileValidationErrors = validationErrors
      }
  where
    successFlag Succeeded = True
    successFlag Failed = False

configureDynFlags :: Logger -> CompileRequest -> DynFlags -> Ghc DynFlags
configureDynFlags logger request flags = do
  (configured, leftovers, _warnings) <- parseDynamicFlags logger flags (map noLoc options)
  case leftovers of
    [] -> pure configured
    unknown -> liftIO $ ioError (userError ("unrecognized GHC options: " ++ unwords (map unLoc unknown)))
  where
    output = compileOutputDir request
    includeFlags = map ("-i" ++) (compileIncludePaths request)
    packageDatabaseFlags =
      (if null (compilePackageDatabases request) then [] else ["-package-env", "-"])
        ++ concatMap (\path -> ["-package-db", path]) (compilePackageDatabases request)
    packageFlags = concatMap (\packageName -> ["-package", packageName]) (compilePackageNames request)
    unitFlags = maybe [] (\unitId -> ["-this-unit-id", unitId]) (compileUnitId request)
    forceFlags = ["-fforce-recomp" | compileForceRecomp request]
    options =
      [ "-O0"
      , "-odir", output
      , "-hidir", output
      , "-stubdir", output
      , "-no-link"
      ]
        ++ includeFlags
        ++ packageDatabaseFlags
        ++ packageFlags
        ++ unitFlags
        ++ forceFlags

moduleBases :: DynFlags -> [ModSummary] -> Map.Map ModuleIdentity ModuleBase
moduleBases flags summaries = Map.fromListWith preferSource (map toEntry summaries)
  where
    homeModules = Set.fromList (map (GhcModule.moduleNameString . GhcModule.moduleName . ms_mod) summaries)
    preferSource first second
      | baseSourceKind first == "HsSrcFile" = first
      | otherwise = second
    toEntry summary =
      ( identityFromModule (ms_mod summary)
      , ModuleBase
          { baseSourcePath = msHsFilePath summary
          , baseSourceKind = show (ms_hsc_src summary)
          , baseSourceFingerprint = Text.pack (show (ms_hs_hash summary))
          , baseDependencies = dependencies summary
          , baseIrDependencies = irDependencies summary
          }
      )
    dependencies summary =
      map (toDependency False) (ms_textual_imps summary)
        ++ map (toDependency True) (ms_srcimps summary)
    toDependency isSource (packageQualifier, locatedName) =
      let renderedPackage = render flags packageQualifier
       in DependencyInfo
            { dependencyModule = GhcModule.moduleNameString (unLoc locatedName)
            , dependencyPackage = if null renderedPackage then Nothing else Just renderedPackage
            , dependencyIsSource = isSource
            }
    irDependencies summary =
      map (toIrDependency summary False) (ms_textual_imps summary)
        ++ map (toIrDependency summary True) (ms_srcimps summary)
    toIrDependency summary isSource (_, locatedName) =
      let dependencyName = GhcModule.moduleNameString (unLoc locatedName)
          currentUnit = HsUnitId (Text.pack (unitIdString (GhcModule.moduleUnitId (ms_mod summary))))
       in HsModuleDependency
            { moduleDependencyUnit = if dependencyName `Set.member` homeModules then Just currentUnit else Nothing
            , moduleDependencyName = HsModuleName (Text.pack dependencyName)
            , moduleDependencyIsSource = isSource
            }

captureStgHook flags capturesRef irModulesRef basesRef logger tmpfs config infoTables tyCons costCentres bindings hpcInfo = do
  liftIO $ do
    bases <- readIORef basesRef
    let identity = identityFromModule (stgToCmmThisModule config)
        base = Map.findWithDefault (ModuleBase "<unknown>" "HsSrcFile" "unknown" [] []) identity bases
        capture =
          ModuleCapture
            { captureIdentity = identity
            , captureSourcePath = baseSourcePath base
            , captureSourceKind = baseSourceKind base
            , captureDependencies = baseDependencies base
            , captureBinders = map (binderInfo flags) (collectBinders bindings)
            , captureTyCons = map (tyConInfo flags) tyCons
            , capturePrimOps = sort . nub $ map (render flags) (collectPrimOps bindings)
            , captureStg = renderDoc flags (pprStgTopBindings (StgPprOpts False) bindings)
            }
        irModule =
          lowerModule
            dotNetCil64
            flags
            (stgToCmmThisModule config)
            (baseSourcePath base)
            (baseSourceFingerprint base)
            (baseIrDependencies base)
            tyCons
            bindings
    modifyIORef' capturesRef (Map.insert identity capture)
    modifyIORef' irModulesRef (Map.insert identity irModule)
  codeGen logger tmpfs config infoTables tyCons costCentres bindings hpcInfo

identityFromModule :: Module -> ModuleIdentity
identityFromModule ghcModule =
  ModuleIdentity
    { moduleUnitId = unitIdString (GhcModule.moduleUnitId ghcModule)
    , moduleName = GhcModule.moduleNameString (GhcModule.moduleName ghcModule)
    }

binderInfo :: DynFlags -> (Bool, Id) -> BinderInfo
binderInfo flags (isTopLevel, identifier) =
  BinderInfo
    { binderName = render flags name
    , binderStableName = stableName name
    , binderDefiningModule = identityFromModule <$> nameModule_maybe name
    , binderSourceSpan = render flags (nameSrcSpan name)
    , binderType = render flags (idType identifier)
    , binderIsTopLevel = isTopLevel
    }
  where
    name = idName identifier
    stableName value
      | isExternalName value = nameStableString value
      | otherwise = render flags value ++ "#" ++ show (getKey (nameUnique value))

tyConInfo :: DynFlags -> TyCon -> TyConInfo
tyConInfo flags tyCon =
  TyConInfo
    { tyConName = render flags name
    , tyConSourceSpan = render flags (nameSrcSpan name)
    , tyConDataCons = map dataConInfo (GhcTyCon.tyConDataCons tyCon)
    }
  where
    name = GhcTyCon.tyConName tyCon
    dataConInfo dataCon =
      let conName = GhcDataCon.dataConName dataCon
       in DataConInfo
            { dataConName = render flags conName
            , dataConSourceSpan = render flags (nameSrcSpan conName)
            }

collectBinders :: [CgStgTopBinding] -> [(Bool, Id)]
collectBinders = concatMap topBinding
  where
    topBinding (StgTopLifted binding) = bindingBinders True binding
    topBinding (StgTopStringLit identifier _) = [(True, identifier)]

    bindingBinders isTopLevel (StgNonRec identifier rhs) =
      (isTopLevel, identifier) : rhsBinders rhs
    bindingBinders isTopLevel (StgRec pairs) =
      map ((,) isTopLevel . fst) pairs ++ concatMap (rhsBinders . snd) pairs

    rhsBinders (StgRhsClosure _ _ _ arguments expression) =
      map ((,) False) arguments ++ expressionBinders expression
    rhsBinders StgRhsCon {} = []

    expressionBinders = \case
      StgApp {} -> []
      StgLit {} -> []
      StgConApp {} -> []
      StgOpApp {} -> []
      StgCase scrutinee identifier _ alternatives ->
        (False, identifier) : expressionBinders scrutinee ++ concatMap alternativeBinders alternatives
      StgLet _ binding body -> bindingBinders False binding ++ expressionBinders body
      StgLetNoEscape _ binding body -> bindingBinders False binding ++ expressionBinders body
      StgTick _ expression -> expressionBinders expression

    alternativeBinders (GenStgAlt _ identifiers expression) =
      map ((,) False) identifiers ++ expressionBinders expression

collectPrimOps :: [CgStgTopBinding] -> [StgOp]
collectPrimOps = concatMap topBinding
  where
    topBinding (StgTopLifted binding) = bindingOps binding
    topBinding StgTopStringLit {} = []

    bindingOps (StgNonRec _ rhs) = rhsOps rhs
    bindingOps (StgRec pairs) = concatMap (rhsOps . snd) pairs

    rhsOps (StgRhsClosure _ _ _ _ expression) = expressionOps expression
    rhsOps StgRhsCon {} = []

    expressionOps = \case
      StgApp {} -> []
      StgLit {} -> []
      StgConApp {} -> []
      StgOpApp operation _ _ -> [operation]
      StgCase scrutinee _ _ alternatives ->
        expressionOps scrutinee ++ concatMap alternativeOps alternatives
      StgLet _ binding body -> bindingOps binding ++ expressionOps body
      StgLetNoEscape _ binding body -> bindingOps binding ++ expressionOps body
      StgTick _ expression -> expressionOps expression

    alternativeOps (GenStgAlt _ _ expression) = expressionOps expression

render :: Outputable value => DynFlags -> value -> String
render flags = renderDoc flags . ppr

renderDoc :: DynFlags -> SDoc -> String
renderDoc flags = renderWithContext (initSDocContext flags defaultUserStyle)

writeCaptureArtifacts :: FilePath -> [ModuleCapture] -> IO ()
writeCaptureArtifacts output captures = forM_ captures $ \capture -> do
  let identity = captureIdentity capture
      unitDirectory = output </> sanitize (moduleUnitId identity)
      artifactPath = unitDirectory </> modulePath (moduleName identity) ++ ".hsnet"
  createDirectoryIfMissing True (takeDirectory artifactPath)
  writeFile artifactPath (renderModuleCapture capture)
  where
    modulePath = map (\character -> if character == '.' then '/' else character)
    sanitize = map (\character -> if character `elem` ("/\\:" :: String) then '_' else character)

writePackageArtifacts :: FilePath -> HsPackage -> IO ()
writePackageArtifacts output hsPackage = do
  TextIO.writeFile (output </> "package.hsnet-ir") (prettyPackage hsPackage)
  LazyByteString.writeFile
    (output </> "package.hsnet-manifest.json")
    (encodeManifest (manifestFromPackage hsPackage))

mergeDataTypes :: [HsDataType] -> [HsDataType] -> [HsDataType]
mergeDataTypes preferred fallback =
  Map.elems
    ( Map.union
        (Map.fromList [(dataTypeSymbol dataType, dataType) | dataType <- preferred])
        (Map.fromList [(dataTypeSymbol dataType, dataType) | dataType <- fallback])
    )
