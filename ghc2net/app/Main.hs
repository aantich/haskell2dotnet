{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import GHC
import GHC.Paths (libdir)

import GHC.Driver.Session
import GHC.Utils.Outputable
import GHC.Driver.Env
import GHC.Driver.Ppr (showPprUnsafe)
import GHC.Driver.Backend (ncgBackend)
import GHC.CoreToStg.Prep (corePrepPgm)
import GHC.CoreToStg (coreToStg)
import GHC.Stg.Pipeline (stg2stg)
import GHC.Core.Opt.Pipeline (core2core)

import GHC.Core
import GHC.Stg.Syntax
import GHC.Driver.Ppr (showSDocUnsafe)
import GHC.Core.TyCon

import GHC.Types.Var
import GHC.Types.Name (nameStableString)
import GHC.Types.Id.Info
import GHC.Unit.Module.ModGuts (mg_binds, mg_tcs, mg_inst_env)

import GHC.Driver.Config.CoreToStg.Prep (initCorePrepConfig, initCorePrepPgmConfig)
import GHC.Driver.Config.CoreToStg (initCoreToStgOpts)
import GHC.Driver.Config.Stg.Pipeline (initStgPipelineOpts)

import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Types.SourceFile (HscSource(..))

import Control.Monad.Trans
import Control.Monad (forM, when)

import Compiler
import CSharpGen (csharpExternalStubs, irToText)
import ILGen (generateILFile)
import JSGen (irToJS, generateJSFile)

import Control.Monad.State
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, makeAbsolute)
import System.FilePath (takeDirectory, takeFileName, (</>), takeExtension)
import GHC.Data.StringBuffer ()
import GHC.Types.SrcLoc (noLoc, GenLocated(..))
import GHC.Driver.Plugins (StaticPlugin(..), PluginWithArgs(..), Plugins(..))
import GHC.Driver.Env.Types (hsc_plugins, Hsc)
import GHC.Driver.Hooks (Hooks(..))
import BasePlugin (baseSourcePlugin)
import Language.Haskell.Syntax.Decls (ForeignDecl(..))
import GHC.Types.ForeignStubs (ForeignStubs(..))
import GHC.Data.OrdList (OrdList, toOL)
import GHC.Core (Expr(..))
import GHC.HsToCore.Types (DsM)
import GHC.Hs.Extension (GhcTc)

banner :: MonadIO m => String -> m ()
banner msg = liftIO $ putStrLn (
  (replicate (fromIntegral n) '=')
  ++
  msg
  ++
  (replicate (fromIntegral n) '=')
  )
  where
    n = (76 - length msg) `div` 2

-- | Compile a single module through GHC pipeline down to STG bindings.
-- Also returns all TyCons from the module (for generating class selectors and constructor wrappers).
compileModuleToSTG :: HscEnv -> DynFlags -> Logger -> ModSummary -> Ghc ([CgStgTopBinding], [TyCon])
compileModuleToSTG env' dflags' logger modSum = do
    let modName = showGhc (ms_mod modSum)
    liftIO $ putStrLn $ "  Compiling module: " ++ modName

    pmod <- parseModule modSum
    tmod <- typecheckModule pmod
    dmod <- desugarModule tmod
    let coreMod = coreModule dmod
    let mod   = ms_mod modSum
    let loc   = ms_location modSum

    -- run core2core passes
    guts' <- liftIO $ core2core env' coreMod
    let core' = mg_binds guts'
    let allTcs = mg_tcs guts'
    -- Include both data TyCons AND class TyCons so corePrepPgm generates
    -- constructor workers and dict constructor wrappers
    let tcs   = filter (\tc -> isDataTyCon tc || isClassTyCon tc) allTcs

    -- core prep
    corePrepCfg <- liftIO $ initCorePrepConfig env'
    let corePrepPgmCfg = initCorePrepPgmConfig dflags' []
    prep <- liftIO $ corePrepPgm logger corePrepCfg corePrepPgmCfg mod loc core' tcs

    -- compiling to stg
    let coreToStgOpts = initCoreToStgOpts dflags'
    let (stg, _, _) = coreToStg coreToStgOpts mod loc prep

    -- stg2stg optimization passes
    let stgPipelineOpts = initStgPipelineOpts dflags' False
    (stg_binds, _) <- liftIO $ stg2stg logger [] stgPipelineOpts mod stg

    return (stg_binds, allTcs)

data CompileOptions = CompileOptions
    { optTargetFile :: FilePath
    , optImportDirs :: [FilePath]
    , optDumpCSharp :: Bool
    }

-- | Resolve command-line arguments into target/imports plus debug output flags.
-- Usage:
--   hsdotnet-exe                       -- compiles Example.hs (legacy)
--   hsdotnet-exe path/to/project/      -- compiles Main.hs in that directory
--   hsdotnet-exe path/to/Main.hs       -- compiles that file, adds its dir to imports
--   hsdotnet-exe -i path/to/project/ path/to/Main.hs  -- explicit import dir + file
--   hsdotnet-exe --dump-csharp ...     -- also print generated C# bindings to stdout
resolveTarget :: IO CompileOptions
resolveTarget = do
    args <- getArgs
    let dumpCSharp = "--dump-csharp" `elem` args || "--verbose" `elem` args
        positional = filter (`notElem` ["--dump-csharp", "--verbose"]) args
    case positional of
        [] -> return $ CompileOptions "Example.hs" [] dumpCSharp
        ["-i", idir, mainFile] -> do
            absDir <- makeAbsolute idir
            return $ CompileOptions mainFile [absDir] dumpCSharp
        [path] -> do
            isDir <- doesDirectoryExist path
            if isDir
                then do
                    absDir <- makeAbsolute path
                    let mainFile = absDir </> "Main.hs"
                    exists <- doesFileExist mainFile
                    if exists
                        then return $ CompileOptions mainFile [absDir] dumpCSharp
                        else error $ "No Main.hs found in " ++ path
                else do
                    -- It's a file
                    absFile <- makeAbsolute path
                    let dir = takeDirectory absFile
                    return $ CompileOptions absFile [dir] dumpCSharp
        _ -> error "Usage: hsdotnet-exe [--dump-csharp] [project-dir | Main.hs | -i import-dir Main.hs]"

main :: IO ()
main = do
    opts <- resolveTarget
    let targetFile = optTargetFile opts
        extraImportDirs = optImportDirs opts
    putStrLn $ "Compiling: " ++ targetFile
    putStrLn $ "Import dirs: " ++ show extraImportDirs

    runGhc (Just libdir) $ do
        env <- getSession
        dflags <- getSessionDynFlags

        -- Set ALL flags before loading: backend, optimizations, import paths
        let dflags1 = dflags { backend = ncgBackend, ghcLink = LinkInMemory }
        let dflags2 = foldl (\acc flag -> gopt_set acc flag) dflags1
                [Opt_StgCSE, Opt_DoEtaReduction, Opt_CallArity, Opt_StgStats]
        -- Layer 1: CPP include paths — let #include directives resolve naturally
        -- from GHC's installed header files (MachDeps.h, HsBaseConfig.h, etc.)
        let rtsInclude  = libdir ++ "/aarch64-osx-ghc-9.6.7/rts-1.0.2/include"
            baseInclude = libdir ++ "/aarch64-osx-ghc-9.6.7/base-4.18.3.0/include"
        let ghcFlags =
              [ -- CPP include paths for #include "MachDeps.h", "HsBaseConfig.h", "CTypes.h"
                noLoc "-optP", noLoc ("-I" ++ rtsInclude)
              , noLoc "-optP", noLoc ("-I" ++ baseInclude)
              , noLoc "-optP", noLoc "-Ibaselib/include"
              -- Suppress CPP macro-redefined warnings
              , noLoc "-optP", noLoc "-Wno-macro-redefined"
              -- Essential -D defines for files that use CPP without #include
              , noLoc "-optP", noLoc "-DWORD_SIZE_IN_BITS=64"
              , noLoc "-optP", noLoc "-DSIZEOF_HSWORD=8"
              , noLoc "-optP", noLoc "-DSIZEOF_HSINT=8"
              , noLoc "-optP", noLoc "-DSIZEOF_HSPTR=8"
              , noLoc "-optP", noLoc "-DMIN_VERSION_base(a,b,c)=1"
              -- Package setup: our home package IS base
              , noLoc "-hide-all-packages"
              , noLoc "-package", noLoc "ghc-prim"
              , noLoc "-package", noLoc "ghc-bignum"
              , noLoc "-this-unit-id", noLoc "base"
              , noLoc "-O0", noLoc "-v1"
              ]
        (dflags3, _, _) <- parseDynamicFlags (hsc_logger env) dflags2 ghcFlags
        let dflags' = dflags3 { importPaths = importPaths dflags3 ++ ["baselib/src", "bindings"] ++ extraImportDirs }
        setSessionDynFlags dflags'

        -- Register our source plugin (converts SOURCE imports to regular)
        -- and dsForeignsHook (replaces foreign imports with self-recursive stubs)
        env0 <- getSession
        let plugins0 = hsc_plugins env0
            ourStaticPlugin = StaticPlugin (PluginWithArgs baseSourcePlugin [])
            plugins1 = plugins0 { staticPlugins = ourStaticPlugin : staticPlugins plugins0 }
            -- Hook: replace foreign import desugaring with self-recursive stubs
            hooks0 = hsc_hooks env0
            hooks1 = hooks0 { dsForeignsHook = Just stubForeignImports }
        setSession (env0 { hsc_plugins = plugins1, hsc_hooks = hooks1 })

        target <- guessTarget targetFile Nothing Nothing
        addTarget target
        load LoadAllTargets

        env' <- getSession
        let logger = hsc_logger env'

        -- Get module graph and filter to home-package .hs modules
        modGraph <- getModuleGraph
        let allSummaries = mgModSummaries modGraph
        let homeSummaries = filter (\ms -> ms_hsc_src ms == HsSrcFile) allSummaries

        liftIO $ banner "Multi-Module Compilation"
        liftIO $ putStrLn $ "Found " ++ show (length homeSummaries) ++ " home module(s)"

        -- Compile each module to STG and concatenate all bindings + TyCons
        results <- forM homeSummaries $ \modSum ->
            compileModuleToSTG env' dflags' logger modSum
        let allStgBinds = concatMap fst results
        let allTyCons   = concatMap snd results

        -- Generate class method selectors and constructor wrappers from TyCon metadata
        let classSelectors = generateClassSelectors allTyCons
        let conWrappers    = generateConWrappers allTyCons
        let syntheticIR    = classSelectors ++ conWrappers
        liftIO $ putStrLn $ "Generated " ++ show (length classSelectors) ++ " class selectors, "
                         ++ show (length conWrappers) ++ " constructor wrappers"

        -- Build IR once, apply dead code elimination, then pass to all backends
        let fullIR = stgToIR allStgBinds ++ syntheticIR
        let trimmedIR = eliminateDeadCode fullIR
        liftIO $ putStrLn $ "DCE: " ++ show (length fullIR) ++ " -> "
                          ++ show (length trimmedIR) ++ " bindings"

        let csLines = irToText trimmedIR
        liftIO $ when (optDumpCSharp opts) $ do
            banner "OUR STG COMPILATION"
            mapM_ putStrLn csLines

        liftIO $ createDirectoryIfMissing True "output"

        -- Write generated C# to file for end-to-end testing
        let csFile = generateCSharpFile csLines
        liftIO $ writeFile "output/Generated.cs" csFile
        liftIO $ putStrLn "\n=== Written to output/Generated.cs ==="

        -- IL backend: generate .il file alongside .cs
        let ilText = generateILFile trimmedIR
        liftIO $ writeFile "output/Generated.il" ilText
        liftIO $ putStrLn "=== Written to output/Generated.il ==="

        -- JS backend: generate .mjs file
        let jsLines2 = irToJS trimmedIR
        let jsText = generateJSFile jsLines2
        liftIO $ writeFile "output/generated.mjs" jsText
        liftIO $ putStrLn "=== Written to output/generated.mjs ==="


-- | Wrap generated C# lines in a proper C# class with using/namespace
-- The main binding is module-qualified (e.g., ExampleDotmain), so we search for it.
generateCSharpFile :: [String] -> String
generateCSharpFile csLines = unlines $
    [ "// Auto-generated by hsdotnet compiler"
    , "using System;"
    , "using SuperstringSolutions.HSNet.STG;"
    , ""
    , "namespace HsGenerated"
    , "{"
    , "    public static class Module"
    , "    {"
    ] ++
    csharpExternalStubs csLines ++
    [ ""
    , "        // --- Compiled bindings ---"
    ] ++
    map (\l -> "        public static CLOSURE " ++ l) csLines ++
    [ ""
    , "        public static void Main(string[] args)"
    , "        {"
    , "            STG.RunMain(Module." ++ findMainName csLines ++ ");"
    , "        }"
    , "    }"
    , "}"
    ]

-- | Find the main binding name in generated code lines.
-- Looks for a binding ending in "main" (module-qualified, e.g., "ExampleDotmain").
findMainName :: [String] -> String
findMainName [] = "main"  -- fallback
findMainName (l:ls) =
    let name = takeWhile (/= ' ') l
    in if endsWith "main" name then name else findMainName ls
    where endsWith suffix s = drop (length s - length suffix) s == suffix

-- Mapping Core
processBind :: CoreBind -> String
processBind (NonRec b ex) = showGhc b ++ " =\n" ++ showExpr ex
processBind (Rec exs)     = "Recursive "

showExpr (Var v) = showGhc v
showExpr (Lit l) = "Literal " ++ showGhc l
showExpr (App ex arg) = "App [" ++ showExpr ex ++ "(" ++ showExpr arg ++ ")" ++ "]"
showExpr (Lam v ex) = "\\" ++ showGhc v ++ " . " ++ showExpr ex
showExpr (Let b ex) = "Let: " ++ processBind b ++ " = " ++ showExpr ex
showExpr (Case ex b tp alts) = "Case: " ++ showExpr ex ++ " var: " ++ showGhc b ++ ":"
    ++ showGhc tp ++ (foldl (\acc a -> acc ++ showAlt a) "" alts)
showExpr e@(Cast ex coer) = "Cast: " ++ showGhc e
showExpr (Type t) = "Type: " ++ showGhc t
showExpr (Tick tick ex) = "Tick: " ++ showExpr ex
showExpr e@(Coercion coerc) = "Coercion: " ++ showGhc e

-- showing Alts (changed from tuple to Alt constructor in 9.6)
showAlt (Alt con vars ex) = showGhc con ++ " vars: " ++ showGhc vars ++ "-->" ++ showExpr ex ++ "\n"

-- | Hook: replace foreign imports with self-recursive Core bindings.
-- Each `foreign import ccall "foo" c_foo :: T` becomes `c_foo = c_foo` in Core.
-- These are NOINLINE self-recursive stubs dispatched by knownFunction at code gen.
stubForeignImports :: [LForeignDecl GhcTc] -> DsM (ForeignStubs, OrdList (Var, Expr Var))
stubForeignImports decls = return (NoStubs, toOL binds)
  where
    binds = [ (id, Var id) | L _ (ForeignImport { fd_name = L _ id }) <- decls ]
