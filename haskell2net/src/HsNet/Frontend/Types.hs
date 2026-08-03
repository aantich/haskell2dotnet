module HsNet.Frontend.Types
  ( BinderInfo (..)
  , CompileRequest (..)
  , CompileResult (..)
  , DataConInfo (..)
  , DependencyInfo (..)
  , ModuleCapture (..)
  , ModuleIdentity (..)
  , TyConInfo (..)
  , defaultCompileRequest
  , renderModuleCapture
  ) where

import Data.List (intercalate)
import HsNet.IR (HsPackage)
import HsNet.IR.Validate (ValidationError)

data ModuleIdentity = ModuleIdentity
  { moduleUnitId :: String
  , moduleName :: String
  }
  deriving (Eq, Ord, Read, Show)

data DependencyInfo = DependencyInfo
  { dependencyModule :: String
  , dependencyPackage :: Maybe String
  , dependencyIsSource :: Bool
  }
  deriving (Eq, Ord, Read, Show)

data BinderInfo = BinderInfo
  { binderName :: String
  , binderStableName :: String
  , binderDefiningModule :: Maybe ModuleIdentity
  , binderSourceSpan :: String
  , binderType :: String
  , binderIsTopLevel :: Bool
  }
  deriving (Eq, Ord, Read, Show)

data DataConInfo = DataConInfo
  { dataConName :: String
  , dataConSourceSpan :: String
  }
  deriving (Eq, Ord, Read, Show)

data TyConInfo = TyConInfo
  { tyConName :: String
  , tyConSourceSpan :: String
  , tyConDataCons :: [DataConInfo]
  }
  deriving (Eq, Ord, Read, Show)

data ModuleCapture = ModuleCapture
  { captureIdentity :: ModuleIdentity
  , captureSourcePath :: FilePath
  , captureSourceKind :: String
  , captureDependencies :: [DependencyInfo]
  , captureBinders :: [BinderInfo]
  , captureTyCons :: [TyConInfo]
  , capturePrimOps :: [String]
  , captureStg :: String
  }
  deriving (Eq, Read, Show)

data CompileRequest = CompileRequest
  { compileTargets :: [FilePath]
  , compileOutputDir :: FilePath
  , compileIncludePaths :: [FilePath]
  , compilePackageDatabases :: [FilePath]
  , compilePackageNames :: [String]
  , compileUnitId :: Maybe String
  , compileDumpHsNet :: Bool
  , compileForceRecomp :: Bool
  }
  deriving (Eq, Read, Show)

data CompileResult = CompileResult
  { compileSucceeded :: Bool
  , compiledModules :: [ModuleCapture]
  , compiledPackage :: Maybe HsPackage
  , compileValidationErrors :: [ValidationError]
  }
  deriving (Eq, Read, Show)

defaultCompileRequest :: [FilePath] -> CompileRequest
defaultCompileRequest targets =
  CompileRequest
    { compileTargets = targets
    , compileOutputDir = ".hsnet"
    , compileIncludePaths = []
    , compilePackageDatabases = []
    , compilePackageNames = []
    , compileUnitId = Nothing
    , compileDumpHsNet = False
    , compileForceRecomp = False
    }

renderModuleCapture :: ModuleCapture -> String
renderModuleCapture capture =
  unlines
    [ "HsNet capture version: 1"
    , "module: " ++ renderIdentity (captureIdentity capture)
    , "source: " ++ captureSourcePath capture
    , "source-kind: " ++ captureSourceKind capture
    , "dependencies: " ++ renderList renderDependency (captureDependencies capture)
    , "binders: " ++ renderList renderBinder (captureBinders capture)
    , "tycons: " ++ renderList renderTyCon (captureTyCons capture)
    , "primops: " ++ renderList id (capturePrimOps capture)
    , "stg:"
    , captureStg capture
    ]
  where
    renderIdentity identity = moduleUnitId identity ++ ":" ++ moduleName identity
    renderDependency dependency =
      (if dependencyIsSource dependency then "SOURCE " else "")
        ++ maybe "" (++ ":") (dependencyPackage dependency)
        ++ dependencyModule dependency
    renderBinder binder =
      binderStableName binder
        ++ " | "
        ++ binderSourceSpan binder
        ++ " | "
        ++ binderType binder
        ++ if binderIsTopLevel binder then " | top-level" else " | local"
    renderTyCon tyCon =
      tyConName tyCon
        ++ " | "
        ++ tyConSourceSpan tyCon
        ++ " | constructors="
        ++ intercalate "," (map dataConName (tyConDataCons tyCon))
    renderList renderItem values = "[" ++ intercalate "; " (map renderItem values) ++ "]"
