{-# LANGUAGE LambdaCase #-}

module Phase5 (runPhase5Tests) where

import Data.List (isInfixOf)
import qualified Data.Text as Text
import HsNet.IR
import HsNet.Package.Build
import HsNet.Package.Database
import HsNet.Package.Manifest
import HsNet.Project
import HsNet.Target
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getTemporaryDirectory
  , removePathForcibly
  )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)

runPhase5Tests :: IO ()
runPhase5Tests = do
  root <- freshRoot
  let sourceA = root </> "source-a"
  createDirectoryIfMissing True sourceA
  writeFile (sourceA </> "PackageA.hs") "source is deliberately removed after package A"

  artifactA <- build root [] packageA Nothing [] False
  removePathForcibly sourceA
  sourceStillExists <- doesDirectoryExist sourceA
  assertEqual "package A source removal" False sourceStillExists

  artifactB <- build root [artifactA] packageB Nothing [] False
  artifactApp <- build root [artifactB] applicationPackage (Just (top applicationUnit applicationModule "main")) [] False

  let appDirectory = takeDirectory (packageArtifactAssemblyPath artifactApp)
  copyFile (packageArtifactAssemblyPath artifactA) (appDirectory </> "package_a.dll")
  copyFile (packageArtifactAssemblyPath artifactB) (appDirectory </> "package_b.dll")
  (runExit, runOutput, runError) <- readProcessWithExitCode "dotnet" [packageArtifactAssemblyPath artifactApp] ""
  assertEqual ("three-package application failed: " ++ runError) ExitSuccess runExit
  assertEqual "three-package output" "42\n42\n42\n" runOutput

  inspectDirectReferences artifactA artifactB artifactApp
  testManifestCompatibility artifactA artifactB
  testPackageDatabase root artifactA artifactB artifactApp
  testProjectBuild root

build
  :: FilePath
  -> [PackageArtifact]
  -> HsPackage
  -> Maybe BinderId
  -> [HsValue]
  -> Bool
  -> IO PackageArtifact
build root dependencies package entry arguments printResult = do
  result <-
    buildPackageArtifact
      PackageBuildRequest
        { packageBuildPackage = package
        , packageBuildDependencies = dependencies
        , packageBuildOutputRoot = root </> "artifacts"
        , packageBuildMode = ReleaseBuild
        , packageBuildInterfaceDirectories = []
        , packageBuildEntryPoint = entry
        , packageBuildEntryArguments = arguments
        , packageBuildPrintResult = printResult
        }
  case result of
    Left failure -> error ("Phase 5 package build failed: " ++ show failure)
    Right artifact -> pure artifact

inspectDirectReferences :: PackageArtifact -> PackageArtifact -> PackageArtifact -> IO ()
inspectDirectReferences artifactA artifactB artifactApp = do
  let inspector = "tools" </> "HsNet.CilEmitter" </> "bin" </> "Release" </> "net10.0" </> "HsNet.CilEmitter.dll"
  (bExit, bOutput, bError) <- readProcessWithExitCode "dotnet" [inspector, "inspect", packageArtifactAssemblyPath artifactB] ""
  assertEqual ("package B metadata inspection failed: " ++ bError) ExitSuccess bExit
  assertTrue "package B lacks a direct AssemblyRef to package A" ("package_a" `isInfixOf` bOutput)
  assertTrue "package B lacks direct closure field MemberRefs" ("closure_PackageA_add" `isInfixOf` bOutput)
  (appExit, appOutput, appError) <- readProcessWithExitCode "dotnet" [inspector, "inspect", packageArtifactAssemblyPath artifactApp] ""
  assertEqual ("application metadata inspection failed: " ++ appError) ExitSuccess appExit
  assertTrue "application lacks a direct AssemblyRef to package B" ("package_b" `isInfixOf` appOutput)
  assertTrue "application should not directly reference transitive package A" (not ("package_a" `isInfixOf` appOutput))
  let constructors = manifestConstructors (packageArtifactManifest artifactA)
  assertTrue "package A manifest omitted constructor identities" (length constructors >= 2)

testManifestCompatibility :: PackageArtifact -> PackageArtifact -> IO ()
testManifestCompatibility artifactA artifactB = do
  let manifestA = packageArtifactManifest artifactA
      manifestB = packageArtifactManifest artifactB
      incompatible = manifestA {manifestAbiMajor = manifestAbiMajor manifestA + 1}
      changed = manifestA {manifestPackageFingerprint = "changed-package-a"}
  case manifestFromPackageWithDependencies packageB [incompatible] of
    Left DependencyAbiMismatch {} -> pure ()
    other -> error ("dependency ABI mismatch was not rejected: " ++ show other)
  case validateManifestDependencies manifestB [changed] of
    Left DependencyFingerprintMismatch {} -> pure ()
    other -> error ("dependency fingerprint mismatch was not rejected: " ++ show other)

testPackageDatabase :: FilePath -> PackageArtifact -> PackageArtifact -> PackageArtifact -> IO ()
testPackageDatabase root artifactA artifactB artifactApp = do
  let databasePath = root </> "package-db" </> "packages.json"
  mapM_ (install databasePath) [artifactA, artifactB, artifactApp]
  loaded <- loadPackageDatabase databasePath
  database <- either (error . show) pure loaded
  assertEqual "package database entry count" 3 (length (packageDatabaseEntries database))
  let resolved = resolvePackageArtifact database "package-b" ReleaseBuild
  assertEqual "package database resolution" (Right artifactB) resolved
  assertEqual "build-mode separation" (Left (PackageNotInstalled "package-b" DebugBuild)) (resolvePackageArtifact database "package-b" DebugBuild)
  where
    install path artifact = do
      installed <- installPackageArtifact path artifact
      either (error . show) (const (pure ())) installed

testProjectBuild :: FilePath -> IO ()
testProjectBuild root = do
  let projectRoot = root </> "project-build"
  createDirectoryIfMissing True projectRoot
  writeFile (projectRoot </> "cabal.project") "packages: package-a package-b application\n"
  writeProjectPackage projectRoot "package-a" "project-a" "PackageA" [] []
  writeProjectPackage projectRoot "package-b" "project-b" "PackageB" ["project-a"] []
  writeProjectPackage
    projectRoot
    "application"
    "project-application"
    "Application"
    ["project-b"]
    [ "x-hsnet-entry: Application.answer"
    , "x-hsnet-arg-int: 40"
    , "x-hsnet-print-result: true"
    ]
  writeFile
    (projectRoot </> "package-a" </> "src" </> "PackageA.hs")
    ( unlines
        [ "{-# LANGUAGE MagicHash #-}"
        , "module PackageA (addTwo) where"
        , "import GHC.Exts (Int#, (+#))"
        , "addTwo :: Int# -> Int#"
        , "addTwo value = value +# 2#"
        ]
    )
  writeFile
    (projectRoot </> "package-b" </> "src" </> "PackageB.hs")
    ( unlines
        [ "{-# LANGUAGE MagicHash #-}"
        , "module PackageB (answer) where"
        , "import GHC.Exts (Int#)"
        , "import PackageA (addTwo)"
        , "answer :: Int# -> Int#"
        , "answer = addTwo"
        ]
    )
  writeFile
    (projectRoot </> "application" </> "src" </> "Application.hs")
    ( unlines
        [ "{-# LANGUAGE MagicHash #-}"
        , "module Application (answer) where"
        , "import GHC.Exts (Int#)"
        , "import qualified PackageB"
        , "answer :: Int# -> Int#"
        , "answer = PackageB.answer"
        ]
    )
  cabalDiscovery <- discoverProject projectRoot
  workspace <- either (error . show) pure cabalDiscovery
  assertEqual "Cabal project discovery" CabalProject (projectWorkspaceKind workspace)
  assertEqual "Cabal package count" 3 (length (projectWorkspacePackages workspace))
  assertEqual "local package build order" ["project-a", "project-b", "project-application"] (map projectPackageName (projectWorkspacePackages workspace))
  writeFile (projectRoot </> "stack.yaml") "resolver: lts-22.44\npackages:\n- package-a\n- package-b\n- application\n"
  stackDiscovery <- discoverProject projectRoot
  stackWorkspace <- either (error . show) pure stackDiscovery
  assertEqual "Stack project discovery" StackProject (projectWorkspaceKind stackWorkspace)
  buildResult <- buildProject (ProjectBuildOptions projectRoot ReleaseBuild True)
  artifacts <- either (error . show) pure buildResult
  assertEqual "multi-package project artifact count" 3 (length artifacts)
  rebuildResult <- buildProject (ProjectBuildOptions projectRoot ReleaseBuild False)
  rebuiltArtifacts <- either (error . show) pure rebuildResult
  assertEqual "repeat project artifact count" 3 (length rebuiltArtifacts)
  artifact <- case filter ((== "project-application") . manifestUnit . packageArtifactManifest) rebuiltArtifacts of
    [value] -> pure value
    _ -> error ("project build omitted its application artifact: " ++ show artifacts)
  (runExit, runOutput, runError) <- readProcessWithExitCode "dotnet" [packageArtifactAssemblyPath artifact] ""
  assertEqual ("project-built application failed: " ++ runError) ExitSuccess runExit
  assertEqual "project-built application output" "42\n" runOutput

writeProjectPackage :: FilePath -> FilePath -> String -> String -> [String] -> [String] -> IO ()
writeProjectPackage projectRoot directory name moduleName dependencies customFields = do
  let packageRoot = projectRoot </> directory
      sourceRoot = packageRoot </> "src"
      dependencyList = unwords ("base >= 4.18 && < 5" : map (", " ++) dependencies)
  createDirectoryIfMissing True sourceRoot
  writeFile
    (packageRoot </> name ++ ".cabal")
    ( unlines
        ( [ "cabal-version: 2.4"
          , "name: " ++ name
          , "version: 0.1.0.0"
          , "build-type: Simple"
          ]
            ++ customFields
            ++ [ "library"
               , "  exposed-modules: " ++ moduleName
               , "  hs-source-dirs: src"
               , "  build-depends: " ++ dependencyList
               , "  default-language: Haskell2010"
               ]
        )
    )

freshRoot :: IO FilePath
freshRoot = do
  temporary <- getTemporaryDirectory
  let root = temporary </> "haskell2net-phase5-tests"
  removePathForcibly root
  pure root

packageA :: HsPackage
packageA = package packageAUnit [moduleA]

moduleA :: HsModule
moduleA =
  hsModule
    packageAUnit
    packageAModule
    []
    [ function packageAUnit packageAModule "add" [local packageAModule 1 "left", local packageAModule 2 "right"]
        (primitive "+#" [signedLocalValue packageAModule 1 "left", signedLocalValue packageAModule 2 "right"])
    , thunk packageAUnit packageAModule "base" (ValueExpr (int 40))
    , constructor packageAUnit packageAModule "pair" pairConstructor [int 20, int 22]
    , constructor packageAUnit packageAModule "dictionary" dictionaryConstructor [topValue packageAUnit packageAModule "add"]
    ]
    []
    [ symbol packageAUnit packageAModule "add" ValueNamespace
    , symbol packageAUnit packageAModule "base" ValueNamespace
    , symbol packageAUnit packageAModule "pair" ValueNamespace
    , symbol packageAUnit packageAModule "dictionary" ValueNamespace
    , constructorSymbol pairConstructor
    , constructorSymbol dictionaryConstructor
    ]
    [ HsDataType
        (symbol packageAUnit packageAModule "PairType" TypeConstructorNamespace)
        noSpan
        [ConstructorDecl pairConstructor noSpan [[RepSigned 64], [RepSigned 64]]]
    , HsDataType
        (symbol packageAUnit packageAModule "DictionaryType" TypeConstructorNamespace)
        noSpan
        [ConstructorDecl dictionaryConstructor noSpan [[RepClosure]]]
    ]

packageB :: HsPackage
packageB = package packageBUnit [moduleB]

moduleB :: HsModule
moduleB =
  hsModule
    packageBUnit
    packageBModule
    []
    [ thunk packageBUnit packageBModule "answer"
        (DirectCall (top packageAUnit packageAModule "add") 2 [topValue packageAUnit packageAModule "base", int 2] [RepSigned 64])
    , thunk packageBUnit packageBModule "pairAnswer" pairAnswerBody
    , thunk packageBUnit packageBModule "dictionaryAnswer" dictionaryAnswerBody
    ]
    [ symbol packageAUnit packageAModule "add" ValueNamespace
    , symbol packageAUnit packageAModule "base" ValueNamespace
    , symbol packageAUnit packageAModule "pair" ValueNamespace
    , symbol packageAUnit packageAModule "dictionary" ValueNamespace
    , constructorSymbol pairConstructor
    , constructorSymbol dictionaryConstructor
    ]
    [ symbol packageBUnit packageBModule "answer" ValueNamespace
    , symbol packageBUnit packageBModule "pairAnswer" ValueNamespace
    , symbol packageBUnit packageBModule "dictionaryAnswer" ValueNamespace
    ]
    []

pairAnswerBody :: HsExpr
pairAnswerBody =
  Case
    (ValueExpr (topValue packageAUnit packageAModule "pair"))
    (local packageBModule 10 "pairCase")
    [ HsAlt
        (DataPattern pairConstructor)
        [local packageBModule 11 "first", local packageBModule 12 "second"]
        (primitive "+#" [signedLocalValue packageBModule 11 "first", signedLocalValue packageBModule 12 "second"])
    ]

dictionaryAnswerBody :: HsExpr
dictionaryAnswerBody =
  Case
    (ValueExpr (topValue packageAUnit packageAModule "dictionary"))
    (local packageBModule 13 "dictionaryCase")
    [ HsAlt
        (DataPattern dictionaryConstructor)
        [local packageBModule 14 "method"]
        (Apply (localValue packageBModule 14 "method") [int 20, int 22] [RepSigned 64])
    ]

applicationPackage :: HsPackage
applicationPackage = package applicationUnit [applicationHsModule]

applicationHsModule :: HsModule
applicationHsModule =
  hsModule
    applicationUnit
    applicationModule
    []
    [ thunk applicationUnit applicationModule "main" mainBody ]
    [ symbol packageBUnit packageBModule "answer" ValueNamespace
    , symbol packageBUnit packageBModule "pairAnswer" ValueNamespace
    , symbol packageBUnit packageBModule "dictionaryAnswer" ValueNamespace
    ]
    [symbol applicationUnit applicationModule "main" ValueNamespace]
    []

mainBody :: HsExpr
mainBody =
  foldr
    (\(index, value) rest -> Case (printExpression value) (local applicationModule index "state") [HsAlt DefaultPattern [] rest])
    (ValueExpr (int 0))
    ( zip
        [30 ..]
        [ topValue packageBUnit packageBModule "answer"
        , topValue packageBUnit packageBModule "pairAnswer"
        , topValue packageBUnit packageBModule "dictionaryAnswer"
        ]
    )

printExpression :: HsValue -> HsExpr
printExpression value =
  ExternalApplication
    ExternalCall
      { externalCallKind = OtherExternalCall "hsnet-runtime"
      , externalCallUnit = Nothing
      , externalCallName = "hsnet.printLine"
      , externalCallArgumentReps = [[RepClosure]]
      , externalCallResultReps = [RepClosure]
      }
    [value]

package :: HsUnitId -> [HsModule] -> HsPackage
package unit modules = HsPackage unit hsNetAbiVersion dotNetCil64 modules

hsModule
  :: HsUnitId
  -> HsModuleName
  -> [HsModuleDependency]
  -> [ClosureDecl]
  -> [HsSymbol]
  -> [HsSymbol]
  -> [HsDataType]
  -> HsModule
hsModule unit moduleName dependencies declarations externalReferences exports dataTypes =
  HsModule
    { hsModuleUnit = unit
    , hsModuleName = moduleName
    , hsModuleSourcePath = Text.unpack (unHsModuleName moduleName) <> ".hs"
    , hsModuleSourceFingerprint = unHsUnitId unit <> "-source-v1"
    , hsModuleDependencies = dependencies
    , hsModuleDataTypes = dataTypes
    , hsModuleBindingGroups = map NonRecursive declarations
    , hsModuleStringDeclarations = []
    , hsModuleExternalReferences = externalReferences
    , hsModuleExports = exports
    , hsModuleInitializers = []
    }

function :: HsUnitId -> HsModuleName -> Text.Text -> [BinderId] -> HsExpr -> ClosureDecl
function unit moduleName name arguments body = closure unit moduleName name ReEntrantClosure arguments (ExpressionBody body)

thunk :: HsUnitId -> HsModuleName -> Text.Text -> HsExpr -> ClosureDecl
thunk unit moduleName name body = closure unit moduleName name UpdatableClosure [] (ExpressionBody body)

constructor :: HsUnitId -> HsModuleName -> Text.Text -> ConstructorRef -> [HsValue] -> ClosureDecl
constructor unit moduleName name constructorRef fields = closure unit moduleName name ConstructorClosure [] (ConstructorBody constructorRef fields)

closure :: HsUnitId -> HsModuleName -> Text.Text -> ClosureKind -> [BinderId] -> ClosureBody -> ClosureDecl
closure unit moduleName name kind arguments body =
  ClosureDecl
    { closureBinder = top unit moduleName name
    , closureSourceSpan = noSpan
    , closureKind = kind
    , closureFreeVariables = []
    , closureArguments = arguments
    , closureArity = length arguments
    , closureResultReps = [RepClosure]
    , closureBody = body
    }

primitive :: Text.Text -> [HsValue] -> HsExpr
primitive name values = PrimitiveApplication (HsPrimOp (PrimOpKey 0) name (replicate (length values) [RepSigned 64]) [RepSigned 64]) values

top :: HsUnitId -> HsModuleName -> Text.Text -> BinderId
top unit moduleName name = ExternalBinder (symbol unit moduleName name ValueNamespace)

topValue :: HsUnitId -> HsModuleName -> Text.Text -> HsValue
topValue unit moduleName name = BinderValue (top unit moduleName name) [RepClosure]

local :: HsModuleName -> Int -> Text.Text -> BinderId
local moduleName index name = LocalBinder (LocalId moduleName index (HsOccName name))

localValue :: HsModuleName -> Int -> Text.Text -> HsValue
localValue moduleName index name = BinderValue (local moduleName index name) [RepClosure]

signedLocalValue :: HsModuleName -> Int -> Text.Text -> HsValue
signedLocalValue moduleName index name = BinderValue (local moduleName index name) [RepSigned 64]

int :: Integer -> HsValue
int value = LiteralValue (SignedLiteral 64 value) [RepSigned 64]

symbol :: HsUnitId -> HsModuleName -> Text.Text -> HsNamespace -> HsSymbol
symbol unit moduleName name namespace = HsSymbol unit moduleName (HsOccName name) namespace

constructorRef :: HsUnitId -> HsModuleName -> Text.Text -> Int -> ConstructorRef
constructorRef unit moduleName name tag = ConstructorRef (symbol unit moduleName name DataConstructorNamespace) tag

pairConstructor, dictionaryConstructor :: ConstructorRef
pairConstructor = constructorRef packageAUnit packageAModule "Pair" 1
dictionaryConstructor = constructorRef packageAUnit packageAModule "Dictionary" 1

packageAUnit, packageBUnit, applicationUnit :: HsUnitId
packageAUnit = HsUnitId "package-a"
packageBUnit = HsUnitId "package-b"
applicationUnit = HsUnitId "application"

packageAModule, packageBModule, applicationModule :: HsModuleName
packageAModule = HsModuleName "PackageA"
packageBModule = HsModuleName "PackageB"
applicationModule = HsModuleName "Application"

noSpan :: SourceSpan
noSpan = SourceSpan "Phase5"

assertTrue :: String -> Bool -> IO ()
assertTrue label condition
  | condition = pure ()
  | otherwise = error label

assertEqual :: (Eq value, Show value) => String -> value -> value -> IO ()
assertEqual label expected actual
  | expected == actual = pure ()
  | otherwise = error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
