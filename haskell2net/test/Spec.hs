{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (find, isInfixOf, nub, sort)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import HsNet.CIL
import HsNet.CIL.Emit
import HsNet.CIL.Validate
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import HsNet.IR
import HsNet.IR.Pretty (prettyModule)
import HsNet.IR.Validate
import HsNet.Package.Manifest
import HsNet.Target
import System.Directory
  ( doesFileExist
  , getTemporaryDirectory
  , makeAbsolute
  , removePathForcibly
  )
import System.FilePath ((</>), takeDirectory)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Phase4 (runPhase4Tests)
import Phase5 (runPhase5Tests)

main :: IO ()
main = do
  run "single module capture" testSingleModule
  run "two module dependency graph" testTwoModules
  run "unit-qualified module identity" testModuleIdentityCollision
  run "hs-boot cycle" testHsBoot
  run "GHC diagnostics" testDiagnostics
  run "Phase 2 target ABI" testTargetAbi
  run "Phase 2 structured lowering" testStructuredLowering
  run "Phase 2 validation failures" testValidationFailures
  run "Phase 2 manifest versioning" testManifestVersioning
  run "Phase 3 CIL validation rejection" testCilValidationRejection
  run "Phase 3 direct PE/CLI emission" testDirectCilEmission
  run "Phase 4 runtime semantic vertical slice" runPhase4Tests
  run "Phase 5 separate package compilation" runPhase5Tests
  putStrLn "All Phase 1 through Phase 5 tests passed"

run :: String -> IO () -> IO ()
run label test = do
  putStr (label ++ ": ")
  test
  putStrLn "ok"

testSingleModule :: IO ()
testSingleModule = do
  fixture <- makeAbsolute "test/fixtures/single/Single.hs"
  output <- freshOutput "single"
  result <- compileFixture "phase1-single" output [fixture]
  assertTrue "single module compilation failed" (compileSucceeded result)
  assertEqual "single capture count" 1 (length (compiledModules result))
  let capture = requireModule "Single" result
  assertTrue "unit id was not preserved" (moduleUnitId (captureIdentity capture) == "phase1-single")
  assertTrue "TyCon metadata was not captured" (any ((== "Box") . tyConName) (captureTyCons capture))
  assertTrue
    "DataCon metadata was not captured"
    (any (any ((== "Box") . dataConName) . tyConDataCons) (captureTyCons capture))
  assertTrue "PrimOp metadata was not captured" (not (null (capturePrimOps capture)))
  assertFile "single .hi" (output </> "Single.hi")
  assertFile "single capture" (output </> "phase1-single" </> "Single.hsnet")
  assertFile "HsNet IR package" (output </> "package.hsnet-ir")
  assertFile "HsNet package manifest" (output </> "package.hsnet-manifest.json")

testTwoModules :: IO ()
testTwoModules = do
  target <- makeAbsolute "test/fixtures/two/Two/Main.hs"
  output <- freshOutput "two"
  result <- compileFixture "phase1-two" output [target]
  assertTrue "two module compilation failed" (compileSucceeded result)
  assertEqual "two module capture count" 2 (length (compiledModules result))
  let mainCapture = requireModule "Two.Main" result
  assertTrue
    "home dependency was not preserved"
    (any ((== "Two.Value") . dependencyModule) (captureDependencies mainCapture))
  assertFile "dependency .hi" (output </> "Two" </> "Value.hi")
  assertFile "root .hi" (output </> "Two" </> "Main.hi")

testModuleIdentityCollision :: IO ()
testModuleIdentityCollision = do
  firstTarget <- makeAbsolute "test/fixtures/collision/first/Shared.hs"
  secondTarget <- makeAbsolute "test/fixtures/collision/second/Shared.hs"
  firstOutput <- freshOutput "collision-first"
  secondOutput <- freshOutput "collision-second"
  first <- compileFixture "collision-first" firstOutput [firstTarget]
  second <- compileFixture "collision-second" secondOutput [secondTarget]
  let firstIdentity = captureIdentity (requireModule "Shared" first)
      secondIdentity = captureIdentity (requireModule "Shared" second)
  assertTrue "same module name should be preserved" (moduleName firstIdentity == moduleName secondIdentity)
  assertTrue "unit ids must disambiguate module identity" (firstIdentity /= secondIdentity)
  firstPackage <- requirePackage first
  secondPackage <- requirePackage second
  let firstSymbol = requireExport "value" firstPackage
      secondSymbol = requireExport "value" secondPackage
  assertEqual "IR occurrence identity" (symbolOcc firstSymbol) (symbolOcc secondSymbol)
  assertTrue "IR unit identity collision" (symbolUnit firstSymbol /= symbolUnit secondSymbol)

testHsBoot :: IO ()
testHsBoot = do
  target <- makeAbsolute "test/fixtures/hsboot/Cycle/Main.hs"
  output <- freshOutput "hsboot"
  result <- compileFixture "phase1-hsboot" output [target]
  assertTrue "hs-boot graph compilation failed" (compileSucceeded result)
  assertEqual "hs-boot source capture count" 3 (length (compiledModules result))
  assertTrue
    "SOURCE dependency was not preserved"
    (any dependencyIsSource (captureDependencies (requireModule "Cycle.A" result)))
  assertFile "boot interface" (output </> "Cycle" </> "B.hi-boot")
  assertFile "implementation interface" (output </> "Cycle" </> "B.hi")

testDiagnostics :: IO ()
testDiagnostics = do
  target <- makeAbsolute "test/fixtures/diagnostics/Broken.hs"
  output <- freshOutput "diagnostics"
  attempted <- try (compileFixture "phase1-diagnostics" output [target]) :: IO (Either SomeException CompileResult)
  case attempted of
    Left _ -> pure ()
    Right result -> assertTrue "invalid Haskell was accepted" (not (compileSucceeded result))

testTargetAbi :: IO ()
testTargetAbi = do
  assertEqual "target name" "dotnet-cil64" (targetName dotNetCil64)
  assertEqual "target endianness" LittleEndian (targetEndianness dotNetCil64)
  let widths = targetPrimitiveWidths dotNetCil64
  assertEqual "Int# width" 64 (widthInt widths)
  assertEqual "Word# width" 64 (widthWord widths)
  assertEqual "Float# width" 32 (widthFloat widths)
  assertEqual "Double# width" 64 (widthDouble widths)
  assertEqual "Char# width" 32 (widthChar widths)
  assertEqual "Addr# width" 64 (widthAddress widths)
  assertEqual "ABI version" (AbiVersion 1 0) hsNetAbiVersion

testStructuredLowering :: IO ()
testStructuredLowering = do
  target <- makeAbsolute "test/fixtures/phase2/Phase2/Core.hs"
  output <- freshOutput "phase2-core"
  result <- compileFixture "phase2-core" output [target]
  assertTrue "Phase 2 fixture failed validation" (compileSucceeded result)
  assertEqual "Phase 2 validation errors" [] (compileValidationErrors result)
  package <- requirePackage result
  assertEqual "package target" dotNetCil64 (hsPackageTarget package)
  let hsModule = requireIrModule "Phase2.Core" package
      expressions = moduleExpressions hsModule
      declarations = moduleDeclarations hsModule
  assertTrue "literal IR missing" (any isLiteralExpr expressions)
  assertTrue "direct-call IR missing" (any isDirectCall expressions)
  assertTrue "generic apply IR missing" (any isApply expressions)
  assertTrue "constructor IR missing" (any isConstructorExpr expressions)
  assertTrue "case IR missing" (any isCaseExpr expressions)
  assertTrue "recursive group IR missing" (any isRecursiveGroup (hsModuleBindingGroups hsModule))
  assertTrue "closure IR missing" (any ((> 0) . closureArity) declarations)
  assertTrue "closure result representations missing" (all (not . null . closureResultReps) declarations)
  assertTrue "class dictionary IR missing" (any isDictionary declarations)
  assertTrue "PrimOp identity missing" (any isPrimitiveExpr expressions)
  assertTrue "Char# target representation is not 32-bit" (any isCharPrimitive expressions)
  goldenPath <- makeAbsolute "test/golden/phase2-core.summary"
  expected <- TextIO.readFile goldenPath
  assertEqual "Phase 2 golden summary" expected (phase2GoldenSummary hsModule)
  assertTrue "pretty printer omitted the module" ("module phase2-core:Phase2.Core" `Text.isInfixOf` prettyModule hsModule)

testValidationFailures :: IO ()
testValidationFailures = do
  let expectedCodes =
        [ DuplicateDefinition
        , UnresolvedSymbol
        , InvalidConstructorLayout
        , RepresentationMismatch
        , InvalidArity
        , InvalidInitializer
        , UnresolvedClrMember
        , UnsupportedOperation
        ]
      actualCodes = nub (map validationCode (validatePackage deliberatelyInvalidPackage))
  mapM_ (\code -> assertTrue ("validator did not report " ++ show code) (code `elem` actualCodes)) expectedCodes

testManifestVersioning :: IO ()
testManifestVersioning = do
  target <- makeAbsolute "test/fixtures/single/Single.hs"
  output <- freshOutput "manifest"
  result <- compileFixture "phase2-manifest" output [target]
  package <- requirePackage result
  let manifest = manifestFromPackage package
      exportedOccurrences = map manifestSymbolOccurrence (manifestExportedSymbols manifest)
  assertTrue "manifest omitted a GHC export" ("addIntHash" `elem` exportedOccurrences)
  assertTrue "manifest leaked a non-exported generated symbol" (not ("$tcBox" `elem` exportedOccurrences))
  assertTrue "manifest listed its own unit as a dependency" (manifestUnit manifest `notElem` manifestDependencyUnits manifest)
  assertTrue "manifest omitted constructor layout metadata" (not (null (manifestConstructors manifest)))
  assertEqual "manifest round trip" (Right manifest) (decodeManifest (encodeManifest manifest))
  assertEqual
    "manifest schema rejection"
    (Left (UnsupportedManifestSchema 999))
    (decodeManifest (encodeManifest manifest {manifestSchemaVersion = 999}))
  let incompatible = manifest {manifestAbiMajor = abiMajor hsNetAbiVersion + 1}
  assertEqual
    "manifest ABI rejection"
    (Left (IncompatibleAbiVersion hsNetAbiVersion (AbiVersion (manifestAbiMajor incompatible) (manifestAbiMinor incompatible))))
    (decodeManifest (encodeManifest incompatible))
  bytes <- LazyByteString.readFile (output </> "package.hsnet-manifest.json")
  assertEqual "written manifest decode" (Right manifest) (decodeManifest bytes)

testCilValidationRejection :: IO ()
testCilValidationRejection =
  case validateAssembly invalidStackAssembly of
    Right _ -> error "CIL validator accepted incompatible arithmetic operands"
    Left errors ->
      assertTrue
        "CIL validator did not report a stack type mismatch"
        (StackTypeMismatch `elem` map cilValidationCode errors)

testDirectCilEmission :: IO ()
testDirectCilEmission = do
  outputDirectory <- freshOutput "phase3-cil"
  let first = outputDirectory </> "Phase3Probe.dll"
      second = outputDirectory </> "Phase3Probe-copy.dll"
  firstResult <- emitAssembly first phase3ProbeAssembly
  secondResult <- emitAssembly second phase3ProbeAssembly
  firstOutput <- requireEmission firstResult
  _ <- requireEmission secondResult
  assertFile "direct PE/CLI assembly" first
  assertFile "CIL diagnostic listing" (emittedListingPath firstOutput)
  assertFile "minimal source map" (emittedSourceMapPath firstOutput)
  assertFile "runtime configuration" (outputDirectory </> "Phase3Probe.runtimeconfig.json")
  firstBytes <- LazyByteString.readFile first
  secondBytes <- LazyByteString.readFile second
  assertEqual "deterministic PE/CLI bytes" firstBytes secondBytes
  (runExit, runOutput, runError) <- readProcessWithExitCode "dotnet" [first] ""
  assertEqual ("CoreCLR execution failed: " ++ runError) ExitSuccess runExit
  assertEqual "CoreCLR output" "42\nbranch\n7\ncaught\n" runOutput
  let inspector = "tools" </> "HsNet.CilEmitter" </> "bin" </> "Release" </> "net10.0" </> "HsNet.CilEmitter.dll"
  (inspectExit, inspectOutput, inspectError) <- readProcessWithExitCode "dotnet" [inspector, "inspect", first] ""
  assertEqual ("metadata inspection failed: " ++ inspectError) ExitSuccess inspectExit
  assertTrue "metadata omitted assembly name" ("Phase3Probe" `isInfixOf` inspectOutput)
  assertTrue "metadata omitted Program type" ("Program" `isInfixOf` inspectOutput)
  assertTrue "metadata omitted Main method" ("Main" `isInfixOf` inspectOutput)

requireEmission :: Either CilEmitError CilEmitResult -> IO CilEmitResult
requireEmission = \case
  Left failure -> error ("CIL emission failed: " ++ show failure)
  Right output -> pure output

phase3ProbeAssembly :: AssemblyDef
phase3ProbeAssembly =
  AssemblyDef
    { assemblyName = "Phase3Probe"
    , assemblyVersion = (1, 0, 0, 0)
    , assemblyModuleName = "Phase3Probe.dll"
    , assemblyKind = ConsoleApplication
    , assemblyReferences = [systemRuntime, systemConsole]
    , assemblyTypes = [programType]
    }
  where
    programType =
      TypeDef
        { typeNamespace = "Phase3"
        , typeName = "Program"
        , typeVisibility = PublicType
        , typeIsAbstract = True
        , typeIsSealed = True
        , typeBaseType = Just objectTypeRef
        , typeGenericParameters = []
        , typeInterfaces = []
        , typeFields = [FieldDef "Answer" CliInt32 True True]
        , typeMethods = [mainMethod]
        , typeProperties = []
        , typeEvents = []
        }
    mainMethod =
      MethodDef
        { methodName = "Main"
        , methodVisibility = PublicMethod
        , methodIsStatic = True
        , methodIsEntryPoint = True
        , methodGenericParameters = []
        , methodParameters = []
        , methodReturnType = CliVoid
        , methodLocals = [LocalDef "answer" CliInt32, LocalDef "values" (CliArray CliInt32)]
        , methodInitLocals = True
        , methodBody =
            [ LoadInt32 40
            , LoadInt32 2
            , Add
            , StoreLocal 0
            , LoadLocal 0
            , Call writeLineInt32
            , LoadInt32 1
            , BranchIfFalse (Label "after-branch")
            , LoadString "branch"
            , Call writeLineString
            , MarkLabel (Label "after-branch")
            , LoadInt32 3
            , NewArray CliInt32
            , StoreLocal 1
            , LoadLocal 1
            , LoadInt32 0
            , LoadInt32 7
            , StoreElementInt32
            , LoadLocal 1
            , LoadInt32 0
            , LoadElementInt32
            , Call writeLineInt32
            , MarkLabel (Label "try-start")
            , LoadNull
            , Throw
            , MarkLabel (Label "try-end")
            , Leave (Label "done")
            , MarkLabel (Label "handler-start")
            , Pop
            , LoadString "caught"
            , Call writeLineString
            , Leave (Label "done")
            , MarkLabel (Label "handler-end")
            , MarkLabel (Label "done")
            , Return
            ]
        , methodExceptionRegions =
            [ ExceptionRegion
                (Label "try-start")
                (Label "try-end")
                (Label "handler-start")
                (Label "handler-end")
                (CatchHandler exceptionTypeRef)
            ]
        , methodSourceMap = [SourceMapEntry 0 "Phase3Probe.hs" 1 1 1 10]
        }

invalidStackAssembly :: AssemblyDef
invalidStackAssembly =
  phase3ProbeAssembly
    { assemblyName = "InvalidStack"
    , assemblyModuleName = "InvalidStack.dll"
    , assemblyTypes =
        [ (head (assemblyTypes phase3ProbeAssembly))
            { typeMethods =
                [ (head (typeMethods (head (assemblyTypes phase3ProbeAssembly))))
                    { methodBody = [LoadInt32 1, LoadString "wrong", Add, Return]
                    , methodExceptionRegions = []
                    }
                ]
            }
        ]
    }

writeLineInt32 :: CallSite
writeLineInt32 = CallSite (MethodRef consoleTypeRef "WriteLine" (MethodSignature False 0 [CliInt32] CliVoid)) False

writeLineString :: CallSite
writeLineString = CallSite (MethodRef consoleTypeRef "WriteLine" (MethodSignature False 0 [CliString] CliVoid)) False

exceptionTypeRef :: TypeRef
exceptionTypeRef = TypeRef systemRuntime "System" "Exception"

compileFixture :: String -> FilePath -> [FilePath] -> IO CompileResult
compileFixture unitId output targets =
  compileWithGhc
    ( (defaultCompileRequest targets)
        { compileOutputDir = output
        , compileIncludePaths = nub (concatMap includeDirectories targets)
        , compileUnitId = Just unitId
        , compileDumpHsNet = True
        , compileForceRecomp = True
        }
    )
  where
    includeDirectories target =
      let directory = takeDirectory target
       in [directory, takeDirectory directory]

freshOutput :: String -> IO FilePath
freshOutput label = do
  temporary <- getTemporaryDirectory
  let output = temporary </> "haskell2net-phase1-tests" </> label
  removePathForcibly output
  pure output

requireModule :: String -> CompileResult -> ModuleCapture
requireModule expected result =
  case find ((== expected) . moduleName . captureIdentity) (compiledModules result) of
    Just capture -> capture
    Nothing -> error ("missing module capture: " ++ expected)

requirePackage :: CompileResult -> IO HsPackage
requirePackage result = case compiledPackage result of
  Just package -> pure package
  Nothing -> error "missing HsNet package"

requireIrModule :: Text.Text -> HsPackage -> HsModule
requireIrModule expected package =
  case find ((== HsModuleName expected) . hsModuleName) (hsPackageModules package) of
    Just hsModule -> hsModule
    Nothing -> error ("missing HsNet module: " ++ Text.unpack expected)

requireExport :: Text.Text -> HsPackage -> HsSymbol
requireExport expected package =
  case find ((== HsOccName expected) . symbolOcc) (concatMap hsModuleExports (hsPackageModules package)) of
    Just symbol -> symbol
    Nothing -> error ("missing HsNet export: " ++ Text.unpack expected)

moduleDeclarations :: HsModule -> [ClosureDecl]
moduleDeclarations = concatMap declarations . hsModuleBindingGroups
  where
    declarations (NonRecursive declaration) = [declaration]
    declarations (Recursive values) = values

moduleExpressions :: HsModule -> [HsExpr]
moduleExpressions = concatMap groupExpressions . hsModuleBindingGroups
  where
    groupExpressions (NonRecursive declaration) = closureExpressions declaration
    groupExpressions (Recursive declarations) = concatMap closureExpressions declarations
    closureExpressions declaration = case closureBody declaration of
      ConstructorBody {} -> []
      ExpressionBody expression -> expression : childExpressions expression
    childExpressions expression = case expression of
      Case scrutinee _ alternatives ->
        scrutinee : childExpressions scrutinee
          ++ concatMap (\alternative -> alternativeBody alternative : childExpressions (alternativeBody alternative)) alternatives
      Let group body -> groupExpressions group ++ body : childExpressions body
      LetNoEscape group body -> groupExpressions group ++ body : childExpressions body
      _ -> []

isLiteralExpr :: HsExpr -> Bool
isLiteralExpr (ValueExpr LiteralValue {}) = True
isLiteralExpr _ = False

isDirectCall :: HsExpr -> Bool
isDirectCall DirectCall {} = True
isDirectCall _ = False

isApply :: HsExpr -> Bool
isApply Apply {} = True
isApply _ = False

isConstructorExpr :: HsExpr -> Bool
isConstructorExpr ConstructorApplication {} = True
isConstructorExpr _ = False

isCaseExpr :: HsExpr -> Bool
isCaseExpr Case {} = True
isCaseExpr _ = False

isPrimitiveExpr :: HsExpr -> Bool
isPrimitiveExpr PrimitiveApplication {} = True
isPrimitiveExpr _ = False

isCharPrimitive :: HsExpr -> Bool
isCharPrimitive (PrimitiveApplication operation _) = [RepChar32] `elem` primOpArgumentReps operation
isCharPrimitive _ = False

isRecursiveGroup :: BindingGroup -> Bool
isRecursiveGroup Recursive {} = True
isRecursiveGroup _ = False

isDictionary :: ClosureDecl -> Bool
isDictionary declaration = "$fDescribed" `Text.isInfixOf` binderDisplayName (closureBinder declaration)

phase2GoldenSummary :: HsModule -> Text.Text
phase2GoldenSummary hsModule =
  Text.unlines
    [ "module=" <> unHsModuleName (hsModuleName hsModule)
    , "data=" <> Text.intercalate "," userDataTypes
    , "constructors=" <> Text.intercalate "," userConstructors
    , "closures=" <> Text.intercalate "," userClosures
    , "has-literal=" <> boolText (any isLiteralExpr expressions)
    , "has-direct-call=" <> boolText (any isDirectCall expressions)
    , "has-apply=" <> boolText (any isApply expressions)
    , "has-constructor=" <> boolText (any isConstructorExpr expressions)
    , "has-case=" <> boolText (any isCaseExpr expressions)
    , "has-recursive-group=" <> boolText (any isRecursiveGroup (hsModuleBindingGroups hsModule))
    , "has-dictionary=" <> boolText (any isDictionary declarations)
    ]
  where
    expressions = moduleExpressions hsModule
    declarations = moduleDeclarations hsModule
    userDataTypes =
      sort
        [ unHsOccName (symbolOcc (dataTypeSymbol dataType))
        | dataType <- hsModuleDataTypes hsModule
        , not ("$" `Text.isPrefixOf` unHsOccName (symbolOcc (dataTypeSymbol dataType)))
        ]
    userConstructors =
      sort
        [ unHsOccName (symbolOcc (constructorSymbol (declaredConstructor constructor)))
        | dataType <- hsModuleDataTypes hsModule
        , constructor <- dataTypeConstructors dataType
        ]
    selected = ["applyOne", "captured", "choose", "literal", "partial", "recursive"]
    userClosures =
      sort
        [ occurrence <> "/" <> Text.pack (show (closureArity declaration))
        | declaration <- declarations
        , ExternalBinder symbol <- [closureBinder declaration]
        , let occurrence = unHsOccName (symbolOcc symbol)
        , occurrence `elem` selected
        ]
    boolText True = "true"
    boolText False = "false"

deliberatelyInvalidPackage :: HsPackage
deliberatelyInvalidPackage =
  HsPackage
    { hsPackageUnit = testUnit
    , hsPackageAbiVersion = hsNetAbiVersion
    , hsPackageTarget = dotNetCil64
    , hsPackageModules = [invalidModule]
    }
  where
    testUnit = HsUnitId "validator"
    testModule = HsModuleName "Validator"
    goodSymbol = HsSymbol testUnit testModule (HsOccName "good") ValueNamespace
    missingSymbol = HsSymbol testUnit testModule (HsOccName "missing") ValueNamespace
    constructorSymbol' = HsSymbol testUnit testModule (HsOccName "Bad") DataConstructorNamespace
    typeSymbol = HsSymbol testUnit testModule (HsOccName "Bad") TypeConstructorNamespace
    goodBinder = ExternalBinder goodSymbol
    badSpan = SourceSpan "Validator.hs:1:1"
    unresolvedClrType = ClrTypeRef (ClrAssemblyRef "Missing") "Missing" "Type" 0 False
    unresolvedClrMember = ClrMemberRef unresolvedClrType "Call" [] Nothing Nothing
    invalidClosures =
      [ closure goodBinder 1 [] (ValueExpr (BinderValue (ExternalBinder missingSymbol) [RepClosure]))
      , closure goodBinder 0 [] (ClrExpr (ClrCall StaticCall unresolvedClrMember Nothing []))
      , closure (LocalBinder (LocalId testModule 0 (HsOccName "unsupported"))) 0 []
          (UnsupportedExpr (UnsupportedNode "lowering" "fixture" "unsupported" badSpan))
      , (closure (LocalBinder (LocalId testModule 1 (HsOccName "representation"))) 0 []
          (ValueExpr (LiteralValue (SignedLiteral 64 1) [RepSigned 64])))
          {closureResultReps = [RepUnsupported "bad"]}
      ]
    closure binder arity arguments body =
      ClosureDecl binder badSpan ReEntrantClosure [] arguments arity [] (ExpressionBody body)
    invalidModule =
      HsModule
        { hsModuleUnit = testUnit
        , hsModuleName = testModule
        , hsModuleSourcePath = "Validator.hs"
        , hsModuleSourceFingerprint = "validator-fixture"
        , hsModuleDependencies = []
        , hsModuleDataTypes =
            [ HsDataType typeSymbol badSpan
                [ConstructorDecl (ConstructorRef constructorSymbol' 0) badSpan []]
            ]
        , hsModuleBindingGroups = [Recursive invalidClosures]
        , hsModuleStringDeclarations = []
        , hsModuleExternalReferences = []
        , hsModuleExports = [goodSymbol]
        , hsModuleInitializers = [HsInitializer (ExternalBinder missingSymbol) 0]
        }

assertFile :: String -> FilePath -> IO ()
assertFile label path = do
  exists <- doesFileExist path
  assertTrue (label ++ " missing at " ++ path) exists

assertTrue :: String -> Bool -> IO ()
assertTrue message condition = unless condition (error message)

assertEqual :: (Eq value, Show value) => String -> value -> value -> IO ()
assertEqual label expected actual =
  assertTrue (label ++ ": expected " ++ show expected ++ ", got " ++ show actual) (expected == actual)
