{-# LANGUAGE LambdaCase #-}

module Phase4 (runPhase4Tests) where

import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.ByteString as ByteString
import Data.List (find)
import HsNet.CIL.Emit
import HsNet.CIL.RuntimeLower
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import HsNet.IR
import HsNet.Runtime.Build
import HsNet.Target
import System.Directory (getTemporaryDirectory, makeAbsolute, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)

runPhase4Tests :: IO ()
runPhase4Tests = do
  runtimeContractTests
  output <- phase4Output "semantic"
  let assemblyPath = output </> "Phase4Semantic.dll"
  assembly <- case lowerRuntimeProgram lowerOptions semanticPackage of
    Left failures -> error ("Phase 4 runtime lowering failed: " ++ show failures)
    Right value -> pure value
  emitted <- emitAssembly assemblyPath assembly
  case emitted of
    Left failure -> error ("Phase 4 CIL emission failed: " ++ show failure)
    Right _ -> pure ()
  runtime <- buildRuntimeInto (output </> "HsNet.Runtime.dll")
  case runtime of
    Left failure -> error ("Phase 4 runtime build failed: " ++ show failure)
    Right _ -> pure ()
  (exitCode, stdoutText, stderrText) <- readProcessWithExitCode "dotnet" [assemblyPath] ""
  assertEqual ("Phase 4 semantic executable failed: " ++ stderrText) ExitSuccess exitCode
  assertEqual "Phase 4 semantic output" expectedOutput stdoutText
  ghcProducedProgram

ghcProducedProgram :: IO ()
ghcProducedProgram = do
  source <- makeAbsolute "test/fixtures/phase4/Phase4/Source.hs"
  output <- phase4Output "ghc-source"
  compiled <-
    compileWithGhc
      ( (defaultCompileRequest [source])
          { compileOutputDir = output
          , compileIncludePaths = [takeDirectory (takeDirectory source)]
          , compileUnitId = Just "phase4-ghc-source"
          , compileDumpHsNet = True
          , compileForceRecomp = True
          }
      )
  assertEqual "GHC-produced Phase 4 IR compilation" True (compileSucceeded compiled)
  package <- maybe (error "GHC-produced Phase 4 fixture has no HsNet package") pure (compiledPackage compiled)
  let allDeclarations = concatMap (concatMap groupDeclarations . hsModuleBindingGroups) (hsPackageModules package)
      entry = find ((== "answer") . binderDisplayName . closureBinder) allDeclarations
  entryBinder <- maybe (error "GHC-produced Phase 4 fixture omitted answer") (pure . closureBinder) entry
  assembly <- case
      lowerRuntimeProgram
        RuntimeLowerOptions
          { runtimeProgramAssemblyName = "Phase4GhcSource"
          , runtimeProgramEntryPoint = Just entryBinder
          , runtimeProgramEntryArguments = [int 40, int 2]
          , runtimeProgramPrintResult = True
          , runtimeProgramDependencies = []
          }
        package of
    Left failures -> error ("GHC-produced Phase 4 lowering failed: " ++ show failures)
    Right value' -> pure value'
  let assemblyPath = output </> "Phase4GhcSource.dll"
  emission <- emitAssembly assemblyPath assembly
  case emission of
    Left failure -> error ("GHC-produced Phase 4 emission failed: " ++ show failure)
    Right _ -> pure ()
  runtime <- buildRuntimeInto (output </> "HsNet.Runtime.dll")
  case runtime of
    Left failure -> error ("GHC-produced Phase 4 runtime build failed: " ++ show failure)
    Right _ -> pure ()
  (exitCode, stdoutText, stderrText) <- readProcessWithExitCode "dotnet" [assemblyPath] ""
  assertEqual ("GHC-produced Phase 4 executable failed: " ++ stderrText) ExitSuccess exitCode
  assertEqual "GHC -> HsNet -> CIL -> CoreCLR output" "42\n" stdoutText
  where
    groupDeclarations (NonRecursive declaration') = [declaration']
    groupDeclarations (Recursive declarations') = declarations'

runtimeContractTests :: IO ()
runtimeContractTests = do
  (exitCode, stdoutText, stderrText) <-
    readProcessWithExitCode
      "dotnet"
      [ "run"
      , "--project"
      , "runtime/HsNet.Runtime.Tests/HsNet.Runtime.Tests.csproj"
      , "--configuration"
      , "Release"
      , "--no-restore"
      ]
      ""
  assertEqual ("runtime contract tests failed: " ++ stderrText) ExitSuccess exitCode
  assertEqual "runtime contract output" "runtime contract tests passed\n" stdoutText

phase4Output :: String -> IO FilePath
phase4Output label = do
  temporary <- getTemporaryDirectory
  let output = temporary </> "haskell2net-phase4-tests" </> label
  removePathForcibly output
  pure output

lowerOptions :: RuntimeLowerOptions
lowerOptions =
  RuntimeLowerOptions
    { runtimeProgramAssemblyName = "Phase4Semantic"
    , runtimeProgramEntryPoint = Just (top "main")
    , runtimeProgramEntryArguments = []
    , runtimeProgramPrintResult = False
    , runtimeProgramDependencies = []
    }

expectedOutput :: String
expectedOutput = "42\n42\n42\n42\n42\n15\n1\n1\nHello Phase 4\n"

semanticPackage :: HsPackage
semanticPackage =
  HsPackage
    { hsPackageUnit = unit
    , hsPackageAbiVersion = hsNetAbiVersion
    , hsPackageTarget = dotNetCil64
    , hsPackageModules = [semanticModule]
    }

semanticModule :: HsModule
semanticModule =
  HsModule
    { hsModuleUnit = unit
    , hsModuleName = moduleName'
    , hsModuleSourcePath = "Phase4Semantic.hs"
    , hsModuleSourceFingerprint = "phase4-semantic-fixture"
    , hsModuleDependencies = []
    , hsModuleDataTypes = []
    , hsModuleBindingGroups = map NonRecursive declarations
    , hsModuleStringDeclarations = []
    , hsModuleExternalReferences = []
    , hsModuleExports = map (symbol . binderOccurrence . closureBinder) declarations
    , hsModuleInitializers = []
    }

declarations :: [ClosureDecl]
declarations =
  [ function "add" [addLeft, addRight] (primitive "+#" [value addLeft, value addRight])
  , function "returnAdd" [dummy] (ValueExpr (topValue "add"))
  , function "applyTwo" [higherFunction, higherLeft, higherRight] (Apply (value higherFunction) [value higherLeft, value higherRight] [RepClosure])
  , thunk "partial" (Apply (topValue "add") [int 20] [RepClosure])
  , thunk "partialResult" (Apply (topValue "partial") [int 22] [RepSigned 64])
  , thunk "overResult" (Apply (topValue "returnAdd") [int 0, int 20, int 22] [RepSigned 64])
  , thunk "higherResult" (DirectCall (top "applyTwo") 3 [topValue "add", int 20, int 22] [RepSigned 64])
  , constructor "pair" pairConstructor [int 20, int 22]
  , function "sumPair" [pairArgument] sumPairBody
  , thunk "constructorResult" (DirectCall (top "sumPair") 1 [topValue "pair"] [RepSigned 64])
  , thunk "shared" (ValueExpr (int 21))
  , thunk "sharingResult" (primitive "+#" [topValue "shared", topValue "shared"])
  , function "sumDown" [sumArgument] sumDownBody
  , thunk "sumResult" (DirectCall (top "sumDown") 1 [int 5] [RepSigned 64])
  , constructor "ones" consConstructor [int 1, topValue "ones"]
  , function "headValue" [listArgument] headBody
  , thunk "recursiveDataResult" (DirectCall (top "headValue") 1 [topValue "ones"] [RepSigned 64])
  , constructor "cycleA" cycleAConstructor [topValue "cycleB"]
  , constructor "cycleB" cycleBConstructor [topValue "cycleA"]
  , function "even" [evenArgument] evenBody
  , function "odd" [oddArgument] oddBody
  , thunk "mutualResult" (DirectCall (top "even") 1 [int 4] [RepSigned 64])
  , thunk "main" mainBody
  ]

sumPairBody :: HsExpr
sumPairBody =
  Case
    (ValueExpr (value pairArgument))
    pairScrutinee
    [HsAlt (DataPattern pairConstructor) [pairFirst, pairSecond] (primitive "+#" [value pairFirst, value pairSecond])]

headBody :: HsExpr
headBody =
  Case
    (ValueExpr (value listArgument))
    listScrutinee
    [HsAlt (DataPattern consConstructor) [listHead, listTail] (ValueExpr (value listHead))]

sumDownBody :: HsExpr
sumDownBody =
  Case
    (ValueExpr (value sumArgument))
    sumScrutinee
    [ HsAlt (LiteralPattern (SignedLiteral 64 0)) [] (ValueExpr (int 0))
    , HsAlt DefaultPattern []
        ( Case
            (primitive "-#" [value sumArgument, int 1])
            sumDecrement
            [ HsAlt DefaultPattern []
                ( Case
                    (DirectCall (top "sumDown") 1 [value sumDecrement] [RepSigned 64])
                    sumRecursive
                    [HsAlt DefaultPattern [] (primitive "+#" [value sumArgument, value sumRecursive])]
                )
            ]
        )
    ]

evenBody :: HsExpr
evenBody = parityBody evenArgument evenScrutinee evenDecrement "odd" 1

oddBody :: HsExpr
oddBody = parityBody oddArgument oddScrutinee oddDecrement "even" 0

parityBody :: BinderId -> BinderId -> BinderId -> Text.Text -> Integer -> HsExpr
parityBody argument scrutinee decrement other base =
  Case
    (ValueExpr (value argument))
    scrutinee
    [ HsAlt (LiteralPattern (SignedLiteral 64 0)) [] (ValueExpr (int base))
    , HsAlt DefaultPattern []
        ( Case
            (primitive "-#" [value argument, int 1])
            decrement
            [HsAlt DefaultPattern [] (DirectCall (top other) 1 [value decrement] [RepSigned 64])]
        )
    ]

mainBody :: HsExpr
mainBody =
  sequencePrint
    [ topValue "partialResult"
    , topValue "overResult"
    , topValue "higherResult"
    , topValue "constructorResult"
    , topValue "sharingResult"
    , topValue "sumResult"
    , topValue "recursiveDataResult"
    , topValue "mutualResult"
    ]
    (printExpression (string "Hello Phase 4"))

sequencePrint :: [HsValue] -> HsExpr -> HsExpr
sequencePrint values final = foldr step final (zip [40 ..] values)
  where
    step (index, printed) rest =
      Case
        (printExpression printed)
        (local index "state")
        [HsAlt DefaultPattern [] rest]

printExpression :: HsValue -> HsExpr
printExpression printed =
  ExternalApplication
    ExternalCall
      { externalCallKind = OtherExternalCall "hsnet-runtime"
      , externalCallUnit = Nothing
      , externalCallName = "hsnet.printLine"
      , externalCallArgumentReps = [[RepClosure]]
      , externalCallResultReps = [RepClosure]
      }
    [printed]

function :: Text.Text -> [BinderId] -> HsExpr -> ClosureDecl
function name arguments body = declaration name ReEntrantClosure arguments (ExpressionBody body)

thunk :: Text.Text -> HsExpr -> ClosureDecl
thunk name body = declaration name UpdatableClosure [] (ExpressionBody body)

constructor :: Text.Text -> ConstructorRef -> [HsValue] -> ClosureDecl
constructor name constructorRef fields = declaration name ConstructorClosure [] (ConstructorBody constructorRef fields)

declaration :: Text.Text -> ClosureKind -> [BinderId] -> ClosureBody -> ClosureDecl
declaration name kind arguments body =
  ClosureDecl
    { closureBinder = top name
    , closureSourceSpan = SourceSpan "Phase4Semantic.hs"
    , closureKind = kind
    , closureFreeVariables = []
    , closureArguments = arguments
    , closureArity = length arguments
    , closureResultReps = [RepClosure]
    , closureBody = body
    }

primitive :: Text.Text -> [HsValue] -> HsExpr
primitive name arguments =
  PrimitiveApplication
    HsPrimOp
      { primOpKey = PrimOpKey 0
      , primOpDiagnosticName = name
      , primOpArgumentReps = replicate (length arguments) [RepSigned 64]
      , primOpResultReps = [RepSigned 64]
      }
    arguments

value :: BinderId -> HsValue
value binder = BinderValue binder [RepClosure]

topValue :: Text.Text -> HsValue
topValue = value . top

int :: Integer -> HsValue
int value' = LiteralValue (SignedLiteral 64 value') [RepSigned 64]

string :: Text.Text -> HsValue
string value' = LiteralValue (StringLiteral (ByteString.unpack (TextEncoding.encodeUtf8 value'))) [RepAddress]

top :: Text.Text -> BinderId
top name = ExternalBinder (symbol name)

symbol :: Text.Text -> HsSymbol
symbol name = HsSymbol unit moduleName' (HsOccName name) ValueNamespace

binderOccurrence :: BinderId -> Text.Text
binderOccurrence = \case
  ExternalBinder value' -> unHsOccName (symbolOcc value')
  LocalBinder value' -> unHsOccName (localOcc value')

local :: Int -> Text.Text -> BinderId
local index name = LocalBinder (LocalId moduleName' index (HsOccName name))

constructorRef :: Text.Text -> Int -> ConstructorRef
constructorRef name tag = ConstructorRef (HsSymbol unit moduleName' (HsOccName name) DataConstructorNamespace) tag

pairConstructor, consConstructor, cycleAConstructor, cycleBConstructor :: ConstructorRef
pairConstructor = constructorRef "Pair" 1
consConstructor = constructorRef "Cons" 1
cycleAConstructor = constructorRef "CycleA" 2
cycleBConstructor = constructorRef "CycleB" 3

addLeft, addRight, dummy, higherFunction, higherLeft, higherRight :: BinderId
addLeft = local 1 "left"
addRight = local 2 "right"
dummy = local 3 "dummy"
higherFunction = local 4 "function"
higherLeft = local 5 "left"
higherRight = local 6 "right"

pairArgument, pairScrutinee, pairFirst, pairSecond :: BinderId
pairArgument = local 7 "pair"
pairScrutinee = local 8 "pairCase"
pairFirst = local 9 "first"
pairSecond = local 10 "second"

sumArgument, sumScrutinee, sumDecrement, sumRecursive :: BinderId
sumArgument = local 11 "number"
sumScrutinee = local 12 "sumCase"
sumDecrement = local 13 "decrement"
sumRecursive = local 14 "recursive"

listArgument, listScrutinee, listHead, listTail :: BinderId
listArgument = local 15 "list"
listScrutinee = local 16 "listCase"
listHead = local 17 "head"
listTail = local 18 "tail"

evenArgument, evenScrutinee, evenDecrement, oddArgument, oddScrutinee, oddDecrement :: BinderId
evenArgument = local 19 "evenNumber"
evenScrutinee = local 20 "evenCase"
evenDecrement = local 21 "evenDecrement"
oddArgument = local 22 "oddNumber"
oddScrutinee = local 23 "oddCase"
oddDecrement = local 24 "oddDecrement"

unit :: HsUnitId
unit = HsUnitId "phase4-semantic"

moduleName' :: HsModuleName
moduleName' = HsModuleName "Phase4.Semantic"

assertEqual :: (Eq value, Show value) => String -> value -> value -> IO ()
assertEqual label expected actual
  | expected == actual = pure ()
  | otherwise = error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
