{-# LANGUAGE LambdaCase #-}

module HsNet.CIL.RuntimeLower
  ( RuntimeLowerError (..)
  , RuntimeLowerOptions (..)
  , lowerRuntimeProgram
  ) where

import Control.Monad (forM, forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.ByteString as ByteString
import HsNet.CIL
import HsNet.IR
import HsNet.Package.Naming
import HsNet.Package.Manifest
import HsNet.Runtime.ABI

data RuntimeLowerOptions = RuntimeLowerOptions
  { runtimeProgramAssemblyName :: Text
  , runtimeProgramEntryPoint :: Maybe BinderId
  , runtimeProgramEntryArguments :: [HsValue]
  , runtimeProgramPrintResult :: Bool
  , runtimeProgramDependencies :: [PackageManifest]
  }
  deriving (Eq, Ord, Read, Show)

data RuntimeLowerError = RuntimeLowerError
  { runtimeLowerBinder :: Maybe BinderId
  , runtimeLowerMessage :: Text
  }
  deriving (Eq, Ord, Read, Show)

data TopInfo = TopInfo
  { topDeclaration :: ClosureDecl
  , topOwnerType :: TypeRef
  , topField :: FieldRef
  , topEntryMethod :: MethodRef
  }

data ValueLocation
  = ArgumentElement Int Int
  | LocalValue Int
  | TopValue FieldRef

data CompileContext = CompileContext
  { contextTopValues :: Map.Map BinderId TopInfo
  , contextExternalValues :: Map.Map ManifestSymbol FieldRef
  , contextValues :: Map.Map BinderId ValueLocation
  }

data CompileState = CompileState
  { compileLocals :: [LocalDef]
  , compileNextLabel :: Int
  }

type Compile = StateT CompileState (Either RuntimeLowerError)

lowerRuntimeProgram :: RuntimeLowerOptions -> HsPackage -> Either [RuntimeLowerError] AssemblyDef
lowerRuntimeProgram options package = case buildProgram options package of
  Left failure -> Left [failure]
  Right assembly -> Right assembly

buildProgram :: RuntimeLowerOptions -> HsPackage -> Either RuntimeLowerError AssemblyDef
buildProgram options package = do
  manifest <- either (Left . RuntimeLowerError Nothing . Text.pack . show) Right
    (manifestFromPackageWithDependencies package (runtimeProgramDependencies options))
  let dependencies =
        filter
          ((`elem` manifestDependencyUnits manifest) . manifestUnit)
          (runtimeProgramDependencies options)
      assemblyReference = AssemblyRef (runtimeProgramAssemblyName options) (1, 0, 0, 0) Nothing
      modules = hsPackageModules package
      moduleTypes = Map.fromList [(hsModuleName hsModule, generatedModuleType assemblyReference hsModule) | hsModule <- modules]
      declarations = [(hsModuleName hsModule, declaration) | hsModule <- modules, declaration <- moduleDeclarations hsModule]
      topValues = Map.fromList [(closureBinder declaration, topInfo assemblyReference moduleTypes moduleName declaration) | (moduleName, declaration) <- declarations]
      externalValues = dependencyFields dependencies
  if Map.size topValues /= length declarations
    then Left (RuntimeLowerError Nothing "duplicate top-level HsNet binder during runtime lowering")
    else pure ()
  entry <- forM (runtimeProgramEntryPoint options) $ \entryBinder ->
    maybe
      (Left (RuntimeLowerError (Just entryBinder) "runtime entry binder is not defined in this package"))
      Right
      (Map.lookup entryBinder topValues)
  generatedTypes <- forM modules (compileModule topValues externalValues moduleTypes)
  initializer <- compileInitializer assemblyReference topValues externalValues dependencies
  coordinator <- coordinatorType assemblyReference options topValues externalValues entry initializer
  pure
    AssemblyDef
      { assemblyName = runtimeProgramAssemblyName options
      , assemblyVersion = (1, 0, 0, 0)
      , assemblyModuleName = runtimeProgramAssemblyName options <> ".dll"
      , assemblyKind = maybe Library (const ConsoleApplication) entry
      , assemblyReferences = [systemRuntime, runtimeAssembly] ++ map dependencyAssemblyRef dependencies
      , assemblyTypes = generatedTypes ++ [coordinator]
      }

moduleDeclarations :: HsModule -> [ClosureDecl]
moduleDeclarations = concatMap fromGroup . hsModuleBindingGroups
  where
    fromGroup (NonRecursive declaration) = [declaration]
    fromGroup (Recursive declarations) = declarations

generatedModuleType :: AssemblyRef -> HsModule -> TypeRef
generatedModuleType assemblyReference hsModule =
  TypeRef assemblyReference generatedModuleNamespace (moduleOwnerName (hsModuleName hsModule))

topInfo :: AssemblyRef -> Map.Map HsModuleName TypeRef -> HsModuleName -> ClosureDecl -> TopInfo
topInfo _ moduleTypes moduleName declaration =
  let owner = moduleTypes Map.! moduleName
      field = FieldRef owner (closureFieldName (closureBinder declaration)) closureType
      entry = MethodRef owner (closureEntryName (closureBinder declaration)) entrySignature
   in TopInfo declaration owner field entry

compileModule :: Map.Map BinderId TopInfo -> Map.Map ManifestSymbol FieldRef -> Map.Map HsModuleName TypeRef -> HsModule -> Either RuntimeLowerError TypeDef
compileModule topValues externalValues moduleTypes hsModule = do
  let owner = moduleTypes Map.! hsModuleName hsModule
      declarations = moduleDeclarations hsModule
      infos = map (topValues Map.!) (map closureBinder declarations)
  methods <- fmap concat (mapM (compileEntryMethod topValues externalValues) infos)
  pure
    TypeDef
      { typeNamespace = typeRefNamespace owner
      , typeName = typeRefName owner
      , typeVisibility = PublicType
      , typeIsAbstract = True
      , typeIsSealed = True
      , typeBaseType = Just objectTypeRef
      , typeGenericParameters = []
      , typeInterfaces = []
      , typeFields = [FieldDef (fieldRefName (topField info)) closureType True True | info <- infos]
      , typeMethods = methods
      , typeProperties = []
      , typeEvents = []
      }

compileEntryMethod :: Map.Map BinderId TopInfo -> Map.Map ManifestSymbol FieldRef -> TopInfo -> Either RuntimeLowerError [MethodDef]
compileEntryMethod topValues externalValues info = case closureBody declaration of
  ConstructorBody {} -> Right []
  ExpressionBody expression -> do
    let argumentLocations =
          Map.fromList
            ( zipWith (\index binder -> (binder, ArgumentElement 1 index)) [0 ..] (closureArguments declaration)
                ++ zipWith (\index binder -> (binder, ArgumentElement 0 index)) [0 ..] (closureFreeVariables declaration)
            )
        context = CompileContext topValues externalValues argumentLocations
        initialState = CompileState [] 0
    (instructions, finalState) <- runStateT (compileExpression context expression) initialState
    pure
      [ MethodDef
          { methodName = methodRefName (topEntryMethod info)
          , methodVisibility = AssemblyMethod
          , methodIsStatic = True
          , methodIsEntryPoint = False
          , methodGenericParameters = []
          , methodParameters = [ParameterDef "freeVariables" closureArrayType, ParameterDef "arguments" closureArrayType]
          , methodReturnType = closureType
          , methodLocals = compileLocals finalState
          , methodInitLocals = True
          , methodBody = instructions ++ [Return]
          , methodExceptionRegions = []
          , methodSourceMap = []
          }
      ]
  where
    declaration = topDeclaration info

compileInitializer :: AssemblyRef -> Map.Map BinderId TopInfo -> Map.Map ManifestSymbol FieldRef -> [PackageManifest] -> Either RuntimeLowerError MethodDef
compileInitializer assemblyReference topValues externalValues dependencies = do
  definitions <- fmap concat $ forM (Map.toAscList topValues) $ \(_, info) -> do
    actual <- compileTopClosure topValues externalValues info
    pure ([LoadStaticField (topField info)] ++ actual ++ [Call (staticCall backpatchMethod)])
  let initializedField = FieldRef (TypeRef assemblyReference "HsNet" "Program") "__initialized" CliBoolean
      done = Label "package_initialized"
      dependencyInitializers = [Call (staticCall (dependencyInitializer dependency)) | dependency <- dependencies]
      allocations = concat [[Call (staticCall indirectionMethod), StoreStaticField (topField info)] | (_, info) <- Map.toAscList topValues]
  pure
    MethodDef
      { methodName = "Initialize"
      , methodVisibility = PublicMethod
      , methodIsStatic = True
      , methodIsEntryPoint = False
      , methodGenericParameters = []
      , methodParameters = []
      , methodReturnType = CliVoid
      , methodLocals = []
      , methodInitLocals = False
      , methodBody =
          [LoadStaticField initializedField, BranchIfTrue done, LoadInt32 1, StoreStaticField initializedField]
            ++ dependencyInitializers
            ++ allocations
            ++ definitions
            ++ [MarkLabel done, Return]
      , methodExceptionRegions = []
      , methodSourceMap = []
      }

compileTopClosure :: Map.Map BinderId TopInfo -> Map.Map ManifestSymbol FieldRef -> TopInfo -> Either RuntimeLowerError [CilInstruction]
compileTopClosure topValues externalValues info = case closureBody declaration of
  ConstructorBody constructor values -> do
    fields <- runSimple (compileValuesArray (CompileContext topValues externalValues Map.empty) values)
    pure (LoadInt32 (constructorTag constructor) : fields ++ [Call (staticCall constructorMethod)])
  ExpressionBody _
    | closureKind declaration == UpdatableClosure || closureKind declaration == SingleEntryClosure || closureKind declaration == ConstructorClosure ->
        pure (emptyClosureArray ++ delegateInstructions info ++ [Call (staticCall thunkMethod)])
    | otherwise ->
        pure (LoadInt32 (closureArity declaration) : emptyClosureArray ++ delegateInstructions info ++ [Call (staticCall functionMethod)])
  where
    declaration = topDeclaration info

delegateInstructions :: TopInfo -> [CilInstruction]
delegateInstructions info =
  [ LoadNull
  , LoadFunctionPointer (topEntryMethod info)
  , NewObject entryCodeConstructor
  ]

coordinatorType :: AssemblyRef -> RuntimeLowerOptions -> Map.Map BinderId TopInfo -> Map.Map ManifestSymbol FieldRef -> Maybe TopInfo -> MethodDef -> Either RuntimeLowerError TypeDef
coordinatorType assemblyReference options topValues externalValues entry initializer = do
  let initializeRef = MethodRef (TypeRef assemblyReference "HsNet" "Program") "Initialize" (MethodSignature False 0 [] CliVoid)
  mainMethod <- forM entry $ \entryInfo -> do
    entryInstructions <-
      if null (runtimeProgramEntryArguments options)
        then pure [LoadStaticField (topField entryInfo), Call (staticCall enterMethod)]
        else do
          arguments <- runSimple (compileValuesArray (CompileContext topValues externalValues Map.empty) (runtimeProgramEntryArguments options))
          pure ([LoadStaticField (topField entryInfo)] ++ arguments ++ [Call (staticCall applyMethod), Call (staticCall enterMethod)])
    let afterEntry
          | runtimeProgramPrintResult options = [Call (staticCall printLineMethod), Pop]
          | otherwise = [Pop]
    pure
      MethodDef
        { methodName = "Main"
        , methodVisibility = PublicMethod
        , methodIsStatic = True
        , methodIsEntryPoint = True
        , methodGenericParameters = []
        , methodParameters = []
        , methodReturnType = CliVoid
        , methodLocals = []
        , methodInitLocals = False
        , methodBody = [Call (staticCall initializeRef)] ++ entryInstructions ++ afterEntry ++ [Return]
        , methodExceptionRegions = []
        , methodSourceMap = []
        }
  pure TypeDef
    { typeNamespace = "HsNet"
    , typeName = "Program"
    , typeVisibility = PublicType
    , typeIsAbstract = True
    , typeIsSealed = True
    , typeBaseType = Just objectTypeRef
    , typeGenericParameters = []
    , typeInterfaces = []
    , typeFields = [FieldDef "__initialized" CliBoolean True False]
    , typeMethods = initializer : maybe [] pure mainMethod
    , typeProperties = []
    , typeEvents = []
    }

compileExpression :: CompileContext -> HsExpr -> Compile [CilInstruction]
compileExpression context = \case
  ValueExpr value -> compileValue context value
  DirectCall binder _ arguments _ -> compileApplication context (BinderValue binder [RepClosure]) arguments
  Apply function arguments _ -> compileApplication context function arguments
  ConstructorApplication constructor arguments -> do
    fields <- compileValuesArray context arguments
    pure (LoadInt32 (constructorTag constructor) : fields ++ [Call (staticCall constructorMethod)])
  PrimitiveApplication primitive arguments -> do
    method <- liftEither (primitiveMethod primitive (length arguments))
    values <- fmap concat (mapM (compileValue context) arguments)
    pure (values ++ [Call (staticCall method)])
  ExternalApplication external arguments
    | externalCallName external == "hsnet.printLine" && length arguments == 1 -> do
        value <- compileValue context (head arguments)
        pure (value ++ [Call (staticCall printLineMethod)])
    | otherwise -> lowerFailure Nothing ("unsupported runtime external call: " <> externalCallName external)
  Case scrutinee binder alternatives -> compileCase context scrutinee binder alternatives
  Let {} -> lowerFailure Nothing "local let closure lowering is not implemented in the Phase 4 vertical slice"
  LetNoEscape {} -> lowerFailure Nothing "local let-no-escape lowering is not implemented in the Phase 4 vertical slice"
  ClrExpr {} -> lowerFailure Nothing "CLR expressions belong to the managed interop stages"
  UnsupportedExpr unsupported -> lowerFailure Nothing ("unsupported HsNet expression: " <> unsupportedDetail unsupported)

compileApplication :: CompileContext -> HsValue -> [HsValue] -> Compile [CilInstruction]
compileApplication context function arguments = do
  functionInstructions <- compileValue context function
  argumentInstructions <- compileValuesArray context arguments
  pure (functionInstructions ++ argumentInstructions ++ [Call (staticCall applyMethod)])

compileValuesArray :: CompileContext -> [HsValue] -> Compile [CilInstruction]
compileValuesArray context values = do
  elements <- forM (zip [0 ..] values) $ \(index, value) -> do
    instructions <- compileValue context value
    pure ([Duplicate, LoadInt32 index] ++ instructions ++ [StoreElementReference])
  pure ([LoadInt32 (length values), NewArray closureType] ++ concat elements)

compileValue :: CompileContext -> HsValue -> Compile [CilInstruction]
compileValue context = \case
  BinderValue binder _ -> case Map.lookup binder (contextValues context) of
    Just (ArgumentElement argument index) -> pure [LoadArgument argument, LoadInt32 index, LoadElementReference]
    Just (LocalValue index) -> pure [LoadLocal index]
    Just (TopValue field) -> pure [LoadStaticField field]
    Nothing -> case Map.lookup binder (contextTopValues context) of
      Just info -> pure [LoadStaticField (topField info)]
      Nothing -> case binder of
        ExternalBinder symbol -> case Map.lookup (manifestSymbol symbol) (contextExternalValues context) of
          Just field -> pure [LoadStaticField field]
          Nothing -> lowerFailure (Just binder) "unresolved runtime dependency binder"
        LocalBinder {} -> lowerFailure (Just binder) "unresolved runtime value binder"
  LiteralValue literal _ -> compileLiteral literal

compileLiteral :: HsLiteral -> Compile [CilInstruction]
compileLiteral = \case
  SignedLiteral _ value -> integer64 value intValueMethod
  UnsignedLiteral _ value -> integer64 value wordValueMethod
  BigNaturalLiteral value -> integer64 value wordValueMethod
  CharLiteral value -> pure [LoadInt32 (fromEnum value), Call (staticCall charValueMethod)]
  FloatLiteral value -> pure [LoadFloat32 (fromRational value), Call (staticCall floatValueMethod)]
  DoubleLiteral value -> pure [LoadFloat64 (fromRational value), Call (staticCall doubleValueMethod)]
  StringLiteral bytes ->
    pure [LoadString (TextEncoding.decodeUtf8With lenientDecode (ByteString.pack bytes)), Call (staticCall stringValueMethod)]
  NullAddressLiteral -> lowerFailure Nothing "null address literals require the address runtime"
  LabelLiteral {} -> lowerFailure Nothing "label literals require the address runtime"
  RubbishLiteral {} -> lowerFailure Nothing "rubbish literals cannot be materialized"
  where
    integer64 value method
      | value < toInteger (minBound :: Int64) || value > toInteger (maxBound :: Int64) = lowerFailure Nothing "integer literal exceeds the Phase 4 64-bit primitive range"
      | otherwise = pure [LoadInt64 value, Call (staticCall method)]

compileCase :: CompileContext -> HsExpr -> BinderId -> [HsAlt] -> Compile [CilInstruction]
compileCase context scrutinee binder alternatives = do
  scrutineeLocal <- allocateLocal (binderName binder <> "_scrutinee") closureType
  resultLocal <- allocateLocal "case_result" closureType
  done <- freshLabel "case_done"
  scrutineeInstructions <- compileExpression context scrutinee
  let caseContext = context {contextValues = Map.insert binder (LocalValue scrutineeLocal) (contextValues context)}
  alternativesInstructions <- fmap concat $ forM (zip [0 ..] alternatives) $ \(index, alternative) -> do
    next <- freshLabel ("case_next_" <> Text.pack (show index))
    test <- compilePatternTest scrutineeLocal (alternativePattern alternative) next
    let binders = alternativeBinders alternative
    (bindings, locations) <- compilePatternBindings scrutineeLocal (alternativePattern alternative) binders
    body <- compileExpression (caseContext {contextValues = Map.union locations (contextValues caseContext)}) (alternativeBody alternative)
    pure (test ++ bindings ++ body ++ [StoreLocal resultLocal, Branch done, MarkLabel next])
  pure
    ( scrutineeInstructions
        ++ [Call (staticCall enterMethod), StoreLocal scrutineeLocal]
        ++ alternativesInstructions
        ++ [Call (staticCall patternFailureMethod), StoreLocal resultLocal, MarkLabel done, LoadLocal resultLocal]
    )

compilePatternTest :: Int -> AltPattern -> Label -> Compile [CilInstruction]
compilePatternTest _ DefaultPattern _ = pure []
compilePatternTest scrutinee (DataPattern constructor) next =
  pure
    [ LoadLocal scrutinee
    , Call (staticCall constructorTagMethod)
    , LoadInt32 (constructorTag constructor)
    , CompareEqual
    , BranchIfFalse next
    ]
compilePatternTest scrutinee (LiteralPattern literal) next = case literal of
  SignedLiteral _ value ->
    pure
      [ LoadLocal scrutinee
      , Call (staticCall unboxIntMethod)
      , LoadInt64 value
      , CompareEqual
      , BranchIfFalse next
      ]
  CharLiteral value ->
    pure
      [ LoadLocal scrutinee
      , Call (staticCall unboxCharMethod)
      , LoadInt32 (fromEnum value)
      , CompareEqual
      , BranchIfFalse next
      ]
  _ -> lowerFailure Nothing "Phase 4 case lowering supports signed integer, character, and constructor patterns"

compilePatternBindings :: Int -> AltPattern -> [BinderId] -> Compile ([CilInstruction], Map.Map BinderId ValueLocation)
compilePatternBindings _ DefaultPattern [] = pure ([], Map.empty)
compilePatternBindings _ (LiteralPattern _) [] = pure ([], Map.empty)
compilePatternBindings scrutinee (DataPattern _) binders = do
  pairs <- forM (zip [0 ..] binders) $ \(fieldIndex, binder) -> do
    local <- allocateLocal (binderName binder) closureType
    pure
      ( [LoadLocal scrutinee, LoadInt32 fieldIndex, Call (staticCall constructorFieldMethod), StoreLocal local]
      , (binder, LocalValue local)
      )
  pure (concatMap fst pairs, Map.fromList (map snd pairs))
compilePatternBindings _ _ _ = lowerFailure Nothing "pattern binder count does not match the supported runtime pattern"

primitiveMethod :: HsPrimOp -> Int -> Either RuntimeLowerError MethodRef
primitiveMethod primitive arity = case (primOpDiagnosticName primitive, arity) of
  ("+#", 2) -> Right (binaryPrim "AddInt")
  ("-#", 2) -> Right (binaryPrim "SubtractInt")
  ("*#", 2) -> Right (binaryPrim "MultiplyInt")
  ("quotInt#", 2) -> Right (binaryPrim "QuotientInt")
  ("remInt#", 2) -> Right (binaryPrim "RemainderInt")
  ("==#", 2) -> Right (binaryPrim "EqualInt")
  ("<#", 2) -> Right (binaryPrim "LessInt")
  (">#", 2) -> Right (binaryPrim "GreaterInt")
  ("plusWord#", 2) -> Right (binaryPrim "AddWord")
  ("and#", 2) -> Right (binaryPrim "AndWord")
  ("eqChar#", 2) -> Right (binaryPrim "EqualChar")
  ("plusFloat#", 2) -> Right (binaryPrim "AddFloat")
  ("plusDouble#", 2) -> Right (binaryPrim "AddDouble")
  ("stateToken#", 0) -> Right (runtimePrimMethod "StateToken" [] closureType)
  _ -> Left (RuntimeLowerError Nothing ("unsupported Phase 4 PrimOp: " <> primOpDiagnosticName primitive))
  where
    binaryPrim name = runtimePrimMethod name [closureType, closureType] closureType

runSimple :: Compile [CilInstruction] -> Either RuntimeLowerError [CilInstruction]
runSimple action = fst <$> runStateT action (CompileState [] 0)

allocateLocal :: Text -> CliType -> Compile Int
allocateLocal name valueType = do
  state <- get
  let index = length (compileLocals state)
  put state {compileLocals = compileLocals state ++ [LocalDef name valueType]}
  pure index

freshLabel :: Text -> Compile Label
freshLabel prefix = do
  state <- get
  put state {compileNextLabel = compileNextLabel state + 1}
  pure (Label (prefix <> "_" <> Text.pack (show (compileNextLabel state))))

lowerFailure :: Maybe BinderId -> Text -> Compile value
lowerFailure binder message = lift (Left (RuntimeLowerError binder message))

liftEither :: Either RuntimeLowerError value -> Compile value
liftEither = either (lift . Left) pure

binderName :: BinderId -> Text
binderName = sanitizeIdentifier . binderDisplayName

closureType :: CliType
closureType = CliNamed closureTypeRef

entrySignature :: MethodSignature
entrySignature = MethodSignature False 0 [closureArrayType, closureArrayType] closureType

staticCall :: MethodRef -> CallSite
staticCall method = CallSite method False

emptyClosureArray :: [CilInstruction]
emptyClosureArray = [LoadInt32 0, NewArray closureType]

functionMethod, thunkMethod, constructorMethod, indirectionMethod, backpatchMethod :: MethodRef
functionMethod = runtimeFactoryMethod "Function" [CliInt32, closureArrayType, CliNamed entryCodeTypeRef] closureType
thunkMethod = runtimeFactoryMethod "Thunk" [closureArrayType, CliNamed entryCodeTypeRef] closureType
constructorMethod = runtimeFactoryMethod "Constructor" [CliInt32, closureArrayType] closureType
indirectionMethod = runtimeFactoryMethod "Indirection" [] closureType
backpatchMethod = runtimeFactoryMethod "Backpatch" [closureType, closureType] CliVoid

applyMethod, enterMethod, constructorTagMethod, constructorFieldMethod, unboxIntMethod, unboxCharMethod, patternFailureMethod :: MethodRef
applyMethod = runtimeOpsMethod "Apply" [closureType, closureArrayType] closureType
enterMethod = runtimeOpsMethod "Enter" [closureType] closureType
constructorTagMethod = runtimeOpsMethod "ConstructorTag" [closureType] CliInt32
constructorFieldMethod = runtimeOpsMethod "ConstructorField" [closureType, CliInt32] closureType
unboxIntMethod = runtimeOpsMethod "Int" [closureType] CliInt64
unboxCharMethod = runtimeOpsMethod "Char" [closureType] CliInt32
patternFailureMethod = runtimeOpsMethod "PatternMatchFailure" [] closureType

intValueMethod, wordValueMethod, charValueMethod, floatValueMethod, doubleValueMethod, stringValueMethod :: MethodRef
intValueMethod = runtimeValuesMethod "Int" [CliInt64] closureType
wordValueMethod = runtimeValuesMethod "Word" [CliInt64] closureType
charValueMethod = runtimeValuesMethod "Char" [CliInt32] closureType
floatValueMethod = runtimeValuesMethod "Float" [CliFloat32] closureType
doubleValueMethod = runtimeValuesMethod "Double" [CliFloat64] closureType
stringValueMethod = runtimeValuesMethod "String" [CliString] closureType

printLineMethod :: MethodRef
printLineMethod = runtimeIoMethod "PrintLine" [closureType] closureType

dependencyFields :: [PackageManifest] -> Map.Map ManifestSymbol FieldRef
dependencyFields dependencies = Map.fromList
  [ ( manifestClrHaskellSymbol mapping
    , FieldRef
        (TypeRef (dependencyAssemblyRef dependency) namespace name)
        member
        closureType
    )
  | dependency <- dependencies
  , mapping <- manifestClrMappings dependency
  , Just member <- [manifestClrMember mapping]
  , let (namespace, name) = splitTypeName (manifestClrType mapping)
  ]

dependencyAssemblyRef :: PackageManifest -> AssemblyRef
dependencyAssemblyRef manifest = AssemblyRef (manifestAssemblyName manifest) (1, 0, 0, 0) Nothing

dependencyInitializer :: PackageManifest -> MethodRef
dependencyInitializer manifest =
  let (namespace, name) = splitTypeName (manifestInitializerType manifest)
   in MethodRef
        (TypeRef (dependencyAssemblyRef manifest) namespace name)
        (manifestInitializerMember manifest)
        (MethodSignature False 0 [] CliVoid)

splitTypeName :: Text -> (Text, Text)
splitTypeName fullName =
  let (prefix, name) = Text.breakOnEnd "." fullName
   in (Text.dropEnd 1 prefix, name)
