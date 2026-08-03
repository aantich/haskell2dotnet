{-# LANGUAGE LambdaCase #-}

module HsNet.CIL.Validate
  ( CilValidationCode (..)
  , CilValidationError (..)
  , MethodKey (..)
  , ValidatedAssembly (..)
  , methodKey
  , validateAssembly
  ) where

import Data.List (group, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.CIL

data CilValidationCode
  = DuplicateMetadataDefinition
  | InvalidEntryPoint
  | DuplicateLabel
  | UnknownLabel
  | InvalidLocalIndex
  | InvalidArgumentIndex
  | StackUnderflow
  | StackTypeMismatch
  | StackMergeMismatch
  | InvalidReturnStack
  | InvalidExceptionRegion
  deriving (Eq, Ord, Read, Show)

data CilValidationError = CilValidationError
  { cilValidationCode :: CilValidationCode
  , cilValidationType :: Maybe Text
  , cilValidationMethod :: Maybe Text
  , cilValidationInstruction :: Maybe Int
  , cilValidationMessage :: Text
  }
  deriving (Eq, Ord, Read, Show)

data MethodKey = MethodKey
  { methodKeyNamespace :: Text
  , methodKeyType :: Text
  , methodKeyName :: Text
  , methodKeyParameters :: [CliType]
  }
  deriving (Eq, Ord, Read, Show)

data ValidatedAssembly = ValidatedAssembly
  { validatedAssemblyDef :: AssemblyDef
  , validatedMaxStacks :: Map.Map MethodKey Int
  }
  deriving (Eq, Read, Show)

validateAssembly :: AssemblyDef -> Either [CilValidationError] ValidatedAssembly
validateAssembly assembly =
  if null errors
    then Right (ValidatedAssembly assembly maxStacks)
    else Left errors
  where
    metadataErrors = validateMetadata assembly
    methodResults =
      [ (methodKey typeDef method, validateMethod typeDef method)
      | typeDef <- assemblyTypes assembly
      , method <- typeMethods typeDef
      ]
    methodErrors = concat [values | (_, Left values) <- methodResults]
    maxStacks = Map.fromList [(key, value) | (key, Right value) <- methodResults]
    errors = metadataErrors ++ methodErrors

validateMetadata :: AssemblyDef -> [CilValidationError]
validateMetadata assembly = typeErrors ++ methodErrors ++ entryPointErrors
  where
    typeNames = [(typeNamespace typeDef, typeName typeDef) | typeDef <- assemblyTypes assembly]
    typeErrors =
      [ metadataError DuplicateMetadataDefinition Nothing Nothing ("duplicate type: " <> namespace <> "." <> name)
      | (namespace, name) <- duplicates typeNames
      ]
    methodErrors = concatMap duplicateMethods (assemblyTypes assembly)
    duplicateMethods typeDef =
      [ metadataError
          DuplicateMetadataDefinition
          (Just (typeName typeDef))
          (Just name)
          "duplicate method name and signature"
      | (name, _) <- duplicates [(methodName method, map parameterType (methodParameters method)) | method <- typeMethods typeDef]
      ]
    entryPoints =
      [ method
      | typeDef <- assemblyTypes assembly
      , method <- typeMethods typeDef
      , methodIsEntryPoint method
      ]
    entryPointErrors = case assemblyKind assembly of
      Library ->
        [metadataError InvalidEntryPoint Nothing Nothing "library assembly cannot declare an entry point" | not (null entryPoints)]
      ConsoleApplication -> case entryPoints of
        [entry]
          | not (methodIsStatic entry) -> [entryError entry "entry point must be static"]
          | not (null (methodParameters entry)) -> [entryError entry "Stage 3 entry point must not have parameters"]
          | methodReturnType entry `notElem` [CliVoid, CliInt32] -> [entryError entry "entry point must return void or int32"]
          | otherwise -> []
        _ -> [metadataError InvalidEntryPoint Nothing Nothing "console assembly must declare exactly one entry point"]

    entryError method message = metadataError InvalidEntryPoint Nothing (Just (methodName method)) message

validateMethod :: TypeDef -> MethodDef -> Either [CilValidationError] Int
validateMethod typeDef method =
  if null initialErrors
    then validateFlow typeDef method labels handlerSeeds
    else Left initialErrors
  where
    body = methodBody method
    labelPairs = [(label, index) | (index, MarkLabel label) <- zip [0 ..] body]
    labels = Map.fromList labelPairs
    duplicateLabelErrors =
      [ methodError typeDef method DuplicateLabel Nothing ("duplicate label: " <> unLabel label)
      | label <- duplicates (map fst labelPairs)
      ]
    referencedLabels = concatMap instructionLabels body ++ concatMap regionLabels (methodExceptionRegions method)
    unknownLabelErrors =
      [ methodError typeDef method UnknownLabel Nothing ("unknown label: " <> unLabel label)
      | label <- Set.toList (Set.fromList referencedLabels)
      , label `Map.notMember` labels
      ]
    regionResults = map (validateRegion typeDef method labels) (methodExceptionRegions method)
    regionErrors = concat [values | Left values <- regionResults]
    handlerSeeds = concat [values | Right values <- regionResults]
    initialErrors = duplicateLabelErrors ++ unknownLabelErrors ++ regionErrors

validateRegion
  :: TypeDef
  -> MethodDef
  -> Map.Map Label Int
  -> ExceptionRegion
  -> Either [CilValidationError] [(Int, [CliType])]
validateRegion typeDef method labels region =
  case traverse (`Map.lookup` labels) (regionLabels region) of
    Nothing -> Right []
    Just [tryStart, tryEnd, handlerStart, handlerEnd]
      | tryStart >= tryEnd -> Left [error' "exception try range is empty or reversed"]
      | handlerStart >= handlerEnd -> Left [error' "exception handler range is empty or reversed"]
      | rangesOverlap (tryStart, tryEnd) (handlerStart, handlerEnd) -> Left [error' "try and handler ranges overlap"]
      | otherwise ->
          Right
            [ ( handlerStart
              , case exceptionHandlerKind region of
                  CatchHandler typeRef -> [CliNamed typeRef]
                  FinallyHandler -> []
              )
            ]
    _ -> Right []
  where
    error' = methodError typeDef method InvalidExceptionRegion Nothing

validateFlow
  :: TypeDef
  -> MethodDef
  -> Map.Map Label Int
  -> [(Int, [CliType])]
  -> Either [CilValidationError] Int
validateFlow typeDef method labels handlerSeeds = go initialQueue Map.empty 0 []
  where
    body = methodBody method
    initialQueue = (0, []) : handlerSeeds

    go [] _ maximumStack errors
      | null errors = Right maximumStack
      | otherwise = Left (reverse errors)
    go ((index, stack) : pending) seen maximumStack errors
      | index < 0 || index > length body = go pending seen maximumStack errors
      | index == length body =
          case Map.lookup index seen of
            Just _ -> go pending seen maximumStack errors
            Nothing ->
              go
                pending
                (Map.insert index stack seen)
                maximumStack
                (methodError typeDef method InvalidReturnStack (Just index) "control flow reaches the end of the method without a terminating instruction" : errors)
      | otherwise = case Map.lookup index seen of
          Just existing
            | existing == stack -> go pending seen maximumStack errors
            | otherwise ->
                go
                  pending
                  seen
                  maximumStack
                  (methodError typeDef method StackMergeMismatch (Just index) "control-flow paths merge with different evaluation stacks" : errors)
          Nothing ->
            let seen' = Map.insert index stack seen
                maximumStack' = max maximumStack (length stack)
             in case transferInstruction method labels index stack (body !! index) of
                  Left (code, message) ->
                    go pending seen' maximumStack' (methodError typeDef method code (Just index) message : errors)
                  Right successors -> go (successors ++ pending) seen' maximumStack' errors

transferInstruction
  :: MethodDef
  -> Map.Map Label Int
  -> Int
  -> [CliType]
  -> CilInstruction
  -> Either (CilValidationCode, Text) [(Int, [CliType])]
transferInstruction method labels index stack instruction = case instruction of
  MarkLabel {} -> next stack
  Nop -> next stack
  LoadNull -> next (CliObject : stack)
  LoadInt32 {} -> next (CliInt32 : stack)
  LoadInt64 {} -> next (CliInt64 : stack)
  LoadFloat32 {} -> next (CliFloat32 : stack)
  LoadFloat64 {} -> next (CliFloat64 : stack)
  LoadString {} -> next (CliString : stack)
  LoadArgument argumentIndex -> do
    argumentType <- indexType InvalidArgumentIndex "argument" argumentIndex (methodArgumentTypes method)
    next (argumentType : stack)
  StoreArgument argumentIndex -> do
    argumentType <- indexType InvalidArgumentIndex "argument" argumentIndex (methodArgumentTypes method)
    remaining <- popExpected argumentType stack
    next remaining
  LoadLocal localIndex -> do
    localType' <- indexType InvalidLocalIndex "local" localIndex (map localType (methodLocals method))
    next (localType' : stack)
  StoreLocal localIndex -> do
    localType' <- indexType InvalidLocalIndex "local" localIndex (map localType (methodLocals method))
    remaining <- popExpected localType' stack
    next remaining
  LoadStaticField field -> next (fieldRefType field : stack)
  StoreStaticField field -> popExpected (fieldRefType field) stack >>= next
  Duplicate -> case stack of
    value : rest -> next (value : value : rest)
    [] -> underflow
  Pop -> popOne stack >>= next
  Add -> binaryNumeric stack >>= next
  Subtract -> binaryNumeric stack >>= next
  Multiply -> binaryNumeric stack >>= next
  Divide -> binaryNumeric stack >>= next
  Remainder -> binaryNumeric stack >>= next
  CompareEqual -> compareValues stack >>= next
  CompareGreaterThan -> compareValues stack >>= next
  CompareLessThan -> compareValues stack >>= next
  Branch label -> branchTo label stack
  BranchIfTrue label -> popOne stack >>= \remaining -> branchAndNext label remaining
  BranchIfFalse label -> popOne stack >>= \remaining -> branchAndNext label remaining
  Switch branchLabels -> do
    remaining <- popExpected CliInt32 stack
    targets <- traverse (\label -> target label remaining) branchLabels
    fallthrough <- next remaining
    pure (targets ++ fallthrough)
  Call callSite -> do
    remaining <- popCallArguments (methodRefSignature (callMethod callSite)) stack
    next (pushReturn (signatureReturnType (methodRefSignature (callMethod callSite))) remaining)
  NewObject constructor -> do
    remaining <- popParameters (signatureParameters (methodRefSignature constructor)) stack
    next (CliNamed (methodRefDeclaringType constructor) : remaining)
  LoadFunctionPointer {} -> next (CliNativeInt : stack)
  NewArray elementType -> do
    remaining <- popExpected CliInt32 stack
    next (CliArray elementType : remaining)
  LoadArrayLength -> case stack of
    CliArray _ : remaining -> next (CliNativeInt : remaining)
    _ -> mismatch "ldlen requires an array"
  LoadElementInt32 -> case stack of
    indexType' : CliArray CliInt32 : remaining | indexType' `elem` [CliInt32, CliNativeInt] -> next (CliInt32 : remaining)
    _ -> mismatch "ldelem.i4 requires an int32 array and index"
  StoreElementInt32 -> case stack of
    CliInt32 : indexType' : CliArray CliInt32 : remaining | indexType' `elem` [CliInt32, CliNativeInt] -> next remaining
    _ -> mismatch "stelem.i4 requires int32 value, index, and array"
  LoadElementReference -> case stack of
    indexType' : CliArray element : remaining
      | indexType' `elem` [CliInt32, CliNativeInt] && isReferenceType element -> next (element : remaining)
    _ -> mismatch "ldelem.ref requires a reference array and index"
  StoreElementReference -> case stack of
    value : indexType' : CliArray element : remaining
      | indexType' `elem` [CliInt32, CliNativeInt]
      , isReferenceType element
      , compatible element value -> next remaining
    _ -> mismatch "stelem.ref requires a compatible reference value, index, and array"
  Throw -> case stack of
    value : _ | isReferenceType value -> pure []
    _ -> mismatch "throw requires an object reference"
  Leave label
    | null stack -> branchTo label []
    | otherwise -> mismatch "leave requires an empty evaluation stack"
  EndFinally
    | null stack -> pure []
    | otherwise -> mismatch "endfinally requires an empty evaluation stack"
  Return -> validateReturn method stack >> pure []
  where
    next nextStack = pure [(index + 1, nextStack)]
    target label targetStack = case Map.lookup label labels of
      Just targetIndex -> Right (targetIndex, targetStack)
      Nothing -> Left (UnknownLabel, "unknown branch label: " <> unLabel label)
    branchTo label targetStack = (: []) <$> target label targetStack
    branchAndNext label targetStack = do
      branch <- target label targetStack
      fallthrough <- next targetStack
      pure (branch : fallthrough)
    underflow = Left (StackUnderflow, "evaluation stack underflow")
    mismatch message = Left (StackTypeMismatch, message)

validateReturn :: MethodDef -> [CliType] -> Either (CilValidationCode, Text) ()
validateReturn method stack = case methodReturnType method of
  CliVoid
    | null stack -> Right ()
    | otherwise -> Left (InvalidReturnStack, "void return requires an empty evaluation stack")
  expected -> case stack of
    [actual] | compatible expected actual -> Right ()
    _ -> Left (InvalidReturnStack, "non-void return requires exactly one compatible value")

popCallArguments :: MethodSignature -> [CliType] -> Either (CilValidationCode, Text) [CliType]
popCallArguments signature stack = do
  afterParameters <- popParameters (signatureParameters signature) stack
  if signatureHasThis signature
    then case afterParameters of
      receiver : remaining | isReferenceType receiver -> Right remaining
      _ -> Left (StackTypeMismatch, "instance call requires a receiver")
    else Right afterParameters

popParameters :: [CliType] -> [CliType] -> Either (CilValidationCode, Text) [CliType]
popParameters parameters stack = foldl step (Right stack) (reverse parameters)
  where
    step result expected = result >>= popExpected expected

popExpected :: CliType -> [CliType] -> Either (CilValidationCode, Text) [CliType]
popExpected expected = \case
  actual : remaining
    | compatible expected actual -> Right remaining
    | otherwise -> Left (StackTypeMismatch, "expected " <> cilTypeDisplay expected <> " but found " <> cilTypeDisplay actual)
  [] -> Left (StackUnderflow, "evaluation stack underflow")

popOne :: [CliType] -> Either (CilValidationCode, Text) [CliType]
popOne (_ : remaining) = Right remaining
popOne [] = Left (StackUnderflow, "evaluation stack underflow")

binaryNumeric :: [CliType] -> Either (CilValidationCode, Text) [CliType]
binaryNumeric (right : left : remaining)
  | right == left && isNumeric right = Right (right : remaining)
  | otherwise = Left (StackTypeMismatch, "arithmetic operands must have the same numeric type")
binaryNumeric _ = Left (StackUnderflow, "binary arithmetic requires two values")

compareValues :: [CliType] -> Either (CilValidationCode, Text) [CliType]
compareValues (right : left : remaining)
  | right == left = Right (CliInt32 : remaining)
  | otherwise = Left (StackTypeMismatch, "comparison operands must have the same type")
compareValues _ = Left (StackUnderflow, "comparison requires two values")

indexType
  :: CilValidationCode
  -> Text
  -> Int
  -> [CliType]
  -> Either (CilValidationCode, Text) CliType
indexType code label index values
  | index < 0 || index >= length values = Left (code, label <> " index out of range: " <> tshow index)
  | otherwise = Right (values !! index)

methodArgumentTypes :: MethodDef -> [CliType]
methodArgumentTypes method =
  [CliObject | not (methodIsStatic method)] ++ map parameterType (methodParameters method)

pushReturn :: CliType -> [CliType] -> [CliType]
pushReturn CliVoid stack = stack
pushReturn returnType stack = returnType : stack

compatible :: CliType -> CliType -> Bool
compatible expected actual
  | expected == actual = True
compatible CliBoolean CliInt32 = True
compatible CliObject actual = isReferenceType actual
compatible (CliNamed expected) (CliNamed actual) = expected == actual
compatible _ _ = False

isReferenceType :: CliType -> Bool
isReferenceType CliObject = True
isReferenceType CliString = True
isReferenceType CliArray {} = True
isReferenceType CliNamed {} = True
isReferenceType _ = False

isNumeric :: CliType -> Bool
isNumeric value = value `elem` [CliInt32, CliInt64, CliNativeInt, CliFloat32, CliFloat64]

instructionLabels :: CilInstruction -> [Label]
instructionLabels (Branch label) = [label]
instructionLabels (BranchIfTrue label) = [label]
instructionLabels (BranchIfFalse label) = [label]
instructionLabels (Switch labels) = labels
instructionLabels (Leave label) = [label]
instructionLabels _ = []

regionLabels :: ExceptionRegion -> [Label]
regionLabels region =
  [ exceptionTryStart region
  , exceptionTryEnd region
  , exceptionHandlerStart region
  , exceptionHandlerEnd region
  ]

rangesOverlap :: (Int, Int) -> (Int, Int) -> Bool
rangesOverlap (firstStart, firstEnd) (secondStart, secondEnd) =
  firstStart < secondEnd && secondStart < firstEnd

methodKey :: TypeDef -> MethodDef -> MethodKey
methodKey typeDef method =
  MethodKey
    { methodKeyNamespace = typeNamespace typeDef
    , methodKeyType = typeName typeDef
    , methodKeyName = methodName method
    , methodKeyParameters = map parameterType (methodParameters method)
    }

methodError
  :: TypeDef
  -> MethodDef
  -> CilValidationCode
  -> Maybe Int
  -> Text
  -> CilValidationError
methodError typeDef method code instruction message =
  CilValidationError code (Just (typeName typeDef)) (Just (methodName method)) instruction message

metadataError
  :: CilValidationCode
  -> Maybe Text
  -> Maybe Text
  -> Text
  -> CilValidationError
metadataError code typeName' methodName' message =
  CilValidationError code typeName' methodName' Nothing message

duplicates :: Ord value => [value] -> [value]
duplicates = map head . filter ((> 1) . length) . group . sort

tshow :: Show value => value -> Text
tshow = Text.pack . show
