{-# LANGUAGE LambdaCase #-}

module HsNet.IR.Validate
  ( ValidationCode (..)
  , ValidationError (..)
  , validatePackage
  ) where

import Data.List (group, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.IR

data ValidationCode
  = DuplicateDefinition
  | UnresolvedSymbol
  | InvalidConstructorLayout
  | RepresentationMismatch
  | InvalidArity
  | InvalidInitializer
  | UnresolvedClrMember
  | UnsupportedOperation
  deriving (Eq, Ord, Read, Show)

data ValidationError = ValidationError
  { validationCode :: ValidationCode
  , validationPhase :: Text
  , validationModule :: Maybe HsModuleName
  , validationSymbol :: Maybe BinderId
  , validationSourceSpan :: Maybe SourceSpan
  , validationMessage :: Text
  }
  deriving (Eq, Ord, Read, Show)

validatePackage :: HsPackage -> [ValidationError]
validatePackage package =
  duplicateErrors
    ++ concatMap (validateModule allDefinitions arities constructors) modules
  where
    modules = hsPackageModules package
    declarations = concatMap moduleDeclarations modules
    allDefinitions = Set.fromList (map closureBinder declarations)
    arities = Map.fromList [(closureBinder declaration, closureArity declaration) | declaration <- declarations]
    constructors = Set.fromList (concatMap moduleConstructors modules)
    duplicateErrors =
      [ validationError
          DuplicateDefinition
          Nothing
          (Just binder)
          Nothing
          ("duplicate HsNet definition: " <> binderDisplayName binder)
      | binder <- duplicates (map closureBinder declarations)
      ]

validateModule
  :: Set.Set BinderId
  -> Map.Map BinderId Int
  -> Set.Set HsSymbol
  -> HsModule
  -> [ValidationError]
validateModule definitions arities constructors hsModule =
  dataTypeErrors
    ++ stringErrors
    ++ exportErrors
    ++ concatMap (validateTopGroup context) (hsModuleBindingGroups hsModule)
    ++ initializerErrors
  where
    moduleName' = hsModuleName hsModule
    externalBinders = Set.fromList (map ExternalBinder (hsModuleExternalReferences hsModule))
    context =
      ValidationContext
        { contextModule = moduleName'
        , contextDefinitions = definitions
        , contextExternalBinders = externalBinders
        , contextArities = arities
        , contextConstructors = constructors
        }
    dataTypeErrors = concatMap (validateDataType moduleName') (hsModuleDataTypes hsModule)
    stringErrors =
      [ validationError
          UnresolvedSymbol
          (Just moduleName')
          (Just (stringBinder stringDecl))
          (Just (stringSourceSpan stringDecl))
          "string declaration has no matching closure definition"
      | stringDecl <- hsModuleStringDeclarations hsModule
      , stringBinder stringDecl `Set.notMember` definitions
      ]
    knownExportSymbols =
      Set.fromList
        ( [symbol | ExternalBinder symbol <- Set.toList definitions]
            ++ Set.toList constructors
            ++ map dataTypeSymbol (hsModuleDataTypes hsModule)
            ++ hsModuleExternalReferences hsModule
        )
    exportErrors =
      [ validationError
          UnresolvedSymbol
          (Just moduleName')
          (Just (ExternalBinder symbol))
          Nothing
          "exported symbol has no HsNet declaration"
      | symbol <- hsModuleExports hsModule
      , symbol `Set.notMember` knownExportSymbols
      ]
    initializerErrors =
      [ validationError
          InvalidInitializer
          (Just moduleName')
          (Just (initializerBinder initializer))
          Nothing
          "initializer does not reference a declaration in this package"
      | initializer <- hsModuleInitializers hsModule
      , initializerBinder initializer `Set.notMember` definitions
      ]

data ValidationContext = ValidationContext
  { contextModule :: HsModuleName
  , contextDefinitions :: Set.Set BinderId
  , contextExternalBinders :: Set.Set BinderId
  , contextArities :: Map.Map BinderId Int
  , contextConstructors :: Set.Set HsSymbol
  }

validateTopGroup :: ValidationContext -> BindingGroup -> [ValidationError]
validateTopGroup context = validateGroup context (contextDefinitions context)

validateGroup :: ValidationContext -> Set.Set BinderId -> BindingGroup -> [ValidationError]
validateGroup context outerScope group =
  duplicateGroupErrors ++ concatMap validateDeclaration declarations
  where
    declarations = groupDeclarations group
    groupBinders = Set.fromList (map closureBinder declarations)
    bodyScope = case group of
      NonRecursive {} -> outerScope
      Recursive {} -> Set.union outerScope groupBinders
    duplicateGroupErrors =
      [ validationError
          DuplicateDefinition
          (Just (contextModule context))
          (Just binder)
          Nothing
          "duplicate binder in recursive group"
      | binder <- duplicates (map closureBinder declarations)
      ]
    validateDeclaration declaration = validateClosure context bodyScope declaration

validateClosure :: ValidationContext -> Set.Set BinderId -> ClosureDecl -> [ValidationError]
validateClosure context outerScope closure =
  arityErrors
    ++ duplicateArgumentErrors
    ++ freeVariableErrors
    ++ representationErrors (closureResultReps closure)
    ++ case closureBody closure of
      ExpressionBody expression -> validateExpr context expressionScope span' expression
      ConstructorBody constructor values ->
        validateConstructorRef context span' constructor
          ++ concatMap (validateValue context expressionScope span') values
  where
    span' = Just (closureSourceSpan closure)
    expressionScope = Set.unions [outerScope, Set.fromList (closureArguments closure)]
    arityErrors =
      [ validationError
          InvalidArity
          (Just (contextModule context))
          (Just (closureBinder closure))
          span'
          "closure arity does not match its argument list"
      | closureArity closure /= length (closureArguments closure)
      ]
    duplicateArgumentErrors =
      [ validationError
          DuplicateDefinition
          (Just (contextModule context))
          (Just binder)
          span'
          "duplicate closure argument"
      | binder <- duplicates (closureArguments closure)
      ]
    freeVariableErrors =
      concatMap (validateResolvedBinder context outerScope span') (closureFreeVariables closure)
    representationErrors representations =
      [ validationError
          RepresentationMismatch
          (Just (contextModule context))
          (Just (closureBinder closure))
          span'
          "closure contains an unsupported target representation"
      | any isUnsupportedRep representations
      ]

validateExpr
  :: ValidationContext
  -> Set.Set BinderId
  -> Maybe SourceSpan
  -> HsExpr
  -> [ValidationError]
validateExpr context scope span' = \case
  ValueExpr value -> validateValue context scope span' value
  DirectCall binder declaredArity arguments resultReps ->
    validateResolvedBinder context scope span' binder
      ++ concatMap (validateValue context scope span') arguments
      ++ [ validationError
             InvalidArity
             (Just (contextModule context))
             (Just binder)
             span'
             ("direct call declares arity " <> tshow declaredArity <> " but has " <> tshow (length arguments) <> " arguments")
         | declaredArity /= length arguments
         ]
      ++ [ validationError
             InvalidArity
             (Just (contextModule context))
             (Just binder)
             span'
             ("direct call arity disagrees with declaration: " <> tshow knownArity)
         | Just knownArity <- [Map.lookup binder (contextArities context)]
         , knownArity /= declaredArity
         ]
      ++ validateReps context binder span' resultReps
  Apply function arguments resultReps ->
    validateValue context scope span' function
      ++ concatMap (validateValue context scope span') arguments
      ++ validateReps context (valueBinder function) span' resultReps
  ConstructorApplication constructor arguments ->
    validateConstructorRef context span' constructor
      ++ concatMap (validateValue context scope span') arguments
  PrimitiveApplication operation arguments ->
    concatMap (validateValue context scope span') arguments
      ++ validatePrimitive context span' operation arguments
  ExternalApplication call arguments ->
    concatMap (validateValue context scope span') arguments
      ++ concatMap (validateReps context externalCallBinder span') (externalCallArgumentReps call)
      ++ validateReps context externalCallBinder span' (externalCallResultReps call)
    where
      externalCallBinder = LocalBinder (LocalId (contextModule context) (-1) (HsOccName "external-call"))
  Case scrutinee binder alternatives ->
    validateExpr context scope span' scrutinee
      ++ concatMap (validateAlternative context (Set.insert binder scope) span') alternatives
  Let group body ->
    let binders = Set.fromList (map closureBinder (groupDeclarations group))
     in validateGroup context scope group
          ++ validateExpr context (Set.union scope binders) span' body
  LetNoEscape group body ->
    let binders = Set.fromList (map closureBinder (groupDeclarations group))
     in validateGroup context scope group
          ++ validateExpr context (Set.union scope binders) span' body
  ClrExpr operation -> validateClrOperation context span' operation
  UnsupportedExpr unsupported ->
    [ ValidationError
        { validationCode = UnsupportedOperation
        , validationPhase = unsupportedPhase unsupported
        , validationModule = Just (contextModule context)
        , validationSymbol = Nothing
        , validationSourceSpan = Just (unsupportedSourceSpan unsupported)
        , validationMessage =
            "unsupported " <> unsupportedKind unsupported <> ": " <> unsupportedDetail unsupported
        }
    ]

validateAlternative
  :: ValidationContext
  -> Set.Set BinderId
  -> Maybe SourceSpan
  -> HsAlt
  -> [ValidationError]
validateAlternative context scope span' alternative =
  patternErrors
    ++ validateExpr
      context
      (Set.union scope (Set.fromList (alternativeBinders alternative)))
      span'
      (alternativeBody alternative)
  where
    patternErrors = case alternativePattern alternative of
      DataPattern constructor -> validateConstructorRef context span' constructor
      _ -> []

validateValue
  :: ValidationContext
  -> Set.Set BinderId
  -> Maybe SourceSpan
  -> HsValue
  -> [ValidationError]
validateValue context scope span' value =
  binderErrors ++ validateReps context (valueBinder value) span' (valueReps value)
  where
    binderErrors = case value of
      BinderValue binder _ -> validateResolvedBinder context scope span' binder
      LiteralValue {} -> []

validateResolvedBinder
  :: ValidationContext
  -> Set.Set BinderId
  -> Maybe SourceSpan
  -> BinderId
  -> [ValidationError]
validateResolvedBinder context scope span' binder =
  [ validationError
      UnresolvedSymbol
      (Just (contextModule context))
      (Just binder)
      span'
      ("unresolved Haskell symbol: " <> binderDisplayName binder)
  | binder `Set.notMember` scope
  , binder `Set.notMember` contextDefinitions context
  , binder `Set.notMember` contextExternalBinders context
  ]

validateConstructorRef :: ValidationContext -> Maybe SourceSpan -> ConstructorRef -> [ValidationError]
validateConstructorRef context span' constructor =
  [ validationError
      UnresolvedSymbol
      (Just (contextModule context))
      (Just (ExternalBinder (constructorSymbol constructor)))
      span'
      "constructor reference is neither declared nor external"
  | constructorSymbol constructor `Set.notMember` contextConstructors context
  , ExternalBinder (constructorSymbol constructor) `Set.notMember` contextExternalBinders context
  ]

validatePrimitive :: ValidationContext -> Maybe SourceSpan -> HsPrimOp -> [HsValue] -> [ValidationError]
validatePrimitive context span' operation arguments =
  arityErrors ++ representationErrors ++ validateReps context diagnosticBinder span' (primOpResultReps operation)
  where
    diagnosticBinder = LocalBinder (LocalId (contextModule context) (-1) (HsOccName (primOpDiagnosticName operation)))
    expected = primOpArgumentReps operation
    actual = map valueReps arguments
    arityErrors =
      [ validationError
          InvalidArity
          (Just (contextModule context))
          (Just diagnosticBinder)
          span'
          "PrimOp argument count does not match its GHC signature"
      | length expected /= length actual
      ]
    representationErrors =
      [ validationError
          RepresentationMismatch
          (Just (contextModule context))
          (Just diagnosticBinder)
          span'
          ("PrimOp argument " <> tshow index <> " representation mismatch")
      | (index, (expectedReps, actualReps)) <- zip [0 :: Int ..] (zip expected actual)
      , expectedReps /= actualReps
      ]

validateClrOperation :: ValidationContext -> Maybe SourceSpan -> ClrOperation -> [ValidationError]
validateClrOperation context span' operation =
  concatMap validateMember members ++ concatMap validateType types
  where
    members = case operation of
      ClrNew member _ -> [member]
      ClrCall _ member _ _ -> [member]
      ClrGet member _ -> [member]
      ClrSet member _ _ -> [member]
      ClrAddEvent member _ _ -> [member]
      ClrRemoveEvent member _ _ -> [member]
      ClrCast {} -> []
      ClrAwait {} -> []
    types = case operation of
      ClrCast typeRef _ -> [typeRef]
      ClrAwait typeRef _ -> [typeRef]
      _ -> []
    validateMember member =
      [ validationError
          UnresolvedClrMember
          (Just (contextModule context))
          Nothing
          span'
          ("CLR member is unresolved: " <> clrMemberName member)
      | clrMemberMetadataToken member == Nothing || not (clrTypeResolved (clrMemberDeclaringType member))
      ]
    validateType typeRef =
      [ validationError
          UnresolvedClrMember
          (Just (contextModule context))
          Nothing
          span'
          ("CLR type is unresolved: " <> clrTypeName typeRef)
      | not (clrTypeResolved typeRef)
      ]

validateDataType :: HsModuleName -> HsDataType -> [ValidationError]
validateDataType moduleName' dataType =
  duplicateTags ++ duplicateConstructors ++ concatMap validateConstructor constructors
  where
    constructors = dataTypeConstructors dataType
    duplicateTags =
      [ validationError
          InvalidConstructorLayout
          (Just moduleName')
          (Just (ExternalBinder (dataTypeSymbol dataType)))
          (Just (dataTypeSourceSpan dataType))
          ("duplicate constructor tag: " <> tshow tag)
      | tag <- duplicates (map (constructorTag . declaredConstructor) constructors)
      ]
    duplicateConstructors =
      [ validationError
          InvalidConstructorLayout
          (Just moduleName')
          (Just (ExternalBinder symbol))
          (Just (dataTypeSourceSpan dataType))
          "duplicate constructor identity"
      | symbol <- duplicates (map (constructorSymbol . declaredConstructor) constructors)
      ]
    validateConstructor constructor =
      [ validationError
          InvalidConstructorLayout
          (Just moduleName')
          (Just (ExternalBinder (constructorSymbol (declaredConstructor constructor))))
          (Just (constructorSourceSpan constructor))
          "constructor tags must be positive"
      | constructorTag (declaredConstructor constructor) <= 0
      ]
        ++ [ validationError
               RepresentationMismatch
               (Just moduleName')
               (Just (ExternalBinder (constructorSymbol (declaredConstructor constructor))))
               (Just (constructorSourceSpan constructor))
               "constructor field has an unsupported target representation"
           | any (any isUnsupportedRep) (constructorFieldReps constructor)
           ]

validateReps :: ValidationContext -> BinderId -> Maybe SourceSpan -> [HsTypeRep] -> [ValidationError]
validateReps context binder span' representations =
  [ validationError
      RepresentationMismatch
      (Just (contextModule context))
      (Just binder)
      span'
      "value has an unsupported target representation"
  | any isUnsupportedRep representations
  ]

validationError
  :: ValidationCode
  -> Maybe HsModuleName
  -> Maybe BinderId
  -> Maybe SourceSpan
  -> Text
  -> ValidationError
validationError code moduleName' symbol span' message =
  ValidationError
    { validationCode = code
    , validationPhase = "ir-validation"
    , validationModule = moduleName'
    , validationSymbol = symbol
    , validationSourceSpan = span'
    , validationMessage = message
    }

moduleDeclarations :: HsModule -> [ClosureDecl]
moduleDeclarations = concatMap groupDeclarations . hsModuleBindingGroups

groupDeclarations :: BindingGroup -> [ClosureDecl]
groupDeclarations (NonRecursive declaration) = [declaration]
groupDeclarations (Recursive declarations) = declarations

moduleConstructors :: HsModule -> [HsSymbol]
moduleConstructors =
  map (constructorSymbol . declaredConstructor)
    . concatMap dataTypeConstructors
    . hsModuleDataTypes

valueBinder :: HsValue -> BinderId
valueBinder (BinderValue binder _) = binder
valueBinder (LiteralValue _ _) = LocalBinder (LocalId (HsModuleName "<literal>") (-1) (HsOccName "literal"))

valueReps :: HsValue -> [HsTypeRep]
valueReps (BinderValue _ representations) = representations
valueReps (LiteralValue _ representations) = representations

isUnsupportedRep :: HsTypeRep -> Bool
isUnsupportedRep RepUnsupported {} = True
isUnsupportedRep (RepTuple representations) = any isUnsupportedRep representations
isUnsupportedRep _ = False

duplicates :: Ord value => [value] -> [value]
duplicates = map head . filter ((> 1) . length) . group . sort

tshow :: Show value => value -> Text
tshow = Text.pack . show
