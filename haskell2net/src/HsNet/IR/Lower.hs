{-# LANGUAGE LambdaCase #-}

module HsNet.IR.Lower
  ( lowerModule
  , lowerTypeConstructor
  , symbolFromName
  , typeRepresentations
  ) where

import Control.Monad.Trans.State.Strict
import qualified Data.ByteString as ByteString
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import GHC.Builtin.PrimOps (PrimCall (..), primOpSig, primOpTag)
import GHC.Builtin.Types.Prim (charPrimTy)
import GHC.Core (AltCon (..))
import qualified GHC.Core.DataCon as GhcDataCon
import GHC.Core.Multiplicity (scaledThing)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCon (PrimRep (..), TyCon)
import qualified GHC.Core.TyCon as GhcTyCon
import GHC.Core.Type (Type, dropForAlls, splitFunTy_maybe)
import GHC.Data.FastString (unpackFS)
import GHC.Driver.Session (DynFlags, initSDocContext)
import GHC.Stg.Syntax
import GHC.Types.Basic (FunctionOrData (..))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Literal (LitNumType (..), Literal (..))
import GHC.Types.Name (Name, nameModule_maybe, nameOccName, nameSrcSpan, nameUnique)
import GHC.Types.Name.Occurrence
  ( isDataConNameSpace
  , isTcClsNameSpace
  , isTvNameSpace
  , isVarNameSpace
  , occNameSpace
  , occNameString
  )
import GHC.Types.Unique (getKey)
import GHC.Types.RepType (typePrimRep)
import GHC.Types.Var.Set (dVarSetElems)
import qualified GHC.Unit.Module as GhcModule
import GHC.Unit.Types (toUnitId, unitIdString)
import GHC.Utils.Outputable
  ( Outputable (ppr)
  , defaultUserStyle
  , renderWithContext
  )
import HsNet.IR
import HsNet.Target (TargetDescription (targetPrimitiveWidths), PrimitiveWidths (..))

data LowerState = LowerState
  { lowerCurrentModule :: HsModuleName
  , lowerNextLocal :: Int
  , lowerBinders :: Map.Map Word64 BinderId
  , lowerKnownArities :: Map.Map BinderId Int
  , lowerExternalReferences :: Set.Set HsSymbol
  }

type Lower = State LowerState

lowerModule
  :: TargetDescription
  -> DynFlags
  -> GhcModule.Module
  -> FilePath
  -> Text
  -> [HsModuleDependency]
  -> [TyCon]
  -> [CgStgTopBinding]
  -> HsModule
lowerModule target flags ghcModule sourcePath sourceFingerprint dependencies tyCons bindings =
  let currentModule = moduleNameFromGhc ghcModule
      initial = initialLowerState currentModule
      action = do
        mapM_ registerTopBinding bindings
        dataTypes <- mapM (lowerDataType target flags currentModule) tyCons
        groups <- fmap concat (mapM (lowerTopBinding target flags currentModule) bindings)
        externals <- sort . Set.toList . lowerExternalReferences <$> get
        pure (dataTypes, groups, externals)
      ((dataTypes, groups, externals), _) = runState action initial
   in HsModule
        { hsModuleUnit = unitIdFromGhc ghcModule
        , hsModuleName = currentModule
        , hsModuleSourcePath = sourcePath
        , hsModuleSourceFingerprint = sourceFingerprint
        , hsModuleDependencies = dependencies
        , hsModuleDataTypes = dataTypes
        , hsModuleBindingGroups = map fst groups
        , hsModuleStringDeclarations = map sndString (filter isString groups)
        , hsModuleExternalReferences = externals
        , hsModuleExports = []
        , hsModuleInitializers = []
        }
  where
    isString (_, Just _) = True
    isString _ = False
    sndString (_, Just value) = value
    sndString _ = error "internal error: expected string declaration"

lowerTypeConstructor :: TargetDescription -> DynFlags -> TyCon -> Maybe HsDataType
lowerTypeConstructor target flags tyCon = do
  ghcModule <- nameModule_maybe (GhcTyCon.tyConName tyCon)
  let currentModule = moduleNameFromGhc ghcModule
  pure (evalState (lowerDataType target flags currentModule tyCon) (initialLowerState currentModule))

initialLowerState :: HsModuleName -> LowerState
initialLowerState currentModule = LowerState currentModule 0 Map.empty Map.empty Set.empty

registerTopBinding :: CgStgTopBinding -> Lower ()
registerTopBinding (StgTopLifted binding) = registerBinding binding
registerTopBinding (StgTopStringLit identifier _) = do
  _ <- binderFor identifier
  pure ()

registerBinding :: CgStgBinding -> Lower ()
registerBinding (StgNonRec identifier rhs) = registerRhs identifier rhs
registerBinding (StgRec pairs) = mapM_ (uncurry registerRhs) pairs

registerRhs :: Id -> CgStgRhs -> Lower ()
registerRhs identifier rhs = do
  binder <- binderFor identifier
  let arity = case rhs of
        StgRhsClosure _ _ _ arguments _ -> length arguments
        StgRhsCon {} -> 0
  modify' $ \state -> state {lowerKnownArities = Map.insert binder arity (lowerKnownArities state)}

lowerTopBinding
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> CgStgTopBinding
  -> Lower [(BindingGroup, Maybe StringDecl)]
lowerTopBinding target flags currentModule = \case
  StgTopLifted binding -> do
    group <- lowerBinding target flags currentModule binding
    pure [(group, Nothing)]
  StgTopStringLit identifier bytes -> do
    binder <- binderFor identifier
    pure
      [ ( NonRecursive
            ClosureDecl
              { closureBinder = binder
              , closureSourceSpan = sourceSpan flags (idName identifier)
              , closureKind = ConstructorClosure
              , closureFreeVariables = []
              , closureArguments = []
              , closureArity = 0
              , closureResultReps = [RepAddress]
              , closureBody = ExpressionBody (ValueExpr (LiteralValue (StringLiteral (ByteString.unpack bytes)) [RepAddress]))
              }
        , Just (StringDecl binder (sourceSpan flags (idName identifier)) (ByteString.unpack bytes))
        )
      ]

lowerBinding
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> CgStgBinding
  -> Lower BindingGroup
lowerBinding target flags currentModule binding = do
  registerBinding binding
  case binding of
    StgNonRec identifier rhs -> NonRecursive <$> lowerClosure target flags currentModule identifier rhs
    StgRec pairs -> Recursive <$> mapM (uncurry (lowerClosure target flags currentModule)) pairs

lowerClosure
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> Id
  -> CgStgRhs
  -> Lower ClosureDecl
lowerClosure target flags currentModule identifier rhs = do
  binder <- binderFor identifier
  case rhs of
    StgRhsClosure freeVariables _ updateFlag arguments expression -> do
      argumentBinders <- mapM binderFor arguments
      freeVariableBinders <- sort <$> mapM binderFor (dVarSetElems freeVariables)
      body <- lowerExpr target flags currentModule expression
      pure
        ClosureDecl
          { closureBinder = binder
          , closureSourceSpan = sourceSpan flags (idName identifier)
          , closureKind = lowerUpdateFlag updateFlag
          , closureFreeVariables = freeVariableBinders
          , closureArguments = argumentBinders
          , closureArity = length argumentBinders
          , closureResultReps = resultRepresentations target (length argumentBinders) (idType identifier)
          , closureBody = ExpressionBody body
          }
    StgRhsCon _ dataCon tag _ arguments -> do
      constructor <- constructorRef currentModule dataCon (constructorNumberTag dataCon tag)
      values <- mapM (lowerArg target) arguments
      pure
        ClosureDecl
          { closureBinder = binder
          , closureSourceSpan = sourceSpan flags (idName identifier)
          , closureKind = ConstructorClosure
          , closureFreeVariables = []
          , closureArguments = []
          , closureArity = 0
          , closureResultReps = [RepClosure]
          , closureBody = ConstructorBody constructor values
          }

lowerExpr
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> CgStgExpr
  -> Lower HsExpr
lowerExpr target flags currentModule = \case
  StgApp identifier arguments -> do
    function <- binderFor identifier
    values <- mapM (lowerArg target) arguments
    arities <- lowerKnownArities <$> get
    let resultReps = resultRepresentations target (length values) (idType identifier)
    pure $ case Map.lookup function arities of
      Just arity | arity == length values -> DirectCall function arity values resultReps
      _ -> Apply (BinderValue function (typeRepresentations target (idType identifier))) values resultReps
  StgLit literal -> pure (ValueExpr (lowerLiteral target literal))
  StgConApp dataCon tag arguments _ -> do
    constructor <- constructorRef currentModule dataCon (constructorNumberTag dataCon tag)
    ConstructorApplication constructor <$> mapM (lowerArg target) arguments
  StgOpApp operation arguments resultType -> do
    values <- mapM (lowerArg target) arguments
    lowerOperation target flags operation values resultType
  StgCase scrutinee identifier _ alternatives -> do
    loweredScrutinee <- lowerExpr target flags currentModule scrutinee
    caseBinder <- binderFor identifier
    loweredAlternatives <- mapM (lowerAlternative target flags currentModule) alternatives
    pure (Case loweredScrutinee caseBinder loweredAlternatives)
  StgLet _ binding body -> do
    loweredBinding <- lowerBinding target flags currentModule binding
    Let loweredBinding <$> lowerExpr target flags currentModule body
  StgLetNoEscape _ binding body -> do
    loweredBinding <- lowerBinding target flags currentModule binding
    LetNoEscape loweredBinding <$> lowerExpr target flags currentModule body
  StgTick _ expression -> lowerExpr target flags currentModule expression

lowerAlternative
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> CgStgAlt
  -> Lower HsAlt
lowerAlternative target flags currentModule (GenStgAlt altCon identifiers expression) = do
  binders <- mapM binderFor identifiers
  pattern' <- case altCon of
    DEFAULT -> pure DefaultPattern
    LitAlt literal -> pure (LiteralPattern (literalOnly target literal))
    DataAlt dataCon -> DataPattern <$> constructorRef currentModule dataCon (fromIntegral (GhcDataCon.dataConTag dataCon))
  body <- lowerExpr target flags currentModule expression
  pure (HsAlt pattern' binders body)

lowerOperation
  :: TargetDescription
  -> DynFlags
  -> StgOp
  -> [HsValue]
  -> Type
  -> Lower HsExpr
lowerOperation target flags operation values resultType = case operation of
  StgPrimOp primOp ->
    let (_, argumentTypes, signatureResult, _, _) = primOpSig primOp
     in pure
          ( PrimitiveApplication
              HsPrimOp
                { primOpKey = PrimOpKey (primOpTag primOp)
                , primOpDiagnosticName = Text.pack (render flags primOp)
                , primOpArgumentReps = map (typeRepresentations target) argumentTypes
                , primOpResultReps = typeRepresentations target signatureResult
                }
              values
          )
  StgPrimCallOp (PrimCall label unit) ->
    pure
      ( ExternalApplication
          ExternalCall
            { externalCallKind = GHCPrimCall
            , externalCallUnit = Just (HsUnitId (Text.pack (unitIdString (toUnitId unit))))
            , externalCallName = Text.pack (unpackFS label)
            , externalCallArgumentReps = map valueRepresentations values
            , externalCallResultReps = typeRepresentations target resultType
            }
          values
      )
  StgFCallOp foreignCall _ ->
    pure
      ( UnsupportedExpr
          UnsupportedNode
            { unsupportedPhase = "lowering"
            , unsupportedKind = "foreign-call"
            , unsupportedDetail = Text.pack (render flags foreignCall)
            , unsupportedSourceSpan = SourceSpan "<no location>"
            }
      )

lowerArg :: TargetDescription -> StgArg -> Lower HsValue
lowerArg target (StgVarArg identifier) = do
  binder <- binderFor identifier
  pure (BinderValue binder (typeRepresentations target (idType identifier)))
lowerArg target (StgLitArg literal) = pure (lowerLiteral target literal)

lowerLiteral :: TargetDescription -> Literal -> HsValue
lowerLiteral target literal =
  let value = literalOnly target literal
   in LiteralValue value (literalRepresentations target literal)

literalOnly :: TargetDescription -> Literal -> HsLiteral
literalOnly target = \case
  LitChar value -> CharLiteral value
  LitNumber numberType value -> case numberType of
    LitNumBigNat -> BigNaturalLiteral value
    LitNumInt -> SignedLiteral (widthInt widths) value
    LitNumInt8 -> SignedLiteral 8 value
    LitNumInt16 -> SignedLiteral 16 value
    LitNumInt32 -> SignedLiteral 32 value
    LitNumInt64 -> SignedLiteral 64 value
    LitNumWord -> UnsignedLiteral (widthWord widths) value
    LitNumWord8 -> UnsignedLiteral 8 value
    LitNumWord16 -> UnsignedLiteral 16 value
    LitNumWord32 -> UnsignedLiteral 32 value
    LitNumWord64 -> UnsignedLiteral 64 value
  LitString bytes -> StringLiteral (ByteString.unpack bytes)
  LitNullAddr -> NullAddressLiteral
  LitRubbish {} -> RubbishLiteral (RepUnsupported "rubbish-runtime-representation")
  LitFloat value -> FloatLiteral value
  LitDouble value -> DoubleLiteral value
  LitLabel label size functionOrData -> LabelLiteral (Text.pack (unpackFS label)) size (functionOrData == IsFunction)
  where
    widths = targetPrimitiveWidths target

literalRepresentations :: TargetDescription -> Literal -> [HsTypeRep]
literalRepresentations target = \case
  LitChar {} -> [RepChar32]
  LitNumber numberType _ -> case numberType of
    LitNumBigNat -> [RepClosure]
    LitNumInt -> [RepSigned (widthInt widths)]
    LitNumInt8 -> [RepSigned 8]
    LitNumInt16 -> [RepSigned 16]
    LitNumInt32 -> [RepSigned 32]
    LitNumInt64 -> [RepSigned 64]
    LitNumWord -> [RepUnsigned (widthWord widths)]
    LitNumWord8 -> [RepUnsigned 8]
    LitNumWord16 -> [RepUnsigned 16]
    LitNumWord32 -> [RepUnsigned 32]
    LitNumWord64 -> [RepUnsigned 64]
  LitString {} -> [RepAddress]
  LitNullAddr -> [RepAddress]
  LitRubbish {} -> [RepUnsupported "rubbish"]
  LitFloat {} -> [RepFloat32]
  LitDouble {} -> [RepFloat64]
  LitLabel {} -> [RepAddress]
  where
    widths = targetPrimitiveWidths target

typeRepresentations :: TargetDescription -> Type -> [HsTypeRep]
typeRepresentations target type'
  | eqType type' charPrimTy = [RepChar32]
  | otherwise = map lowerRep (typePrimRep type')
  where
    widths = targetPrimitiveWidths target
    lowerRep VoidRep = RepVoid
    lowerRep LiftedRep = RepClosure
    lowerRep UnliftedRep = RepUnliftedReference
    lowerRep Int8Rep = RepSigned 8
    lowerRep Int16Rep = RepSigned 16
    lowerRep Int32Rep = RepSigned 32
    lowerRep Int64Rep = RepSigned 64
    lowerRep IntRep = RepSigned (widthInt widths)
    lowerRep Word8Rep = RepUnsigned 8
    lowerRep Word16Rep = RepUnsigned 16
    lowerRep Word32Rep = RepUnsigned 32
    lowerRep Word64Rep = RepUnsigned 64
    lowerRep WordRep = RepUnsigned (widthWord widths)
    lowerRep AddrRep = RepAddress
    lowerRep FloatRep = RepFloat32
    lowerRep DoubleRep = RepFloat64
    lowerRep (VecRep count element) = RepVector count (Text.pack (show element))

resultRepresentations :: TargetDescription -> Int -> Type -> [HsTypeRep]
resultRepresentations target argumentCount = typeRepresentations target . dropArguments argumentCount . dropForAlls
  where
    dropArguments 0 type' = dropForAlls type'
    dropArguments remaining type' = case splitFunTy_maybe (dropForAlls type') of
      Just (_, _, _, resultType) -> dropArguments (remaining - 1) resultType
      Nothing -> type'

lowerDataType
  :: TargetDescription
  -> DynFlags
  -> HsModuleName
  -> TyCon
  -> Lower HsDataType
lowerDataType target flags currentModule tyCon = do
  let name = GhcTyCon.tyConName tyCon
  symbol <- requireSymbol name
  constructors <- mapM lowerConstructor (GhcTyCon.tyConDataCons tyCon)
  pure
    HsDataType
      { dataTypeSymbol = symbol
      , dataTypeSourceSpan = sourceSpan flags name
      , dataTypeConstructors = constructors
      }
  where
    lowerConstructor dataCon = do
      reference <- constructorRef currentModule dataCon (fromIntegral (GhcDataCon.dataConTag dataCon))
      pure
        ConstructorDecl
          { declaredConstructor = reference
          , constructorSourceSpan = sourceSpan flags (GhcDataCon.dataConName dataCon)
          , constructorFieldReps =
              map (typeRepresentations target . scaledThing) (GhcDataCon.dataConRepArgTys dataCon)
          }

constructorRef :: HsModuleName -> GhcDataCon.DataCon -> Int -> Lower ConstructorRef
constructorRef currentModule dataCon tag = do
  symbol <- requireSymbol (GhcDataCon.dataConName dataCon)
  rememberExternal currentModule symbol
  pure (ConstructorRef symbol tag)

requireSymbol :: Name -> Lower HsSymbol
requireSymbol name = case symbolFromName name of
  Just symbol -> pure symbol
  Nothing -> error "GHC supplied a non-external name where an external symbol is required"

symbolFromName :: Name -> Maybe HsSymbol
symbolFromName name = do
  ghcModule <- nameModule_maybe name
  let occurrence = nameOccName name
  pure
    HsSymbol
      { symbolUnit = unitIdFromGhc ghcModule
      , symbolModule = moduleNameFromGhc ghcModule
      , symbolOcc = HsOccName (Text.pack (occNameString occurrence))
      , symbolNamespace = lowerNamespace (occNameSpace occurrence)
      }

lowerNamespace namespace
  | isVarNameSpace namespace = ValueNamespace
  | isDataConNameSpace namespace = DataConstructorNamespace
  | isTcClsNameSpace namespace = TypeConstructorNamespace
  | isTvNameSpace namespace = TypeVariableNamespace
  | otherwise = OtherNamespace "ghc-name-space"

binderFor :: Id -> Lower BinderId
binderFor identifier = case symbolFromName name of
  Just symbol -> do
    currentModule <- lowerCurrentModule <$> get
    rememberExternal currentModule symbol
    let binder = ExternalBinder symbol
    pure binder
  Nothing -> do
    state <- get
    let key = fromIntegral (getKey (nameUnique name))
    case Map.lookup key (lowerBinders state) of
      Just binder -> pure binder
      Nothing -> do
        let index = lowerNextLocal state
            occurrence = HsOccName (Text.pack (occNameString (nameOccName name)))
            binder = LocalBinder (LocalId (lowerCurrentModule state) index occurrence)
        put
          state
            { lowerNextLocal = index + 1
            , lowerBinders = Map.insert key binder (lowerBinders state)
            }
        pure binder
  where
    name = idName identifier

rememberExternal :: HsModuleName -> HsSymbol -> Lower ()
rememberExternal currentModule symbol =
  if symbolModule symbol == currentModule
    then pure ()
    else modify' $ \state -> state {lowerExternalReferences = Set.insert symbol (lowerExternalReferences state)}

sourceSpan :: DynFlags -> Name -> SourceSpan
sourceSpan flags = SourceSpan . Text.pack . render flags . nameSrcSpan

render :: Outputable value => DynFlags -> value -> String
render flags = renderWithContext (initSDocContext flags defaultUserStyle) . ppr

unitIdFromGhc :: GhcModule.Module -> HsUnitId
unitIdFromGhc = HsUnitId . Text.pack . unitIdString . GhcModule.moduleUnitId

moduleNameFromGhc :: GhcModule.Module -> HsModuleName
moduleNameFromGhc = HsModuleName . Text.pack . GhcModule.moduleNameString . GhcModule.moduleName

lowerUpdateFlag :: UpdateFlag -> ClosureKind
lowerUpdateFlag ReEntrant = ReEntrantClosure
lowerUpdateFlag Updatable = UpdatableClosure
lowerUpdateFlag SingleEntry = SingleEntryClosure

valueRepresentations :: HsValue -> [HsTypeRep]
valueRepresentations (BinderValue _ representations) = representations
valueRepresentations (LiteralValue _ representations) = representations

constructorNumberTag :: GhcDataCon.DataCon -> ConstructorNumber -> Int
constructorNumberTag dataCon NoNumber = fromIntegral (GhcDataCon.dataConTag dataCon)
constructorNumberTag _ (Numbered tag) = tag
