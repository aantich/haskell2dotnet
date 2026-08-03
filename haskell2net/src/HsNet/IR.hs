module HsNet.IR
  ( AltPattern (..)
  , BinderId (..)
  , BindingGroup (..)
  , CallKind (..)
  , ClrAssemblyRef (..)
  , ClrMemberRef (..)
  , ClrOperation (..)
  , ClrTypeRef (..)
  , ClosureBody (..)
  , ClosureDecl (..)
  , ClosureKind (..)
  , ConstructorDecl (..)
  , ConstructorRef (..)
  , ExternalCall (..)
  , ExternalCallKind (..)
  , HsAlt (..)
  , HsDataType (..)
  , HsExpr (..)
  , HsInitializer (..)
  , HsLiteral (..)
  , HsModule (..)
  , HsModuleDependency (..)
  , HsModuleName (..)
  , HsNamespace (..)
  , HsOccName (..)
  , HsPackage (..)
  , HsPrimOp (..)
  , HsSymbol (..)
  , HsTypeRep (..)
  , HsUnitId (..)
  , HsValue (..)
  , LocalId (..)
  , PrimOpKey (..)
  , SourceSpan (..)
  , StringDecl (..)
  , UnsupportedNode (..)
  , binderDisplayName
  ) where

import Data.Text (Text)
import Data.Word (Word8)
import GHC.Generics (Generic)
import HsNet.Target (AbiVersion, TargetDescription)

newtype HsUnitId = HsUnitId {unHsUnitId :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

newtype HsModuleName = HsModuleName {unHsModuleName :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

newtype HsOccName = HsOccName {unHsOccName :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

data HsNamespace
  = ValueNamespace
  | DataConstructorNamespace
  | TypeConstructorNamespace
  | TypeVariableNamespace
  | OtherNamespace Text
  deriving (Eq, Ord, Read, Show, Generic)

data HsSymbol = HsSymbol
  { symbolUnit :: HsUnitId
  , symbolModule :: HsModuleName
  , symbolOcc :: HsOccName
  , symbolNamespace :: HsNamespace
  }
  deriving (Eq, Ord, Read, Show, Generic)

data LocalId = LocalId
  { localModule :: HsModuleName
  , localIndex :: Int
  , localOcc :: HsOccName
  }
  deriving (Eq, Ord, Read, Show, Generic)

data BinderId
  = ExternalBinder HsSymbol
  | LocalBinder LocalId
  deriving (Eq, Ord, Read, Show, Generic)

newtype SourceSpan = SourceSpan {unSourceSpan :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

data HsTypeRep
  = RepVoid
  | RepClosure
  | RepUnliftedReference
  | RepSigned Int
  | RepUnsigned Int
  | RepFloat32
  | RepFloat64
  | RepChar32
  | RepAddress
  | RepVector Int Text
  | RepTuple [HsTypeRep]
  | RepUnsupported Text
  deriving (Eq, Ord, Read, Show, Generic)

data HsLiteral
  = CharLiteral Char
  | SignedLiteral Int Integer
  | UnsignedLiteral Int Integer
  | BigNaturalLiteral Integer
  | StringLiteral [Word8]
  | NullAddressLiteral
  | FloatLiteral Rational
  | DoubleLiteral Rational
  | LabelLiteral Text (Maybe Int) Bool
  | RubbishLiteral HsTypeRep
  deriving (Eq, Ord, Read, Show, Generic)

data HsValue
  = BinderValue BinderId [HsTypeRep]
  | LiteralValue HsLiteral [HsTypeRep]
  deriving (Eq, Ord, Read, Show, Generic)

newtype PrimOpKey = PrimOpKey {unPrimOpKey :: Int}
  deriving (Eq, Ord, Read, Show, Generic)

data HsPrimOp = HsPrimOp
  { primOpKey :: PrimOpKey
  , primOpDiagnosticName :: Text
  , primOpArgumentReps :: [[HsTypeRep]]
  , primOpResultReps :: [HsTypeRep]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data ConstructorRef = ConstructorRef
  { constructorSymbol :: HsSymbol
  , constructorTag :: Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data ClosureKind
  = ReEntrantClosure
  | UpdatableClosure
  | SingleEntryClosure
  | ConstructorClosure
  deriving (Eq, Ord, Read, Show, Generic)

data ClosureBody
  = ExpressionBody HsExpr
  | ConstructorBody ConstructorRef [HsValue]
  deriving (Eq, Ord, Read, Show, Generic)

data ClosureDecl = ClosureDecl
  { closureBinder :: BinderId
  , closureSourceSpan :: SourceSpan
  , closureKind :: ClosureKind
  , closureFreeVariables :: [BinderId]
  , closureArguments :: [BinderId]
  , closureArity :: Int
  , closureResultReps :: [HsTypeRep]
  , closureBody :: ClosureBody
  }
  deriving (Eq, Ord, Read, Show, Generic)

data StringDecl = StringDecl
  { stringBinder :: BinderId
  , stringSourceSpan :: SourceSpan
  , stringBytes :: [Word8]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data BindingGroup
  = NonRecursive ClosureDecl
  | Recursive [ClosureDecl]
  deriving (Eq, Ord, Read, Show, Generic)

data AltPattern
  = DefaultPattern
  | DataPattern ConstructorRef
  | LiteralPattern HsLiteral
  deriving (Eq, Ord, Read, Show, Generic)

data HsAlt = HsAlt
  { alternativePattern :: AltPattern
  , alternativeBinders :: [BinderId]
  , alternativeBody :: HsExpr
  }
  deriving (Eq, Ord, Read, Show, Generic)

data ExternalCallKind
  = GHCPrimCall
  | CCall
  | CApiCall
  | JavaScriptCall
  | OtherExternalCall Text
  deriving (Eq, Ord, Read, Show, Generic)

data ExternalCall = ExternalCall
  { externalCallKind :: ExternalCallKind
  , externalCallUnit :: Maybe HsUnitId
  , externalCallName :: Text
  , externalCallArgumentReps :: [[HsTypeRep]]
  , externalCallResultReps :: [HsTypeRep]
  }
  deriving (Eq, Ord, Read, Show, Generic)

newtype ClrAssemblyRef = ClrAssemblyRef {clrAssemblyName :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

data ClrTypeRef = ClrTypeRef
  { clrTypeAssembly :: ClrAssemblyRef
  , clrTypeNamespace :: Text
  , clrTypeName :: Text
  , clrTypeArity :: Int
  , clrTypeResolved :: Bool
  }
  deriving (Eq, Ord, Read, Show, Generic)

data ClrMemberRef = ClrMemberRef
  { clrMemberDeclaringType :: ClrTypeRef
  , clrMemberName :: Text
  , clrMemberParameterTypes :: [ClrTypeRef]
  , clrMemberReturnType :: Maybe ClrTypeRef
  , clrMemberMetadataToken :: Maybe Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data CallKind = StaticCall | InstanceCall | VirtualCall
  deriving (Eq, Ord, Read, Show, Generic)

data ClrOperation
  = ClrNew ClrMemberRef [HsValue]
  | ClrCall CallKind ClrMemberRef (Maybe HsValue) [HsValue]
  | ClrGet ClrMemberRef HsValue
  | ClrSet ClrMemberRef HsValue HsValue
  | ClrAddEvent ClrMemberRef HsValue HsValue
  | ClrRemoveEvent ClrMemberRef HsValue HsValue
  | ClrCast ClrTypeRef HsValue
  | ClrAwait ClrTypeRef HsValue
  deriving (Eq, Ord, Read, Show, Generic)

data UnsupportedNode = UnsupportedNode
  { unsupportedPhase :: Text
  , unsupportedKind :: Text
  , unsupportedDetail :: Text
  , unsupportedSourceSpan :: SourceSpan
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsExpr
  = ValueExpr HsValue
  | DirectCall BinderId Int [HsValue] [HsTypeRep]
  | Apply HsValue [HsValue] [HsTypeRep]
  | ConstructorApplication ConstructorRef [HsValue]
  | PrimitiveApplication HsPrimOp [HsValue]
  | ExternalApplication ExternalCall [HsValue]
  | Case HsExpr BinderId [HsAlt]
  | Let BindingGroup HsExpr
  | LetNoEscape BindingGroup HsExpr
  | ClrExpr ClrOperation
  | UnsupportedExpr UnsupportedNode
  deriving (Eq, Ord, Read, Show, Generic)

data ConstructorDecl = ConstructorDecl
  { declaredConstructor :: ConstructorRef
  , constructorSourceSpan :: SourceSpan
  , constructorFieldReps :: [[HsTypeRep]]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsDataType = HsDataType
  { dataTypeSymbol :: HsSymbol
  , dataTypeSourceSpan :: SourceSpan
  , dataTypeConstructors :: [ConstructorDecl]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsModuleDependency = HsModuleDependency
  { moduleDependencyUnit :: Maybe HsUnitId
  , moduleDependencyName :: HsModuleName
  , moduleDependencyIsSource :: Bool
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsInitializer = HsInitializer
  { initializerBinder :: BinderId
  , initializerPriority :: Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsModule = HsModule
  { hsModuleUnit :: HsUnitId
  , hsModuleName :: HsModuleName
  , hsModuleSourcePath :: FilePath
  , hsModuleSourceFingerprint :: Text
  , hsModuleDependencies :: [HsModuleDependency]
  , hsModuleDataTypes :: [HsDataType]
  , hsModuleBindingGroups :: [BindingGroup]
  , hsModuleStringDeclarations :: [StringDecl]
  , hsModuleExternalReferences :: [HsSymbol]
  , hsModuleExports :: [HsSymbol]
  , hsModuleInitializers :: [HsInitializer]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data HsPackage = HsPackage
  { hsPackageUnit :: HsUnitId
  , hsPackageAbiVersion :: AbiVersion
  , hsPackageTarget :: TargetDescription
  , hsPackageModules :: [HsModule]
  }
  deriving (Eq, Ord, Read, Show, Generic)

binderDisplayName :: BinderId -> Text
binderDisplayName (ExternalBinder symbol) = unHsOccName (symbolOcc symbol)
binderDisplayName (LocalBinder local) = unHsOccName (localOcc local)
