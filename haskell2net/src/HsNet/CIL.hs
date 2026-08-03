module HsNet.CIL
  ( AssemblyDef (..)
  , AssemblyKind (..)
  , AssemblyRef (..)
  , CallSite (..)
  , CilInstruction (..)
  , CliType (..)
  , EventDef (..)
  , ExceptionHandlerKind (..)
  , ExceptionRegion (..)
  , FieldDef (..)
  , FieldRef (..)
  , GenericParameterDef (..)
  , InterfaceImpl (..)
  , Label (..)
  , LocalDef (..)
  , MethodDef (..)
  , MethodRef (..)
  , MethodSignature (..)
  , MethodVisibility (..)
  , ParameterDef (..)
  , PropertyDef (..)
  , SourceMapEntry (..)
  , TypeDef (..)
  , TypeRef (..)
  , TypeSpec (..)
  , TypeVisibility (..)
  , cilTypeDisplay
  , consoleTypeRef
  , objectTypeRef
  , systemConsole
  , systemRuntime
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

data AssemblyKind = Library | ConsoleApplication
  deriving (Eq, Ord, Read, Show, Generic)

data AssemblyRef = AssemblyRef
  { assemblyRefName :: Text
  , assemblyRefVersion :: (Int, Int, Int, Int)
  , assemblyRefPublicKeyToken :: Maybe Text
  }
  deriving (Eq, Ord, Read, Show, Generic)

data TypeRef = TypeRef
  { typeRefAssembly :: AssemblyRef
  , typeRefNamespace :: Text
  , typeRefName :: Text
  }
  deriving (Eq, Ord, Read, Show, Generic)

data TypeSpec
  = ConcreteType CliType
  | GenericInstance TypeRef [CliType]
  | PointerType CliType
  | ByReferenceType CliType
  deriving (Eq, Ord, Read, Show, Generic)

data CliType
  = CliVoid
  | CliBoolean
  | CliChar
  | CliInt32
  | CliInt64
  | CliNativeInt
  | CliFloat32
  | CliFloat64
  | CliString
  | CliObject
  | CliArray CliType
  | CliNamed TypeRef
  | CliGenericTypeParameter Int
  | CliGenericMethodParameter Int
  | CliByRef CliType
  deriving (Eq, Ord, Read, Show, Generic)

data ParameterDef = ParameterDef
  { parameterName :: Text
  , parameterType :: CliType
  }
  deriving (Eq, Ord, Read, Show, Generic)

data MethodSignature = MethodSignature
  { signatureHasThis :: Bool
  , signatureGenericArity :: Int
  , signatureParameters :: [CliType]
  , signatureReturnType :: CliType
  }
  deriving (Eq, Ord, Read, Show, Generic)

data MethodRef = MethodRef
  { methodRefDeclaringType :: TypeRef
  , methodRefName :: Text
  , methodRefSignature :: MethodSignature
  }
  deriving (Eq, Ord, Read, Show, Generic)

data CallSite = CallSite
  { callMethod :: MethodRef
  , callVirtual :: Bool
  }
  deriving (Eq, Ord, Read, Show, Generic)

data LocalDef = LocalDef
  { localName :: Text
  , localType :: CliType
  }
  deriving (Eq, Ord, Read, Show, Generic)

newtype Label = Label {unLabel :: Text}
  deriving (Eq, Ord, Read, Show, Generic)

data CilInstruction
  = MarkLabel Label
  | Nop
  | LoadNull
  | LoadInt32 Int
  | LoadInt64 Integer
  | LoadFloat32 Float
  | LoadFloat64 Double
  | LoadString Text
  | LoadArgument Int
  | StoreArgument Int
  | LoadLocal Int
  | StoreLocal Int
  | LoadStaticField FieldRef
  | StoreStaticField FieldRef
  | Duplicate
  | Pop
  | Add
  | Subtract
  | Multiply
  | Divide
  | Remainder
  | CompareEqual
  | CompareGreaterThan
  | CompareLessThan
  | Branch Label
  | BranchIfTrue Label
  | BranchIfFalse Label
  | Switch [Label]
  | Call CallSite
  | NewObject MethodRef
  | LoadFunctionPointer MethodRef
  | NewArray CliType
  | LoadArrayLength
  | LoadElementInt32
  | StoreElementInt32
  | LoadElementReference
  | StoreElementReference
  | Throw
  | Leave Label
  | EndFinally
  | Return
  deriving (Eq, Ord, Read, Show, Generic)

data ExceptionHandlerKind
  = CatchHandler TypeRef
  | FinallyHandler
  deriving (Eq, Ord, Read, Show, Generic)

data ExceptionRegion = ExceptionRegion
  { exceptionTryStart :: Label
  , exceptionTryEnd :: Label
  , exceptionHandlerStart :: Label
  , exceptionHandlerEnd :: Label
  , exceptionHandlerKind :: ExceptionHandlerKind
  }
  deriving (Eq, Ord, Read, Show, Generic)

data MethodVisibility = PrivateMethod | AssemblyMethod | PublicMethod
  deriving (Eq, Ord, Read, Show, Generic)

data MethodDef = MethodDef
  { methodName :: Text
  , methodVisibility :: MethodVisibility
  , methodIsStatic :: Bool
  , methodIsEntryPoint :: Bool
  , methodGenericParameters :: [GenericParameterDef]
  , methodParameters :: [ParameterDef]
  , methodReturnType :: CliType
  , methodLocals :: [LocalDef]
  , methodInitLocals :: Bool
  , methodBody :: [CilInstruction]
  , methodExceptionRegions :: [ExceptionRegion]
  , methodSourceMap :: [SourceMapEntry]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data FieldDef = FieldDef
  { fieldName :: Text
  , fieldType :: CliType
  , fieldIsStatic :: Bool
  , fieldIsPublic :: Bool
  }
  deriving (Eq, Ord, Read, Show, Generic)

data FieldRef = FieldRef
  { fieldRefDeclaringType :: TypeRef
  , fieldRefName :: Text
  , fieldRefType :: CliType
  }
  deriving (Eq, Ord, Read, Show, Generic)

data PropertyDef = PropertyDef
  { propertyName :: Text
  , propertyType :: CliType
  , propertyGetter :: Maybe Text
  , propertySetter :: Maybe Text
  }
  deriving (Eq, Ord, Read, Show, Generic)

data EventDef = EventDef
  { eventName :: Text
  , eventType :: TypeRef
  , eventAdder :: Text
  , eventRemover :: Text
  }
  deriving (Eq, Ord, Read, Show, Generic)

newtype InterfaceImpl = InterfaceImpl {interfaceType :: TypeRef}
  deriving (Eq, Ord, Read, Show, Generic)

data GenericParameterDef = GenericParameterDef
  { genericParameterName :: Text
  , genericParameterIndex :: Int
  , genericParameterReferenceType :: Bool
  , genericParameterValueType :: Bool
  , genericParameterDefaultConstructor :: Bool
  , genericParameterConstraints :: [TypeRef]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data TypeVisibility = InternalType | PublicType
  deriving (Eq, Ord, Read, Show, Generic)

data TypeDef = TypeDef
  { typeNamespace :: Text
  , typeName :: Text
  , typeVisibility :: TypeVisibility
  , typeIsAbstract :: Bool
  , typeIsSealed :: Bool
  , typeBaseType :: Maybe TypeRef
  , typeGenericParameters :: [GenericParameterDef]
  , typeInterfaces :: [InterfaceImpl]
  , typeFields :: [FieldDef]
  , typeMethods :: [MethodDef]
  , typeProperties :: [PropertyDef]
  , typeEvents :: [EventDef]
  }
  deriving (Eq, Ord, Read, Show, Generic)

data SourceMapEntry = SourceMapEntry
  { sourceMapInstruction :: Int
  , sourceMapFile :: FilePath
  , sourceMapStartLine :: Int
  , sourceMapStartColumn :: Int
  , sourceMapEndLine :: Int
  , sourceMapEndColumn :: Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data AssemblyDef = AssemblyDef
  { assemblyName :: Text
  , assemblyVersion :: (Int, Int, Int, Int)
  , assemblyModuleName :: Text
  , assemblyKind :: AssemblyKind
  , assemblyReferences :: [AssemblyRef]
  , assemblyTypes :: [TypeDef]
  }
  deriving (Eq, Ord, Read, Show, Generic)

systemRuntime :: AssemblyRef
systemRuntime = AssemblyRef "System.Runtime" (10, 0, 0, 0) Nothing

objectTypeRef :: TypeRef
objectTypeRef = TypeRef systemRuntime "System" "Object"

consoleTypeRef :: TypeRef
consoleTypeRef = TypeRef systemConsole "System" "Console"

systemConsole :: AssemblyRef
systemConsole = AssemblyRef "System.Console" (10, 0, 0, 0) Nothing

cilTypeDisplay :: CliType -> Text
cilTypeDisplay CliVoid = "void"
cilTypeDisplay CliBoolean = "bool"
cilTypeDisplay CliChar = "char"
cilTypeDisplay CliInt32 = "int32"
cilTypeDisplay CliInt64 = "int64"
cilTypeDisplay CliNativeInt = "native int"
cilTypeDisplay CliFloat32 = "float32"
cilTypeDisplay CliFloat64 = "float64"
cilTypeDisplay CliString = "string"
cilTypeDisplay CliObject = "object"
cilTypeDisplay (CliArray element) = cilTypeDisplay element <> "[]"
cilTypeDisplay (CliNamed typeRef) = typeRefNamespace typeRef <> "." <> typeRefName typeRef
cilTypeDisplay (CliGenericTypeParameter index) = "!" <> fromInt index
cilTypeDisplay (CliGenericMethodParameter index) = "!!" <> fromInt index
cilTypeDisplay (CliByRef value) = cilTypeDisplay value <> "&"

fromInt :: Int -> Text
fromInt = Text.pack . show
