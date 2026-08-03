{-# LANGUAGE LambdaCase #-}

module HsNet.CIL.Json
  ( encodeValidatedAssembly
  ) where

import Data.Aeson
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import HsNet.CIL
import HsNet.CIL.Validate

encodeValidatedAssembly :: ValidatedAssembly -> LazyByteString.ByteString
encodeValidatedAssembly validated = encode (assemblyJson validated)

assemblyJson :: ValidatedAssembly -> Value
assemblyJson validated =
  object
    [ "name" .= assemblyName assembly
    , "version" .= versionJson (assemblyVersion assembly)
    , "moduleName" .= assemblyModuleName assembly
    , "kind" .= case assemblyKind assembly of Library -> ("library" :: Text); ConsoleApplication -> "console"
    , "references" .= map assemblyRefJson (assemblyReferences assembly)
    , "types" .= map (typeJson validated) (assemblyTypes assembly)
    ]
  where
    assembly = validatedAssemblyDef validated

assemblyRefJson :: AssemblyRef -> Value
assemblyRefJson reference =
  object
    [ "name" .= assemblyRefName reference
    , "version" .= versionJson (assemblyRefVersion reference)
    , "publicKeyToken" .= assemblyRefPublicKeyToken reference
    ]

typeRefJson :: TypeRef -> Value
typeRefJson typeRef =
  object
    [ "assembly" .= assemblyRefJson (typeRefAssembly typeRef)
    , "namespace" .= typeRefNamespace typeRef
    , "name" .= typeRefName typeRef
    ]

cliTypeJson :: CliType -> Value
cliTypeJson = \case
  CliVoid -> primitive "void"
  CliBoolean -> primitive "bool"
  CliChar -> primitive "char"
  CliInt32 -> primitive "int32"
  CliInt64 -> primitive "int64"
  CliNativeInt -> primitive "native-int"
  CliFloat32 -> primitive "float32"
  CliFloat64 -> primitive "float64"
  CliString -> primitive "string"
  CliObject -> primitive "object"
  CliArray element -> object ["kind" .= ("array" :: Text), "element" .= cliTypeJson element]
  CliNamed typeRef -> object ["kind" .= ("named" :: Text), "type" .= typeRefJson typeRef]
  CliGenericTypeParameter index -> object ["kind" .= ("generic-type" :: Text), "index" .= index]
  CliGenericMethodParameter index -> object ["kind" .= ("generic-method" :: Text), "index" .= index]
  CliByRef value -> object ["kind" .= ("byref" :: Text), "element" .= cliTypeJson value]
  where
    primitive name = object ["kind" .= (name :: Text)]

typeJson :: ValidatedAssembly -> TypeDef -> Value
typeJson validated typeDef =
  object
    [ "namespace" .= typeNamespace typeDef
    , "name" .= typeName typeDef
    , "visibility" .= visibility
    , "abstract" .= typeIsAbstract typeDef
    , "sealed" .= typeIsSealed typeDef
    , "baseType" .= fmap typeRefJson (typeBaseType typeDef)
    , "genericParameters" .= map genericParameterJson (typeGenericParameters typeDef)
    , "interfaces" .= map (typeRefJson . interfaceType) (typeInterfaces typeDef)
    , "fields" .= map fieldJson (typeFields typeDef)
    , "methods" .= map (methodJson validated typeDef) (typeMethods typeDef)
    , "properties" .= map propertyJson (typeProperties typeDef)
    , "events" .= map eventJson (typeEvents typeDef)
    ]
  where
    visibility = case typeVisibility typeDef of InternalType -> ("internal" :: Text); PublicType -> "public"

fieldJson :: FieldDef -> Value
fieldJson field =
  object
    [ "name" .= fieldName field
    , "type" .= cliTypeJson (fieldType field)
    , "static" .= fieldIsStatic field
    , "public" .= fieldIsPublic field
    ]

methodJson :: ValidatedAssembly -> TypeDef -> MethodDef -> Value
methodJson validated typeDef method =
  object
    [ "name" .= methodName method
    , "visibility" .= visibility
    , "static" .= methodIsStatic method
    , "entryPoint" .= methodIsEntryPoint method
    , "genericParameters" .= map genericParameterJson (methodGenericParameters method)
    , "parameters" .= map parameterJson (methodParameters method)
    , "returnType" .= cliTypeJson (methodReturnType method)
    , "locals" .= map localJson (methodLocals method)
    , "initLocals" .= methodInitLocals method
    , "maxStack" .= Map.findWithDefault 0 (methodKey typeDef method) (validatedMaxStacks validated)
    , "instructions" .= map instructionJson (methodBody method)
    , "exceptionRegions" .= map exceptionRegionJson (methodExceptionRegions method)
    , "sourceMap" .= map sourceMapJson (methodSourceMap method)
    ]
  where
    visibility = case methodVisibility method of
      PrivateMethod -> ("private" :: Text)
      AssemblyMethod -> "assembly"
      PublicMethod -> "public"

parameterJson :: ParameterDef -> Value
parameterJson parameter = object ["name" .= parameterName parameter, "type" .= cliTypeJson (parameterType parameter)]

localJson :: LocalDef -> Value
localJson local = object ["name" .= localName local, "type" .= cliTypeJson (localType local)]

genericParameterJson :: GenericParameterDef -> Value
genericParameterJson parameter =
  object
    [ "name" .= genericParameterName parameter
    , "index" .= genericParameterIndex parameter
    , "referenceType" .= genericParameterReferenceType parameter
    , "valueType" .= genericParameterValueType parameter
    , "defaultConstructor" .= genericParameterDefaultConstructor parameter
    , "constraints" .= map typeRefJson (genericParameterConstraints parameter)
    ]

propertyJson :: PropertyDef -> Value
propertyJson property =
  object
    [ "name" .= propertyName property
    , "type" .= cliTypeJson (propertyType property)
    , "getter" .= propertyGetter property
    , "setter" .= propertySetter property
    ]

eventJson :: EventDef -> Value
eventJson event =
  object
    [ "name" .= eventName event
    , "type" .= typeRefJson (eventType event)
    , "adder" .= eventAdder event
    , "remover" .= eventRemover event
    ]

instructionJson :: CilInstruction -> Value
instructionJson = \case
  MarkLabel label -> op "label" ["label" .= unLabel label]
  Nop -> op "nop" []
  LoadNull -> op "ldnull" []
  LoadInt32 value -> op "ldc.i4" ["value" .= value]
  LoadInt64 value -> op "ldc.i8" ["value" .= value]
  LoadFloat32 value -> op "ldc.r4" ["value" .= value]
  LoadFloat64 value -> op "ldc.r8" ["value" .= value]
  LoadString value -> op "ldstr" ["value" .= value]
  LoadArgument index -> op "ldarg" ["index" .= index]
  StoreArgument index -> op "starg" ["index" .= index]
  LoadLocal index -> op "ldloc" ["index" .= index]
  StoreLocal index -> op "stloc" ["index" .= index]
  LoadStaticField field -> op "ldsfld" ["field" .= fieldRefJson field]
  StoreStaticField field -> op "stsfld" ["field" .= fieldRefJson field]
  Duplicate -> op "dup" []
  Pop -> op "pop" []
  Add -> op "add" []
  Subtract -> op "sub" []
  Multiply -> op "mul" []
  Divide -> op "div" []
  Remainder -> op "rem" []
  CompareEqual -> op "ceq" []
  CompareGreaterThan -> op "cgt" []
  CompareLessThan -> op "clt" []
  Branch label -> branch "br" label
  BranchIfTrue label -> branch "brtrue" label
  BranchIfFalse label -> branch "brfalse" label
  Switch labels -> op "switch" ["labels" .= map unLabel labels]
  Call callSite -> op "call" ["method" .= methodRefJson (callMethod callSite), "virtual" .= callVirtual callSite]
  NewObject constructor -> op "newobj" ["method" .= methodRefJson constructor]
  LoadFunctionPointer method -> op "ldftn" ["method" .= methodRefJson method]
  NewArray element -> op "newarr" ["type" .= cliTypeJson element]
  LoadArrayLength -> op "ldlen" []
  LoadElementInt32 -> op "ldelem.i4" []
  StoreElementInt32 -> op "stelem.i4" []
  LoadElementReference -> op "ldelem.ref" []
  StoreElementReference -> op "stelem.ref" []
  Throw -> op "throw" []
  Leave label -> branch "leave" label
  EndFinally -> op "endfinally" []
  Return -> op "ret" []
  where
    op name fields = object ("op" .= (name :: Text) : fields)
    branch name label = op name ["label" .= unLabel label]

methodRefJson :: MethodRef -> Value
methodRefJson methodRef =
  object
    [ "declaringType" .= typeRefJson (methodRefDeclaringType methodRef)
    , "name" .= methodRefName methodRef
    , "signature" .= signatureJson (methodRefSignature methodRef)
    ]

fieldRefJson :: FieldRef -> Value
fieldRefJson fieldRef =
  object
    [ "declaringType" .= typeRefJson (fieldRefDeclaringType fieldRef)
    , "name" .= fieldRefName fieldRef
    , "type" .= cliTypeJson (fieldRefType fieldRef)
    ]

signatureJson :: MethodSignature -> Value
signatureJson signature =
  object
    [ "hasThis" .= signatureHasThis signature
    , "genericArity" .= signatureGenericArity signature
    , "parameters" .= map cliTypeJson (signatureParameters signature)
    , "returnType" .= cliTypeJson (signatureReturnType signature)
    ]

exceptionRegionJson :: ExceptionRegion -> Value
exceptionRegionJson region =
  object
    [ "tryStart" .= unLabel (exceptionTryStart region)
    , "tryEnd" .= unLabel (exceptionTryEnd region)
    , "handlerStart" .= unLabel (exceptionHandlerStart region)
    , "handlerEnd" .= unLabel (exceptionHandlerEnd region)
    , "kind" .= case exceptionHandlerKind region of CatchHandler {} -> ("catch" :: Text); FinallyHandler -> "finally"
    , "catchType" .= case exceptionHandlerKind region of CatchHandler typeRef -> Just (typeRefJson typeRef); FinallyHandler -> Nothing
    ]

sourceMapJson :: SourceMapEntry -> Value
sourceMapJson sourceMap =
  object
    [ "instruction" .= sourceMapInstruction sourceMap
    , "file" .= sourceMapFile sourceMap
    , "startLine" .= sourceMapStartLine sourceMap
    , "startColumn" .= sourceMapStartColumn sourceMap
    , "endLine" .= sourceMapEndLine sourceMap
    , "endColumn" .= sourceMapEndColumn sourceMap
    ]

versionJson :: (Int, Int, Int, Int) -> Value
versionJson (major, minor, build, revision) = toJSON [major, minor, build, revision]
