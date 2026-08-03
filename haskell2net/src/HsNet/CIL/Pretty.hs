{-# LANGUAGE LambdaCase #-}

module HsNet.CIL.Pretty
  ( renderAssembly
  , renderInstruction
  , renderValidationError
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.CIL
import HsNet.CIL.Validate

renderAssembly :: AssemblyDef -> Text
renderAssembly assembly =
  Text.unlines
    ( [ ".assembly " <> assemblyName assembly
      , ".module " <> assemblyModuleName assembly
      ]
        ++ concatMap renderType (assemblyTypes assembly)
    )

renderType :: TypeDef -> [Text]
renderType typeDef =
  ( ".class "
      <> visibility
      <> " "
      <> typeNamespace typeDef
      <> "."
      <> typeName typeDef
  )
    : concatMap renderMethod (typeMethods typeDef)
  where
    visibility = case typeVisibility typeDef of
      InternalType -> "private"
      PublicType -> "public"

renderMethod :: MethodDef -> [Text]
renderMethod method =
  [ "  .method "
      <> (if methodIsStatic method then "static " else "instance ")
      <> cilTypeDisplay (methodReturnType method)
      <> " "
      <> methodName method
      <> "("
      <> Text.intercalate ", " (map (cilTypeDisplay . parameterType) (methodParameters method))
      <> ")"
  ]
    ++ map (("    " <>) . renderInstruction) (methodBody method)

renderInstruction :: CilInstruction -> Text
renderInstruction = \case
  MarkLabel label -> unLabel label <> ":"
  Nop -> "nop"
  LoadNull -> "ldnull"
  LoadInt32 value -> "ldc.i4 " <> tshow value
  LoadInt64 value -> "ldc.i8 " <> tshow value
  LoadFloat32 value -> "ldc.r4 " <> tshow value
  LoadFloat64 value -> "ldc.r8 " <> tshow value
  LoadString value -> "ldstr " <> tshow value
  LoadArgument index -> "ldarg " <> tshow index
  StoreArgument index -> "starg " <> tshow index
  LoadLocal index -> "ldloc " <> tshow index
  StoreLocal index -> "stloc " <> tshow index
  LoadStaticField field -> "ldsfld " <> renderFieldRef field
  StoreStaticField field -> "stsfld " <> renderFieldRef field
  Duplicate -> "dup"
  Pop -> "pop"
  Add -> "add"
  Subtract -> "sub"
  Multiply -> "mul"
  Divide -> "div"
  Remainder -> "rem"
  CompareEqual -> "ceq"
  CompareGreaterThan -> "cgt"
  CompareLessThan -> "clt"
  Branch label -> "br " <> unLabel label
  BranchIfTrue label -> "brtrue " <> unLabel label
  BranchIfFalse label -> "brfalse " <> unLabel label
  Switch labels -> "switch (" <> Text.intercalate ", " (map unLabel labels) <> ")"
  Call callSite -> (if callVirtual callSite then "callvirt " else "call ") <> renderMethodRef (callMethod callSite)
  NewObject constructor -> "newobj " <> renderMethodRef constructor
  LoadFunctionPointer method -> "ldftn " <> renderMethodRef method
  NewArray element -> "newarr " <> cilTypeDisplay element
  LoadArrayLength -> "ldlen"
  LoadElementInt32 -> "ldelem.i4"
  StoreElementInt32 -> "stelem.i4"
  LoadElementReference -> "ldelem.ref"
  StoreElementReference -> "stelem.ref"
  Throw -> "throw"
  Leave label -> "leave " <> unLabel label
  EndFinally -> "endfinally"
  Return -> "ret"

renderMethodRef :: MethodRef -> Text
renderMethodRef methodRef =
  typeRefNamespace declaringType
    <> "."
    <> typeRefName declaringType
    <> "::"
    <> methodRefName methodRef
  where
    declaringType = methodRefDeclaringType methodRef

renderFieldRef :: FieldRef -> Text
renderFieldRef fieldRef =
  typeRefNamespace declaringType
    <> "."
    <> typeRefName declaringType
    <> "::"
    <> fieldRefName fieldRef
  where
    declaringType = fieldRefDeclaringType fieldRef

renderValidationError :: CilValidationError -> Text
renderValidationError validation =
  Text.intercalate
    " | "
    [ Text.pack (show (cilValidationCode validation))
    , maybe "<assembly>" id (cilValidationType validation)
    , maybe "<metadata>" id (cilValidationMethod validation)
    , maybe "<no instruction>" tshow (cilValidationInstruction validation)
    , cilValidationMessage validation
    ]

tshow :: Show value => value -> Text
tshow = Text.pack . show
