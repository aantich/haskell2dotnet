{-# LANGUAGE LambdaCase #-}

module HsNet.IR.Pretty
  ( prettyModule
  , prettyPackage
  , prettySymbol
  , prettyValidationError
  ) where

import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.IR
import HsNet.IR.Validate (ValidationError (..))
import HsNet.Target (AbiVersion (..), TargetDescription (targetName))

prettyPackage :: HsPackage -> Text
prettyPackage package =
  Text.unlines
    ( [ "hsnet-package " <> unHsUnitId (hsPackageUnit package)
      , "abi " <> prettyAbi (hsPackageAbiVersion package)
      , "target " <> Text.pack (targetName (hsPackageTarget package))
      ]
        ++ concatMap (Text.lines . prettyModule) (hsPackageModules package)
    )

prettyModule :: HsModule -> Text
prettyModule hsModule =
  Text.unlines
    ( [ "module " <> unHsUnitId (hsModuleUnit hsModule) <> ":" <> unHsModuleName (hsModuleName hsModule)
      , "source " <> Text.pack (hsModuleSourcePath hsModule)
      ]
        ++ map prettyDependency (hsModuleDependencies hsModule)
        ++ concatMap prettyDataType (hsModuleDataTypes hsModule)
        ++ concatMap prettyGroup (hsModuleBindingGroups hsModule)
        ++ map ("external " <>) (map prettySymbol (hsModuleExternalReferences hsModule))
    )

prettySymbol :: HsSymbol -> Text
prettySymbol symbol =
  unHsUnitId (symbolUnit symbol)
    <> ":"
    <> unHsModuleName (symbolModule symbol)
    <> ":"
    <> prettyNamespace (symbolNamespace symbol)
    <> ":"
    <> unHsOccName (symbolOcc symbol)

prettyValidationError :: ValidationError -> Text
prettyValidationError validation =
  Text.intercalate
    " | "
    [ Text.pack (show (validationCode validation))
    , validationPhase validation
    , maybe "<package>" unHsModuleName (validationModule validation)
    , maybe "<no symbol>" binderName (validationSymbol validation)
    , maybe "<no location>" unSourceSpan (validationSourceSpan validation)
    , validationMessage validation
    ]

prettyDependency :: HsModuleDependency -> Text
prettyDependency dependency =
  "depends "
    <> (if moduleDependencyIsSource dependency then "SOURCE " else "")
    <> maybe "?:" ((<> ":") . unHsUnitId) (moduleDependencyUnit dependency)
    <> unHsModuleName (moduleDependencyName dependency)

prettyDataType :: HsDataType -> [Text]
prettyDataType dataType =
  ("data " <> prettySymbol (dataTypeSymbol dataType))
    : map prettyConstructor (dataTypeConstructors dataType)

prettyConstructor :: ConstructorDecl -> Text
prettyConstructor constructor =
  "  constructor "
    <> prettySymbol (constructorSymbol reference)
    <> " tag="
    <> tshow (constructorTag reference)
    <> " fields="
    <> prettyRepLists (constructorFieldReps constructor)
  where
    reference = declaredConstructor constructor

prettyGroup :: BindingGroup -> [Text]
prettyGroup (NonRecursive declaration) = "group nonrec" : prettyClosure declaration
prettyGroup (Recursive declarations) =
  ("group rec size=" <> tshow (length declarations)) : concatMap prettyClosure declarations

prettyClosure :: ClosureDecl -> [Text]
prettyClosure closure =
  [ "  closure "
      <> binderName (closureBinder closure)
      <> " kind="
      <> Text.pack (show (closureKind closure))
      <> " arity="
      <> tshow (closureArity closure)
      <> " free="
      <> bracketed (map binderName (closureFreeVariables closure))
  , "    " <> prettyBody (closureBody closure)
  ]

prettyBody :: ClosureBody -> Text
prettyBody (ConstructorBody constructor values) =
  "constructor-body "
    <> prettySymbol (constructorSymbol constructor)
    <> " "
    <> bracketed (map prettyValue values)
prettyBody (ExpressionBody expression) = prettyExpr expression

prettyExpr :: HsExpr -> Text
prettyExpr = \case
  ValueExpr value -> "value " <> prettyValue value
  DirectCall binder arity arguments _ ->
    "direct " <> binderName binder <> "/" <> tshow arity <> " " <> bracketed (map prettyValue arguments)
  Apply function arguments _ ->
    "apply " <> prettyValue function <> " " <> bracketed (map prettyValue arguments)
  ConstructorApplication constructor arguments ->
    "construct " <> prettySymbol (constructorSymbol constructor) <> " " <> bracketed (map prettyValue arguments)
  PrimitiveApplication operation arguments ->
    "primop #" <> tshow (unPrimOpKey (primOpKey operation)) <> " " <> bracketed (map prettyValue arguments)
  ExternalApplication call arguments ->
    "external-call " <> externalCallName call <> " " <> bracketed (map prettyValue arguments)
  Case scrutinee binder alternatives ->
    "case (" <> prettyExpr scrutinee <> ") as " <> binderName binder <> " " <> bracketed (map prettyAlt alternatives)
  Let group body -> "let { " <> oneLine (prettyGroup group) <> " } in " <> prettyExpr body
  LetNoEscape group body -> "let-no-escape { " <> oneLine (prettyGroup group) <> " } in " <> prettyExpr body
  ClrExpr operation -> "clr " <> Text.pack (show operation)
  UnsupportedExpr unsupported ->
    "unsupported " <> unsupportedKind unsupported <> " " <> unsupportedDetail unsupported

prettyAlt :: HsAlt -> Text
prettyAlt alternative =
  prettyPattern (alternativePattern alternative)
    <> " "
    <> bracketed (map binderName (alternativeBinders alternative))
    <> " -> "
    <> prettyExpr (alternativeBody alternative)

prettyPattern :: AltPattern -> Text
prettyPattern DefaultPattern = "default"
prettyPattern (DataPattern constructor) = prettySymbol (constructorSymbol constructor)
prettyPattern (LiteralPattern literal) = Text.pack (show literal)

prettyValue :: HsValue -> Text
prettyValue (BinderValue binder representations) = binderName binder <> ":" <> prettyReps representations
prettyValue (LiteralValue literal representations) = Text.pack (show literal) <> ":" <> prettyReps representations

binderName :: BinderId -> Text
binderName (ExternalBinder symbol) = prettySymbol symbol
binderName (LocalBinder local) =
  "%" <> tshow (localIndex local) <> ":" <> unHsOccName (localOcc local)

prettyNamespace :: HsNamespace -> Text
prettyNamespace ValueNamespace = "value"
prettyNamespace DataConstructorNamespace = "data"
prettyNamespace TypeConstructorNamespace = "type"
prettyNamespace TypeVariableNamespace = "type-variable"
prettyNamespace (OtherNamespace value) = "other(" <> value <> ")"

prettyReps :: [HsTypeRep] -> Text
prettyReps = bracketed . map (Text.pack . show)

prettyRepLists :: [[HsTypeRep]] -> Text
prettyRepLists = bracketed . map prettyReps

bracketed :: [Text] -> Text
bracketed values = "[" <> Text.pack (intercalate "," (map Text.unpack values)) <> "]"

oneLine :: [Text] -> Text
oneLine = Text.intercalate "; "

prettyAbi :: AbiVersion -> Text
prettyAbi version = tshow (abiMajor version) <> "." <> tshow (abiMinor version)

tshow :: Show value => value -> Text
tshow = Text.pack . show
