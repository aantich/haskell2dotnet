{-# LANGUAGE LambdaCase #-}

module HsNet.Package.Naming
  ( closureEntryName
  , closureFieldName
  , generatedModuleNamespace
  , moduleOwnerName
  , packageAssemblyName
  , sanitizeIdentifier
  ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as Text
import HsNet.IR

generatedModuleNamespace :: Text
generatedModuleNamespace = "HsNet.Modules"

packageAssemblyName :: HsUnitId -> Text
packageAssemblyName = sanitizeIdentifier . unHsUnitId

moduleOwnerName :: HsModuleName -> Text
moduleOwnerName = sanitizeIdentifier . unHsModuleName

closureFieldName :: BinderId -> Text
closureFieldName = ("closure_" <>) . binderName

closureEntryName :: BinderId -> Text
closureEntryName = ("entry_" <>) . binderName

binderName :: BinderId -> Text
binderName = sanitizeIdentifier . \case
  ExternalBinder symbol -> unHsModuleName (symbolModule symbol) <> "_" <> unHsOccName (symbolOcc symbol)
  LocalBinder local -> "local_" <> Text.pack (show (localIndex local)) <> "_" <> unHsOccName (localOcc local)

sanitizeIdentifier :: Text -> Text
sanitizeIdentifier value =
  let cleaned = Text.map (\character -> if isAlphaNum character || character == '_' then character else '_') value
   in if Text.null cleaned then "value" else cleaned
