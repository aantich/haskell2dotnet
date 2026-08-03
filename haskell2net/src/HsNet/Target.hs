module HsNet.Target
  ( AbiVersion (..)
  , AddressPolicy (..)
  , CharacterPolicy (..)
  , Endianness (..)
  , ManagedReferencePolicy (..)
  , PrimitiveWidths (..)
  , TargetDescription (..)
  , dotNetCil64
  , hsNetAbiVersion
  ) where

import GHC.Generics (Generic)

data AbiVersion = AbiVersion
  { abiMajor :: Int
  , abiMinor :: Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data Endianness = LittleEndian | BigEndian
  deriving (Eq, Ord, Read, Show, Generic)

data CharacterPolicy = UnicodeScalarValue
  deriving (Eq, Ord, Read, Show, Generic)

data ManagedReferencePolicy = ClrGarbageCollected
  deriving (Eq, Ord, Read, Show, Generic)

data AddressPolicy = ExplicitPinnedOrUnmanaged
  deriving (Eq, Ord, Read, Show, Generic)

data PrimitiveWidths = PrimitiveWidths
  { widthInt :: Int
  , widthWord :: Int
  , widthFloat :: Int
  , widthDouble :: Int
  , widthChar :: Int
  , widthAddress :: Int
  }
  deriving (Eq, Ord, Read, Show, Generic)

data TargetDescription = TargetDescription
  { targetName :: String
  , targetEndianness :: Endianness
  , targetPrimitiveWidths :: PrimitiveWidths
  , targetCharacterPolicy :: CharacterPolicy
  , targetManagedReferences :: ManagedReferencePolicy
  , targetAddressPolicy :: AddressPolicy
  , targetMetadataStandard :: String
  , targetClsExportsByDefault :: Bool
  }
  deriving (Eq, Ord, Read, Show, Generic)

hsNetAbiVersion :: AbiVersion
hsNetAbiVersion = AbiVersion 1 0

dotNetCil64 :: TargetDescription
dotNetCil64 =
  TargetDescription
    { targetName = "dotnet-cil64"
    , targetEndianness = LittleEndian
    , targetPrimitiveWidths =
        PrimitiveWidths
          { widthInt = 64
          , widthWord = 64
          , widthFloat = 32
          , widthDouble = 64
          , widthChar = 32
          , widthAddress = 64
          }
    , targetCharacterPolicy = UnicodeScalarValue
    , targetManagedReferences = ClrGarbageCollected
    , targetAddressPolicy = ExplicitPinnedOrUnmanaged
    , targetMetadataStandard = "ECMA-335"
    , targetClsExportsByDefault = True
    }
