module DB.Types
  ( Value(..)
  , ColumnName
  , TableName
  , Column(..)
  , ColType(..)
  , Row
  , Table(..)
  , Database(..)
  , emptyDatabase
  , valueType
  , typeMatches
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- | Dynamically-typed cell value
data Value
  = VNull
  | VInt Int
  | VDouble Double
  | VStr String
  | VBool Bool
  deriving (Show, Eq)

-- Ord instance: define a sensible ordering
instance Ord Value where
  compare VNull VNull           = EQ
  compare VNull _               = LT
  compare _ VNull               = GT
  compare (VInt a) (VInt b)     = compare a b
  compare (VInt a) (VDouble b)  = compare (fromIntegral a) b
  compare (VDouble a) (VInt b)  = compare a (fromIntegral b)
  compare (VDouble a) (VDouble b) = compare a b
  compare (VStr a) (VStr b)     = compare a b
  compare (VBool a) (VBool b)   = compare a b
  compare a b                   = compare (valueTag a) (valueTag b)

valueTag :: Value -> Int
valueTag VNull       = 0
valueTag (VBool _)   = 1
valueTag (VInt _)    = 2
valueTag (VDouble _) = 3
valueTag (VStr _)    = 4

type ColumnName = String
type TableName  = String

-- | Column definition
data Column = Column
  { colName :: ColumnName
  , colType :: ColType
  } deriving (Show, Eq)

-- | Supported column types
data ColType = TInt | TDouble | TStr | TBool
  deriving (Show, Eq)

-- | A row is a map from column names to values
type Row = Map ColumnName Value

-- | A table has a schema (columns) and rows
data Table = Table
  { tableCols :: [Column]
  , tableRows :: [Row]
  } deriving (Show)

-- | A database is a named collection of tables
data Database = Database
  { dbTables :: Map TableName Table
  } deriving (Show)

-- | Empty database with no tables
emptyDatabase :: Database
emptyDatabase = Database Map.empty

-- | Get the ColType that a Value corresponds to (Nothing for VNull)
valueType :: Value -> Maybe ColType
valueType VNull       = Nothing
valueType (VInt _)    = Just TInt
valueType (VDouble _) = Just TDouble
valueType (VStr _)    = Just TStr
valueType (VBool _)   = Just TBool

-- | Check if a value matches a column type (VNull matches anything)
typeMatches :: ColType -> Value -> Bool
typeMatches _    VNull       = True
typeMatches TInt (VInt _)    = True
typeMatches TDouble (VDouble _) = True
typeMatches TStr (VStr _)    = True
typeMatches TBool (VBool _)  = True
typeMatches _ _              = False
