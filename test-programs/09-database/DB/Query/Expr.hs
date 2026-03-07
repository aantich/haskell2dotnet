module DB.Query.Expr
  ( Query(..)
  , SelectItem(..)
  , From(..)
  , Where(..)
  , Condition(..)
  , CmpOp(..)
  , AggFunc(..)
  , OrderBy(..)
  , Limit(..)
  ) where

import DB.Types (ColumnName, TableName, Value)

-- | A complete query
data Query = Query
  { qSelect  :: [SelectItem]
  , qFrom    :: From
  , qWhere   :: Where
  , qOrderBy :: OrderBy
  , qLimit   :: Limit
  } deriving (Show)

-- | What to select
data SelectItem
  = Star                          -- SELECT *
  | Col ColumnName                -- SELECT name
  | ColAs ColumnName String       -- SELECT name AS n
  | Agg AggFunc ColumnName        -- SELECT COUNT(id)
  deriving (Show)

-- | Data source
data From
  = FromTable TableName
  | FromJoin TableName TableName ColumnName ColumnName
    -- ^ JOIN t1 ON t1.col1 = t2.col2
  deriving (Show)

-- | Optional WHERE clause
data Where
  = NoWhere
  | Where Condition
  deriving (Show)

-- | Filter conditions
data Condition
  = Cmp ColumnName CmpOp Value
  | CondAnd Condition Condition
  | CondOr Condition Condition
  | CondNot Condition
  | IsNull ColumnName
  deriving (Show)

-- | Comparison operators
data CmpOp = CEq | CNeq | CLt | CGt | CLe | CGe
  deriving (Show, Eq)

-- | Aggregate functions
data AggFunc = ACount | ASum | AAvg | AMin | AMax
  deriving (Show, Eq)

-- | Optional ORDER BY
data OrderBy
  = NoOrder
  | OrderBy ColumnName Bool  -- ^ Bool = True for ascending
  deriving (Show)

-- | Optional LIMIT
data Limit
  = NoLimit
  | Limit Int
  deriving (Show)
