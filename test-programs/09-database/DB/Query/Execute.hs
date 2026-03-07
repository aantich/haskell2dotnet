module DB.Query.Execute
  ( executeQuery
  ) where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.List (sortBy, foldl')

import DB.Types
import DB.Query.Expr

-- | Execute a Query against a Database, producing a result Table
executeQuery :: Query -> Database -> Either String Table
executeQuery (Query selItems from whr orderBy limit) db = do
  -- 1. Resolve FROM (base table or join)
  baseTbl <- resolveFrom from db

  -- 2. Apply WHERE filter
  let filtered = applyWhere whr baseTbl

  -- 3. Check if we have aggregation
  let hasAgg = any isAggItem selItems

  -- 4. Apply projection / aggregation
  resultTbl <- if hasAgg
    then applyAggregation selItems filtered
    else applySelect selItems filtered

  -- 5. Apply ORDER BY
  let ordered = applyOrderBy orderBy resultTbl

  -- 6. Apply LIMIT
  let limited = applyLimit limit ordered

  Right limited

-- --------------------------------------------------------------------------
-- FROM resolution
-- --------------------------------------------------------------------------

resolveFrom :: From -> Database -> Either String Table
resolveFrom (FromTable name) db =
  case Map.lookup name (dbTables db) of
    Nothing  -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl -> Right tbl

resolveFrom (FromJoin t1Name t2Name col1 col2) db = do
  tbl1 <- lookupTable t1Name db
  tbl2 <- lookupTable t2Name db
  let joinedCols = tableCols tbl1 ++ tableCols tbl2
  let joinedRows =
        [ Map.union r1 r2
        | r1 <- tableRows tbl1
        , r2 <- tableRows tbl2
        , lookupVal col1 r1 == lookupVal col2 r2
        , lookupVal col1 r1 /= VNull
        ]
  Right $ Table joinedCols joinedRows

lookupTable :: TableName -> Database -> Either String Table
lookupTable name db =
  case Map.lookup name (dbTables db) of
    Nothing  -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl -> Right tbl

lookupVal :: ColumnName -> Row -> Value
lookupVal cn row = Map.findWithDefault VNull cn row

-- --------------------------------------------------------------------------
-- WHERE filtering
-- --------------------------------------------------------------------------

applyWhere :: Where -> Table -> Table
applyWhere NoWhere tbl = tbl
applyWhere (Where cond) tbl =
  tbl { tableRows = filter (evalCondition cond) (tableRows tbl) }

evalCondition :: Condition -> Row -> Bool
evalCondition (Cmp cn op val) row =
  let rowVal = lookupVal cn row
  in evalCmp op rowVal val
evalCondition (CondAnd c1 c2) row =
  evalCondition c1 row && evalCondition c2 row
evalCondition (CondOr c1 c2) row =
  evalCondition c1 row || evalCondition c2 row
evalCondition (CondNot c) row =
  not (evalCondition c row)
evalCondition (IsNull cn) row =
  lookupVal cn row == VNull

evalCmp :: CmpOp -> Value -> Value -> Bool
evalCmp CEq  a b = a == b
evalCmp CNeq a b = a /= b
evalCmp CLt  a b = a < b
evalCmp CGt  a b = a > b
evalCmp CLe  a b = a <= b
evalCmp CGe  a b = a >= b

-- --------------------------------------------------------------------------
-- SELECT projection
-- --------------------------------------------------------------------------

applySelect :: [SelectItem] -> Table -> Either String Table
applySelect items tbl
  | any isStar items = Right tbl
  | otherwise =
    let colNames = concatMap selectItemCols items
        cols' = map (\cn -> Column cn TStr) colNames  -- simplified schema
        rows' = map (projectRow colNames) (tableRows tbl)
    in Right $ Table cols' rows'

isStar :: SelectItem -> Bool
isStar Star = True
isStar _    = False

isAggItem :: SelectItem -> Bool
isAggItem (Agg _ _) = True
isAggItem _         = False

selectItemCols :: SelectItem -> [ColumnName]
selectItemCols Star         = []
selectItemCols (Col cn)     = [cn]
selectItemCols (ColAs cn _) = [cn]
selectItemCols (Agg _ cn)   = [cn]

projectRow :: [ColumnName] -> Row -> Row
projectRow cols row = Map.fromList
  [ (cn, Map.findWithDefault VNull cn row) | cn <- cols ]

-- --------------------------------------------------------------------------
-- Aggregation
-- --------------------------------------------------------------------------

applyAggregation :: [SelectItem] -> Table -> Either String Table
applyAggregation items tbl =
  let rows = tableRows tbl
      results = map (computeAggItem rows) items
      colNames = map aggResultName items
      cols' = map (\cn -> Column cn TStr) colNames
      row'  = Map.fromList (zip colNames results)
  in Right $ Table cols' [row']

aggResultName :: SelectItem -> String
aggResultName (Agg ACount cn) = "COUNT(" ++ cn ++ ")"
aggResultName (Agg ASum cn)   = "SUM(" ++ cn ++ ")"
aggResultName (Agg AAvg cn)   = "AVG(" ++ cn ++ ")"
aggResultName (Agg AMin cn)   = "MIN(" ++ cn ++ ")"
aggResultName (Agg AMax cn)   = "MAX(" ++ cn ++ ")"
aggResultName (Col cn)        = cn
aggResultName (ColAs _ alias) = alias
aggResultName Star            = "*"

computeAggItem :: [Row] -> SelectItem -> Value
computeAggItem rows (Agg ACount _) = VInt (length rows)
computeAggItem rows (Agg ASum cn) =
  let vals = map (lookupVal cn) rows
  in sumValues vals
computeAggItem rows (Agg AAvg cn) =
  let vals = map (lookupVal cn) rows
      s = toDouble (sumValues vals)
      n = length (filter (/= VNull) vals)
  in if n == 0 then VNull else VDouble (s / fromIntegral n)
computeAggItem rows (Agg AMin cn) =
  let vals = filter (/= VNull) (map (lookupVal cn) rows)
  in if null vals then VNull else minimum vals
computeAggItem rows (Agg AMax cn) =
  let vals = filter (/= VNull) (map (lookupVal cn) rows)
  in if null vals then VNull else maximum vals
computeAggItem rows item =
  -- For non-agg items in an aggregation query, take first row's value
  case rows of
    []    -> VNull
    (r:_) -> case item of
               Col cn     -> lookupVal cn r
               ColAs cn _ -> lookupVal cn r
               _          -> VNull

sumValues :: [Value] -> Value
sumValues vals = foldl' addVal (VInt 0) (filter (/= VNull) vals)
  where
    addVal (VInt a) (VInt b)       = VInt (a + b)
    addVal (VInt a) (VDouble b)    = VDouble (fromIntegral a + b)
    addVal (VDouble a) (VInt b)    = VDouble (a + fromIntegral b)
    addVal (VDouble a) (VDouble b) = VDouble (a + b)
    addVal acc _                   = acc

toDouble :: Value -> Double
toDouble (VInt n)    = fromIntegral n
toDouble (VDouble d) = d
toDouble _           = 0.0

-- --------------------------------------------------------------------------
-- ORDER BY
-- --------------------------------------------------------------------------

applyOrderBy :: OrderBy -> Table -> Table
applyOrderBy NoOrder tbl = tbl
applyOrderBy (OrderBy cn asc) tbl =
  let cmpFn r1 r2 =
        let v1 = lookupVal cn r1
            v2 = lookupVal cn r2
        in if asc then compare v1 v2 else compare v2 v1
  in tbl { tableRows = sortBy cmpFn (tableRows tbl) }

-- --------------------------------------------------------------------------
-- LIMIT
-- --------------------------------------------------------------------------

applyLimit :: Limit -> Table -> Table
applyLimit NoLimit tbl = tbl
applyLimit (Limit n) tbl =
  tbl { tableRows = take n (tableRows tbl) }
