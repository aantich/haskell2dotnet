module DB.Engine
  ( createTable
  , dropTable
  , insertRow
  , insertRowFromList
  , deleteRows
  , updateRows
  , selectFrom
  ) where

import qualified Data.Map.Strict as Map
import Data.List (find)

import DB.Types

-- | Create a new empty table in the database
createTable :: TableName -> [Column] -> Database -> Either String Database
createTable name cols db
  | Map.member name (dbTables db) =
      Left $ "Table '" ++ name ++ "' already exists"
  | hasDuplicateCols cols =
      Left "Duplicate column names"
  | otherwise =
      Right $ db { dbTables = Map.insert name (Table cols []) (dbTables db) }

hasDuplicateCols :: [Column] -> Bool
hasDuplicateCols cols =
  let names = map colName cols
  in length names /= length (removeDups names)
  where
    removeDups [] = []
    removeDups (x:xs) = x : removeDups (filter (/= x) xs)

-- | Drop a table from the database
dropTable :: TableName -> Database -> Either String Database
dropTable name db
  | not (Map.member name (dbTables db)) =
      Left $ "Table '" ++ name ++ "' does not exist"
  | otherwise =
      Right $ db { dbTables = Map.delete name (dbTables db) }

-- | Insert a row (as a Map) into a table, validating types
insertRow :: TableName -> Row -> Database -> Either String Database
insertRow name row db =
  case Map.lookup name (dbTables db) of
    Nothing -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl -> do
      validateRow (tableCols tbl) row
      let tbl' = tbl { tableRows = tableRows tbl ++ [row] }
      Right $ db { dbTables = Map.insert name tbl' (dbTables db) }

-- | Insert a row from a list of (column_name, value) pairs
insertRowFromList :: TableName -> [(ColumnName, Value)] -> Database -> Either String Database
insertRowFromList name pairs = insertRow name (Map.fromList pairs)

-- | Validate a row against the table schema
validateRow :: [Column] -> Row -> Either String ()
validateRow cols row = mapM_ checkCol cols
  where
    checkCol (Column cn ct) =
      case Map.lookup cn row of
        Nothing   -> Right ()  -- missing columns default to NULL
        Just val
          | typeMatches ct val -> Right ()
          | otherwise -> Left $ "Type mismatch for column '" ++ cn
                              ++ "': expected " ++ show ct
                              ++ ", got " ++ show val

-- | Delete rows matching a predicate
deleteRows :: TableName -> (Row -> Bool) -> Database -> Either String Database
deleteRows name predicate db =
  case Map.lookup name (dbTables db) of
    Nothing -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl ->
      let tbl' = tbl { tableRows = filter (not . predicate) (tableRows tbl) }
      in Right $ db { dbTables = Map.insert name tbl' (dbTables db) }

-- | Update rows matching a predicate with a transformation function
updateRows :: TableName -> (Row -> Bool) -> (Row -> Row) -> Database -> Either String Database
updateRows name predicate transform db =
  case Map.lookup name (dbTables db) of
    Nothing -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl ->
      let rows' = map (\r -> if predicate r then transform r else r) (tableRows tbl)
          tbl'  = tbl { tableRows = rows' }
      in Right $ db { dbTables = Map.insert name tbl' (dbTables db) }

-- | Get a table by name
selectFrom :: TableName -> Database -> Either String Table
selectFrom name db =
  case Map.lookup name (dbTables db) of
    Nothing  -> Left $ "Table '" ++ name ++ "' does not exist"
    Just tbl -> Right tbl
