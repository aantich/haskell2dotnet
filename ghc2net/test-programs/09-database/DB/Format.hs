module DB.Format
  ( formatTable
  , formatTableWithTitle
  ) where

import qualified Data.Map.Strict as Map
import Data.List (intercalate, transpose)

import DB.Types

-- | Format a table as aligned columns with borders (psql-style)
formatTable :: Table -> String
formatTable = formatTableWithTitle Nothing

-- | Format a table with an optional title header
formatTableWithTitle :: Maybe String -> Table -> String
formatTableWithTitle mTitle tbl =
  let cols    = tableCols tbl
      rows    = tableRows tbl
      headers = map colName cols
      -- Convert each row to a list of strings in column order
      rowStrs = map (rowToStrings headers) rows
      -- Calculate column widths
      allRows = headers : rowStrs
      widths  = colWidths allRows
      -- Build output
      sepLine   = "+" ++ intercalate "+" (map (\w -> replicate (w + 2) '-') widths) ++ "+"
      headerLine = formatRow widths headers
      dataLines  = map (formatRow widths) rowStrs
      titleLines = case mTitle of
        Nothing -> []
        Just t  ->
          let totalW = sum widths + 3 * length widths + 1
              padded = " " ++ t ++ replicate (totalW - length t - 2) ' '
          in [sepLine, "|" ++ padded ++ "|"]
      countLine = "(" ++ show (length rows) ++ " row" ++ (if length rows /= 1 then "s" else "") ++ ")"
  in unlines $
       titleLines
    ++ [sepLine, headerLine, sepLine]
    ++ dataLines
    ++ [sepLine, countLine]

-- | Convert a row (Map) to ordered string values matching column headers
rowToStrings :: [ColumnName] -> Row -> [String]
rowToStrings headers row =
  [ formatValue (Map.findWithDefault VNull h row) | h <- headers ]

-- | Format a single value for display
formatValue :: Value -> String
formatValue VNull       = "NULL"
formatValue (VInt n)    = show n
formatValue (VDouble d) = show d
formatValue (VStr s)    = s
formatValue (VBool b)   = if b then "true" else "false"

-- | Calculate the width for each column (max of header + all row values)
colWidths :: [[String]] -> [Int]
colWidths [] = []
colWidths rows =
  let cols = transpose rows
  in map (maximum . map length) cols

-- | Format a single row with given column widths
formatRow :: [Int] -> [String] -> String
formatRow widths vals =
  "| " ++ intercalate " | " (zipWith padRight widths vals) ++ " |"

-- | Right-pad a string to a given width
padRight :: Int -> String -> String
padRight w s = s ++ replicate (max 0 (w - length s)) ' '
