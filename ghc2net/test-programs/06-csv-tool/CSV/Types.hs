module CSV.Types
    ( Row
    , Header
    , Table(..)
    , CsvError(..)
    , Column
    ) where

type Row = [String]
type Header = [String]
type Column = String

data Table = Table
    { tableHeader :: Header
    , tableRows   :: [Row]
    } deriving (Eq)

instance Show Table where
    show (Table hdr rows) =
        let allRows = hdr : rows
            widths = foldr (zipWith max . map length) (replicate (length hdr) 0) allRows
            padded = map (zipWith padTo widths) allRows
            separator = map (\w -> replicate w '-') widths
        in unlines (map (intercalateWith " | ") (take 1 padded ++ [separator] ++ drop 1 padded))
      where
        padTo w s = s ++ replicate (w - length s) ' '
        intercalateWith sep [] = ""
        intercalateWith sep [x] = x
        intercalateWith sep (x:xs) = x ++ sep ++ intercalateWith sep xs

data CsvError
    = ParseError String Int String   -- file, line, message
    | ColumnNotFound String
    | TypeError String String        -- expected, got
    deriving (Show, Eq)
