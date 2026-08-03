module CSV.Parser
    ( parseCsv
    , parseRow
    , renderCsv
    , renderRow
    ) where

import CSV.Types

parseCsv :: String -> Either CsvError Table
parseCsv input =
    case lines input of
        [] -> Left (ParseError "<input>" 0 "Empty input")
        (headerLine:dataLines) ->
            let hdr = parseRow headerLine
                rows = map parseRow (filter (not . null) dataLines)
                expectedCols = length hdr
                badRows = [(i, r) | (i, r) <- zip [2..] rows, length r /= expectedCols]
            in case badRows of
                ((lineNo, _):_) -> Left (ParseError "<input>" lineNo
                    ("Expected " ++ show expectedCols ++ " columns"))
                [] -> Right (Table hdr rows)

parseRow :: String -> Row
parseRow = go "" []
  where
    go field acc [] = reverse (reverse field : acc)
    go field acc (',':rest) = go "" (reverse field : acc) rest
    go field acc ('"':rest) = goQuoted field acc rest
    go field acc (c:rest)   = go (c:field) acc rest

    goQuoted field acc [] = reverse (reverse field : acc)  -- unclosed quote
    goQuoted field acc ('"':'"':rest) = goQuoted ('"':field) acc rest
    goQuoted field acc ('"':rest) = go field acc rest
    goQuoted field acc (c:rest) = goQuoted (c:field) acc rest

renderCsv :: Table -> String
renderCsv (Table hdr rows) = unlines (renderRow hdr : map renderRow rows)

renderRow :: Row -> String
renderRow [] = ""
renderRow [x] = escapeField x
renderRow (x:xs) = escapeField x ++ "," ++ renderRow xs

escapeField :: String -> String
escapeField s
    | any (\c -> c == ',' || c == '"' || c == '\n') s = "\"" ++ concatMap esc s ++ "\""
    | otherwise = s
  where
    esc '"' = "\"\""
    esc c   = [c]
