module LiteralEscapes
    ( csharpCharLiteral
    , escapeCSharpString
    , escapeJSChar
    , escapeJSString
    ) where

import Data.Char (ord, toUpper)
import Numeric (showHex)

hexPad :: Int -> Int -> String
hexPad width n =
    let hex = map toUpper (showHex n "")
    in replicate (max 0 (width - length hex)) '0' ++ hex

escapeCSharpString :: String -> String
escapeCSharpString = concatMap escapeCSharpStringChar

escapeCSharpStringChar :: Char -> String
escapeCSharpStringChar '\\' = "\\\\"
escapeCSharpStringChar '"'  = "\\\""
escapeCSharpStringChar '\a' = "\\a"
escapeCSharpStringChar '\b' = "\\b"
escapeCSharpStringChar '\f' = "\\f"
escapeCSharpStringChar '\n' = "\\n"
escapeCSharpStringChar '\r' = "\\r"
escapeCSharpStringChar '\t' = "\\t"
escapeCSharpStringChar '\v' = "\\v"
escapeCSharpStringChar '\0' = "\\0"
escapeCSharpStringChar c
    | code < 0x20 || code > 0x7e =
        if code <= 0xffff
            then "\\u" ++ hexPad 4 code
            else "\\U" ++ hexPad 8 code
    | otherwise = [c]
    where
        code = ord c

csharpCharLiteral :: Char -> String
csharpCharLiteral c
    | code <= 0xffff = "'" ++ escapeCSharpChar c ++ "'"
    | otherwise = "unchecked((char)" ++ show code ++ ")"
    where
        code = ord c

escapeCSharpChar :: Char -> String
escapeCSharpChar '\'' = "\\'"
escapeCSharpChar '\\' = "\\\\"
escapeCSharpChar '"'  = "\\\""
escapeCSharpChar '\a' = "\\a"
escapeCSharpChar '\b' = "\\b"
escapeCSharpChar '\f' = "\\f"
escapeCSharpChar '\n' = "\\n"
escapeCSharpChar '\r' = "\\r"
escapeCSharpChar '\t' = "\\t"
escapeCSharpChar '\v' = "\\v"
escapeCSharpChar '\0' = "\\0"
escapeCSharpChar c
    | code < 0x20 || code > 0x7e = "\\u" ++ hexPad 4 code
    | otherwise = [c]
    where
        code = ord c

escapeJSString :: String -> String
escapeJSString = concatMap escapeJSChar

escapeJSChar :: Char -> String
escapeJSChar '\\' = "\\\\"
escapeJSChar '"'  = "\\\""
escapeJSChar '\b' = "\\b"
escapeJSChar '\f' = "\\f"
escapeJSChar '\n' = "\\n"
escapeJSChar '\r' = "\\r"
escapeJSChar '\t' = "\\t"
escapeJSChar '\0' = "\\0"
escapeJSChar c
    | code < 0x20 || code > 0x7e =
        if code <= 0xffff
            then "\\u" ++ hexPad 4 code
            else "\\u{" ++ map toUpper (showHex code "") ++ "}"
    | otherwise = [c]
    where
        code = ord c
