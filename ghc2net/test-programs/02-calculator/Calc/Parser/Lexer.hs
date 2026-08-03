module Calc.Parser.Lexer
    ( Token(..)
    , tokenize
    ) where

import Data.Char (isDigit, isAlpha, isAlphaNum, isSpace)

data Token
    = TNum Double
    | TIdent String
    | TPlus | TMinus | TStar | TSlash | TCaret
    | TLParen | TRParen
    | TEquals
    | TEnd
    deriving (Show, Eq)

tokenize :: String -> [Token]
tokenize [] = [TEnd]
tokenize (c:cs)
    | isSpace c = tokenize cs
    | c == '+'  = TPlus   : tokenize cs
    | c == '-'  = TMinus  : tokenize cs
    | c == '*'  = TStar   : tokenize cs
    | c == '/'  = TSlash  : tokenize cs
    | c == '^'  = TCaret  : tokenize cs
    | c == '('  = TLParen : tokenize cs
    | c == ')'  = TRParen : tokenize cs
    | c == '='  = TEquals : tokenize cs
    | isDigit c || c == '.' = lexNumber (c:cs)
    | isAlpha c = lexIdent (c:cs)
    | otherwise = tokenize cs  -- skip unknown

lexNumber :: String -> [Token]
lexNumber s =
    let (numStr, rest) = span (\c -> isDigit c || c == '.') s
    in case reads numStr :: [(Double, String)] of
        [(n, "")] -> TNum n : tokenize rest
        _         -> tokenize rest

lexIdent :: String -> [Token]
lexIdent s =
    let (name, rest) = span isAlphaNum s
    in TIdent name : tokenize rest
