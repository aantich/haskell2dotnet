module Lang.Lexer
  ( Token(..)
  , tokenize
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)

data Token
  = TokInt Int
  | TokStr String
  | TokIdent String
  | TokTrue
  | TokFalse
  | TokLet
  | TokRec
  | TokIn
  | TokIf
  | TokThen
  | TokElse
  | TokFun
  | TokMatch
  | TokWith
  | TokHead
  | TokTail
  | TokFst
  | TokSnd
  | TokNot
  | TokPlus
  | TokMinus
  | TokStar
  | TokSlash
  | TokMod
  | TokEqEq
  | TokNeq
  | TokLt
  | TokGt
  | TokLe
  | TokGe
  | TokAndAnd
  | TokOrOr
  | TokColonColon
  | TokAt
  | TokArrow
  | TokEq
  | TokLParen
  | TokRParen
  | TokLBrack
  | TokRBrack
  | TokComma
  | TokSemicolon
  | TokPipe
  | TokUnderscore
  | TokEOF
  deriving (Show, Eq)

tokenize :: String -> Either String [Token]
tokenize [] = Right [TokEOF]
tokenize (c:cs)
  | isSpace c = tokenize cs
tokenize ('-':'-':cs) = tokenize (dropWhile (/= '\n') cs)
tokenize ('"':cs) = case lexString cs "" of
    Right (s, rest) -> do
      toks <- tokenize rest
      Right (TokStr s : toks)
    Left err -> Left err
tokenize ('(':cs) = do toks <- tokenize cs; Right (TokLParen : toks)
tokenize (')':cs) = do toks <- tokenize cs; Right (TokRParen : toks)
tokenize ('[':cs) = do toks <- tokenize cs; Right (TokLBrack : toks)
tokenize (']':cs) = do toks <- tokenize cs; Right (TokRBrack : toks)
tokenize (',':cs) = do toks <- tokenize cs; Right (TokComma : toks)
tokenize (';':cs) = do toks <- tokenize cs; Right (TokSemicolon : toks)
tokenize ('|':'|':cs) = do toks <- tokenize cs; Right (TokOrOr : toks)
tokenize ('|':cs) = do toks <- tokenize cs; Right (TokPipe : toks)
tokenize ('@':cs) = do toks <- tokenize cs; Right (TokAt : toks)
tokenize ('+':cs) = do toks <- tokenize cs; Right (TokPlus : toks)
tokenize ('*':cs) = do toks <- tokenize cs; Right (TokStar : toks)
tokenize ('/':cs) = do toks <- tokenize cs; Right (TokSlash : toks)
tokenize ('-':'>':cs) = do toks <- tokenize cs; Right (TokArrow : toks)
tokenize ('-':cs) = do toks <- tokenize cs; Right (TokMinus : toks)
tokenize ('=':'=':cs) = do toks <- tokenize cs; Right (TokEqEq : toks)
tokenize ('!':'=':cs) = do toks <- tokenize cs; Right (TokNeq : toks)
tokenize ('<':'=':cs) = do toks <- tokenize cs; Right (TokLe : toks)
tokenize ('>':'=':cs) = do toks <- tokenize cs; Right (TokGe : toks)
tokenize ('<':cs) = do toks <- tokenize cs; Right (TokLt : toks)
tokenize ('>':cs) = do toks <- tokenize cs; Right (TokGt : toks)
tokenize ('&':'&':cs) = do toks <- tokenize cs; Right (TokAndAnd : toks)
tokenize (':':':':cs) = do toks <- tokenize cs; Right (TokColonColon : toks)
tokenize ('=':cs) = do toks <- tokenize cs; Right (TokEq : toks)
tokenize (c:cs)
  | isDigit c =
      let (digits, rest) = span isDigit (c:cs)
      in do toks <- tokenize rest; Right (TokInt (read digits) : toks)
  | isAlpha c || c == '_' =
      let (word, rest) = span (\x -> isAlphaNum x || x == '_' || x == '\'') (c:cs)
      in do toks <- tokenize rest; Right (classifyWord word : toks)
  | otherwise = Left $ "Unexpected character: " ++ [c]

classifyWord :: String -> Token
classifyWord "let"   = TokLet
classifyWord "rec"   = TokRec
classifyWord "in"    = TokIn
classifyWord "if"    = TokIf
classifyWord "then"  = TokThen
classifyWord "else"  = TokElse
classifyWord "fun"   = TokFun
classifyWord "match" = TokMatch
classifyWord "with"  = TokWith
classifyWord "true"  = TokTrue
classifyWord "false" = TokFalse
classifyWord "head"  = TokHead
classifyWord "tail"  = TokTail
classifyWord "fst"   = TokFst
classifyWord "snd"   = TokSnd
classifyWord "not"   = TokNot
classifyWord "mod"   = TokMod
classifyWord "_"     = TokUnderscore
classifyWord w       = TokIdent w

lexString :: String -> String -> Either String (String, String)
lexString [] _ = Left "Unterminated string literal"
lexString ('"':cs) acc = Right (reverse acc, cs)
lexString ('\\':'n':cs) acc = lexString cs ('\n':acc)
lexString ('\\':'t':cs) acc = lexString cs ('\t':acc)
lexString ('\\':'\\':cs) acc = lexString cs ('\\':acc)
lexString ('\\':'"':cs) acc = lexString cs ('"':acc)
lexString (c:cs) acc = lexString cs (c:acc)
