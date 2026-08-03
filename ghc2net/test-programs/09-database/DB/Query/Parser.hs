module DB.Query.Parser
  ( parseQuery
  ) where

import Data.Char (toLower, toUpper, isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf, stripPrefix)

import DB.Types (Value(..), ColumnName, TableName)
import DB.Query.Expr

-- | Parse a SQL-like string into a Query AST
parseQuery :: String -> Either String Query
parseQuery input = do
  let tokens = tokenize input
  (selItems, rest1) <- parseSelect tokens
  (from, rest2)     <- parseFrom rest1
  (whr, rest3)      <- parseWhere rest2
  (order, rest4)    <- parseOrderBy rest3
  (lim, _)          <- parseLimit rest4
  Right $ Query selItems from whr order lim

-- --------------------------------------------------------------------------
-- Tokenizer
-- --------------------------------------------------------------------------

type Token = String

tokenize :: String -> [Token]
tokenize [] = []
tokenize s@(c:cs)
  | isSpace c = tokenize (dropWhile isSpace cs)
  | c == ','  = "," : tokenize cs
  | c == '('  = "(" : tokenize cs
  | c == ')'  = ")" : tokenize cs
  | c == '*'  = "*" : tokenize cs
  | c == '='  = "=" : tokenize cs
  | c == '<'  = case cs of
      ('=':rest) -> "<=" : tokenize rest
      ('>':rest) -> "<>" : tokenize rest
      _          -> "<"  : tokenize cs
  | c == '>'  = case cs of
      ('=':rest) -> ">=" : tokenize rest
      _          -> ">"  : tokenize cs
  | c == '!'  = case cs of
      ('=':rest) -> "!=" : tokenize rest
      _          -> [c] : tokenize cs
  | c == '\'' = let (str, rest) = spanString cs
                in ("'" ++ str ++ "'") : tokenize rest
  | isDigit c || (c == '-' && not (null cs) && isDigit (head cs)) =
      let (num, rest) = span (\x -> isDigit x || x == '.') (c:cs)
      in num : tokenize rest
  | isAlpha c || c == '_' =
      let (word, rest) = span (\x -> isAlphaNum x || x == '_' || x == '.') (c:cs)
      in word : tokenize rest
  | otherwise = tokenize cs

spanString :: String -> (String, String)
spanString [] = ("", "")
spanString ('\'':rest) = ("", rest)
spanString (c:cs) = let (s, r) = spanString cs in (c:s, r)

-- --------------------------------------------------------------------------
-- Helpers
-- --------------------------------------------------------------------------

upper :: String -> String
upper = map toUpper

matchKw :: String -> Token -> Bool
matchKw kw tok = upper tok == kw

consumeKw :: String -> [Token] -> Either String [Token]
consumeKw kw [] = Left $ "Expected " ++ kw ++ " but got end of input"
consumeKw kw (t:ts)
  | matchKw kw t = Right ts
  | otherwise     = Left $ "Expected " ++ kw ++ " but got '" ++ t ++ "'"

-- --------------------------------------------------------------------------
-- SELECT parsing
-- --------------------------------------------------------------------------

parseSelect :: [Token] -> Either String ([SelectItem], [Token])
parseSelect [] = Left "Expected SELECT"
parseSelect (t:ts)
  | matchKw "SELECT" t = parseSelectItems ts
  | otherwise = Left $ "Expected SELECT, got '" ++ t ++ "'"

parseSelectItems :: [Token] -> Either String ([SelectItem], [Token])
parseSelectItems tokens = do
  (item, rest) <- parseOneSelectItem tokens
  case rest of
    (",":rest') -> do
      (items, rest'') <- parseSelectItems rest'
      Right (item : items, rest'')
    _ -> Right ([item], rest)

parseOneSelectItem :: [Token] -> Either String (SelectItem, [Token])
parseOneSelectItem [] = Left "Expected select item"
parseOneSelectItem ("*":rest) = Right (Star, rest)
parseOneSelectItem (t:rest)
  | matchKw "COUNT" t = parseAggFunc ACount rest
  | matchKw "SUM" t   = parseAggFunc ASum rest
  | matchKw "AVG" t   = parseAggFunc AAvg rest
  | matchKw "MIN" t   = parseAggFunc AMin rest
  | matchKw "MAX" t   = parseAggFunc AMax rest
  | otherwise = case rest of
      (a:r:rs) | matchKw "AS" a -> Right (ColAs t r, rs)
      _ -> Right (Col t, rest)

parseAggFunc :: AggFunc -> [Token] -> Either String (SelectItem, [Token])
parseAggFunc fn tokens = do
  rest1 <- consumeKw "(" tokens
  case rest1 of
    (col:")":rest2) -> Right (Agg fn col, rest2)
    (col:rest2) -> do
      rest3 <- consumeKw ")" rest2
      Right (Agg fn col, rest3)
    _ -> Left "Expected column name in aggregate function"

-- --------------------------------------------------------------------------
-- FROM parsing
-- --------------------------------------------------------------------------

parseFrom :: [Token] -> Either String (From, [Token])
parseFrom tokens = do
  rest1 <- consumeKw "FROM" tokens
  case rest1 of
    (tbl:rest2) ->
      case rest2 of
        (j:rest3) | matchKw "JOIN" j -> do
          case rest3 of
            (tbl2:rest4) -> do
              rest5 <- consumeKw "ON" rest4
              case rest5 of
                (c1:"=":c2:rest6) -> Right (FromJoin tbl tbl2 c1 c2, rest6)
                _ -> Left "Expected ON col1 = col2 after JOIN"
            _ -> Left "Expected table name after JOIN"
        _ -> Right (FromTable tbl, rest2)
    _ -> Left "Expected table name after FROM"

-- --------------------------------------------------------------------------
-- WHERE parsing
-- --------------------------------------------------------------------------

parseWhere :: [Token] -> Either String (Where, [Token])
parseWhere [] = Right (NoWhere, [])
parseWhere tokens@(t:ts)
  | matchKw "WHERE" t = do
      (cond, rest) <- parseConditionOr ts
      Right (Where cond, rest)
  | otherwise = Right (NoWhere, tokens)

parseConditionOr :: [Token] -> Either String (Condition, [Token])
parseConditionOr tokens = do
  (left, rest) <- parseConditionAnd tokens
  case rest of
    (t:ts) | matchKw "OR" t -> do
      (right, rest') <- parseConditionOr ts
      Right (CondOr left right, rest')
    _ -> Right (left, rest)

parseConditionAnd :: [Token] -> Either String (Condition, [Token])
parseConditionAnd tokens = do
  (left, rest) <- parseConditionAtom tokens
  case rest of
    (t:ts) | matchKw "AND" t -> do
      (right, rest') <- parseConditionAnd ts
      Right (CondAnd left right, rest')
    _ -> Right (left, rest)

parseConditionAtom :: [Token] -> Either String (Condition, [Token])
parseConditionAtom [] = Left "Expected condition"
parseConditionAtom (t:ts)
  | matchKw "NOT" t = do
      (cond, rest) <- parseConditionAtom ts
      Right (CondNot cond, rest)
  | matchKw "(" t = do
      (cond, rest) <- parseConditionOr ts
      rest' <- consumeKw ")" rest
      Right (cond, rest')
  | otherwise = do
      -- Check for IS NULL
      case ts of
        (is:nul:rest) | matchKw "IS" is && matchKw "NULL" nul ->
          Right (IsNull t, rest)
        (op:valTok:rest) -> do
          cmpOp <- parseCmpOp op
          val   <- parseValue valTok
          Right (Cmp t cmpOp val, rest)
        _ -> Left $ "Incomplete condition near '" ++ t ++ "'"

parseCmpOp :: Token -> Either String CmpOp
parseCmpOp "="  = Right CEq
parseCmpOp "!=" = Right CNeq
parseCmpOp "<>" = Right CNeq
parseCmpOp "<"  = Right CLt
parseCmpOp ">"  = Right CGt
parseCmpOp "<=" = Right CLe
parseCmpOp ">=" = Right CGe
parseCmpOp t    = Left $ "Unknown operator: " ++ t

parseValue :: Token -> Either String Value
parseValue tok
  | matchKw "NULL" tok = Right VNull
  | matchKw "TRUE" tok = Right (VBool True)
  | matchKw "FALSE" tok = Right (VBool False)
  | "'" `isPrefixOf` tok =
      -- String literal: strip surrounding quotes
      Right $ VStr (init (tail tok))
  | '.' `elem` tok = case reads tok :: [(Double, String)] of
      [(d, "")] -> Right (VDouble d)
      _         -> Left $ "Invalid number: " ++ tok
  | otherwise = case reads tok :: [(Int, String)] of
      [(n, "")] -> Right (VInt n)
      _         -> Left $ "Invalid value: " ++ tok

-- --------------------------------------------------------------------------
-- ORDER BY parsing
-- --------------------------------------------------------------------------

parseOrderBy :: [Token] -> Either String (OrderBy, [Token])
parseOrderBy [] = Right (NoOrder, [])
parseOrderBy tokens@(t1:rest1)
  | matchKw "ORDER" t1 = do
      rest2 <- consumeKw "BY" rest1
      case rest2 of
        (col:dir:rest3) | matchKw "ASC" dir  -> Right (OrderBy col True, rest3)
        (col:dir:rest3) | matchKw "DESC" dir -> Right (OrderBy col False, rest3)
        (col:rest3) -> Right (OrderBy col True, rest3) -- default ASC
        _ -> Left "Expected column name after ORDER BY"
  | otherwise = Right (NoOrder, tokens)

-- --------------------------------------------------------------------------
-- LIMIT parsing
-- --------------------------------------------------------------------------

parseLimit :: [Token] -> Either String (Limit, [Token])
parseLimit [] = Right (NoLimit, [])
parseLimit tokens@(t:ts)
  | matchKw "LIMIT" t = case ts of
      (n:rest) -> case reads n :: [(Int, String)] of
        [(num, "")] -> Right (Limit num, rest)
        _           -> Left $ "Invalid LIMIT value: " ++ n
      _ -> Left "Expected number after LIMIT"
  | otherwise = Right (NoLimit, tokens)
