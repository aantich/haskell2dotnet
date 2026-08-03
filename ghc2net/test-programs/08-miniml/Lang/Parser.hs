module Lang.Parser
  ( parse
  , parseExpr
  ) where

import Lang.Syntax
import Lang.Lexer

type Parser a = [Token] -> Either String (a, [Token])

parse :: String -> Either String Expr
parse input = do
  toks <- tokenize input
  (expr, rest) <- parseExpr toks
  case rest of
    [TokEOF] -> Right expr
    (TokEOF:_) -> Right expr
    _ -> Left $ "Unexpected tokens after expression: " ++ show (take 3 rest)

parseExpr :: Parser Expr
parseExpr = parseLetOrExpr

parseLetOrExpr :: Parser Expr
parseLetOrExpr (TokLet : TokRec : TokIdent name : TokEq : rest) = do
  (val, rest1) <- parseExpr rest
  case rest1 of
    (TokIn : rest2) -> do
      (body, rest3) <- parseExpr rest2
      Right (ELetRec name val body, rest3)
    _ -> Left "Expected 'in' after let rec binding"
parseLetOrExpr (TokLet : TokIdent name : TokEq : rest) = do
  (val, rest1) <- parseExpr rest
  case rest1 of
    (TokIn : rest2) -> do
      (body, rest3) <- parseExpr rest2
      Right (ELet name val body, rest3)
    _ -> Left "Expected 'in' after let binding"
parseLetOrExpr (TokFun : TokIdent param : TokArrow : rest) = do
  (body, rest1) <- parseExpr rest
  Right (ELam param body, rest1)
parseLetOrExpr (TokIf : rest) = do
  (cond, rest1) <- parseExpr rest
  case rest1 of
    (TokThen : rest2) -> do
      (thenE, rest3) <- parseExpr rest2
      case rest3 of
        (TokElse : rest4) -> do
          (elseE, rest5) <- parseExpr rest4
          Right (EIf cond thenE elseE, rest5)
        _ -> Left "Expected 'else' in if expression"
    _ -> Left "Expected 'then' in if expression"
parseLetOrExpr (TokMatch : rest) = do
  (scrutinee, rest1) <- parseExpr rest
  case rest1 of
    (TokWith : rest2) -> do
      (arms, rest3) <- parseMatchArms rest2
      Right (EMatch scrutinee arms, rest3)
    _ -> Left "Expected 'with' after match expression"
parseLetOrExpr toks = parseOr toks

parseMatchArms :: Parser [(Pattern, Expr)]
parseMatchArms (TokPipe : rest) = do
  (pat, rest1) <- parsePattern rest
  case rest1 of
    (TokArrow : rest2) -> do
      (body, rest3) <- parseArmBody rest3'
      (moreArms, rest4) <- parseMoreArms rest3
      Right ((pat, body) : moreArms, rest4)
      where
        -- Parse arm body: stop at pipe or end tokens
        parseArmBody ts = parseExpr ts
        rest3' = rest2
    _ -> Left "Expected '->' in match arm"
parseMatchArms _ = Left "Expected '|' to start match arm"

parseMoreArms :: Parser [(Pattern, Expr)]
parseMoreArms (TokPipe : rest) = do
  (pat, rest1) <- parsePattern rest
  case rest1 of
    (TokArrow : rest2) -> do
      (body, rest3) <- parseExpr rest2
      (moreArms, rest4) <- parseMoreArms rest3
      Right ((pat, body) : moreArms, rest4)
    _ -> Left "Expected '->' in match arm"
parseMoreArms toks = Right ([], toks)

parsePattern :: Parser Pattern
parsePattern (TokUnderscore : rest) = Right (PWild, rest)
parsePattern (TokInt n : rest) = Right (PInt n, rest)
parsePattern (TokTrue : rest) = Right (PBool True, rest)
parsePattern (TokFalse : rest) = Right (PBool False, rest)
parsePattern (TokLParen : rest) = do
  (p1, rest1) <- parsePattern rest
  case rest1 of
    (TokComma : rest2) -> do
      (ps, rest3) <- parseTuplePatterns rest2
      case rest3 of
        (TokRParen : rest4) -> Right (PTuple (p1:ps), rest4)
        _ -> Left "Expected ')' in tuple pattern"
    (TokRParen : rest2) -> Right (p1, rest2)
    _ -> Left "Expected ',' or ')' in pattern"
parsePattern (TokIdent name : rest) = Right (PVar name, rest)
parsePattern toks = Left $ "Expected pattern, got: " ++ show (take 3 toks)

parseTuplePatterns :: Parser [Pattern]
parseTuplePatterns toks = do
  (p, rest) <- parsePattern toks
  case rest of
    (TokComma : rest2) -> do
      (ps, rest3) <- parseTuplePatterns rest2
      Right (p:ps, rest3)
    _ -> Right ([p], rest)

-- Operator precedence: Or < And < Comparison < Cons/Append < Add/Sub < Mul/Div/Mod < Unary < App

parseOr :: Parser Expr
parseOr toks = do
  (left, rest) <- parseAnd toks
  parseOrRest left rest

parseOrRest :: Expr -> Parser Expr
parseOrRest left (TokOrOr : rest) = do
  (right, rest1) <- parseAnd rest
  parseOrRest (EBinOp Or left right) rest1
parseOrRest left toks = Right (left, toks)

parseAnd :: Parser Expr
parseAnd toks = do
  (left, rest) <- parseComparison toks
  parseAndRest left rest

parseAndRest :: Expr -> Parser Expr
parseAndRest left (TokAndAnd : rest) = do
  (right, rest1) <- parseComparison rest
  parseAndRest (EBinOp And left right) rest1
parseAndRest left toks = Right (left, toks)

parseComparison :: Parser Expr
parseComparison toks = do
  (left, rest) <- parseCons toks
  case rest of
    (TokEqEq : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Eq left right, rest2)
    (TokNeq  : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Neq left right, rest2)
    (TokLt   : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Lt left right, rest2)
    (TokGt   : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Gt left right, rest2)
    (TokLe   : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Le left right, rest2)
    (TokGe   : rest1) -> do (right, rest2) <- parseCons rest1; Right (EBinOp Ge left right, rest2)
    _ -> Right (left, rest)

parseCons :: Parser Expr
parseCons toks = do
  (left, rest) <- parseAppend toks
  case rest of
    (TokColonColon : rest1) -> do
      (right, rest2) <- parseCons rest1  -- right-associative
      Right (EBinOp Cons left right, rest2)
    _ -> Right (left, rest)

parseAppend :: Parser Expr
parseAppend toks = do
  (left, rest) <- parseAddSub toks
  parseAppendRest left rest

parseAppendRest :: Expr -> Parser Expr
parseAppendRest left (TokAt : rest) = do
  (right, rest1) <- parseAddSub rest
  parseAppendRest (EBinOp Append left right) rest1
parseAppendRest left toks = Right (left, toks)

parseAddSub :: Parser Expr
parseAddSub toks = do
  (left, rest) <- parseMulDiv toks
  parseAddSubRest left rest

parseAddSubRest :: Expr -> Parser Expr
parseAddSubRest left (TokPlus : rest) = do
  (right, rest1) <- parseMulDiv rest
  parseAddSubRest (EBinOp Add left right) rest1
parseAddSubRest left (TokMinus : rest) = do
  (right, rest1) <- parseMulDiv rest
  parseAddSubRest (EBinOp Sub left right) rest1
parseAddSubRest left toks = Right (left, toks)

parseMulDiv :: Parser Expr
parseMulDiv toks = do
  (left, rest) <- parseUnary toks
  parseMulDivRest left rest

parseMulDivRest :: Expr -> Parser Expr
parseMulDivRest left (TokStar : rest) = do
  (right, rest1) <- parseUnary rest
  parseMulDivRest (EBinOp Mul left right) rest1
parseMulDivRest left (TokSlash : rest) = do
  (right, rest1) <- parseUnary rest
  parseMulDivRest (EBinOp Div left right) rest1
parseMulDivRest left (TokMod : rest) = do
  (right, rest1) <- parseUnary rest
  parseMulDivRest (EBinOp Mod left right) rest1
parseMulDivRest left toks = Right (left, toks)

parseUnary :: Parser Expr
parseUnary (TokMinus : rest) = do
  (e, rest1) <- parseUnary rest
  Right (EUnOp Neg e, rest1)
parseUnary (TokNot : rest) = do
  (e, rest1) <- parseUnary rest
  Right (EUnOp Not e, rest1)
parseUnary (TokHead : rest) = do
  (e, rest1) <- parseAtom rest
  Right (EUnOp Head e, rest1)
parseUnary (TokTail : rest) = do
  (e, rest1) <- parseAtom rest
  Right (EUnOp Tail e, rest1)
parseUnary (TokFst : rest) = do
  (e, rest1) <- parseAtom rest
  Right (EUnOp Fst e, rest1)
parseUnary (TokSnd : rest) = do
  (e, rest1) <- parseAtom rest
  Right (EUnOp Snd e, rest1)
parseUnary toks = parseApp toks

parseApp :: Parser Expr
parseApp toks = do
  (func, rest) <- parseAtom toks
  parseAppRest func rest

parseAppRest :: Expr -> Parser Expr
parseAppRest func toks
  | isAtomStart toks = do
      (arg, rest) <- parseAtom toks
      parseAppRest (EApp func arg) rest
  | otherwise = Right (func, toks)

isAtomStart :: [Token] -> Bool
isAtomStart (TokInt _ : _)   = True
isAtomStart (TokStr _ : _)   = True
isAtomStart (TokIdent _ : _) = True
isAtomStart (TokTrue : _)    = True
isAtomStart (TokFalse : _)   = True
isAtomStart (TokLParen : _)  = True
isAtomStart (TokLBrack : _)  = True
isAtomStart _                = False

parseAtom :: Parser Expr
parseAtom (TokInt n : rest)     = Right (EInt n, rest)
parseAtom (TokStr s : rest)     = Right (EStr s, rest)
parseAtom (TokTrue : rest)      = Right (EBool True, rest)
parseAtom (TokFalse : rest)     = Right (EBool False, rest)
parseAtom (TokIdent name : rest) = Right (EVar name, rest)
parseAtom (TokLBrack : TokRBrack : rest) = Right (EList [], rest)
parseAtom (TokLBrack : rest) = do
  (exprs, rest1) <- parseExprList rest
  case rest1 of
    (TokRBrack : rest2) -> Right (EList exprs, rest2)
    _ -> Left "Expected ']' in list"
parseAtom (TokLParen : rest) = do
  (e, rest1) <- parseExpr rest
  case rest1 of
    (TokRParen : rest2) -> Right (e, rest2)
    (TokComma : rest2) -> do
      (es, rest3) <- parseTupleExprs rest2
      case rest3 of
        (TokRParen : rest4) -> Right (ETuple (e:es), rest4)
        _ -> Left "Expected ')' in tuple"
    _ -> Left "Expected ')' or ',' after expression"
parseAtom toks = Left $ "Expected expression, got: " ++ show (take 3 toks)

parseExprList :: Parser [Expr]
parseExprList toks = do
  (e, rest) <- parseExpr toks
  case rest of
    (TokComma : rest2) -> do
      (es, rest3) <- parseExprList rest2
      Right (e:es, rest3)
    (TokSemicolon : rest2) -> do
      (es, rest3) <- parseExprList rest2
      Right (e:es, rest3)
    _ -> Right ([e], rest)

parseTupleExprs :: Parser [Expr]
parseTupleExprs toks = do
  (e, rest) <- parseExpr toks
  case rest of
    (TokComma : rest2) -> do
      (es, rest3) <- parseTupleExprs rest2
      Right (e:es, rest3)
    _ -> Right ([e], rest)
