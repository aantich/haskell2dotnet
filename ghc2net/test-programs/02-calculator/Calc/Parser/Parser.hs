module Calc.Parser.Parser
    ( parse
    , Statement(..)
    ) where

import Calc.Types
import Calc.Parser.Lexer

data Statement
    = ExprStmt Expr
    | Assign String Expr
    deriving (Show)

type ParseResult a = Either CalcError (a, [Token])

parse :: [Token] -> Either CalcError Statement
parse tokens = case tokens of
    (TIdent name : TEquals : rest) -> do
        (e, _) <- parseExpr rest
        Right (Assign name e)
    _ -> do
        (e, _) <- parseExpr tokens
        Right (ExprStmt e)

parseExpr :: [Token] -> ParseResult Expr
parseExpr tokens = parseTerm tokens >>= parseExprTail

parseExprTail :: (Expr, [Token]) -> ParseResult Expr
parseExprTail (left, TPlus : rest) = do
    (right, rest') <- parseTerm rest
    parseExprTail (BinExpr Add left right, rest')
parseExprTail (left, TMinus : rest) = do
    (right, rest') <- parseTerm rest
    parseExprTail (BinExpr Sub left right, rest')
parseExprTail result = Right result

parseTerm :: [Token] -> ParseResult Expr
parseTerm tokens = parsePower tokens >>= parseTermTail

parseTermTail :: (Expr, [Token]) -> ParseResult Expr
parseTermTail (left, TStar : rest) = do
    (right, rest') <- parsePower rest
    parseTermTail (BinExpr Mul left right, rest')
parseTermTail (left, TSlash : rest) = do
    (right, rest') <- parsePower rest
    parseTermTail (BinExpr Div left right, rest')
parseTermTail result = Right result

parsePower :: [Token] -> ParseResult Expr
parsePower tokens = parseUnary tokens >>= parsePowerTail

parsePowerTail :: (Expr, [Token]) -> ParseResult Expr
parsePowerTail (base, TCaret : rest) = do
    (exp', rest') <- parseUnary rest
    Right (BinExpr Pow base exp', rest')  -- right-associative
parsePowerTail result = Right result

parseUnary :: [Token] -> ParseResult Expr
parseUnary (TMinus : rest) = do
    (e, rest') <- parseAtom rest
    Right (UnExpr Neg e, rest')
parseUnary tokens = parseAtom tokens

parseAtom :: [Token] -> ParseResult Expr
parseAtom (TNum n : rest) = Right (Lit n, rest)
parseAtom (TIdent "abs" : TLParen : rest) = do
    (e, rest') <- parseExpr rest
    case rest' of
        (TRParen : rest'') -> Right (UnExpr Abs e, rest'')
        _ -> Left (ParseError "Expected ')' after abs")
parseAtom (TIdent "sqrt" : TLParen : rest) = do
    (e, rest') <- parseExpr rest
    case rest' of
        (TRParen : rest'') -> Right (UnExpr Sqrt e, rest'')
        _ -> Left (ParseError "Expected ')' after sqrt")
parseAtom (TIdent name : rest) = Right (Var name, rest)
parseAtom (TLParen : rest) = do
    (e, rest') <- parseExpr rest
    case rest' of
        (TRParen : rest'') -> Right (e, rest'')
        _ -> Left (ParseError "Expected ')'")
parseAtom tokens = Left (ParseError ("Unexpected token: " ++ show (take 1 tokens)))
