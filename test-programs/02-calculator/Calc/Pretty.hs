module Calc.Pretty
    ( prettyExpr
    , prettyError
    , prettyResult
    ) where

import Calc.Types

prettyExpr :: Expr -> String
prettyExpr (Lit x)
    | x == fromIntegral (round x) = show (round x :: Integer)
    | otherwise = show x
prettyExpr (Var name) = name
prettyExpr (UnExpr Neg e) = "-" ++ prettyAtom e
prettyExpr (UnExpr Abs e) = "abs(" ++ prettyExpr e ++ ")"
prettyExpr (UnExpr Sqrt e) = "sqrt(" ++ prettyExpr e ++ ")"
prettyExpr (BinExpr op l r) = prettyAtom l ++ " " ++ prettyOp op ++ " " ++ prettyAtom r

prettyAtom :: Expr -> String
prettyAtom e@(BinExpr {}) = "(" ++ prettyExpr e ++ ")"
prettyAtom e = prettyExpr e

prettyOp :: BinOp -> String
prettyOp Add = "+"
prettyOp Sub = "-"
prettyOp Mul = "*"
prettyOp Div = "/"
prettyOp Pow = "^"

prettyError :: CalcError -> String
prettyError DivByZero = "Error: division by zero"
prettyError NegSqrt   = "Error: square root of negative number"
prettyError (UndefinedVar v) = "Error: undefined variable '" ++ v ++ "'"
prettyError (ParseError msg) = "Parse error: " ++ msg

prettyResult :: Double -> String
prettyResult x
    | x == fromIntegral (round x) = show (round x :: Integer)
    | otherwise = show x
