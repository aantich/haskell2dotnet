module Calc.Types
    ( Expr(..)
    , BinOp(..)
    , UnOp(..)
    , CalcError(..)
    ) where

data Expr
    = Lit Double
    | BinExpr BinOp Expr Expr
    | UnExpr UnOp Expr
    | Var String
    deriving (Show, Eq)

data BinOp = Add | Sub | Mul | Div | Pow
    deriving (Show, Eq)

data UnOp = Neg | Abs | Sqrt
    deriving (Show, Eq)

data CalcError
    = DivByZero
    | NegSqrt
    | UndefinedVar String
    | ParseError String
    deriving (Show, Eq)
