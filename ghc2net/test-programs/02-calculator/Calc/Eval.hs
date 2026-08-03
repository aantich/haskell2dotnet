module Calc.Eval
    ( eval
    , Env
    , emptyEnv
    , extendEnv
    ) where

import Calc.Types
import qualified Data.Map.Strict as Map

type Env = Map.Map String Double

emptyEnv :: Env
emptyEnv = Map.empty

extendEnv :: String -> Double -> Env -> Env
extendEnv = Map.insert

eval :: Env -> Expr -> Either CalcError Double
eval _   (Lit x) = Right x
eval env (Var name) =
    case Map.lookup name env of
        Just v  -> Right v
        Nothing -> Left (UndefinedVar name)
eval env (UnExpr Neg e) = negate <$> eval env e
eval env (UnExpr Abs e) = abs <$> eval env e
eval env (UnExpr Sqrt e) = do
    v <- eval env e
    if v < 0 then Left NegSqrt else Right (sqrt v)
eval env (BinExpr op l r) = do
    lv <- eval env l
    rv <- eval env r
    evalBinOp op lv rv

evalBinOp :: BinOp -> Double -> Double -> Either CalcError Double
evalBinOp Add a b = Right (a + b)
evalBinOp Sub a b = Right (a - b)
evalBinOp Mul a b = Right (a * b)
evalBinOp Div _ 0 = Left DivByZero
evalBinOp Div a b = Right (a / b)
evalBinOp Pow a b = Right (a ** b)
