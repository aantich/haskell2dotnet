module Lang.Eval
  ( eval
  , matchPattern
  ) where

import Lang.Syntax
import Lang.Env

eval :: Env -> Expr -> Either String Value
eval _   (EInt n)    = Right (VInt n)
eval _   (EBool b)   = Right (VBool b)
eval _   (EStr s)    = Right (VStr s)
eval env (EVar name) =
  case lookupEnv name env of
    Just v  -> Right v
    Nothing -> Left $ "Unbound variable: " ++ name
eval env (ELam param body) =
  Right (VClosure param body env)
eval env (EApp func arg) = do
  fv <- eval env func
  av <- eval env arg
  applyValue fv av
eval env (ELet name val body) = do
  v <- eval env val
  eval (extendEnv name v env) body
eval env (ELetRec name val body) =
  case val of
    ELam param lamBody ->
      let env' = extendEnv name (VRecClosure name param lamBody env') env
      in eval env' body
    _ -> do
      -- For non-lambda, just evaluate normally (not truly recursive)
      v <- eval env val
      eval (extendEnv name v env) body
eval env (EIf cond thenE elseE) = do
  cv <- eval env cond
  case cv of
    VBool True  -> eval env thenE
    VBool False -> eval env elseE
    _           -> Left "if: condition must be a boolean"
eval env (EBinOp op l r) = do
  lv <- eval env l
  rv <- eval env r
  evalBinOp op lv rv
eval env (EUnOp op e) = do
  v <- eval env e
  evalUnOp op v
eval env (EList exprs) = do
  vs <- mapM (eval env) exprs
  Right (VList vs)
eval env (ETuple exprs) = do
  vs <- mapM (eval env) exprs
  Right (VTuple vs)
eval env (EMatch scrutinee arms) = do
  sv <- eval env scrutinee
  evalMatch env sv arms

applyValue :: Value -> Value -> Either String Value
applyValue (VClosure param body closureEnv) arg =
  eval (extendEnv param arg closureEnv) body
applyValue (VRecClosure name param body closureEnv) arg =
  let env' = extendEnv param arg (extendEnv name (VRecClosure name param body closureEnv) closureEnv)
  in eval env' body
applyValue (VBuiltin _ f) arg = f arg
applyValue v _ = Left $ "Cannot apply non-function: " ++ show v

evalBinOp :: BinOp -> Value -> Value -> Either String Value
evalBinOp Add (VInt a) (VInt b)   = Right (VInt (a + b))
evalBinOp Add (VStr a) (VStr b)   = Right (VStr (a ++ b))
evalBinOp Sub (VInt a) (VInt b)   = Right (VInt (a - b))
evalBinOp Mul (VInt a) (VInt b)   = Right (VInt (a * b))
evalBinOp Div (VInt _) (VInt 0)   = Left "Division by zero"
evalBinOp Div (VInt a) (VInt b)   = Right (VInt (a `div` b))
evalBinOp Mod (VInt _) (VInt 0)   = Left "Modulo by zero"
evalBinOp Mod (VInt a) (VInt b)   = Right (VInt (a `mod` b))
evalBinOp Eq  a b                 = Right (VBool (a == b))
evalBinOp Neq a b                 = Right (VBool (a /= b))
evalBinOp Lt  (VInt a) (VInt b)   = Right (VBool (a < b))
evalBinOp Gt  (VInt a) (VInt b)   = Right (VBool (a > b))
evalBinOp Le  (VInt a) (VInt b)   = Right (VBool (a <= b))
evalBinOp Ge  (VInt a) (VInt b)   = Right (VBool (a >= b))
evalBinOp And (VBool a) (VBool b) = Right (VBool (a && b))
evalBinOp Or  (VBool a) (VBool b) = Right (VBool (a || b))
evalBinOp Cons v (VList vs)       = Right (VList (v : vs))
evalBinOp Append (VList a) (VList b) = Right (VList (a ++ b))
evalBinOp Append (VStr a) (VStr b)   = Right (VStr (a ++ b))
evalBinOp op l r = Left $ "Type error in " ++ show op ++ ": " ++ show l ++ ", " ++ show r

evalUnOp :: UnOp -> Value -> Either String Value
evalUnOp Neg  (VInt n)        = Right (VInt (negate n))
evalUnOp Not  (VBool b)       = Right (VBool (not b))
evalUnOp Head (VList [])      = Left "head: empty list"
evalUnOp Head (VList (v:_))   = Right v
evalUnOp Tail (VList [])      = Left "tail: empty list"
evalUnOp Tail (VList (_:vs))  = Right (VList vs)
evalUnOp Fst  (VTuple (a:_))  = Right a
evalUnOp Fst  _               = Left "fst: expected tuple"
evalUnOp Snd  (VTuple (_:b:_)) = Right b
evalUnOp Snd  _               = Left "snd: expected tuple with at least 2 elements"
evalUnOp op v = Left $ "Type error in " ++ show op ++ ": " ++ show v

evalMatch :: Env -> Value -> [(Pattern, Expr)] -> Either String Value
evalMatch _   sv [] = Left $ "Non-exhaustive match for: " ++ show sv
evalMatch env sv ((pat, body):rest) =
  case matchPattern pat sv of
    Just bindings -> eval (extendEnvMany bindings env) body
    Nothing       -> evalMatch env sv rest

matchPattern :: Pattern -> Value -> Maybe [(String, Value)]
matchPattern PWild _ = Just []
matchPattern (PVar name) v = Just [(name, v)]
matchPattern (PInt n) (VInt m)
  | n == m    = Just []
  | otherwise = Nothing
matchPattern (PBool b) (VBool c)
  | b == c    = Just []
  | otherwise = Nothing
matchPattern (PTuple pats) (VTuple vals)
  | length pats == length vals = do
      bindingsList <- mapM (uncurry matchPattern) (zip pats vals)
      Just (concat bindingsList)
  | otherwise = Nothing
matchPattern (PCons "Cons" [ph, pt]) (VList (v:vs)) = do
  bh <- matchPattern ph v
  bt <- matchPattern pt (VList vs)
  Just (bh ++ bt)
matchPattern (PCons "Nil" []) (VList []) = Just []
matchPattern _ _ = Nothing
