module Lang.Env
  ( Env
  , Value(..)
  , emptyEnv
  , lookupEnv
  , extendEnv
  , extendEnvMany
  , builtinEnv
  ) where

import qualified Data.Map.Strict as Map
import Lang.Syntax (Expr)

type Env = Map.Map String Value

data Value
  = VInt Int
  | VBool Bool
  | VStr String
  | VList [Value]
  | VTuple [Value]
  | VClosure String Expr Env
  | VRecClosure String String Expr Env
  | VBuiltin String (Value -> Either String Value)

instance Show Value where
  show (VInt n)     = show n
  show (VBool b)    = if b then "true" else "false"
  show (VStr s)     = show s
  show (VList vs)   = "[" ++ showList' vs ++ "]"
  show (VTuple vs)  = "(" ++ showTuple vs ++ ")"
  show (VClosure{}) = "<closure>"
  show (VRecClosure{}) = "<rec-closure>"
  show (VBuiltin name _) = "<builtin:" ++ name ++ ">"

showList' :: [Value] -> String
showList' []     = ""
showList' [v]    = show v
showList' (v:vs) = show v ++ ", " ++ showList' vs

showTuple :: [Value] -> String
showTuple []     = ""
showTuple [v]    = show v
showTuple (v:vs) = show v ++ ", " ++ showTuple vs

instance Eq Value where
  VInt a    == VInt b    = a == b
  VBool a   == VBool b   = a == b
  VStr a    == VStr b    = a == b
  VList a   == VList b   = a == b
  VTuple a  == VTuple b  = a == b
  _         == _         = False

emptyEnv :: Env
emptyEnv = Map.empty

lookupEnv :: String -> Env -> Maybe Value
lookupEnv = Map.lookup

extendEnv :: String -> Value -> Env -> Env
extendEnv = Map.insert

extendEnvMany :: [(String, Value)] -> Env -> Env
extendEnvMany bindings env = foldl (\e (k, v) -> Map.insert k v e) env bindings

builtinEnv :: Env
builtinEnv = Map.fromList
  [ ("print", VBuiltin "print" builtinPrint)
  , ("len", VBuiltin "len" builtinLen)
  , ("range", VBuiltin "range" builtinRange)
  , ("str", VBuiltin "str" builtinStr)
  ]

builtinPrint :: Value -> Either String Value
builtinPrint v = Right (VStr (showValue v))

builtinLen :: Value -> Either String Value
builtinLen (VList vs) = Right (VInt (length vs))
builtinLen (VStr s)   = Right (VInt (length s))
builtinLen v          = Left $ "len: expected list or string, got " ++ show v

builtinRange :: Value -> Either String Value
builtinRange (VInt n) = Right (VList (map VInt [0..n-1]))
builtinRange v        = Left $ "range: expected int, got " ++ show v

builtinStr :: Value -> Either String Value
builtinStr v = Right (VStr (showValue v))

showValue :: Value -> String
showValue (VInt n)    = show n
showValue (VBool b)   = if b then "true" else "false"
showValue (VStr s)    = s
showValue (VList vs)  = "[" ++ showList' vs ++ "]"
showValue (VTuple vs) = "(" ++ showTuple vs ++ ")"
showValue (VClosure{}) = "<closure>"
showValue (VRecClosure{}) = "<rec-closure>"
showValue (VBuiltin name _) = "<builtin:" ++ name ++ ">"
