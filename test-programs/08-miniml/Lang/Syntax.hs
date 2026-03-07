module Lang.Syntax
  ( Expr(..)
  , BinOp(..)
  , UnOp(..)
  , Pattern(..)
  , Type(..)
  ) where

data Expr
  = EInt Int
  | EBool Bool
  | EStr String
  | EVar String
  | ELam String Expr
  | EApp Expr Expr
  | ELet String Expr Expr
  | ELetRec String Expr Expr
  | EIf Expr Expr Expr
  | EBinOp BinOp Expr Expr
  | EUnOp UnOp Expr
  | EList [Expr]
  | ETuple [Expr]
  | EMatch Expr [(Pattern, Expr)]
  deriving (Show, Eq)

data BinOp
  = Add | Sub | Mul | Div | Mod
  | Eq | Neq | Lt | Gt | Le | Ge
  | And | Or
  | Cons | Append
  deriving (Show, Eq)

data UnOp
  = Neg | Not | Head | Tail | Fst | Snd
  deriving (Show, Eq)

data Pattern
  = PVar String
  | PInt Int
  | PBool Bool
  | PCons String [Pattern]
  | PWild
  | PTuple [Pattern]
  deriving (Show, Eq)

data Type
  = TInt
  | TBool
  | TStr
  | TFun Type Type
  | TList Type
  | TTuple [Type]
  | TVar String
  deriving (Show, Eq)
