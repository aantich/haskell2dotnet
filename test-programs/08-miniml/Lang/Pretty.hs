module Lang.Pretty
  ( prettyExpr
  , prettyValue
  , prettyPattern
  ) where

import Lang.Syntax
import Lang.Env (Value(..))

prettyExpr :: Expr -> String
prettyExpr (EInt n)     = show n
prettyExpr (EBool True) = "true"
prettyExpr (EBool False) = "false"
prettyExpr (EStr s)     = show s
prettyExpr (EVar x)     = x
prettyExpr (ELam p body) = "fun " ++ p ++ " -> " ++ prettyExpr body
prettyExpr (EApp f a)   = prettyApp f ++ " " ++ prettyAtom a
prettyExpr (ELet x v b) = "let " ++ x ++ " = " ++ prettyExpr v ++ " in " ++ prettyExpr b
prettyExpr (ELetRec x v b) = "let rec " ++ x ++ " = " ++ prettyExpr v ++ " in " ++ prettyExpr b
prettyExpr (EIf c t e)  = "if " ++ prettyExpr c ++ " then " ++ prettyExpr t ++ " else " ++ prettyExpr e
prettyExpr (EBinOp op l r) = prettyAtom l ++ " " ++ prettyBinOp op ++ " " ++ prettyAtom r
prettyExpr (EUnOp op e) = prettyUnOp op ++ " " ++ prettyAtom e
prettyExpr (EList es)   = "[" ++ commaSep (map prettyExpr es) ++ "]"
prettyExpr (ETuple es)  = "(" ++ commaSep (map prettyExpr es) ++ ")"
prettyExpr (EMatch e arms) = "match " ++ prettyExpr e ++ " with " ++
  concatMap (\(p, b) -> "| " ++ prettyPattern p ++ " -> " ++ prettyExpr b ++ " ") arms

prettyApp :: Expr -> String
prettyApp e@(EApp _ _) = prettyExpr e
prettyApp e@(EVar _)   = prettyExpr e
prettyApp e            = "(" ++ prettyExpr e ++ ")"

prettyAtom :: Expr -> String
prettyAtom e@(EInt _)  = prettyExpr e
prettyAtom e@(EBool _) = prettyExpr e
prettyAtom e@(EStr _)  = prettyExpr e
prettyAtom e@(EVar _)  = prettyExpr e
prettyAtom e@(EList _) = prettyExpr e
prettyAtom e@(ETuple _) = prettyExpr e
prettyAtom e           = "(" ++ prettyExpr e ++ ")"

prettyBinOp :: BinOp -> String
prettyBinOp Add    = "+"
prettyBinOp Sub    = "-"
prettyBinOp Mul    = "*"
prettyBinOp Div    = "/"
prettyBinOp Mod    = "mod"
prettyBinOp Eq     = "=="
prettyBinOp Neq    = "!="
prettyBinOp Lt     = "<"
prettyBinOp Gt     = ">"
prettyBinOp Le     = "<="
prettyBinOp Ge     = ">="
prettyBinOp And    = "&&"
prettyBinOp Or     = "||"
prettyBinOp Cons   = "::"
prettyBinOp Append = "@"

prettyUnOp :: UnOp -> String
prettyUnOp Neg  = "-"
prettyUnOp Not  = "not"
prettyUnOp Head = "head"
prettyUnOp Tail = "tail"
prettyUnOp Fst  = "fst"
prettyUnOp Snd  = "snd"

prettyPattern :: Pattern -> String
prettyPattern (PVar x)    = x
prettyPattern (PInt n)    = show n
prettyPattern (PBool True) = "true"
prettyPattern (PBool False) = "false"
prettyPattern PWild       = "_"
prettyPattern (PTuple ps) = "(" ++ commaSep (map prettyPattern ps) ++ ")"
prettyPattern (PCons name []) = name
prettyPattern (PCons name ps) = name ++ " " ++ unwords (map prettyPatternAtom ps)

prettyPatternAtom :: Pattern -> String
prettyPatternAtom p@(PVar _)  = prettyPattern p
prettyPatternAtom p@(PInt _)  = prettyPattern p
prettyPatternAtom p@(PBool _) = prettyPattern p
prettyPatternAtom p@PWild     = prettyPattern p
prettyPatternAtom p           = "(" ++ prettyPattern p ++ ")"

prettyValue :: Value -> String
prettyValue (VInt n)    = show n
prettyValue (VBool True) = "true"
prettyValue (VBool False) = "false"
prettyValue (VStr s)    = show s
prettyValue (VList vs)  = "[" ++ commaSep (map prettyValue vs) ++ "]"
prettyValue (VTuple vs) = "(" ++ commaSep (map prettyValue vs) ++ ")"
prettyValue (VClosure{}) = "<closure>"
prettyValue (VRecClosure{}) = "<rec-closure>"
prettyValue (VBuiltin name _) = "<builtin:" ++ name ++ ">"

commaSep :: [String] -> String
commaSep []     = ""
commaSep [x]    = x
commaSep (x:xs) = x ++ ", " ++ commaSep xs
