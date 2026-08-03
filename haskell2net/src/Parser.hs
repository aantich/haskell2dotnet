-- | Experimental handwritten parser retained from the initial scaffold.
--
-- This parser is incomplete and is not the production compiler frontend.
-- Production source processing uses GHC; this module must not grow into a
-- parallel implementation of Haskell parsing or semantics.
module Parser
  ( parseModule
  , parseExpr
  , parseType
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Data.Maybe (fromMaybe, isJust)
import Control.Monad (void)
import Text.Megaparsec
import Text.Megaparsec.Char

import Syntax
import Lexer

---------------------------------------------------------------------------
-- Entry points
---------------------------------------------------------------------------

-- | Parse a complete Haskell module
parseModule :: FilePath -> Text -> Either (ParseErrorBundle Text Void) Module
parseModule = runParser (sc *> pModule <* eof)

-- | Parse a single expression (for REPL use)
parseExpr :: FilePath -> Text -> Either (ParseErrorBundle Text Void) (Located Expr)
parseExpr = runParser (sc *> located pExpr <* eof)

-- | Parse a type
parseType :: FilePath -> Text -> Either (ParseErrorBundle Text Void) (Located Type)
parseType = runParser (sc *> located pType <* eof)

---------------------------------------------------------------------------
-- Module
---------------------------------------------------------------------------

pModule :: Parser Module
pModule = do
  (mname, exports) <- option (Nothing, Nothing) $ do
    rword "module"
    n <- located pModName
    exps <- optional (parens (pExportSpec `sepBy` comma))
    rword "where"
    pure (Just n, exps)
  imps <- many (located pImportDecl)
  decls <- pTopDecls
  pure Module
    { modName    = mname
    , modExports = exps <$> exports
    , modImports = imps
    , modDecls   = decls
    }
  where
    exps = map id  -- already [Located ExportSpec]

pModName :: Parser QName
pModName = do
  parts <- conid `sepBy1` try (char '.' *> lookAhead upperChar)
  -- Re-parse: actually module names are dot-separated conids
  -- We handle this by joining them
  pure $ case parts of
    [x] -> UnQual x
    _   -> let modPart = T.intercalate "." (init parts)
           in Qual modPart (last parts)

pModNameText :: Parser Name
pModNameText = do
  parts <- conid `sepBy1` try (char '.' *> lookAhead upperChar)
  pure (T.intercalate "." parts)

---------------------------------------------------------------------------
-- Exports
---------------------------------------------------------------------------

pExportSpec :: Parser (Located ExportSpec)
pExportSpec = located $ choice
  [ try $ do
      rword "module"
      m <- pModNameText
      pure (EModule m)
  , do
      n <- pQConName
      mbMembers <- optional $ parens $
        choice
          [ symbol ".." >> pure Nothing
          , Just <$> (varid <|> conid) `sepBy` comma
          ]
      case mbMembers of
        Nothing         -> pure (EVar n)  -- could be var or type with no parens
        Just Nothing    -> pure (EThingAll n)
        Just (Just [])  -> pure (EAbs n)
        Just (Just ms)  -> pure (EThingWith n ms)
  , do
      n <- pQVarName
      pure (EVar n)
  ]

---------------------------------------------------------------------------
-- Imports
---------------------------------------------------------------------------

pImportDecl :: Parser ImportDecl
pImportDecl = do
  rword "import"
  qual <- isJust <$> optional (rword "qualified")
  m <- pModNameAsQName
  as_ <- optional (rword "as" >> pModNameText)
  specs <- optional $ do
    hiding <- isJust <$> optional (rword "hiding")
    items <- parens (located pImportSpec `sepBy` comma)
    pure (hiding, items)
  pure ImportDecl
    { impQualified = qual
    , impModule    = m
    , impAs        = as_
    , impSpecs     = specs
    }

pModNameAsQName :: Parser QName
pModNameAsQName = do
  parts <- conid `sepBy1` try (char '.' *> lookAhead upperChar)
  pure $ case parts of
    [x] -> UnQual x
    _   -> Qual (T.intercalate "." (init parts)) (last parts)

pImportSpec :: Parser ImportSpec
pImportSpec = choice
  [ try $ do
      n <- conid
      mbMembers <- optional $ parens $ choice
        [ symbol ".." >> pure Nothing
        , Just <$> (varid <|> conid) `sepBy` comma
        ]
      case mbMembers of
        Nothing        -> pure (IAbs n)
        Just Nothing   -> pure (IThingAll n)
        Just (Just ms) -> pure (IThingWith n ms)
  , IVar <$> (varid <|> parens varsym)
  ]

---------------------------------------------------------------------------
-- Declarations
---------------------------------------------------------------------------

pTopDecls :: Parser [Located Decl]
pTopDecls = many (located pDecl)

pDecl :: Parser Decl
pDecl = choice
  [ pTypeDecl
  , pDataDecl
  , pNewtypeDecl
  , pClassDecl
  , pInstanceDecl
  , pDefaultDecl
  , pForeignDecl
  , pFixityDecl
  , try pTypeSig
  , try pInfixBind
  , try pFunBind
  , pPatBind
  ]

-- type T a b = ...
pTypeDecl :: Parser Decl
pTypeDecl = do
  rword "type"
  name <- located conid
  vars <- many (located varid)
  _ <- operator "="
  ty <- located pType
  pure (TypeDecl name vars ty)

-- data [Ctx =>] T a b = C1 | C2 [deriving (...)]
pDataDecl :: Parser Decl
pDataDecl = do
  rword "data"
  ctx <- optional (try pContextArrow)
  name <- located conid
  vars <- many (located varid)
  _ <- operator "="
  cons <- pConDecl `sepBy1` operator "|"
  der <- optional pDeriving
  pure (DataDecl ctx name vars cons der)

-- newtype [Ctx =>] T a = C t [deriving (...)]
pNewtypeDecl :: Parser Decl
pNewtypeDecl = do
  rword "newtype"
  ctx <- optional (try pContextArrow)
  name <- located conid
  vars <- many (located varid)
  _ <- operator "="
  con <- pConDecl
  der <- optional pDeriving
  pure (NewtypeDecl ctx name vars con der)

pConDecl :: Parser ConDecl
pConDecl = choice
  [ try pRecConDecl
  , try pInfixConDecl
  , pPrefixConDecl
  ]

pPrefixConDecl :: Parser ConDecl
pPrefixConDecl = do
  name <- located conid
  tys <- many (located pAType)
  pure (ConDecl name tys)

pInfixConDecl :: Parser ConDecl
pInfixConDecl = do
  t1 <- located pAType
  name <- located (consym <|> backtickCon)
  t2 <- located pAType
  pure (InfixConDecl t1 name t2)

backtickCon :: Parser Text
backtickCon = do
  _ <- char '`'
  n <- conid
  _ <- symbol "`"
  pure n

pRecConDecl :: Parser ConDecl
pRecConDecl = do
  name <- located conid
  fields <- braces (pFieldDecl `sepBy1` comma)
  pure (RecConDecl name fields)

pFieldDecl :: Parser ([Located Name], Located Type)
pFieldDecl = do
  names <- located varid `sepBy1` comma
  _ <- operator "::"
  ty <- located pType
  pure (names, ty)

pDeriving :: Parser Deriving
pDeriving = do
  rword "deriving"
  choice
    [ parens (located pQConName `sepBy` comma)
    , (: []) <$> located pQConName
    ]

-- class [Ctx =>] C a where decls
pClassDecl :: Parser Decl
pClassDecl = do
  rword "class"
  ctx <- optional (try pContextArrow)
  name <- located conid
  var <- located varid
  decls <- pWhereDecls
  pure (ClassDecl ctx name var decls)

-- instance [Ctx =>] C T where decls
pInstanceDecl :: Parser Decl
pInstanceDecl = do
  rword "instance"
  ctx <- optional (try pContextArrow)
  cls <- located pQConName
  ty <- located pType
  decls <- pWhereDecls
  pure (InstanceDecl ctx cls ty decls)

-- default (T1, T2)
pDefaultDecl :: Parser Decl
pDefaultDecl = do
  rword "default"
  tys <- parens (located pType `sepBy` comma)
  pure (DefaultDecl tys)

-- foreign import/export
pForeignDecl :: Parser Decl
pForeignDecl = do
  rword "foreign"
  choice [pForeignImport, pForeignExport]

pForeignImport :: Parser Decl
pForeignImport = do
  rword "import"
  cc <- pCallConv
  safety <- optional pSafety
  entity <- optional stringLiteral
  name <- located varid
  _ <- operator "::"
  ty <- located pType
  pure (ForeignImport cc (fromMaybe SafeCall safety) entity name ty)

pForeignExport :: Parser Decl
pForeignExport = do
  rword "export"
  cc <- pCallConv
  entity <- optional stringLiteral
  name <- located varid
  _ <- operator "::"
  ty <- located pType
  pure (ForeignExport cc entity name ty)

pCallConv :: Parser CallConv
pCallConv = choice
  [ rword "ccall"     >> pure CCall
  , rword "stdcall"   >> pure StdCall
  , rword "cplusplus" >> pure CPlusPlus
  , rword "jvm"       >> pure JVM
  , rword "dotnet"    >> pure DotNet
  ]

pSafety :: Parser Safety
pSafety = choice
  [ rword "safe"   >> pure SafeCall
  , rword "unsafe" >> pure UnsafeCall
  ]

-- infixl/infixr/infix N op1, op2
pFixityDecl :: Parser Decl
pFixityDecl = do
  fix <- choice
    [ rword "infixl" >> pure InfixL
    , rword "infixr" >> pure InfixR
    , rword "infix"  >> pure InfixN
    ]
  prec <- fromIntegral <$> intLiteral
  ops <- located pOperatorName `sepBy1` comma
  pure (FixityDecl fix prec ops)

pOperatorName :: Parser Name
pOperatorName = choice
  [ varsym
  , consym
  , between (symbol "`") (symbol "`") (varid <|> conid)
  ]

-- Type signature: f, g :: Type
pTypeSig :: Parser Decl
pTypeSig = do
  names <- located varid `sepBy1` comma
  _ <- operator "::"
  ty <- located pQualType
  pure (TypeSig names ty)

-- f p1 p2 = rhs [where ...]
pFunBind :: Parser Decl
pFunBind = do
  name <- located (varid <|> parens varsym)
  pats <- some (located pAPat)
  rhs <- pRhs (operator "=")
  wh <- optional pWhere
  pure (FunBind name pats rhs wh)

-- p1 `op` p2 = rhs [where ...]
pInfixBind :: Parser Decl
pInfixBind = do
  p1 <- located pAPat
  op <- located (varsym <|> backtickVar)
  p2 <- located pAPat
  rhs <- pRhs (operator "=")
  wh <- optional pWhere
  pure (InfixBind p1 op p2 rhs wh)

backtickVar :: Parser Text
backtickVar = do
  _ <- char '`'
  n <- varid
  _ <- symbol "`"
  pure n

-- pat = rhs [where ...]
pPatBind :: Parser Decl
pPatBind = do
  pat <- located pPat
  rhs <- pRhs (operator "=")
  wh <- optional pWhere
  pure (PatBind pat rhs wh)

---------------------------------------------------------------------------
-- Right-hand side (with guards)
---------------------------------------------------------------------------

pRhs :: Parser Text -> Parser Rhs
pRhs sep = choice
  [ try $ do
      grds <- some (pGuardedRhs sep)
      pure (GuardedRhss grds)
  , do
      _ <- sep
      e <- located pExpr
      pure (UnguardedRhs e)
  ]

pGuardedRhs :: Parser Text -> Parser GuardedRhs
pGuardedRhs sep = do
  _ <- operator "|"
  g <- located pExpr
  _ <- sep
  e <- located pExpr
  pure (GuardedRhs g e)

pAltRhs :: Parser AltRhs
pAltRhs = choice
  [ try $ do
      grds <- some pGuardedAlt
      pure (GuardedAlts grds)
  , do
      _ <- operator "->"
      e <- located pExpr
      pure (UnguardedAlt e)
  ]

pGuardedAlt :: Parser GuardedAlt
pGuardedAlt = do
  _ <- operator "|"
  g <- located pExpr
  _ <- operator "->"
  e <- located pExpr
  pure (GuardedAlt g e)

pWhereDecls :: Parser [Located Decl]
pWhereDecls = option [] $ do
  rword "where"
  pDeclBlock

pWhere :: Parser (Located [Located Decl])
pWhere = located $ do
  rword "where"
  pDeclBlock

pDeclBlock :: Parser [Located Decl]
pDeclBlock = choice
  [ braces (located pDecl `sepBy` semi)
  , many (located pDecl)  -- simple indentation-insensitive fallback
  ]

---------------------------------------------------------------------------
-- Types
---------------------------------------------------------------------------

pQualType :: Parser QualType
pQualType = do
  ctx <- optional (try pContextArrow)
  ty <- located pType
  pure (QualType ctx ty)

pContextArrow :: Parser Context
pContextArrow = do
  ctx <- pContext
  _ <- operator "=>"
  pure ctx

pContext :: Parser Context
pContext = choice
  [ try $ parens (located pConstraint `sepBy` comma)
  , (: []) <$> located pConstraint
  ]

pConstraint :: Parser Constraint
pConstraint = do
  cls <- located pQConName
  tys <- some (located pAType)
  pure (Constraint cls tys)

-- Type: handles function arrows (right-associative)
pType :: Parser Type
pType = do
  t <- located pBType
  rest <- optional (operator "->" >> located pType)
  case rest of
    Nothing -> pure (unLoc t)
    Just t2 -> pure (TyFun t t2)

-- BType: type application (left-associative)
pBType :: Parser Type
pBType = do
  t <- located pAType
  ts <- many (located pAType)
  case ts of
    [] -> pure (unLoc t)
    _  -> pure (unLoc $ foldl (\a b -> L (getLoc a) (TyApp a b)) t ts)

-- AType: atomic types
pAType :: Parser Type
pAType = choice
  [ try $ do
      _ <- symbol "("
      _ <- symbol ")"
      pure (TyCon (UnQual "()"))
  , try $ do
      _ <- symbol "["
      _ <- symbol "]"
      pure (TyCon (UnQual "[]"))
  , try $ do  -- tuple type
      _ <- symbol "("
      t <- located pType
      _ <- comma
      ts <- located pType `sepBy1` comma
      _ <- symbol ")"
      pure (TyTuple (t : ts))
  , do  -- parenthesized or function type constructor
      _ <- symbol "("
      choice
        [ operator "->" >> symbol ")" >> pure (TyCon (UnQual "->"))
        , do
            t <- pType
            _ <- symbol ")"
            pure (TyParen (L (SrcSpan "" 0 0 0 0) t))  -- will fix location
        ]
  , TyList <$> brackets (located pType)
  , TyCon <$> pQConName
  , TyVar <$> varid
  , do
      _ <- symbol "!"
      TyBang <$> located pAType
  ]

---------------------------------------------------------------------------
-- Expressions
---------------------------------------------------------------------------

-- Expression: infix operators (we parse flat and build InfixApp)
pExpr :: Parser Expr
pExpr = do
  e <- located pLExpr
  rest <- many $ do
    op <- located pQOp
    e2 <- located pLExpr
    pure (op, e2)
  case rest of
    [] -> pure (unLoc e)
    _  -> pure (unLoc $ foldl (\l (op, r) -> L (getLoc l) (InfixApp l op r)) e rest)

-- LExpr: lambda, let, if, case, do, negation, typed expression
pLExpr :: Parser Expr
pLExpr = choice
  [ pLambda
  , pLet
  , pIf
  , pCase
  , pDo
  , try pNeg
  , pFExpr
  ]

pLambda :: Parser Expr
pLambda = do
  _ <- operator "\\"
  pats <- some (located pAPat)
  _ <- operator "->"
  body <- located pExpr
  pure (Lambda pats body)

pLet :: Parser Expr
pLet = do
  rword "let"
  decls <- pDeclBlock
  rword "in"
  body <- located pExpr
  pure (Let decls body)

pIf :: Parser Expr
pIf = do
  rword "if"
  cond <- located pExpr
  rword "then"
  thenE <- located pExpr
  rword "else"
  elseE <- located pExpr
  pure (If cond thenE elseE)

pCase :: Parser Expr
pCase = do
  rword "case"
  scrut <- located pExpr
  rword "of"
  alts <- pAltBlock
  pure (Case scrut alts)

pAltBlock :: Parser [Located Alt]
pAltBlock = choice
  [ braces (located pAlt `sepBy` semi)
  , many (located pAlt)
  ]

pAlt :: Parser Alt
pAlt = do
  pat <- located pPat
  rhs <- pAltRhs
  wh <- optional pWhere
  let wh' = fmap unLoc wh
  pure (Alt pat rhs (fmap (\ds -> L (SrcSpan "" 0 0 0 0) ds) wh'))

pDo :: Parser Expr
pDo = do
  rword "do"
  stmts <- pStmtBlock
  pure (Do stmts)

pStmtBlock :: Parser [Located Stmt]
pStmtBlock = choice
  [ braces (located pStmt `sepBy` semi)
  , some (located pStmt)
  ]

pStmt :: Parser Stmt
pStmt = choice
  [ try $ do
      pat <- located pPat
      _ <- operator "<-"
      e <- located pExpr
      pure (Generator pat e)
  , do
      rword "let"
      decls <- pDeclBlock
      pure (LetStmt decls)
  , Qualifier <$> located pExpr
  ]

pNeg :: Parser Expr
pNeg = do
  _ <- symbol "-"
  Neg <$> located pFExpr

-- FExpr: function application (left-associative)
pFExpr :: Parser Expr
pFExpr = do
  f <- located pAExpr
  args <- many (located pAExpr)
  case args of
    [] -> pure (unLoc f)
    _  -> pure (unLoc $ foldl (\fn arg -> L (getLoc fn) (App fn arg)) f args)

-- AExpr: atomic expressions
pAExpr :: Parser Expr
pAExpr = choice
  [ pParenExpr
  , pListExpr
  , Lit . LitChar <$> charLiteral
  , Lit . LitString <$> stringLiteral
  , try (Lit . LitFloat <$> floatLiteral)
  , Lit . LitInt <$> intLiteral
  , try pRecordExpr
  , Con <$> try pQConName
  , Var <$> pQVarName
  ]

-- Parenthesized: unit, tuple, section, or grouped expr
pParenExpr :: Parser Expr
pParenExpr = do
  _ <- symbol "("
  choice
    [ symbol ")" >> pure (Con (UnQual "()"))  -- unit
    , try $ do  -- right section: (op expr)
        op <- located pQOp
        e <- located pExpr
        _ <- symbol ")"
        pure (Section SectR op e)
    , do
        e <- located pExpr
        choice
          [ do  -- tuple: (e1, e2, ...)
              _ <- comma
              es <- located pExpr `sepBy1` comma
              _ <- symbol ")"
              pure (Tuple (e : es))
          , do  -- left section: (expr op)
              op <- located pQOp
              _ <- symbol ")"
              pure (Section SectL op e)
          , do  -- type annotation: (expr :: type)
              _ <- operator "::"
              ty <- located pQualType
              _ <- symbol ")"
              pure (ExpTypeSig e ty)
          , do  -- plain parenthesized expression
              _ <- symbol ")"
              pure (Paren e)
          ]
    ]

-- List expressions: [], [e1,..], [e1..e2], [e1,e2..e3], [e | quals], [e1,e2,...]
pListExpr :: Parser Expr
pListExpr = do
  _ <- symbol "["
  choice
    [ symbol "]" >> pure (List [])  -- empty list
    , do
        e1 <- located pExpr
        choice
          [ do  -- list comprehension: [e | quals]
              _ <- operator "|"
              quals <- located pQual `sepBy1` comma
              _ <- symbol "]"
              pure (ListComp e1 quals)
          , do  -- could be arith seq or comma-separated list
              _ <- comma
              e2 <- located pExpr
              choice
                [ do  -- [e1, e2 .. e3] or [e1, e2 ..]
                    _ <- symbol ".."
                    me3 <- optional (located pExpr)
                    _ <- symbol "]"
                    pure (ArithSeq e1 (Just e2) me3)
                , do  -- [e1, e2, e3, ...]
                    es <- many (comma >> located pExpr)
                    _ <- symbol "]"
                    pure (List (e1 : e2 : es))
                ]
          , do  -- [e1 .. e3] or [e1 ..]
              _ <- symbol ".."
              me2 <- optional (located pExpr)
              _ <- symbol "]"
              pure (ArithSeq e1 Nothing me2)
          , do  -- singleton list [e1]
              _ <- symbol "]"
              pure (List [e1])
          ]
    ]

pQual :: Parser Qual
pQual = choice
  [ try $ do
      pat <- located pPat
      _ <- operator "<-"
      e <- located pExpr
      pure (QualGenerator pat e)
  , do
      rword "let"
      decls <- pDeclBlock
      pure (QualLet decls)
  , QualGuard <$> located pExpr
  ]

-- Record construction/update
pRecordExpr :: Parser Expr
pRecordExpr = do
  con <- pQConName
  fields <- braces (located pFieldBind `sepBy` comma)
  pure (RecCon con fields)

pFieldBind :: Parser FieldBind
pFieldBind = do
  name <- located varid
  _ <- operator "="
  e <- located pExpr
  pure (FieldBind name e)

---------------------------------------------------------------------------
-- Operators
---------------------------------------------------------------------------

pQOp :: Parser QOp
pQOp = choice
  [ QConOp <$> try (pQConsym)
  , QVarOp <$> try (pQVarsym)
  , QVarOp <$> try (between (symbol "`") (symbol "`") pQVarName)
  , QConOp <$> try (between (symbol "`") (symbol "`") pQConName)
  ]

pQVarsym :: Parser QName
pQVarsym = do
  s <- varsym
  pure (UnQual s)

pQConsym :: Parser QName
pQConsym = do
  s <- consym
  pure (UnQual s)

---------------------------------------------------------------------------
-- Patterns
---------------------------------------------------------------------------

-- Full pattern (with infix constructors)
pPat :: Parser Pat
pPat = do
  p <- located pLPat
  rest <- optional $ do
    con <- pQConsymOrCons
    p2 <- located pPat
    pure (con, p2)
  case rest of
    Nothing        -> pure (unLoc p)
    Just (con, p2) -> pure (PInfix p con p2)

-- Constructor ":" is special — it's a consym
pQConsymOrCons :: Parser QName
pQConsymOrCons = choice
  [ try $ do
      _ <- operator ":"
      pure (UnQual ":")
  , do
      s <- consym
      pure (UnQual s)
  , between (symbol "`") (symbol "`") $ do
      n <- conid
      pure (UnQual n)
  ]

-- LPat: negation or constructor application
pLPat :: Parser Pat
pLPat = choice
  [ try $ do  -- negated literal
      _ <- symbol "-"
      l <- pPatLiteral
      pure (PNeg l)
  , try $ do  -- constructor application
      con <- pQConName
      pats <- some (located pAPat)
      pure (PCon con pats)
  , pAPat
  ]

-- APat: atomic patterns
pAPat :: Parser Pat
pAPat = choice
  [ try pAsPat
  , try pIrrefutable
  , rword "_" >> pure PWild
  , try $ do
      _ <- symbol "("
      _ <- symbol ")"
      pure (PCon (UnQual "()") [])
  , try $ do
      _ <- symbol "["
      _ <- symbol "]"
      pure (PList [])
  , try $ do  -- tuple or parenthesized pattern
      _ <- symbol "("
      p <- located pPat
      choice
        [ do  -- tuple
            _ <- comma
            ps <- located pPat `sepBy1` comma
            _ <- symbol ")"
            pure (PTuple (p : ps))
        , do  -- parenthesized
            _ <- symbol ")"
            pure (PParen p)
        ]
  , PList <$> brackets (located pPat `sepBy` comma)
  , try pRecPat
  , try (PLit <$> pPatLiteral)
  , PCon <$> try pQConName <*> pure []  -- nullary constructor
  , PVar <$> varid
  ]

pAsPat :: Parser Pat
pAsPat = do
  v <- varid
  _ <- operator "@"
  p <- located pAPat
  pure (PAs v p)

pIrrefutable :: Parser Pat
pIrrefutable = do
  _ <- operator "~"
  PIrrefutable <$> located pAPat

pRecPat :: Parser Pat
pRecPat = do
  con <- pQConName
  fields <- braces (located pPatField `sepBy` comma)
  pure (PRec con fields)

pPatField :: Parser PatField
pPatField = do
  name <- located varid
  _ <- operator "="
  p <- located pPat
  pure (PatField name p)

pPatLiteral :: Parser Literal
pPatLiteral = choice
  [ LitChar <$> charLiteral
  , LitString <$> stringLiteral
  , try (LitFloat <$> floatLiteral)
  , LitInt <$> intLiteral
  ]

---------------------------------------------------------------------------
-- Names (possibly qualified)
---------------------------------------------------------------------------

-- | Qualified or unqualified variable name
pQVarName :: Parser QName
pQVarName = choice
  [ try $ do
      m <- conid
      _ <- char '.'
      v <- varid
      pure (Qual m v)
  , UnQual <$> varid
  , UnQual <$> parens varsym
  ]

-- | Qualified or unqualified constructor name
pQConName :: Parser QName
pQConName = choice
  [ try $ do
      m <- conid
      _ <- char '.'
      v <- conid
      pure (Qual m v)
  , UnQual <$> conid
  , UnQual <$> parens consym
  ]
