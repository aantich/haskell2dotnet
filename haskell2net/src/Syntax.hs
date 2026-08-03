-- | Experimental surface AST retained for the handwritten parser prototype.
--
-- It is not the production compiler IR and does not claim full Haskell 2010 or
-- GHC-extension coverage. The production frontend uses GHC types and lowers
-- into the HsNet IR defined by the architecture plan.
module Syntax where

import Data.Text (Text)
import Data.Data (Data, Typeable)
import GHC.Generics (Generic)

-- | Source position for error reporting
data SrcSpan = SrcSpan
  { spanFile   :: !FilePath
  , spanLine   :: !Int
  , spanCol    :: !Int
  , spanEndLine :: !Int
  , spanEndCol  :: !Int
  } deriving (Show, Eq, Ord, Data, Typeable, Generic)

-- | AST node annotated with source location
data Located a = L !SrcSpan a
  deriving (Show, Eq, Data, Typeable, Generic, Functor)

unLoc :: Located a -> a
unLoc (L _ a) = a

getLoc :: Located a -> SrcSpan
getLoc (L s _) = s

---------------------------------------------------------------------------
-- Names
---------------------------------------------------------------------------

-- | A simple name (unqualified)
type Name = Text

-- | A possibly-qualified name
data QName
  = Qual !Name !Name   -- ^ Module.name
  | UnQual !Name       -- ^ name
  deriving (Show, Eq, Ord, Data, Typeable, Generic)

-- | Operator (may be qualified)
data QOp
  = QVarOp !QName      -- ^ variable operator (e.g., +, `mod`)
  | QConOp !QName      -- ^ constructor operator (e.g., :, :+)
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Module
---------------------------------------------------------------------------

-- | A complete Haskell module
data Module = Module
  { modName    :: Maybe (Located QName)       -- ^ module name (Nothing for implicit Main)
  , modExports :: Maybe [Located ExportSpec]   -- ^ export list (Nothing = export all)
  , modImports :: [Located ImportDecl]         -- ^ import declarations
  , modDecls   :: [Located Decl]               -- ^ top-level declarations
  } deriving (Show, Eq, Data, Typeable, Generic)

-- | Export specification
data ExportSpec
  = EVar !QName                          -- ^ variable
  | EAbs !QName                          -- ^ T (type/class, no members)
  | EThingAll !QName                     -- ^ T(..)
  | EThingWith !QName [Name]             -- ^ T(C1, C2, ...) or Class(method1, ...)
  | EModule !Name                        -- ^ module M
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Import declaration
data ImportDecl = ImportDecl
  { impQualified :: !Bool
  , impModule    :: !QName                -- ^ module name
  , impAs        :: Maybe Name            -- ^ as alias
  , impSpecs     :: Maybe (Bool, [Located ImportSpec])
    -- ^ (True=hiding, specs). Nothing = import all
  } deriving (Show, Eq, Data, Typeable, Generic)

-- | Import specification
data ImportSpec
  = IVar !Name                           -- ^ variable
  | IAbs !Name                           -- ^ T (no members)
  | IThingAll !Name                      -- ^ T(..)
  | IThingWith !Name [Name]              -- ^ T(C1, C2)
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Declarations
---------------------------------------------------------------------------

data Decl
  -- Type synonym
  = TypeDecl (Located Name) [Located Name] (Located Type)
  -- ^ type T a b = ...

  -- Algebraic data type
  | DataDecl (Maybe Context) (Located Name) [Located Name] [ConDecl] (Maybe Deriving)
  -- ^ data [Ctx =>] T a b = C1 | C2 [deriving (...)]

  -- Newtype
  | NewtypeDecl (Maybe Context) (Located Name) [Located Name] ConDecl (Maybe Deriving)
  -- ^ newtype [Ctx =>] T a = C ...

  -- Type class
  | ClassDecl (Maybe Context) (Located Name) (Located Name) [Located Decl]
  -- ^ class [Ctx =>] C a where decls

  -- Instance
  | InstanceDecl (Maybe Context) (Located QName) (Located Type) [Located Decl]
  -- ^ instance [Ctx =>] C T where decls

  -- Default types
  | DefaultDecl [Located Type]
  -- ^ default (T1, T2, ...)

  -- Foreign import
  | ForeignImport !CallConv !Safety (Maybe Text) (Located Name) (Located Type)
  -- ^ foreign import ccall [safe|unsafe] ["entity"] name :: type

  -- Foreign export
  | ForeignExport !CallConv (Maybe Text) (Located Name) (Located Type)
  -- ^ foreign export ccall ["entity"] name :: type

  -- Fixity declaration
  | FixityDecl !Fixity !Int [Located Name]
  -- ^ infixl/infixr/infix N op1, op2, ...

  -- Type signature
  | TypeSig [Located Name] (Located QualType)
  -- ^ f, g :: [Ctx =>] Type

  -- Function binding (single equation)
  | FunBind (Located Name) [Located Pat] (Rhs) (Maybe (Located [Located Decl]))
  -- ^ f p1 p2 = rhs where decls
  -- Multiple equations for same function are separate FunBind nodes;
  -- grouping happens in a later pass.

  -- Pattern binding
  | PatBind (Located Pat) (Rhs) (Maybe (Located [Located Decl]))
  -- ^ pat = rhs where decls

  -- Operator binding (infix definition)
  | InfixBind (Located Pat) (Located Name) (Located Pat) (Rhs) (Maybe (Located [Located Decl]))
  -- ^ p1 `op` p2 = rhs where decls

  deriving (Show, Eq, Data, Typeable, Generic)

-- | Constructor declaration
data ConDecl
  = ConDecl (Located Name) [Located Type]
  -- ^ C t1 t2 ...
  | InfixConDecl (Located Type) (Located Name) (Located Type)
  -- ^ t1 `C` t2
  | RecConDecl (Located Name) [([Located Name], Located Type)]
  -- ^ C { f1, f2 :: T, f3 :: U }
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Deriving clause
type Deriving = [Located QName]

-- | Calling convention for FFI
data CallConv = CCall | StdCall | CPlusPlus | JVM | DotNet
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Safety for FFI
data Safety = SafeCall | UnsafeCall
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Fixity direction
data Fixity = InfixL | InfixR | InfixN
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Right-hand side & guards
---------------------------------------------------------------------------

-- | Right-hand side of a binding
data Rhs
  = UnguardedRhs (Located Expr)
  -- ^ = expr
  | GuardedRhss [GuardedRhs]
  -- ^ | guard = expr ...
  deriving (Show, Eq, Data, Typeable, Generic)

data GuardedRhs = GuardedRhs (Located Expr) (Located Expr)
  -- ^ | guard = body
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Types
---------------------------------------------------------------------------

-- | Qualified type (with optional context)
data QualType = QualType (Maybe Context) (Located Type)
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Class constraint context
type Context = [Located Constraint]

-- | A single class constraint: C a  or  C (a t1 t2)
data Constraint = Constraint (Located QName) [Located Type]
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Types
data Type
  = TyCon !QName                      -- ^ Named type (Int, Maybe, etc.)
  | TyVar !Name                       -- ^ Type variable (a, b, etc.)
  | TyApp (Located Type) (Located Type)  -- ^ Type application (Maybe Int)
  | TyFun (Located Type) (Located Type)  -- ^ Function type (a -> b)
  | TyTuple [Located Type]            -- ^ Tuple type (a, b, c)
  | TyList (Located Type)             -- ^ List type [a]
  | TyParen (Located Type)            -- ^ Parenthesized type
  | TyBang (Located Type)             -- ^ Strict type (!a) in data constructors
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Expressions
---------------------------------------------------------------------------

data Expr
  = Var !QName                             -- ^ variable
  | Con !QName                             -- ^ constructor
  | Lit !Literal                           -- ^ literal
  | App (Located Expr) (Located Expr)      -- ^ function application
  | InfixApp (Located Expr) (Located QOp) (Located Expr)
    -- ^ e1 op e2
  | Neg (Located Expr)                     -- ^ negation (-e)
  | Lambda [Located Pat] (Located Expr)    -- ^ \p1 p2 -> e
  | Let [Located Decl] (Located Expr)      -- ^ let decls in e
  | If (Located Expr) (Located Expr) (Located Expr)
    -- ^ if e1 then e2 else e3
  | Case (Located Expr) [Located Alt]      -- ^ case e of alts
  | Do [Located Stmt]                      -- ^ do { stmts }
  | Tuple [Located Expr]                   -- ^ (e1, e2, ...)
  | List [Located Expr]                    -- ^ [e1, e2, ...]
  | ArithSeq (Located Expr) (Maybe (Located Expr)) (Maybe (Located Expr))
    -- ^ [e1..], [e1,e2..], [e1..e3], [e1,e2..e3]
  | ListComp (Located Expr) [Located Qual]
    -- ^ [e | quals]
  | Section SectionSide (Located QOp) (Located Expr)
    -- ^ left section (e op) or right section (op e)
  | RecCon !QName [Located FieldBind]      -- ^ C { f1 = e1, f2 = e2 }
  | RecUpdate (Located Expr) [Located FieldBind]
    -- ^ e { f1 = e1 }
  | ExpTypeSig (Located Expr) (Located QualType)
    -- ^ e :: [Ctx =>] T
  | Paren (Located Expr)                   -- ^ (e)
  deriving (Show, Eq, Data, Typeable, Generic)

data SectionSide = SectL | SectR
  deriving (Show, Eq, Data, Typeable, Generic)

-- | Field binding in record construction/update
data FieldBind = FieldBind (Located Name) (Located Expr)
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Case alternatives
---------------------------------------------------------------------------

data Alt = Alt (Located Pat) (AltRhs) (Maybe (Located [Located Decl]))
  -- ^ pat -> expr [where decls]   or   pat | guards -> expr [where decls]
  deriving (Show, Eq, Data, Typeable, Generic)

data AltRhs
  = UnguardedAlt (Located Expr)
  | GuardedAlts [GuardedAlt]
  deriving (Show, Eq, Data, Typeable, Generic)

data GuardedAlt = GuardedAlt (Located Expr) (Located Expr)
  -- ^ | guard -> body
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Do-notation statements
---------------------------------------------------------------------------

data Stmt
  = Generator (Located Pat) (Located Expr)   -- ^ pat <- expr
  | Qualifier (Located Expr)                  -- ^ expr (bare expression)
  | LetStmt [Located Decl]                    -- ^ let decls (no 'in')
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- List comprehension qualifiers
---------------------------------------------------------------------------

data Qual
  = QualGenerator (Located Pat) (Located Expr)  -- ^ pat <- expr
  | QualGuard (Located Expr)                     -- ^ boolean guard
  | QualLet [Located Decl]                       -- ^ let decls
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Patterns
---------------------------------------------------------------------------

data Pat
  = PVar !Name                                -- ^ variable
  | PLit !Literal                             -- ^ literal
  | PNeg !Literal                             -- ^ negated literal (-1, -3.14)
  | PCon !QName [Located Pat]                 -- ^ constructor application C p1 p2
  | PInfix (Located Pat) !QName (Located Pat) -- ^ p1 `C` p2  or  p1 : p2
  | PTuple [Located Pat]                      -- ^ (p1, p2, ...)
  | PList [Located Pat]                       -- ^ [p1, p2, ...]
  | PRec !QName [Located PatField]            -- ^ C { f1 = p1, f2 = p2 }
  | PAs !Name (Located Pat)                   -- ^ x@p
  | PWild                                     -- ^ _
  | PIrrefutable (Located Pat)                -- ^ ~p
  | PParen (Located Pat)                      -- ^ (p)
  deriving (Show, Eq, Data, Typeable, Generic)

data PatField = PatField (Located Name) (Located Pat)
  deriving (Show, Eq, Data, Typeable, Generic)

---------------------------------------------------------------------------
-- Literals
---------------------------------------------------------------------------

data Literal
  = LitInt !Integer                -- ^ integer literal
  | LitFloat !Rational             -- ^ floating-point literal
  | LitChar !Char                  -- ^ character literal
  | LitString !Text                -- ^ string literal
  deriving (Show, Eq, Data, Typeable, Generic)
