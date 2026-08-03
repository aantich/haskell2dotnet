{-# LANGUAGE ScopedTypeVariables, StandaloneDeriving, RecordWildCards, DataKinds #-}

{-
This has a Compiler State Monad and converts STG program to intermediary IRObj/IRExpr types.
Actual code gen happens elsewhere (CSharpGen for C#, ILGen for IL, JSGen for JS).
-}

module Compiler (
    -- Types
    CompilerState(..), SM, IdName, Args, IRObj(..), IRExpr(..), IRProgram, BareIRProgram, TextProgram,
    -- GHC helpers
    showGhc, showVarType, var2IdName,
    -- State monad operations
    initialCompilerState, checkTopLevel, pushFreeVars, popFreeVars, readFreeVars,
    freshFreeVarsName, getFreeVarsName, resetFreeVarsName, withFreeVars,
    incTab, decTab, tab, stab,
    -- STG to IR conversion
    stgToIR, stgBindingToIR, stgExpr2IRExpr, stgProgram2IRProgram,
    simplifyStgToBare, convertStgBinding, extractStringLits,
    -- Synthetic IR generation
    generateClassSelectors, generateConWrappers,
    -- IR helpers
    isACase, isALet, isACaseOrLet,
    -- Name utilities
    stripModulePrefix, stripGhcSuffix,
    -- Dead code elimination
    eliminateDeadCode
) where

import GHC

import GHC.Driver.Session
import GHC.Utils.Outputable
import GHC.Driver.Ppr (showPprUnsafe)
import GHC.Driver.Env
import GHC.CoreToStg.Prep
import GHC.CoreToStg
import GHC.Stg.Pipeline
import GHC.Types.Literal

import GHC.Core
import GHC.Stg.Syntax
import GHC.Types.Var
import GHC.Types.Id.Info

import GHC.Core.DataCon
import GHC.Core.TyCon (TyCon, tyConClass_maybe, isClassTyCon, tyConDataCons)
import GHC.Core.Class (classAllSelIds, classSCSelIds)

import GHC.Builtin.PrimOps
import GHC.Types.ForeignCall

import GHC.Types.Var.Set (dVarSetElems)

import GHC.Types.Name (nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (occNameString)

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Control.Monad.State

-- FIRST, SOME GHC HELPERS
showGhc :: (Outputable a) => a -> String
showGhc = showPprUnsafe

showVarType :: Var -> String
showVarType v = showGhc $ varType v

-- NOW OUR COMPILER MONAD
data CompilerState = CompilerState {
    stringAlign :: Int,
    isTopLevel :: Bool,
    -- when we are creating FUN / THUNKs with free vars, need this to convert names to field numbers in the C# class
    currentFreeVars :: Args,
    -- counter for generating unique __freeVars variable names
    freeVarsCounter :: Int,
    -- the current freeVars variable name (for nested scoping)
    currentFreeVarsName :: String
}

-- state monad for code generation
-- most code gen actions happen in Expr -> SM String actions
type SM = State CompilerState

initialCompilerState = CompilerState {
    stringAlign = 0,
    isTopLevel = True,
    currentFreeVars = [],
    freeVarsCounter = 0,
    currentFreeVarsName = "__freeVars"
}

checkTopLevel :: SM Bool
checkTopLevel = get >>= \s -> pure $ (stringAlign s) == 0

pushFreeVars :: Args -> SM ()
pushFreeVars fv = modify (\s -> s {currentFreeVars = fv})

popFreeVars :: SM ()
popFreeVars = modify (\s -> s {currentFreeVars = []})

readFreeVars :: SM Args
readFreeVars = get >>= pure . currentFreeVars

-- Get a fresh unique name for __freeVars (to avoid duplicate var declarations in same scope)
freshFreeVarsName :: SM String
freshFreeVarsName = do
    s <- get
    let n = freeVarsCounter s
    let name = "__fv" ++ show n
    put s { freeVarsCounter = n + 1, currentFreeVarsName = name }
    return name

-- Get the current freeVars variable name
getFreeVarsName :: SM String
getFreeVarsName = get >>= pure . currentFreeVarsName

-- Reset freeVars name to default (for top-level)
resetFreeVarsName :: SM ()
resetFreeVarsName = modify (\s -> s { currentFreeVarsName = "__freeVars" })

-- | Bracket pattern: set free vars name and push free vars for scope,
-- execute action, then restore previous state
withFreeVars :: String -> Args -> SM a -> SM a
withFreeVars fvName fv action = do
    savedFvName <- getFreeVarsName
    modify (\s -> s { currentFreeVarsName = fvName })
    pushFreeVars fv
    result <- action
    popFreeVars
    modify (\s -> s { currentFreeVarsName = savedFvName })
    return result

incTab :: SM ()
incTab = modify (\s -> s { stringAlign = (stringAlign s) + 4 } )

decTab :: SM ()
decTab = modify (\s -> s { stringAlign = (stringAlign s) - 4 } )

tab :: SM String
tab = do
    st <- get
    return (replicate (stringAlign st) ' ')

-- helper method that returns a string aligned by current alignment
stab :: String -> SM String
stab s = do
    st <- get
    let t = replicate (stringAlign st) ' '
    return (t ++ s)

------------------------------------------------------------------------------------------------
-- Now for the interesting part, conversion from STG into internal codegen rep
------------------------------------------------------------------------------------------------
-- Filtering out some bindings / rhs we don't want:
-- GHC internal bindings for type representations and module info.
-- We keep typeclass-related bindings ($f = instance dicts, $c = class methods,
-- $d = dict args, $w = workers, $s = specializations) as these are needed
-- for typeclass support.
isInternalBinding :: CgStgTopBinding -> Bool
isInternalBinding (StgTopLifted (StgNonRec bndr _)) = isInternalName (showGhc bndr)
isInternalBinding (StgTopLifted (StgRec ((bndr,_):_))) = isInternalName (showGhc bndr)
isInternalBinding _ = False

-- Filter only GHC type-representation plumbing, not typeclass dictionaries
isInternalName :: String -> Bool
isInternalName ('$':'t':'r':_) = True   -- $trModule, $trXxx — type representation
-- $tc* type constructor reps are now kept — they are referenced by Typeable instances
isInternalName ('$':'k':'r':_) = True   -- $krep — kind representations
isInternalName _ = False
-- top level constructor applications to type/kind metadata
isHelperConApp :: CgStgTopBinding -> Bool
isHelperConApp (StgTopLifted (StgNonRec bndr _)) = elem (showVarType bndr) helperCons
    where helperCons = ["KindRep", "TrName", "TyCon", "Module", "[KindRep]"]
isHelperConApp _ = False
-- all filters combined
allStgTopBindingFilters b = isInternalBinding b || isHelperConApp b

-- We are stripping going down the GenStgTopBinding --> GenStgBinding hierarchy,
-- then killing the difference between REC and NONREC (may need it in the future, but not now???)
-- and simply representing the program as the list of bindings from Var to GenStgRhs
type BareIRProgram = [(Var, CgStgRhs)]
-- function that does this simplification, then we can simply call stgProcessGenericBinding to create the program
simplifyStgToBare :: [CgStgTopBinding] -> BareIRProgram
simplifyStgToBare [] = []
simplifyStgToBare (x:xs) = if (allStgTopBindingFilters x)
        then simplifyStgToBare xs else (convertTopBinding x) ++ (simplifyStgToBare xs)

convertTopBinding :: CgStgTopBinding -> BareIRProgram
convertTopBinding (StgTopLifted x) = convertStgBinding x
convertTopBinding (StgTopStringLit _ _) = [] -- handled separately in simplifyStgToBare

-- need this separately as this is used in let expressions!
convertStgBinding :: CgStgBinding -> BareIRProgram
convertStgBinding (StgNonRec bndr rhs) = [(bndr, rhs)]
convertStgBinding (StgRec ls) = ls

-- we want to store all op applications together,
-- thus adding some tags to process StgOpApp below
type IdName = String
type Args = [Var]

-- | Convert a Var to its IdName. For top-level (External) names, include
-- the module name to avoid collisions when multiple modules export the
-- same function name (e.g., Avalonia.Controls.Button.create vs Window.create).
-- For local/internal names (lambda binders, case binders), use showGhc as before.
var2IdName :: Var -> IdName
var2IdName v = case nameModule_maybe (varName v) of
    Just mod -> showGhc mod ++ "." ++ occNameString (nameOccName (varName v))
    Nothing  -> showGhc v

-- Types for handling code generation later on
-- Heap objects, loosely following standard STG operational semantics
-- 'name' is always the variable to which we are binding the expression
data IRObj =
    -- function object
      FUN   { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr}
    -- updatable thunk
    | THUNK { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr}
    -- thunk that only gets called once and can be garbage collected afterwards
    | ONCE  { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr}
     -- constructor application, always saturated
    | CON   { name :: IdName, conName :: String, conTag :: Int, conArgs :: [StgArg]}
    -- top-level string literal binding
    | STRINGLIT { name :: IdName, strBytes :: ByteString }
    -- class method/superclass selector — extracts field from dictionary CON
    | SELECTOR { name :: IdName, fieldIndex :: Int }
    -- constructor wrapper — applies data constructor with given tag and arity
    | CONWRAPPER { name :: IdName, conTag :: Int, conArity :: Int }

-- following BareIRProgram
type IRProgram = [IRObj]

-- converting closures to heap object representation while stripping unneeded info
-- In GHC 9.6: StgRhsClosure ext ccs updateFlag binders body
-- For CodeGen pass, ext :: DIdSet (free vars)
stgBindingToIR :: (Var, CgStgRhs) -> IRObj
-- this is probably a function
stgBindingToIR (v, (StgRhsClosure fvSet ccs ReEntrant args expr)) =
    FUN   (var2IdName v) (dVarSetElems fvSet) args (stgExpr2IRExpr expr)
stgBindingToIR (v, (StgRhsClosure fvSet ccs SingleEntry args expr)) =
    ONCE  (var2IdName v) (dVarSetElems fvSet) args (stgExpr2IRExpr expr)
stgBindingToIR (v, (StgRhsClosure fvSet ccs _flag args expr)) =
    THUNK (var2IdName v) (dVarSetElems fvSet) args (stgExpr2IRExpr expr)
stgBindingToIR (v, (StgRhsCon ccs dcon _cn _ticks args)) = CON (var2IdName v) (showGhc dcon) (dataConTag dcon) args

stgProgram2IRProgram :: BareIRProgram -> IRProgram
stgProgram2IRProgram p = map stgBindingToIR p

-- Expression representation
data IRExpr = RAWSTG CgStgExpr -- non implemented conversion yet
    | UNBOXED_TUPLE [StgArg] -- unboxed tuple (# a, b, ... #)
    | VAR IdName -- lone Var not being applied to anything, corresponds to App Var [] in Stg
    | LITERAL Literal
    -- various calls
    | FUNCALL IdName [StgArg]
    | PAPCALL IdName [StgArg] -- partial function application (if we know it at compile time)
    | CONCALL IdName Int [StgArg] -- constructor application with tag
    | PRIMOP  IdName [StgArg]
    | PRIMCALL IdName [StgArg]
    | FOREIGNCALL IdName [StgArg]
    -- let bindings as in effect they create a separate isolated piece of code
    | LET IRObj IRExpr -- let (binding) in (expr)
    | LETREC IRProgram IRExpr -- same but letrec
    -- Case: only 1 default option, so simple evaluation and return
    -- varName - variable to bind expr to and evaluate (CASE drives evaluation!)
    -- retExpr - expression to return
    | CASEDEFAULT { bndrName :: String, expr :: IRExpr, retExpr :: IRExpr, altType :: AltType }
    -- casesimple - only 1 case, this means it is used only for pattern matching but there's
    -- in fact no branching needed in the code, so also - evaluation, pattern match, return
    | CASESIMPLE { bndrName :: String, expr :: IRExpr, singleCase :: (AltCon, [String], IRExpr), altType :: AltType }
    | CASE {bndrName :: String, expr :: IRExpr,
            defaultCase :: Maybe IRExpr,
            cases :: [(AltCon, [String], IRExpr)], altType :: AltType }

-- helper cons checks we need to drive code generation
isACase CASESIMPLE {..} = True
isACase CASEDEFAULT {..} = True
isACase CASE {..} = True
isACase _ = False

isALet (LET _ _) = True
isALet (LETREC _ _) = True
isALet _ = False

isACaseOrLet e = (isACase e) || (isALet e)

stgExpr2IRExpr :: CgStgExpr -> IRExpr
stgExpr2IRExpr (StgLit lit) = LITERAL lit
stgExpr2IRExpr (StgApp occ []) = VAR (var2IdName occ)
stgExpr2IRExpr (StgApp occ args) = FUNCALL (var2IdName occ) args
-- unboxed tuple constructor application
stgExpr2IRExpr (StgConApp dcon _cn args _tps)
    | isUnboxedTupleDataCon dcon = UNBOXED_TUPLE args
-- constructor application (gained ConstructorNumber in 9.6)
stgExpr2IRExpr (StgConApp dcon _cn args _tps) = CONCALL (showGhc dcon) (dataConTag dcon) args
-- primops and foreign calls
stgExpr2IRExpr (StgOpApp (StgPrimOp pop) args _tp) = PRIMOP (showGhc pop) args
stgExpr2IRExpr (StgOpApp (StgPrimCallOp pop) args _tp) = PRIMCALL (showGhc pop) args
stgExpr2IRExpr (StgOpApp (StgFCallOp pop _) args _tp) = FOREIGNCALL (showGhc pop) args
-- let bindings (gained extension field in 9.6)
stgExpr2IRExpr (StgLet _ext (StgNonRec bndr rhs) expr) = LET (stgBindingToIR (bndr,rhs)) (stgExpr2IRExpr expr)
stgExpr2IRExpr (StgLet _ext (StgRec ls) expr) = LETREC (stgProgram2IRProgram ls) (stgExpr2IRExpr expr)
stgExpr2IRExpr (StgLetNoEscape _ext (StgNonRec bndr rhs) expr) = LET (stgBindingToIR (bndr,rhs)) (stgExpr2IRExpr expr)
stgExpr2IRExpr (StgLetNoEscape _ext (StgRec ls) expr) = LETREC (stgProgram2IRProgram ls) (stgExpr2IRExpr expr)
-- case - 1 default option (alts are now records in 9.6)
stgExpr2IRExpr (StgCase ex bndr altType (GenStgAlt{alt_con=DEFAULT, alt_bndrs=bndrs, alt_rhs=ex1}:[])) =
    CASEDEFAULT (showGhc bndr) (stgExpr2IRExpr ex) (stgExpr2IRExpr ex1) altType
-- case - 1 option, so driving eval and pattern match but no branching
stgExpr2IRExpr (StgCase ex bndr altType (GenStgAlt{alt_con=con, alt_bndrs=bndrs, alt_rhs=expr}:[])) =
    CASESIMPLE (showGhc bndr) (stgExpr2IRExpr ex) (con, map showGhc bndrs, stgExpr2IRExpr expr) altType
-- general case
stgExpr2IRExpr (StgCase ex bndr altType alts) =
    CASE (showGhc bndr) (stgExpr2IRExpr ex) (maybeDefault alts) (convertAlts alts) altType
    where maybeDefault (GenStgAlt{alt_con=DEFAULT, alt_rhs=ex}:_) = Just (stgExpr2IRExpr ex)
          maybeDefault _ = Nothing
          convertAlts (GenStgAlt{alt_con=DEFAULT}:xs) = convertAlts xs
          convertAlts [] = []
          convertAlts (GenStgAlt{alt_con=con, alt_bndrs=bndrs, alt_rhs=ex}:xs) =
              (con, map showGhc bndrs, stgExpr2IRExpr ex):(convertAlts xs)
-- Strip profiling/source location ticks — just recurse into the inner expression
stgExpr2IRExpr (StgTick _ expr) = stgExpr2IRExpr expr
stgExpr2IRExpr e = RAWSTG e



-- | Extract top-level string literals as STRINGLIT objects (skip internal GHC plumbing ones)
extractStringLits :: [CgStgTopBinding] -> [IRObj]
extractStringLits [] = []
extractStringLits (StgTopStringLit v bs : xs)
    | isInternalName (showGhc v) = extractStringLits xs
    | otherwise = STRINGLIT (var2IdName v) bs : extractStringLits xs
extractStringLits (_ : xs) = extractStringLits xs

stgToIR :: [CgStgTopBinding] -> IRProgram
stgToIR stg = extractStringLits stg ++ (stgProgram2IRProgram . simplifyStgToBare) stg

-- | Generate class method/superclass selector IRObjs from a list of TyCons.
-- Class selectors are implicit Ids in GHC — they're not in mg_binds.
-- We generate them here as SELECTOR nodes: FUN([], [dict], dict.Vals[i]).
generateClassSelectors :: [TyCon] -> [IRObj]
generateClassSelectors tcs = concatMap gen classTyCons
  where
    classTyCons = [(tc, cls) | tc <- tcs, Just cls <- [tyConClass_maybe tc]]
    gen (_tc, cls) =
        let selIds = classAllSelIds cls
        in zipWith (\idx sel -> SELECTOR (var2IdName sel) idx) [0..] selIds

-- | Generate constructor wrapper IRObjs from a list of TyCons.
-- Constructor wrappers ($W*) are implicit in GHC for GADTs, strict fields, etc.
-- We generate CONWRAPPER nodes: FUN([], [args...], new CON(tag, [args...])).
generateConWrappers :: [TyCon] -> [IRObj]
generateConWrappers tcs = concatMap genTC tcs
  where
    genTC tc = concatMap genDC (tyConDataCons tc)
    genDC dc =
        let wrapperName = "$W" ++ showGhc dc
            tag = dataConTag dc
            arity = dataConRepArity dc
            fullName = case nameModule_maybe (varName (dataConWorkId dc)) of
                Just m  -> showGhc m ++ "." ++ wrapperName
                Nothing -> wrapperName
        in [CONWRAPPER fullName tag arity]


--------------------------------------------------------
-- simple show instances converting to text - LEGACY
--------------------------------------------------------
instance Show IRObj where
    show (STRINGLIT v bs) = v ++ " = \"" ++ BS.unpack bs ++ "\"\n"
    show (CON v n tag ar) = v ++ " = new CON(" ++ show tag ++ ", " ++ showGhc ar ++ ")\n"
    show e@(FUN _ _ _ _) = _s e "FUN"
    show e@(ONCE _ _ _ _) = _s e "THUNK_ONCE"
    show e@(THUNK _ _ _ _) = _s e "THUNK"
    show (SELECTOR v idx) = v ++ " = SELECTOR[" ++ show idx ++ "]\n"
    show (CONWRAPPER v tag ar) = v ++ " = CONWRAPPER(tag=" ++ show tag ++ ", arity=" ++ show ar ++ ")\n"
-- helper function
_s o con = name o ++ " = new "
            ++ con ++ "("
            ++ showGhc (freeVars o) ++ ", "
            ++ "(" ++ showGhc (args o) ++ ")=> {\n"
            ++ show (code o) ++ "})\n"

instance Show IRExpr where
    show (RAWSTG e) = "[NOT IMPLEMENTED] " ++ "(" ++ showGhc e ++ ")\n"
    show (VAR v) = v
    show (LITERAL l) = showGhc l
    show (FUNCALL n args) = n ++ ".CALL" ++ showGhc args ++ "\n"
    show (PAPCALL n args) = "[PAP]" ++ n ++ ".CALL" ++ showGhc args ++ "\n"
    show (CONCALL n tag args) = "new CON(" ++ show tag ++ ", " ++ showGhc args ++ ")\n"
    show (PRIMOP n args) = "[PRIMOP]" ++ n ++ ".CALL" ++ showGhc args ++ "\n"
    show (PRIMCALL n args) = "[PRIMCALL]" ++ n ++ ".CALL" ++ showGhc args ++ "\n"
    show (FOREIGNCALL n args) = "[FOREIGN]" ++ n ++ ".CALL" ++ showGhc args ++ "\n"
    show (UNBOXED_TUPLE args) = "(# " ++ showGhc args ++ " #)"
    show (LET o e@(LET _ _)) = show o ++ show e
    show (LET o e) = show o ++ "return " ++ show e ++ "\n"
    show (LETREC p e) = "[REC]" ++ show p ++ "return " ++ show e ++ "\n"
    show (CASEDEFAULT n e re _) = "[CASEDEFAULT] " ++ n ++ " = " ++ show e ++ " in " ++ show re
    show (CASESIMPLE n e _ _) = "[CASESIMPLE] " ++ n ++ " = " ++ show e
    show (CASE n e _ cs _) = "[CASE] " ++ n ++ " = " ++ show e ++ " {" ++ show (length cs) ++ " alts}"

type TextProgram = [String]

-- | Strip module prefix from a qualified name (e.g., "DotNet.putStrLn" → "putStrLn").
-- Multi-module compilation produces module-qualified names for top-level bindings.
stripModulePrefix :: String -> String
stripModulePrefix s = case break (== '.') (reverse s) of
    (rname, _:_) | not (null rname) -> reverse rname
    _                               -> s
    where break _ [] = ([], [])
          break p (x:xs) | p x       = ([], x:xs)
                         | otherwise = let (a, b) = break p xs in (x:a, b)

-- | Strip GHC-generated suffixes from a name.
-- GHC appends suffixes like _sXXX, _rXXX to disambiguate identifiers.
-- We strip everything from the last underscore-followed-by-letter-then-digits.
stripGhcSuffix :: String -> String
stripGhcSuffix s = go s ""
    where
        go [] acc = acc
        go ('_':c:rest) acc
            | c `elem` "srcdwt" && all (`elem` "0123456789") rest = acc
            | c `elem` "srcdwt" && all (`elem` "0123456789") (takeWhile (/= '_') rest) =
                go rest (acc ++ ['_', c])
            | otherwise = go rest (acc ++ ['_', c])
        go (c:rest) acc = go rest (acc ++ [c])

------------------------------------------------------------------------
-- Dead Code Elimination via Reachability Analysis
------------------------------------------------------------------------

-- | Extract referenced names from a StgArg
stgArgRef :: StgArg -> [IdName]
stgArgRef (StgVarArg v) = [var2IdName v]
stgArgRef _             = []

-- | Extract all referenced names from an IRExpr (recursive)
irExprRefs :: IRExpr -> [IdName]
irExprRefs (FUNCALL n args)    = n : concatMap stgArgRef args
irExprRefs (PAPCALL n args)    = n : concatMap stgArgRef args
irExprRefs (CONCALL n _ args)  = n : concatMap stgArgRef args
irExprRefs (PRIMOP _ args)     = concatMap stgArgRef args
irExprRefs (PRIMCALL _ args)   = concatMap stgArgRef args
irExprRefs (FOREIGNCALL _ args) = concatMap stgArgRef args
irExprRefs (VAR v)             = [v]
irExprRefs (LITERAL _)         = []
irExprRefs (RAWSTG _)          = []
irExprRefs (UNBOXED_TUPLE args) = concatMap stgArgRef args
irExprRefs (LET obj body)      = irObjRefs obj ++ irExprRefs body
irExprRefs (LETREC objs body)  = concatMap irObjRefs objs ++ irExprRefs body
irExprRefs (CASEDEFAULT _ e re _) = irExprRefs e ++ irExprRefs re
irExprRefs (CASESIMPLE _ e (_, _, re) _) = irExprRefs e ++ irExprRefs re
irExprRefs (CASE _ e def cases _) =
    irExprRefs e
    ++ maybe [] irExprRefs def
    ++ concatMap (\(_, _, ce) -> irExprRefs ce) cases

-- | Extract all referenced names from an IRObj
-- Note: args are lambda-bound parameters, NOT references to other bindings
irObjRefs :: IRObj -> [IdName]
irObjRefs (FUN _ fv _args c)   = map var2IdName fv ++ irExprRefs c
irObjRefs (THUNK _ fv _args c) = map var2IdName fv ++ irExprRefs c
irObjRefs (ONCE _ fv _args c)  = map var2IdName fv ++ irExprRefs c
irObjRefs (CON _ _ _ conAs)   = concatMap stgArgRef conAs
irObjRefs (STRINGLIT _ _)     = []
irObjRefs (SELECTOR _ _)      = []
irObjRefs (CONWRAPPER _ _ _)  = []

type BindingIndex = Map.Map IdName IRObj

-- | Reverse-lookup indexes for fast name resolution
data NameIndex = NameIndex
    { niExact    :: Map.Map IdName IdName           -- exact name → canonical name
    , niStripped :: Map.Map IdName IdName           -- stripGhcSuffix name → canonical name
    , niBare     :: Map.Map IdName IdName           -- stripGhcSuffix(stripModulePrefix name) → canonical name
    }

-- | Build all indexes at once
buildNameIndex :: BindingIndex -> NameIndex
buildNameIndex idx = NameIndex
    { niExact    = Map.mapWithKey (\k _ -> k) idx
    , niStripped = Map.fromList [(stripGhcSuffix k, k) | k <- Map.keys idx]
    , niBare     = Map.fromList [(stripGhcSuffix (stripModulePrefix k), k) | k <- Map.keys idx]
    }

-- | Build index: exact name → binding
buildBindingIndex :: IRProgram -> BindingIndex
buildBindingIndex = Map.fromList . map (\obj -> (name obj, obj))

-- | Resolve a reference against the index with fallback strategies (O(log n) each)
resolveRef :: BindingIndex -> NameIndex -> IdName -> Maybe IdName
resolveRef idx ni n
    -- 1. Exact match
    | Map.member n idx = Just n
    -- 2. Strip GHC suffix
    | Just canonical <- Map.lookup (stripGhcSuffix n) (niStripped ni) = Just canonical
    -- 3. Strip module prefix + GHC suffix
    | Just canonical <- Map.lookup (stripGhcSuffix (stripModulePrefix n)) (niBare ni) = Just canonical
    | otherwise = Nothing

-- | BFS reachability from root set
computeReachable :: BindingIndex -> NameIndex -> Set.Set IdName -> Set.Set IdName
computeReachable idx ni roots = go (Set.toList roots) Set.empty
  where
    go [] processed = processed
    go (n:queue) processed =
        case resolveRef idx ni n of
            Nothing -> go queue processed
            Just resolved
                | Set.member resolved processed ->
                    go queue processed
                | otherwise ->
                    let obj = idx Map.! resolved
                        refs = irObjRefs obj
                        processed' = Set.insert resolved processed
                        newNames = [ rr | r <- refs
                                        , Just rr <- [resolveRef idx ni r]
                                        , not (Set.member rr processed') ]
                        queue' = queue ++ newNames
                    in go queue' processed'

-- | Find root bindings (main entry points)
findRoots :: IRProgram -> [IdName]
findRoots program =
    [ name obj | obj <- program
    , let n = name obj
    , ":Main.main" `isSuffixOf'` n || "Main.main" `isSuffixOf'` n
      || stripModulePrefix n == "main"
    ]
  where
    isSuffixOf' suffix s = drop (length s - length suffix) s == suffix

-- | Top-level API: eliminate dead code from an IR program
eliminateDeadCode :: IRProgram -> IRProgram
eliminateDeadCode program =
    let idx = buildBindingIndex program
        ni  = buildNameIndex idx
        roots = Set.fromList (findRoots program)
        reachable = computeReachable idx ni roots
    in filter (\obj -> Set.member (name obj) reachable) program
