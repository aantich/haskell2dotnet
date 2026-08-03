{-# LANGUAGE ScopedTypeVariables, StandaloneDeriving, RecordWildCards, DataKinds #-}
module CSharpGen where

import Compiler
import LiteralEscapes (csharpCharLiteral, escapeCSharpString)
import GHC.Stg.Syntax
import GHC.Core
import GHC.Types.Var
import GHC.Core.DataCon
import GHC.Types.Literal

import GHC.Types.RepType (PrimRep(..))
import qualified Data.ByteString.Char8 as BS

import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.List.Index (imapM, ifind)
import Data.Foldable (foldlM)
import Data.Char (ord)
import Control.Monad (liftM2, foldM)
import Control.Monad.State
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- to C#
class CSharpable a where
    toCSharp :: a -> SM String

instance CSharpable a => CSharpable (Maybe a) where
    toCSharp Nothing = return ""
    toCSharp (Just x) = toCSharp x


instance CSharpable IRObj where
    toCSharp (STRINGLIT v bs) = do
        ins <- checkTopLevel >>= pure . not
        let prefix = if ins then "var " else ""
        stab (prefix ++ funString2String v ++ " = PRIMOPS.unpackCStringHash(\"" ++ escapeCSharpString (BS.unpack bs) ++ "\");\n")
    toCSharp (CON v n1 tag ar) = do
        ins <- checkTopLevel >>= pure . not
        let prefix = if ins then "var " else ""
        let vn = funString2String v
        case primBoxType n1 of
            Just csType -> do
                s1 <- primBoxArg csType ar
                stab (prefix ++ vn ++ " = " ++ s1 ++ "; /* " ++ funString2String n1 ++ " */\n")
            Nothing -> do
                s1 <- conArgs2CSharpLookup ar
                stab (prefix ++ vn ++ " = new CON(" ++ show tag ++ ", " ++ s1 ++ "); /* " ++ funString2String n1 ++ " */\n")
    toCSharp e@(FUN n fv ar c) = genClosure n fv ar c "FUN"
    toCSharp e@(ONCE n fv ar c) = genClosure n fv ar c "THUNK"  -- ONCE is just THUNK for now
    toCSharp e@(THUNK n fv ar c) = genClosure n fv ar c "THUNK"
    toCSharp (SELECTOR n idx) = do
        let n' = funString2String n
        stab (n' ++ " = new FUN(CLOSURE.EMPTY, 1, (__freeVars, __args)=> {\n"
            ++ "    return ((CON)__args[0].ENTER).Vals[" ++ show idx ++ "];\n"
            ++ "});\n")
    toCSharp (CONWRAPPER n tag arity) = do
        let n' = funString2String n
        if arity == 0
            then stab (n' ++ " = new CON(" ++ show tag ++ ", CLOSURE.EMPTY);\n")
            else stab (n' ++ " = new FUN(CLOSURE.EMPTY, " ++ show arity ++ ", (__freeVars, __args)=> {\n"
                ++ "    return new CON(" ++ show tag ++ ", __args);\n"
                ++ "});\n")
-- Code generation for closures (FUN/THUNK).
-- Free vars are passed explicitly to the delegate (no C# closure capture):
--   var __fv0 = new CLOSURE[] { ... };
--   name = new FUN(__fv0, arity, (__freeVars, __args)=> { body using __freeVars[i] })
--   name = new THUNK(__fv0, (__freeVars)=> { body using __freeVars[i] })

-- | Generate a closure (FUN or THUNK), auto-detecting whether return is needed
genClosure :: IdName -> Args -> Args -> IRExpr -> String -> SM String
genClosure n fv ar c con = genClosureWithReturn n fv ar c con (not $ isACaseOrLet c)

-- | Generate a closure with explicit return control
genClosureWithReturn :: IdName -> Args -> Args -> IRExpr -> String -> Bool -> SM String
genClosureWithReturn n fv ar c con addRet = genClosureFull True n fv ar c con addRet

-- | Full closure generation with all options (addVar controls 'var' prefix)
genClosureFull :: Bool -> IdName -> Args -> Args -> IRExpr -> String -> Bool -> SM String
genClosureFull addVar n fv ar c con addRet = do
    ins <- checkTopLevel >>= pure . not
    s0 <- varargs2CSharpLookup fv
    let prefix = if addVar && ins then "var " else ""
    let n' = funString2String n
    let isFun = con == "FUN"
    let arityStr = show (length ar)
    -- Get a unique freeVars variable name for the outer CLOSURE[] allocation
    fvName <- if null fv then return "__freeVars" else freshFreeVarsName
    fvDecl <- if null fv then return ""
              else stab ("var " ++ fvName ++ " = " ++ s0 ++ ";\n")
    let fvRef = if null fv then "CLOSURE.EMPTY" else fvName
    -- FUN: new FUN(fvRef, arity, (__freeVars, __args)=> { body using __freeVars[i] })
    -- THUNK: new THUNK(fvRef, (__freeVars)=> { body using __freeVars[i] })
    let ctorOpen = if isFun
            then prefix ++ n' ++ " = new FUN(" ++ fvRef ++ ", " ++ arityStr ++ ", (__freeVars, __args)"
            else prefix ++ n' ++ " = new THUNK(" ++ fvRef ++ ", (__freeVars)"
    s1 <- stab (ctorOpen ++ "=> {\n")
    incTab
    -- For FUN: unpack __args into named local variables
    argUnpack <- if isFun
        then fmap concat $ mapM (\(i, argName) -> stab ("var " ++ argName ++ " = __args[" ++ show i ++ "];\n")) (uniqueArgBindings ar)
        else return ""
    -- Inside the lambda, freeVars are always accessed via __freeVars[i]
    s2 <- withFreeVars "__freeVars" fv (toCSharp c)
    if addRet then do
        r1 <- stab "return "
        decTab
        s3 <- stab "});\n"
        return (fvDecl ++ s1 ++ argUnpack ++ r1 ++ s2 ++ ";\n" ++ s3)
    else do
        decTab
        s3 <- stab "});\n"
        return (fvDecl ++ s1 ++ argUnpack ++ s2 ++ "\n" ++ s3)

uniqueArgBindings :: Args -> [(Int, String)]
uniqueArgBindings args = go Set.empty (zip [0 :: Int ..] (map (funString2String . var2IdName) args))
    where
        go _ [] = []
        go seen ((idx, argName):rest)
            | argName `Set.member` seen = go seen rest
            | otherwise = (idx, argName) : go (Set.insert argName seen) rest

-- converting free vars to arguments in a new closure object call
freeVars2CSharp [] = "CLOSURE.EMPTY"
freeVars2CSharp (x:xs) =  (foldl fn ("new CLOSURE[] {" ++ var2IdName x) xs) ++ "}"
    where fn acc v = acc ++ ", " ++ var2IdName v

-- converting function arguments to proper function call syntax in c#
args2CSharp [] = "()"
args2CSharp (x:xs) =  (foldl fn ("(" ++ var2IdName x) xs) ++ ")"
    where fn acc v = acc ++ ", " ++ var2IdName v

-- Generic arg lookup: converts a list of items using a converter function,
-- wrapping in the given delimiters (or returning emptyCase for empty list)
lookupArgs :: String -> String -> String -> (a -> SM String) -> [a] -> SM String
lookupArgs emptyCase _open _close _convert [] = pure emptyCase
lookupArgs _emptyCase open close convert (x:xs) = do
    s1 <- convert x
    s2 <- foldlM fn (open ++ s1) xs
    return (s2 ++ close)
    where fn acc v = do
            s1 <- convert v
            return (acc ++ ", " ++ s1)

-- Convert a StgArg (literal or variable) with free var lookup
convertStgArg :: StgArg -> SM String
convertStgArg (StgLitArg lit) = pure $ lit2CSharp lit
convertStgArg (StgVarArg x)  = case knownNullaryCon (stripModulePrefix (var2IdName x)) of
    Just cs -> pure cs
    Nothing -> lookupFreeVar (var2IdName x)

-- | Known nullary constructors/values that need special C# representation
knownNullaryCon :: String -> Maybe String
knownNullaryCon "[]"    = Just "new CON(1, CLOSURE.EMPTY) /* [] */"
knownNullaryCon "True"  = Just "new CON(2, CLOSURE.EMPTY) /* True */"
knownNullaryCon "False" = Just "new CON(1, CLOSURE.EMPTY) /* False */"
knownNullaryCon "()"    = Just "new CON(1, CLOSURE.EMPTY) /* () */"
knownNullaryCon "void#" = Just "STATE_TOKEN.Instance /* void# */"
knownNullaryCon "realWorld#" = Just "STATE_TOKEN.Instance /* realWorld# */"
knownNullaryCon _       = Nothing

-- Lookup a variable name, resolving to __fvN[i] if it's a captured free var.
-- If not a free var, sanitize the name for C# via funString2String.
lookupFreeVar :: String -> SM String
lookupFreeVar name = do
    freeVars <- readFreeVars
    fvName <- getFreeVarsName
    let fv = ifind (\i el -> name == var2IdName el ) freeVars
    return $ maybe (funString2String name) ( \(i,_) -> fvName ++ "[" ++ show i ++ "]" ) fv

-- Convert a StgArg to raw (unboxed) C# value — no CONPRIM wrapping for literals
convertStgArgRaw :: StgArg -> SM String
convertStgArgRaw (StgLitArg lit) = pure $ lit2CSharpRaw lit
convertStgArgRaw (StgVarArg x)  = case knownNullaryCon (stripModulePrefix (var2IdName x)) of
    Just cs -> pure cs
    Nothing -> lookupFreeVar (var2IdName x)

-- Primitive boxing constructor args: raw values, comma-separated
primArgs2CSharpLookup :: [StgArg] -> SM String
primArgs2CSharpLookup = lookupArgs "" "" "" convertStgArgRaw

-- Free vars for closure construction: new CLOSURE[] {...} or CLOSURE.EMPTY
varargs2CSharpLookup :: Args -> SM String
varargs2CSharpLookup = lookupArgs "CLOSURE.EMPTY" "new CLOSURE[] {" "}" (\x -> lookupFreeVar (var2IdName x))

-- CON constructor args: new CLOSURE[] {...} or CLOSURE.EMPTY
conArgs2CSharpLookup :: [StgArg] -> SM String
conArgs2CSharpLookup = lookupArgs "CLOSURE.EMPTY" "new CLOSURE[] {" "}" convertStgArg

-- Function/thunk call args: (...) or ()
args2CSharpLookup :: [StgArg] -> SM String
args2CSharpLookup = lookupArgs "()" "(" ")" convertStgArg


instance CSharpable IRExpr where
    toCSharp (RAWSTG e) = return $ "[NOT IMPLEMENTED] " ++ "(" ++ showGhc e ++ ")\n"
    toCSharp (VAR v) = lookupFreeVar v
    toCSharp (LITERAL l) = return $ lit2CSharp l
    toCSharp (FUNCALL n1 args) = do
        case knownFunction n1 of
            Just (primop, arity) | length args == arity -> do
                s <- args2CSharpLookup args
                pure (primop ++ s)
            _ -> do
                fn <- lookupFreeVar n1
                s <- conArgs2CSharpLookup args
                pure ("STG.APPLY(" ++ fn ++ ", " ++ s ++ ")")
    toCSharp (CONCALL n1 tag args) = do
        let n = funString2String n1
        case primBoxType n1 of
            Just csType -> do
                -- Primitive boxing constructor (I#, C#, D#, F#, W#) → CONPRIM<T>
                -- If the arg is a variable, it's already a CONPRIM — just pass through.
                -- If it's a literal, wrap in new CONPRIM<T>(rawValue).
                s <- primBoxArg csType args
                pure (s ++ " /* " ++ n ++ " */")
            Nothing -> do
                s <- conArgs2CSharpLookup args
                pure ("new CON(" ++ show tag ++ ", " ++ s ++ ") /* " ++ n ++ " */")
    toCSharp (PRIMOP n1 args)   = args2CSharpLookup args >>= \s -> pure ("PRIMOPS." ++ n ++ s) where n = funString2String n1
    toCSharp (PRIMCALL n1 args) = args2CSharpLookup args >>= \s -> pure ("[PRIMCALL]" ++ n ++ ".CALL" ++ s) where n = funString2String n1
    toCSharp (FOREIGNCALL n1 args) = do
        s <- args2CSharpLookup args
        let n = funString2String n1
        case knownForeignCall n of
            Just gen -> pure (gen s)
            Nothing  -> pure ("/* [FOREIGN] " ++ n ++ " */ null")
    toCSharp (UNBOXED_TUPLE args) = do
        s <- conArgs2CSharpLookup args
        pure ("new UNBOXED_TUPLE(" ++ s ++ ")")
    -- let binding: generate var assignments, then body expression
    -- If body is a case/let, it generates its own return statements
    toCSharp (LET o e) = do
        s2 <- toCSharp o
        s1 <- if isACaseOrLet e
              then toCSharp e >>= stab
              else toCSharp e >>= \x -> stab ("return " ++ x ++ ";")
        return ("\n" ++ s2 ++ s1)
    -- LETREC: forward-declare all bindings as CLOSURE, then assign, then evaluate body
    toCSharp (LETREC bindings e) = do
        -- forward declarations
        decls <- mapM forwardDecl bindings
        -- actual assignments (each binding can reference the others, already declared so no "var")
        assigns <- mapM letrecAssign bindings
        -- body expression
        s1 <- if (isACaseOrLet e)
              then toCSharp e >>= stab
              else toCSharp e >>= \x -> stab ("return " ++ x ++ ";")
        return ("\n" ++ concat decls ++ concat assigns ++ s1)
        where
            forwardDecl obj = stab ("CLOSURE " ++ funString2String (name obj) ++ " = null;\n")
            -- like toCSharp for IRObj but without "var" prefix
            letrecAssign (CON v n1 tag ar) = case primBoxType n1 of
                Just csType -> primBoxArg csType ar >>= \s1 -> stab (funString2String v ++ " = " ++ s1 ++ ";\n")
                Nothing -> conArgs2CSharpLookup ar >>= \s1 -> stab (funString2String v ++ " = new CON(" ++ show tag ++ ", " ++ s1 ++ ");\n")
            letrecAssign obj = genClosureFull False (name obj) (freeVars obj) (args obj) (code obj) (conName' obj) (not $ isACaseOrLet (code obj))
            conName' (FUN {}) = "FUN"
            conName' (THUNK {}) = "THUNK"
            conName' (ONCE {}) = "THUNK"
            conName' _ = "CLOSURE"
    -- only one case and it is default - flat code with evaluation and return
    -- Needs TONS AND TONS OF REFACTORING!!!!!
    toCSharp (CASEDEFAULT n e re altType) = do
        s1 <- processCaseEval n e
        s2 <- if (isACaseOrLet re) then
                    do toCSharp re >>= stab
              else do toCSharp re >>= \x -> stab ("return " ++ x ++ ";")
        return ("/* [CASEDEFAULT][" ++ showGhc altType ++ "] */"  ++ "\n" ++ s1 ++ s2)
    toCSharp (CASESIMPLE n e (con, bndrs, re) altType) = do
        s1 <- processCaseEval n e
        s2 <- if (isACaseOrLet re) then
                do toCSharp re >>= stab
              else do toCSharp re >>= \x -> stab ("return " ++ x ++ ";")
        s3 <- altToPatternMatchCon bndrs (funString2String n) altType con >>= pure . (foldl (++) "")
        return ("/* [CASESIMPLE][" ++ showGhc altType ++ "] */" ++ (altConToComment con bndrs) ++ "\n" ++ s1 ++ s3 ++ s2)
    toCSharp (CASE n e def cases altType) = do
        s2 <- processCaseEval n e
        let cases' = dedupePrimLiteralAlts altType cases
        let switchExpr = caseSwitchExpr n altType
        s6 <- stab ("switch (" ++ switchExpr ++ ") {\n")
        incTab
        s3 <- altsToCSharp n cases' altType
        -- Default case
        s5 <- case def of
            Nothing -> do
                -- No default — add throw to satisfy C# exhaustiveness check
                s4 <- stab "default:\n"
                incTab
                throwSt <- stab "throw new Exception(\"Non-exhaustive case\");\n"
                decTab
                return (s4 ++ throwSt)
            Just defExpr -> do
                s4 <- stab "default:\n"
                incTab
                defBody <- if (isACaseOrLet defExpr) then
                        toCSharp defExpr >>= stab
                    else toCSharp defExpr >>= \x -> stab ("return " ++ x ++ ";")
                decTab
                return (s4 ++ defBody ++ "\n")
        decTab
        s7 <- stab "}"
        return ("/* [CASE][" ++ showGhc altType ++ "] */\n" ++ s2 ++ s6 ++ s3 ++ s5 ++ s7)

----------------------------------------------------------------------
-- HELPER FUNCTIONS
----------------------------------------------------------------------

-- | Generate the C# switch expression based on the AltType
-- The name `n` is raw from showGhc — sanitize it.
caseSwitchExpr :: String -> AltType -> String
caseSwitchExpr n (AlgAlt _)        = "((CON)" ++ n' ++ ").__CONSTAG__"  where n' = funString2String n
caseSwitchExpr n (PrimAlt IntRep)  = "PrimLong(" ++ n' ++ ")"  where n' = funString2String n
caseSwitchExpr n (PrimAlt WordRep) = "PrimUInt(" ++ n' ++ ")"  where n' = funString2String n
caseSwitchExpr n (PrimAlt Int64Rep) = "((CONPRIM<long>)" ++ n' ++ ").Val"  where n' = funString2String n
caseSwitchExpr n (PrimAlt Word64Rep) = "((CONPRIM<ulong>)" ++ n' ++ ").Val"  where n' = funString2String n
caseSwitchExpr n (PrimAlt DoubleRep) = "((CONPRIM<double>)" ++ n' ++ ").Val"  where n' = funString2String n
caseSwitchExpr n (PrimAlt FloatRep)  = "((CONPRIM<float>)" ++ n' ++ ").Val"  where n' = funString2String n
caseSwitchExpr n (PrimAlt _)       = "((CONPRIM<int>)" ++ n' ++ ").Val"  where n' = funString2String n
caseSwitchExpr n (MultiValAlt _)   = funString2String n
caseSwitchExpr n PolyAlt           = funString2String n

-- | Generate case scrutinee evaluation; primops don't need extra EVAL call
-- The name `n` comes from showGhc and needs sanitization.
-- When the scrutinee is a complex expression (case/let), wrap in an
-- immediately-invoked lambda to avoid statement-inside-expression issues.
processCaseEval :: String -> IRExpr -> SM String
processCaseEval n e@(PRIMOP _ _) = toCSharp e >>= \x -> stab ("var " ++ funString2String n ++ " = " ++ x ++ ";\n")
processCaseEval n e
    | isACaseOrLet e = do
        -- Complex scrutinee: hoist it as separate statements
        -- Generate the inner case/let as a block, wrap in Func<CLOSURE> lambda
        x <- toCSharp e
        stab ("var " ++ funString2String n ++ " = ((Func<CLOSURE>)(() => {" ++ x ++ "}))();\n")
    | otherwise = toCSharp e >>= \x -> stab ("var " ++ funString2String n ++ " = STG.EVAL(" ++ x ++ ");\n")

-- | Convert pattern match constructor to destructuring assignment of C# datatypes
-- AltType-aware: AlgAlt uses CON.Vals[i], PrimAlt has no destructuring,
-- MultiValAlt uses UNBOXED_TUPLE.Fields[i]
-- For prim boxing constructors (I#, C#, etc.), use CONPRIM<T>.Val
altToPatternMatch :: [String] -> String -> AltType -> SM [String]
altToPatternMatch bndrs vname (AlgAlt _) = imapM (fn vname) bndrs
        where fn vn i b = stab ("var " ++ funString2String b ++ " = ((CON)" ++ vn ++ ").Vals[" ++ show i ++ "];\n")
altToPatternMatch bndrs vname (PrimAlt _) = return [] -- PrimAlt: scrutinee IS the unboxed value, no destructuring
altToPatternMatch bndrs vname (MultiValAlt _) = imapM (fn vname) bndrs
        where fn vn i b = stab ("var " ++ funString2String b ++ " = ((UNBOXED_TUPLE)" ++ vn ++ ").Fields[" ++ show i ++ "];\n")
altToPatternMatch bndrs vname _ = imapM (fn vname) bndrs
        where fn vn i b = stab ("var " ++ funString2String b ++ " = ((CON)" ++ vn ++ ").Vals[" ++ show i ++ "];\n")

-- | Specialized pattern match for prim boxing constructors (I#, C#, etc.)
-- The scrutinee is already a CONPRIM<T> (a CLOSURE), so we just alias it.
-- PRIMOPs will unbox via .Val themselves. This avoids type mismatches.
altToPatternMatchPrimBox :: [String] -> String -> String -> SM [String]
altToPatternMatchPrimBox [b] vname _csType =
    sequence [stab ("var " ++ funString2String b ++ " = " ++ vname ++ ";\n")]
altToPatternMatchPrimBox bndrs vname _ = altToPatternMatch bndrs vname (AlgAlt undefined) -- fallback

-- | Pattern match that checks for prim boxing constructors first
altToPatternMatchCon :: [String] -> String -> AltType -> AltCon -> SM [String]
altToPatternMatchCon bndrs vname altType (DataAlt dc) =
    case primBoxType (showGhc dc) of
        Just csType -> altToPatternMatchPrimBox bndrs vname csType
        Nothing     -> altToPatternMatch bndrs vname altType
altToPatternMatchCon bndrs vname altType _ = altToPatternMatch bndrs vname altType

-- | Generate C# switch cases from a list of case alternatives
-- `n` is the raw scrutinee name (from showGhc), sanitized here.
altsToCSharp :: String -> [(AltCon, [String], IRExpr)] -> AltType -> SM String
altsToCSharp n alts altType = foldM (altToCSharp (funString2String n) altType) "" alts

dedupePrimLiteralAlts :: AltType -> [(AltCon, [String], IRExpr)] -> [(AltCon, [String], IRExpr)]
dedupePrimLiteralAlts (PrimAlt _) alts = go Set.empty alts
    where
        go _ [] = []
        go seen (alt@(LitAlt lit, _, _):rest) =
            let key = primLiteralCaseKey lit
            in if key `Set.member` seen
                then go seen rest
                else alt : go (Set.insert key seen) rest
        go seen (alt:rest) = alt : go seen rest
dedupePrimLiteralAlts _ alts = alts

primLiteralCaseKey :: Literal -> String
primLiteralCaseKey (LitChar c) = "char:" ++ show (ord c `mod` 65536)
primLiteralCaseKey lit = lit2CSharpRaw lit

-- | Generate a single C# switch case from a case alternative
-- `n` is already sanitized by altsToCSharp.
altToCSharp :: String -> AltType -> String -> (AltCon, [String], IRExpr) -> SM String
altToCSharp n altType acc (altCon, bndrs, ex) = do
    s1 <- stab (altConToCSharp altCon bndrs altType ++ ":\n")
    incTab
    exprRes <- if (isACaseOrLet ex) then
        do toCSharp ex >>= stab
      else do toCSharp ex >>= \x -> stab ("return " ++ x ++ ";")
    let s2 = (exprRes ++ "\n")
    s3 <- altToPatternMatchCon bndrs n altType altCon >>= pure . (foldl (++) "")
    decTab
    return (acc ++ s1 ++ s3 ++ s2)

-- | Convert an AltCon to a C# case label
altConToCSharp :: AltCon -> [String] -> AltType -> String
altConToCSharp (LitAlt lit) _ (PrimAlt _) = "case " ++ lit2CSharpRaw lit
altConToCSharp (LitAlt lit) _ _ = "case " ++ lit2CSharpRaw lit
altConToCSharp (DataAlt dc) bndrs _ = "case /* " ++ showGhc dc ++ show bndrs ++ " */ " ++ show (dataConTag dc)

-- | Convert a literal to a raw C# value (no CONPRIM wrapping) for use in case labels
lit2CSharpRaw :: Literal -> String
lit2CSharpRaw (LitNumber LitNumInt n) = show n
lit2CSharpRaw (LitNumber LitNumInt64 n) = csharpLongLiteral n
lit2CSharpRaw (LitNumber LitNumWord n) = show n ++ "u"
lit2CSharpRaw (LitNumber LitNumWord64 n) = csharpULongLiteral n
lit2CSharpRaw (LitChar c) = csharpCharLiteral c
lit2CSharpRaw (LitString bs) = "\"" ++ escapeCSharpString (BS.unpack bs) ++ "\""
lit2CSharpRaw l = showGhc l

csharpLongLiteral :: Integer -> String
csharpLongLiteral n
    | n == -9223372036854775808 = "long.MinValue"
    | otherwise = show n ++ "L"

csharpULongLiteral :: Integer -> String
csharpULongLiteral n = show n ++ "UL"

boxedIntLiteral :: Integer -> String
boxedIntLiteral n
    | n >= -2147483648 && n <= 2147483647 = "new CONPRIM<int>(" ++ show n ++ ")"
    | otherwise = "new CONPRIM<long>(" ++ csharpLongLiteral n ++ ")"

boxedWordLiteral :: Integer -> String
boxedWordLiteral n
    | n >= 0 && n <= 4294967295 = "new CONPRIM<uint>(" ++ show n ++ "u)"
    | otherwise = "new CONPRIM<ulong>(" ++ csharpULongLiteral n ++ ")"

-- | Convert an AltCon to a C# comment for documentation
altConToComment :: AltCon -> [String] -> String
altConToComment (DataAlt dc) bndrs = "/* " ++ showGhc dc ++ show bndrs ++ " */ "
altConToComment (LitAlt lit) _ = "/* " ++ showGhc lit ++ " */"

-- stripModulePrefix and stripGhcSuffix are now in Compiler.hs

-- | Known functions table — exact match lookup.
-- Maps Haskell function name → (C# method name, arity).
knownFunctionMap :: Map String (String, Int)
knownFunctionMap = Map.fromList
    [ ("putStrLn",           ("PRIMOPS.putStrLnHash_IO", 2))
    , ("putStr",             ("PRIMOPS.putStrHash_IO", 2))
    , ("getLine",            ("PRIMOPS.getLineHash_IO", 1))
    , ("hFlush",             ("PRIMOPS.hFlushHash_IO", 1))
    , ("unpackCString",      ("PRIMOPS.unpackCStringHash", 1))
    , ("appendString",       ("PRIMOPS.appendStringHash", 2))
    -- .NET interop
    , ("dotnetNew",          ("DOTNET.New", 2))
    , ("dotnetGet",          ("DOTNET.GetProp", 3))
    , ("dotnetSetStr",       ("DOTNET.SetPropStr", 4))
    , ("dotnetSetInt",       ("DOTNET.SetPropInt", 4))
    , ("dotnetSet",          ("DOTNET.SetProp", 4))
    , ("dotnetCallStr",      ("DOTNET.CallStr", 4))
    , ("dotnetCall",         ("DOTNET.Call", 3))
    , ("dotnetToString",     ("DOTNET.ToString", 2))
    , ("dotnetOn",           ("DOTNET.Subscribe", 4))
    , ("dotnetAddChild",     ("DOTNET.AddChild", 3))
    , ("dotnetRunAvalonia",  ("DOTNET.RunAvalonia", 2))
    , ("dotnetRunApp",       ("DOTNET.RunApp", 3))
    -- V2: class extension
    , ("dotnetSetOverride",  ("DOTNET.SetOverride", 4))
    , ("dotnetCallBase",     ("DOTNET.CallBase", 3))
    -- Binding generator: multi-arg calls, typed getters, static calls
    , ("dotnetCallRef",      ("DOTNET.CallRef", 4))
    , ("dotnetCallInt",      ("DOTNET.CallInt", 4))
    , ("dotnetCallArgs",     ("DOTNET.CallArgs", 5))
    , ("dotnetGetStr",       ("DOTNET.GetPropStr", 3))
    , ("dotnetGetInt",       ("DOTNET.GetPropInt", 3))
    , ("dotnetGetBool",      ("DOTNET.GetPropBool", 3))
    , ("dotnetNewStr",       ("DOTNET.NewStr", 3))
    , ("dotnetCallStatic",   ("DOTNET.CallStatic", 3))
    , ("dotnetCallStaticStr",("DOTNET.CallStaticStr", 4))
    -- ghc-prim: GHC.Classes (Eq/Ord class methods and boolean ops)
    , ("not",                ("PRIMOPS.ghcNot", 1))
    , ("&&",                 ("PRIMOPS.ghcAndBool", 2))
    , ("||",                 ("PRIMOPS.ghcOrBool", 2))
    , ("eqInt",              ("PRIMOPS.ghcEqInt", 2))
    , ("neInt",              ("PRIMOPS.ghcNeInt", 2))
    , ("ltInt",              ("PRIMOPS.ghcLtInt", 2))
    , ("leInt",              ("PRIMOPS.ghcLeInt", 2))
    , ("gtInt",              ("PRIMOPS.ghcGtInt", 2))
    , ("geInt",              ("PRIMOPS.ghcGeInt", 2))
    , ("eqWord",             ("PRIMOPS.ghcEqWord", 2))
    , ("neWord",             ("PRIMOPS.ghcNeWord", 2))
    , ("ltWord",             ("PRIMOPS.ghcLtWord", 2))
    , ("leWord",             ("PRIMOPS.ghcLeWord", 2))
    , ("gtWord",             ("PRIMOPS.ghcGtWord", 2))
    , ("geWord",             ("PRIMOPS.ghcGeWord", 2))
    , ("eqChar",             ("PRIMOPS.ghcEqChar", 2))
    , ("neChar",             ("PRIMOPS.ghcNeChar", 2))
    , ("eqFloat",            ("PRIMOPS.ghcEqFloat", 2))
    , ("eqDouble",           ("PRIMOPS.ghcEqDouble", 2))
    , ("divInt#",            ("PRIMOPS.ghcDivIntHash", 2))
    , ("modInt#",            ("PRIMOPS.ghcModIntHash", 2))
    -- ghc-prim: GHC.Types
    , ("isTrue#",            ("PRIMOPS.isTrueHash", 1))
    -- ghc-bignum: Integer operations
    , ("integerAdd",         ("PRIMOPS.integerAdd", 2))
    , ("integerSub",         ("PRIMOPS.integerSub", 2))
    , ("integerMul",         ("PRIMOPS.integerMul", 2))
    , ("integerNegate",      ("PRIMOPS.integerNegate", 1))
    , ("integerAbs",         ("PRIMOPS.integerAbs", 1))
    , ("integerSignum",      ("PRIMOPS.integerSignum", 1))
    , ("integerQuot",        ("PRIMOPS.integerQuot", 2))
    , ("integerRem",         ("PRIMOPS.integerRem", 2))
    , ("integerDiv",         ("PRIMOPS.integerDiv", 2))
    , ("integerMod",         ("PRIMOPS.integerMod", 2))
    , ("integerEq",          ("PRIMOPS.integerEq", 2))
    , ("integerNe",          ("PRIMOPS.integerNe", 2))
    , ("integerLt",          ("PRIMOPS.integerLt", 2))
    , ("integerLe",          ("PRIMOPS.integerLe", 2))
    , ("integerGt",          ("PRIMOPS.integerGt", 2))
    , ("integerGe",          ("PRIMOPS.integerGe", 2))
    , ("integerCompare",     ("PRIMOPS.integerCompare", 2))
    , ("integerFromInt",     ("PRIMOPS.integerFromInt", 1))
    , ("integerFromInt#",    ("PRIMOPS.integerFromIntHash", 1))
    , ("integerToInt",       ("PRIMOPS.integerToInt", 1))
    , ("integerToInt#",      ("PRIMOPS.integerToIntHash", 1))
    , ("integerAnd",         ("PRIMOPS.integerAnd", 2))
    , ("integerOr",          ("PRIMOPS.integerOr", 2))
    , ("integerXor",         ("PRIMOPS.integerXor", 2))
    , ("integerShiftL",      ("PRIMOPS.integerShiftL", 2))
    , ("integerShiftR",      ("PRIMOPS.integerShiftR", 2))
    , ("integerEncodeDouble#", ("PRIMOPS.integerEncodeDoubleHash", 2))
    , ("integerToDouble#",   ("PRIMOPS.integerToDoubleHash", 1))
    , ("integerEncodeFloat#",("PRIMOPS.integerEncodeFloatHash", 2))
    , ("integerToFloat#",    ("PRIMOPS.integerToFloatHash", 1))
    -- ghc-bignum: Natural operations
    , ("naturalAdd",         ("PRIMOPS.naturalAdd", 2))
    , ("naturalSub",         ("PRIMOPS.naturalSub", 2))
    , ("naturalMul",         ("PRIMOPS.naturalMul", 2))
    , ("naturalQuot",        ("PRIMOPS.naturalQuot", 2))
    , ("naturalRem",         ("PRIMOPS.naturalRem", 2))
    , ("naturalEq",          ("PRIMOPS.naturalEq", 2))
    , ("naturalNe",          ("PRIMOPS.naturalNe", 2))
    , ("naturalLt",          ("PRIMOPS.naturalLt", 2))
    , ("naturalLe",          ("PRIMOPS.naturalLe", 2))
    , ("naturalGt",          ("PRIMOPS.naturalGt", 2))
    , ("naturalGe",          ("PRIMOPS.naturalGe", 2))
    , ("naturalCompare",     ("PRIMOPS.naturalCompare", 2))
    , ("naturalFromInt",     ("PRIMOPS.naturalFromInt", 1))
    , ("naturalToInt",       ("PRIMOPS.naturalToInt", 1))
    , ("naturalToWord#",     ("PRIMOPS.naturalToWordHash", 1))
    , ("naturalFromWord#",   ("PRIMOPS.naturalFromWordHash", 1))
    , ("integerToNatural",   ("PRIMOPS.integerToNatural", 1))
    , ("naturalToInteger",   ("PRIMOPS.naturalToInteger", 1))
    ]

-- | Prefixes to try when exact match fails (ordered: longer prefixes first)
knownFunctionPrefixes :: [(String, (String, Int))]
knownFunctionPrefixes =
    [ ("dotnetCallStaticStr",("DOTNET.CallStaticStr", 4))
    , ("dotnetCallStatic",   ("DOTNET.CallStatic", 3))
    , ("dotnetSetOverride",  ("DOTNET.SetOverride", 4))
    , ("dotnetCallBase",     ("DOTNET.CallBase", 3))
    , ("dotnetCallRef",      ("DOTNET.CallRef", 4))
    , ("dotnetCallInt",      ("DOTNET.CallInt", 4))
    , ("dotnetCallArgs",     ("DOTNET.CallArgs", 5))
    , ("dotnetGetStr",       ("DOTNET.GetPropStr", 3))
    , ("dotnetGetInt",       ("DOTNET.GetPropInt", 3))
    , ("dotnetGetBool",      ("DOTNET.GetPropBool", 3))
    , ("dotnetNewStr",       ("DOTNET.NewStr", 3))
    , ("dotnetRunAvalonia",  ("DOTNET.RunAvalonia", 2))
    , ("dotnetRunApp",       ("DOTNET.RunApp", 3))
    , ("dotnetAddChild",     ("DOTNET.AddChild", 3))
    , ("dotnetSetStr",       ("DOTNET.SetPropStr", 4))
    , ("dotnetSetInt",       ("DOTNET.SetPropInt", 4))
    , ("dotnetSet",          ("DOTNET.SetProp", 4))
    , ("dotnetCallStr",      ("DOTNET.CallStr", 4))
    , ("dotnetCall",         ("DOTNET.Call", 3))
    , ("dotnetToString",     ("DOTNET.ToString", 2))
    , ("dotnetGet",          ("DOTNET.GetProp", 3))
    , ("dotnetNew",          ("DOTNET.New", 2))
    , ("dotnetOn",           ("DOTNET.Subscribe", 4))
    , ("unpackCString",      ("PRIMOPS.unpackCStringHash", 1))
    , ("appendString",       ("PRIMOPS.appendStringHash", 2))
    , ("putStrLn",           ("PRIMOPS.putStrLnHash_IO", 2))
    , ("putStr",             ("PRIMOPS.putStrHash_IO", 2))
    , ("getLine",            ("PRIMOPS.getLineHash_IO", 1))
    , ("hFlush",             ("PRIMOPS.hFlushHash_IO", 1))
    -- ghc-prim and ghc-bignum prefixes
    , ("integerEncodeDouble", ("PRIMOPS.integerEncodeDoubleHash", 2))
    , ("integerEncodeFloat",  ("PRIMOPS.integerEncodeFloatHash", 2))
    , ("integerToDouble",    ("PRIMOPS.integerToDoubleHash", 1))
    , ("integerToFloat",     ("PRIMOPS.integerToFloatHash", 1))
    , ("integerFromInt",     ("PRIMOPS.integerFromIntHash", 1))
    , ("integerToInt",       ("PRIMOPS.integerToIntHash", 1))
    , ("naturalToWord",      ("PRIMOPS.naturalToWordHash", 1))
    , ("naturalFromWord",    ("PRIMOPS.naturalFromWordHash", 1))
    , ("integerAdd",         ("PRIMOPS.integerAdd", 2))
    , ("integerSub",         ("PRIMOPS.integerSub", 2))
    , ("integerMul",         ("PRIMOPS.integerMul", 2))
    , ("integerNegate",      ("PRIMOPS.integerNegate", 1))
    , ("integerAbs",         ("PRIMOPS.integerAbs", 1))
    , ("integerSignum",      ("PRIMOPS.integerSignum", 1))
    , ("integerQuot",        ("PRIMOPS.integerQuot", 2))
    , ("integerRem",         ("PRIMOPS.integerRem", 2))
    , ("integerDiv",         ("PRIMOPS.integerDiv", 2))
    , ("integerMod",         ("PRIMOPS.integerMod", 2))
    , ("integerEq",          ("PRIMOPS.integerEq", 2))
    , ("integerNe",          ("PRIMOPS.integerNe", 2))
    , ("integerLt",          ("PRIMOPS.integerLt", 2))
    , ("integerLe",          ("PRIMOPS.integerLe", 2))
    , ("integerGt",          ("PRIMOPS.integerGt", 2))
    , ("integerGe",          ("PRIMOPS.integerGe", 2))
    , ("integerCompare",     ("PRIMOPS.integerCompare", 2))
    , ("naturalAdd",         ("PRIMOPS.naturalAdd", 2))
    , ("naturalSub",         ("PRIMOPS.naturalSub", 2))
    , ("naturalMul",         ("PRIMOPS.naturalMul", 2))
    , ("naturalQuot",        ("PRIMOPS.naturalQuot", 2))
    , ("naturalRem",         ("PRIMOPS.naturalRem", 2))
    , ("naturalEq",          ("PRIMOPS.naturalEq", 2))
    , ("naturalNe",          ("PRIMOPS.naturalNe", 2))
    , ("naturalLt",          ("PRIMOPS.naturalLt", 2))
    , ("naturalLe",          ("PRIMOPS.naturalLe", 2))
    , ("naturalGt",          ("PRIMOPS.naturalGt", 2))
    , ("naturalGe",          ("PRIMOPS.naturalGe", 2))
    , ("naturalCompare",     ("PRIMOPS.naturalCompare", 2))
    , ("naturalFromInt",     ("PRIMOPS.naturalFromInt", 1))
    , ("naturalToInt",       ("PRIMOPS.naturalToInt", 1))
    , ("integerToNatural",   ("PRIMOPS.integerToNatural", 1))
    , ("naturalToInteger",   ("PRIMOPS.naturalToInteger", 1))
    , ("isTrue#",            ("PRIMOPS.isTrueHash", 1))
    , ("divInt#",            ("PRIMOPS.ghcDivIntHash", 2))
    , ("modInt#",            ("PRIMOPS.ghcModIntHash", 2))
    ]

-- | Known functions that map directly to RTS/PRIMOPS implementations.
-- When a FUNCALL targets one of these, emit the PRIMOPS call instead of STG.APPLY.
-- Returns (C# method name, expected arity). Arity is checked at call site —
-- if the actual arg count doesn't match, we fall back to STG.APPLY (partial application).
--
-- Strategy: try exact match on stripped name first, then fall back to prefix matching.
knownFunction :: String -> Maybe (String, Int)
knownFunction n =
    let stripped = stripGhcSuffix (stripModulePrefix n)
    in
    -- 1. Try exact match after stripping module prefix + GHC suffix
    case Map.lookup stripped knownFunctionMap of
        Just x  -> Just x
        -- 2. Fall back to prefix matching on stripped name
        Nothing -> case filter (\(prefix, _) -> prefix `isPrefixOf` stripped) knownFunctionPrefixes of
            ((_, x):_) -> Just x
            []         -> Nothing

-- | Map known foreign calls to C# code generators
knownForeignCall :: String -> Maybe (String -> String)
knownForeignCall "hs_free_stable_ptr" = Just $ \_ -> "/* hs_free_stable_ptr: no-op */ null"
knownForeignCall "hs_free_fun_ptr"    = Just $ \_ -> "/* hs_free_fun_ptr: no-op */ null"
knownForeignCall n
    | "unpackCString" `isInfixOf` n = Just $ \s -> "PRIMOPS.unpackCStringHash" ++ s
    | otherwise = Nothing

csharpExternalStubs :: [String] -> [String]
csharpExternalStubs csLines =
    let compiled = Set.fromList (map csharpBindingName csLines)
    in csharpStubHelpers ++ [decl | (name, decl) <- csharpStubDecls, name `Set.notMember` compiled]

csharpBindingName :: String -> String
csharpBindingName = takeWhile (/= ' ')

csharpField :: String -> String -> (String, String)
csharpField name expr = (name, "public static CLOSURE " ++ name ++ " = " ++ expr ++ ";")

csharpCon :: String -> Int -> (String, String)
csharpCon name tag = csharpField name ("new CON(" ++ show tag ++ ", CLOSURE.EMPTY)")

csharpFunExpr :: String -> Int -> String -> (String, String)
csharpFunExpr name arity expr =
    csharpField name ("new FUN(CLOSURE.EMPTY, " ++ show arity ++ ", (fv, args) => " ++ expr ++ ")")

csharpFunBlock :: String -> Int -> [String] -> (String, String)
csharpFunBlock name arity body =
    csharpField name ("new FUN(CLOSURE.EMPTY, " ++ show arity ++ ", (fv, args) => {\n"
        ++ unlines (map ("    " ++) body)
        ++ "})")

csharpSelector :: String -> Int -> (String, String)
csharpSelector name idx = csharpFunExpr name 1 ("((CON)args[0].ENTER).Vals[" ++ show idx ++ "]")

csharpPrimopFun :: String -> String -> Int -> (String, String)
csharpPrimopFun name primop arity =
    csharpFunExpr name arity ("PRIMOPS." ++ primop ++ "(" ++ intercalate ", " (map (\i -> "args[" ++ show i ++ "]") [0 .. arity - 1]) ++ ")")

csharpAlias :: String -> String -> (String, String)
csharpAlias name target = csharpField name target

csharpStubHelpers :: [String]
csharpStubHelpers =
    [ "private static CLOSURE HsTrue() => new CON(2, CLOSURE.EMPTY);"
    , "private static CLOSURE HsFalse() => new CON(1, CLOSURE.EMPTY);"
    , "private static CLOSURE BoolCon(bool value) => value ? HsTrue() : HsFalse();"
    , "private static long PrimLong(CLOSURE x)"
    , "{"
    , "    var e = x.ENTER;"
    , "    if (e is CONPRIM<int> i) return i.Val;"
    , "    if (e is CONPRIM<long> l) return l.Val;"
    , "    if (e is CONPRIM<uint> u) return u.Val;"
    , "    if (e is CONPRIM<ulong> ul) return unchecked((long)ul.Val);"
    , "    if (e is CONPRIM<char> c) return c.Val;"
    , "    if (e is CONPRIM<float> f) return (long)f.Val;"
    , "    if (e is CONPRIM<double> d) return (long)d.Val;"
    , "    if (e is CON con) return con.__CONSTAG__;"
    , "    return 0;"
    , "}"
    , "private static uint PrimUInt(CLOSURE x)"
    , "{"
    , "    var e = x.ENTER;"
    , "    if (e is CONPRIM<uint> u) return u.Val;"
    , "    if (e is CONPRIM<ulong> ul) return unchecked((uint)ul.Val);"
    , "    if (e is CONPRIM<int> i) return unchecked((uint)i.Val);"
    , "    if (e is CONPRIM<long> l) return unchecked((uint)l.Val);"
    , "    if (e is CONPRIM<char> c) return c.Val;"
    , "    if (e is CON con) return unchecked((uint)con.__CONSTAG__);"
    , "    return 0;"
    , "}"
    , "private static int ComparePrim(CLOSURE a, CLOSURE b)"
    , "{"
    , "    long x = PrimLong(a);"
    , "    long y = PrimLong(b);"
    , "    return x < y ? -1 : x > y ? 1 : 0;"
    , "}"
    , "private static bool EqPrim(CLOSURE a, CLOSURE b) => PrimLong(a) == PrimLong(b);"
    , "private static CLOSURE MkEqDict(Func<CLOSURE, CLOSURE, bool> eq)"
    , "{"
    , "    CLOSURE eqFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(eq(args[0], args[1])));"
    , "    CLOSURE neFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(!eq(args[0], args[1])));"
    , "    return new CON(1, new CLOSURE[] { eqFn, neFn });"
    , "}"
    , "private static CLOSURE MkOrdDict(CLOSURE eqDict, Func<CLOSURE, CLOSURE, int> cmp)"
    , "{"
    , "    CLOSURE cmpFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => { int r = cmp(args[0], args[1]); return r < 0 ? GHCDotTypesDotLT : r > 0 ? GHCDotTypesDotGT : GHCDotTypesDotEQ; });"
    , "    CLOSURE ltFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(cmp(args[0], args[1]) < 0));"
    , "    CLOSURE leFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(cmp(args[0], args[1]) <= 0));"
    , "    CLOSURE gtFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(cmp(args[0], args[1]) > 0));"
    , "    CLOSURE geFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => BoolCon(cmp(args[0], args[1]) >= 0));"
    , "    CLOSURE maxFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => cmp(args[0], args[1]) >= 0 ? args[0].ENTER : args[1].ENTER);"
    , "    CLOSURE minFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) => cmp(args[0], args[1]) <= 0 ? args[0].ENTER : args[1].ENTER);"
    , "    return new CON(1, new CLOSURE[] { eqDict, cmpFn, ltFn, leFn, gtFn, geFn, maxFn, minFn });"
    , "}"
    , "private static CLOSURE MkEqList(CLOSURE elemEq)"
    , "{"
    , "    CLOSURE eqFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) =>"
    , "    {"
    , "        CLOSURE xs = args[0].ENTER;"
    , "        CLOSURE ys = args[1].ENTER;"
    , "        while (xs is CON xsCon && xsCon.__CONSTAG__ == 2 && ys is CON ysCon && ysCon.__CONSTAG__ == 2)"
    , "        {"
    , "            CLOSURE eqSel = STG.APPLY(GHCDotClassesDotEqEq, new CLOSURE[] { elemEq });"
    , "            CLOSURE eq = STG.APPLY(eqSel, new CLOSURE[] { xsCon.Vals[0], ysCon.Vals[0] });"
    , "            if (!(eq.ENTER is CON eqCon) || eqCon.__CONSTAG__ != 2) return HsFalse();"
    , "            xs = xsCon.Vals[1].ENTER;"
    , "            ys = ysCon.Vals[1].ENTER;"
    , "        }"
    , "        return xs is CON xsNil && xsNil.__CONSTAG__ == 1 && ys is CON ysNil && ysNil.__CONSTAG__ == 1 ? HsTrue() : HsFalse();"
    , "    });"
    , "    CLOSURE neFn = new FUN(CLOSURE.EMPTY, 2, (fv, args) =>"
    , "    {"
    , "        CLOSURE r = STG.APPLY(eqFn, new CLOSURE[] { args[0], args[1] });"
    , "        return r.ENTER is CON con && con.__CONSTAG__ == 2 ? HsFalse() : HsTrue();"
    , "    });"
    , "    return new CON(1, new CLOSURE[] { eqFn, neFn });"
    , "}"
    , "private static CLOSURE TcStub(string name) => new THUNK(CLOSURE.EMPTY, fv => { throw new Exception(\"ghc-prim stub: \" + name + \" not implemented\"); });"
    , "private static CLOSURE FnStub(string name, int arity) => new FUN(CLOSURE.EMPTY, arity, (fv, args) => { throw new Exception(\"ghc-prim stub: \" + name + \" not implemented\"); });"
    ]

csharpStubDecls :: [(String, String)]
csharpStubDecls =
    concat
        [ map (uncurry csharpCon)
            [ ("GHCDotTypesDotLT", 1), ("GHCDotTypesDotEQ", 2), ("GHCDotTypesDotGT", 3)
            , ("GHCDotTypesDotLifted", 1), ("GHCDotTypesDotUnlifted", 2)
            , ("GHCDotTypesDotDoubleElemRep", 1), ("GHCDotTypesDotInt8ElemRep", 1)
            , ("GHCDotTypesDotVec2", 1), ("GHCDotTypesDotVec64", 1)
            ]
        , [ csharpSelector "GHCDotClassesDotEqEq" 0
          , csharpSelector "GHCDotClassesDotSlashEq" 1
          , csharpSelector "GHCDotClassesDotDLRp1Ord" 0
          , csharpSelector "GHCDotClassesDotcompare" 1
          , csharpSelector "GHCDotClassesDotLT" 2
          , csharpSelector "GHCDotClassesDotLTEq" 3
          , csharpSelector "GHCDotClassesDotGT" 4
          , csharpSelector "GHCDotClassesDotGTEq" 5
          , csharpSelector "GHCDotClassesDotmax" 6
          , csharpSelector "GHCDotClassesDotmin" 7
          , csharpPrimopFun "GHCDotClassesDotnot" "ghcNot" 1
          , csharpPrimopFun "GHCDotClassesDotAmpAmp" "ghcAndBool" 2
          , csharpPrimopFun "GHCDotClassesDotPipePipe" "ghcOrBool" 2
          , csharpFunExpr "GHCDotClassesDotLPPctPctRP" 2 "args[1]"
          , csharpFunBlock "GHCDotClassesDotdivModIntHash" 2
                [ "long a = PrimLong(args[0]);"
                , "long b = PrimLong(args[1]);"
                , "long q = (long)Math.Floor((double)a / b);"
                , "long r = ((a % b) + b) % b;"
                , "return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<long>(q), new CONPRIM<long>(r) });"
                ]
          , csharpFunExpr "GHCDotClassesDotdivInt8Hash" 2 "new CONPRIM<long>((long)Math.Floor((double)PrimLong(args[0]) / PrimLong(args[1])))"
          , csharpFunExpr "GHCDotClassesDotmodInt8Hash" 2 "new CONPRIM<long>(((PrimLong(args[0]) % PrimLong(args[1])) + PrimLong(args[1])) % PrimLong(args[1]))"
          , csharpAlias "GHCDotClassesDotdivInt16Hash" "GHCDotClassesDotdivInt8Hash"
          , csharpAlias "GHCDotClassesDotmodInt16Hash" "GHCDotClassesDotmodInt8Hash"
          , csharpAlias "GHCDotClassesDotdivInt32Hash" "GHCDotClassesDotdivInt8Hash"
          , csharpAlias "GHCDotClassesDotmodInt32Hash" "GHCDotClassesDotmodInt8Hash"
          , csharpAlias "GHCDotClassesDotdivModInt16Hash" "GHCDotClassesDotdivModIntHash"
          , csharpAlias "GHCDotClassesDotdivModInt32Hash" "GHCDotClassesDotdivModIntHash"
          , csharpAlias "GHCDotClassesDotdivModInt8Hash" "GHCDotClassesDotdivModIntHash"
          ]
        , csharpEqOrdStubs
        , [ csharpFunExpr "GHCDotMagicDotrunRWHash" 2 "STG.APPLY(args[0], new CLOSURE[] { STATE_TOKEN.Instance })"
          , csharpCon "GHCDotPrimDotproxyHash" 1
          , csharpCon "GHCDotPrimDotLPHashHashRP" 1
          , csharpFunExpr "GHCDotPrimDotExtDotgetThreadAllocationCounterHash" 1 "new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<long>(0) })"
          , csharpFunExpr "GHCDotPrimDotPtrEqDotsameMutVarHash" 2 "new CONPRIM<int>(Object.ReferenceEquals(args[0], args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotPrimDotPtrEqDotsameMVarHash" 2 "new CONPRIM<int>(Object.ReferenceEquals(args[0], args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotPrimDotPtrEqDotsameMutableArrayHash" 2 "new CONPRIM<int>(Object.ReferenceEquals(args[0], args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotPrimDotPtrEqDotsameTVarHash" 2 "new CONPRIM<int>(Object.ReferenceEquals(args[0], args[1]) ? 1 : 0)"
          , csharpPrimopFun "GHCDotPrimDotisTrueHash" "isTrueHash" 1
          , csharpFunExpr "GHCDotNumDotBigNatDotbigNatIndexHash" 2 "new CONPRIM<long>(0)"
          , csharpFunExpr "GHCDotNumDotBigNatDotunBigNat" 1 "args[0].ENTER"
          ]
        , csharpTcStubs
        , csharpIntegerNaturalStubs
        , [ csharpFunExpr "GHCDotTypesDotcoercible_sel" 1 "args[0]"
          , csharpFunExpr "GHCDotTypesDoteq_sel" 1 "args[0]"
          , csharpFunExpr "GHCDotTypesDotheq_sel" 1 "args[0]"
          ]
        ]

csharpEqOrdStubs :: [(String, String)]
csharpEqOrdStubs =
    [ csharpField "GHCDotClassesDotDLRfEqInt" "MkEqDict(EqPrim)"
    , csharpField "GHCDotClassesDotDLRfEqWord" "MkEqDict(EqPrim)"
    , csharpField "GHCDotClassesDotDLRfEqChar" "MkEqDict(EqPrim)"
    , csharpField "GHCDotClassesDotDLRfEqFloat" "MkEqDict(EqPrim)"
    , csharpField "GHCDotClassesDotDLRfEqDouble" "MkEqDict(EqPrim)"
    , csharpField "GHCDotClassesDotDLRfEqBool" "MkEqDict((a, b) => a.ENTER is CON ca && b.ENTER is CON cb && ca.__CONSTAG__ == cb.__CONSTAG__)"
    , csharpField "GHCDotClassesDotDLRfEqOrdering" "MkEqDict((a, b) => a.ENTER is CON ca && b.ENTER is CON cb && ca.__CONSTAG__ == cb.__CONSTAG__)"
    , csharpField "GHCDotClassesDotDLRfEqTyCon" "MkEqDict(EqPrim)"
    , csharpFunExpr "GHCDotClassesDotDLRfEqList" 1 "MkEqList(args[0])"
    , csharpField "GHCDotClassesDotDLRfOrdInt" "MkOrdDict(GHCDotClassesDotDLRfEqInt, ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdWord" "MkOrdDict(GHCDotClassesDotDLRfEqWord, ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdChar" "MkOrdDict(GHCDotClassesDotDLRfEqChar, ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdFloat" "MkOrdDict(GHCDotClassesDotDLRfEqFloat, ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdDouble" "MkOrdDict(GHCDotClassesDotDLRfEqDouble, ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdBool" "MkOrdDict(GHCDotClassesDotDLRfEqBool, (a, b) => ComparePrim(a, b))"
    , csharpField "GHCDotClassesDotDLRfOrdOrdering" "MkOrdDict(GHCDotClassesDotDLRfEqOrdering, (a, b) => ComparePrim(a, b))"
    , csharpField "GHCDotClassesDotDLRfOrdSolo" "MkOrdDict(MkEqDict(EqPrim), ComparePrim)"
    , csharpFunExpr "GHCDotClassesDotDLRfOrdList" 1 "MkOrdDict(STG.APPLY(GHCDotClassesDotDLRfEqList, new CLOSURE[] { STG.APPLY(GHCDotClassesDotDLRp1Ord, new CLOSURE[] { args[0] }) }), ComparePrim)"
    , csharpField "GHCDotClassesDotDLRfOrdLPRP" "MkOrdDict(MkEqDict((a, b) => true), (a, b) => 0)"
    ] ++ map (\(name, arity) -> csharpFunExpr name arity "MkOrdDict(MkEqDict(EqPrim), ComparePrim)")
        [ ("GHCDotClassesDotDLRfOrdLPComRP", 2)
        , ("GHCDotClassesDotDLRfOrdLPComComRP", 3)
        , ("GHCDotClassesDotDLRfOrdLPComComComRP", 4)
        , ("GHCDotClassesDotDLRfOrdLPComComComComRP", 5)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComRP", 6)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComRP", 7)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComRP", 8)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComRP", 9)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComRP", 10)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComComRP", 11)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComRP", 12)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComRP", 13)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComComRP", 14)
        , ("GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComComComRP", 15)
        ]

csharpTcStubs :: [(String, String)]
csharpTcStubs =
    map (\n -> csharpField ("GHCDotTypesDotDLRtc" ++ n) ("TcStub(\"GHC.Types.$tc" ++ n ++ "\")"))
        [ "Bool", "Char", "FUN", "IO", "List", "RuntimeRep", "Symbol", "TYPE"
        , "Prime__", "PrimeAddrRep", "PrimeBoxedRep", "PrimeColon", "PrimeDoubleElemRep", "PrimeDoubleRep"
        , "PrimeFloatElemRep", "PrimeFloatRep"
        , "PrimeInt8ElemRep", "PrimeInt8Rep", "PrimeInt16ElemRep", "PrimeInt16Rep"
        , "PrimeInt32ElemRep", "PrimeInt32Rep", "PrimeInt64ElemRep", "PrimeInt64Rep"
        , "PrimeIntRep", "PrimeLifted", "PrimeMany"
        , "PrimeSumRep", "PrimeTupleRep", "PrimeUnlifted"
        , "PrimeVec2", "PrimeVec4", "PrimeVec8", "PrimeVec16", "PrimeVec32", "PrimeVec64", "PrimeVecRep"
        , "PrimeWord8ElemRep", "PrimeWord8Rep", "PrimeWord16ElemRep", "PrimeWord16Rep"
        , "PrimeWord32ElemRep", "PrimeWord32Rep", "PrimeWord64ElemRep", "PrimeWord64Rep", "PrimeWordRep"
        ]
    ++ map (\(m, n) -> csharpField (m ++ "DotDLRtc" ++ n) ("TcStub(\"" ++ m ++ ".$tc" ++ n ++ "\")"))
        [ ("ControlDotExceptionDotBase", "NestedAtomically"), ("ControlDotExceptionDotBase", "NoMatchingContinuationPrompt")
        , ("ControlDotExceptionDotBase", "NoMethodError"), ("ControlDotExceptionDotBase", "NonTermination")
        , ("ControlDotExceptionDotBase", "PatternMatchFail"), ("ControlDotExceptionDotBase", "RecConError")
        , ("ControlDotExceptionDotBase", "RecSelError"), ("ControlDotExceptionDotBase", "RecUpdError")
        , ("ControlDotExceptionDotBase", "TypeError")
        , ("DataDotDynamic", "Dynamic")
        , ("GHCDotBase", "Void")
        , ("GHCDotException", "ErrorCall")
        , ("GHCDotExceptionDotType", "ArithException"), ("GHCDotExceptionDotType", "SomeException")
        , ("GHCDotIODotException", "AllocationLimitExceeded"), ("GHCDotIODotException", "ArrayException")
        , ("GHCDotIODotException", "AssertionFailed"), ("GHCDotIODotException", "AsyncException")
        , ("GHCDotIODotException", "BlockedIndefinitelyOnMVar"), ("GHCDotIODotException", "BlockedIndefinitelyOnSTM")
        , ("GHCDotIODotException", "CompactionFailed"), ("GHCDotIODotException", "Deadlock")
        , ("GHCDotIODotException", "ExitCode"), ("GHCDotIODotException", "FixIOException")
        , ("GHCDotIODotException", "IOException"), ("GHCDotIODotException", "SomeAsyncException")
        , ("GHCDotIODotFD", "FD")
        , ("GHCDotIODotHandleDotLockDotCommon", "FileLockingNotSupported")
        , ("GHCDotTupleDotPrim", "LPRP")
        , ("GHCDotNumDotNatural", "Natural")
        ]

csharpIntegerNaturalStubs :: [(String, String)]
csharpIntegerNaturalStubs =
    let intBin2 = [ "integerAdd", "integerSub", "integerMul", "integerQuot", "integerRem"
                  , "integerDiv", "integerMod", "integerAnd", "integerOr", "integerXor"
                  , "integerShiftL", "integerShiftR" ]
        intUn1 = [ "integerNegate", "integerAbs", "integerSignum", "integerFromInt", "integerToInt" ]
        intCmp2 = [ "integerEq", "integerNe", "integerLt", "integerLe", "integerGt", "integerGe", "integerCompare" ]
        natBin2 = [ "naturalAdd", "naturalSub", "naturalMul", "naturalQuot", "naturalRem"
                  , "naturalEq", "naturalNe", "naturalLt", "naturalLe", "naturalGt", "naturalGe", "naturalCompare" ]
        natUn1 = [ "naturalFromInt", "naturalToInt" ]
    in concat
        [ map (\n -> csharpPrimopFun ("GHCDotNumDotIntegerDot" ++ n) n 2) intBin2
        , map (\n -> csharpPrimopFun ("GHCDotNumDotIntegerDot" ++ n) n 1) intUn1
        , map (\n -> csharpPrimopFun ("GHCDotNumDotIntegerDot" ++ n) n 2) intCmp2
        , [ csharpPrimopFun "GHCDotNumDotIntegerDotintegerFromIntHash" "integerFromIntHash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToIntHash" "integerToIntHash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerEncodeDoubleHash" "integerEncodeDoubleHash" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerDecodeDoubleHash" "integerDecodeDoubleHash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToDoubleHash" "integerToDoubleHash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerEncodeFloatHash" "integerEncodeFloatHash" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToFloatHash" "integerToFloatHash" 1
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerComplement" 1 "new CONPRIM<long>(~PrimLong(args[0]))"
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerBitHash" "integerBitHash" 1
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerTestBitHash" 2 "new CONPRIM<int>(((PrimLong(args[0]) >> (int)PrimLong(args[1])) & 1) != 0 ? 1 : 0)"
          , csharpField "GHCDotNumDotIntegerDotintegerZero" "new CONPRIM<long>(0)"
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToNatural" "integerToNatural" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToNaturalClamp" "integerToNatural" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerToNaturalThrow" "integerToNatural" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerFromNatural" "naturalToInteger" 1
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerFromWordHash" 1 "new CONPRIM<long>(Math.Abs(PrimLong(args[0])))"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerFromWord64Hash" 1 "new CONPRIM<long>(Math.Abs(PrimLong(args[0])))"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerToWordHash" 1 "new CONPRIM<long>(PrimLong(args[0]))"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerToWord64Hash" 1 "new CONPRIM<long>(PrimLong(args[0]))"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerEqHash" 2 "new CONPRIM<int>(PrimLong(args[0]) == PrimLong(args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerNeHash" 2 "new CONPRIM<int>(PrimLong(args[0]) != PrimLong(args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerLtHash" 2 "new CONPRIM<int>(PrimLong(args[0]) < PrimLong(args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerLeHash" 2 "new CONPRIM<int>(PrimLong(args[0]) <= PrimLong(args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerGtHash" 2 "new CONPRIM<int>(PrimLong(args[0]) > PrimLong(args[1]) ? 1 : 0)"
          , csharpFunExpr "GHCDotNumDotIntegerDotintegerGeHash" 2 "new CONPRIM<int>(PrimLong(args[0]) >= PrimLong(args[1]) ? 1 : 0)"
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerShiftLHash" "integerShiftL" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerShiftRHash" "integerShiftR" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerQuotRemHash" "integerQuotRemHash" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerDivModHash" "integerDivModHash" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerTestBit" "integerTestBit" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerLog2Hash" "integerLog2Hash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerLogBaseHash" "integerLogBaseHash" 2
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerIsPowerOf2Hash" "integerIsPowerOf2Hash" 1
          , csharpPrimopFun "GHCDotNumDotIntegerDotintegerPopCountHash" "integerPopCountHash" 1
          , csharpField "GHCDotNumDotIntegerDotDLRfEqInteger" "MkEqDict(EqPrim)"
          , csharpField "GHCDotNumDotIntegerDotDLRfOrdInteger" "MkOrdDict(GHCDotNumDotIntegerDotDLRfEqInteger, ComparePrim)"
          ]
        , map (\n -> csharpPrimopFun ("GHCDotNumDotNaturalDot" ++ n) n 2) natBin2
        , map (\n -> csharpPrimopFun ("GHCDotNumDotNaturalDot" ++ n) n 1) natUn1
        , [ csharpPrimopFun "GHCDotNumDotNaturalDotnaturalToWordHash" "naturalToWordHash" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalFromWord" "naturalFromWordHash" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalFromWordHash" "naturalFromWordHash" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalFromWordList" "naturalFromWordList" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalToInteger" "naturalToInteger" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalAnd" "naturalAnd" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalBitHash" "integerBitHash" 1
          , csharpFunExpr "GHCDotNumDotNaturalDotnaturalCheck" 1 "args[0].ENTER"
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalClearBit" "naturalClearBit" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalComplementBit" "naturalComplementBit" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalGcd" "naturalGcd" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalLcm" "naturalLcm" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalNegate" "naturalNegate" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalOr" "naturalOr" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalPopCount" "naturalPopCount" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalPopCountHash" "naturalPopCountHash" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalPowMod" "naturalPowMod" 3
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalQuotRem" "naturalQuotRem" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalSetBit" "naturalSetBit" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalShiftL" "naturalShiftL" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalShiftR" "naturalShiftR" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalSignum" "naturalSignum" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalTestBit" "naturalTestBit" 2
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalToWord" "naturalToWord" 1
          , csharpPrimopFun "GHCDotNumDotNaturalDotnaturalXor" "naturalXor" 2
          , csharpField "GHCDotNumDotNaturalDotnaturalZero" "new CONPRIM<long>(0)"
          , csharpFunExpr "GHCDotNumDotNaturalDotnaturalIsPowerOf2Hash" 1 "new CONPRIM<int>(PrimLong(args[0]) > 0 && (PrimLong(args[0]) & (PrimLong(args[0]) - 1)) == 0 ? 1 : 0)"
          , csharpField "GHCDotNumDotNaturalDotnaturalLog2Hash" "FnStub(\"naturalLog2#\", 1)"
          , csharpField "GHCDotNumDotNaturalDotnaturalLogBaseHash" "FnStub(\"naturalLogBase#\", 2)"
          , csharpField "GHCDotNumDotNaturalDotnaturalLogBaseWordHash" "FnStub(\"naturalLogBaseWord#\", 2)"
          , csharpField "GHCDotNumDotNaturalDotnaturalSizeInBaseHash" "FnStub(\"naturalSizeInBase#\", 2)"
          , csharpField "GHCDotNumDotNaturalDotnaturalSubThrow" "new FUN(CLOSURE.EMPTY, 2, (fv, args) => PRIMOPS.naturalSub(args[0], args[1]))"
          , csharpField "GHCDotNumDotNaturalDotnaturalSubUnsafe" "new FUN(CLOSURE.EMPTY, 2, (fv, args) => PRIMOPS.naturalSub(args[0], args[1]))"
          , csharpField "GHCDotNumDotNaturalDotnaturalToAddr" "FnStub(\"naturalToAddr\", 3)"
          , csharpField "GHCDotNumDotNaturalDotDLRfEqNatural" "MkEqDict(EqPrim)"
          , csharpField "GHCDotNumDotNaturalDotDLRfOrdNatural" "MkOrdDict(GHCDotNumDotNaturalDotDLRfEqNatural, ComparePrim)"
          ]
        ]

-- | Generate code for a primitive boxing constructor (I#, C#, etc.)
-- If the single arg is a literal, wrap in new CONPRIM<T>(rawValue).
-- If the single arg is a variable, it's already a CONPRIM<T> CLOSURE — just pass through.
primBoxArg :: String -> [StgArg] -> SM String
primBoxArg "int" [StgLitArg (LitNumber LitNumInt n)] = pure (boxedIntLiteral n)
primBoxArg "uint" [StgLitArg (LitNumber LitNumWord n)] = pure (boxedWordLiteral n)
primBoxArg csType [StgLitArg lit] = pure ("new CONPRIM<" ++ csType ++ ">(" ++ lit2CSharpRaw lit ++ ")")
primBoxArg _csType [StgVarArg x] = lookupFreeVar (showGhc x) -- already a CONPRIM, just use it
primBoxArg csType args = do
    -- Fallback for unexpected multi-arg case
    s <- primArgs2CSharpLookup args
    pure ("new CONPRIM<" ++ csType ++ ">(" ++ s ++ ")")

-- | Check if a constructor name is a known primitive boxing constructor.
-- Returns the C# type if so.
primBoxType :: String -> Maybe String
primBoxType "I#" = Just "int"
primBoxType "C#" = Just "char"
primBoxType "D#" = Just "double"
primBoxType "F#" = Just "float"
primBoxType "W#" = Just "uint"
primBoxType _    = Nothing

-- MAIN FUNCTION: compiles STG program to C# program
stgToText :: [CgStgTopBinding] -> TextProgram
stgToText stgp = evalState (mapM toCSharp (stgToIR stgp)) initialCompilerState

-- | Compile STG program + additional synthetic IR to C# program
stgToTextWithIR :: [CgStgTopBinding] -> IRProgram -> TextProgram
stgToTextWithIR stgp extraIR = evalState (mapM toCSharp (stgToIR stgp ++ extraIR)) initialCompilerState

-- | Compile IR program directly to C# text (post-DCE entry point)
irToText :: IRProgram -> TextProgram
irToText ir = evalState (mapM toCSharp ir) initialCompilerState

-- converting illegal function names to proper c#
funChar2String :: Char -> String
funChar2String '+' = "Plus"
funChar2String '-' = "Minus"
funChar2String '*' = "Star"
funChar2String '=' = "Eq"
funChar2String '>' = "GT"
funChar2String '<' = "LT"
funChar2String '.' = "Dot"
funChar2String ':' = "Colon"
funChar2String '$' = "DLR"
funChar2String '#' = "Hash"
funChar2String '&' = "Amp"
funChar2String '|' = "Pipe"
funChar2String '^' = "Caret"
funChar2String '!' = "Bang"
funChar2String '~' = "Tilde"
funChar2String '/' = "Slash"
funChar2String '%' = "Pct"
funChar2String '@' = "At"
funChar2String '?' = "Ques"
funChar2String '\\' = "Bslash"
funChar2String '(' = "LP"
funChar2String ')' = "RP"
funChar2String ',' = "Com"
funChar2String ' ' = "_"
funChar2String '{' = "LB"
funChar2String '}' = "RB"
funChar2String ';' = "Semi"
funChar2String '[' = "_"
funChar2String ']' = "_"
funChar2String '\'' = "Prime"
funChar2String c
  | c >= 'a' && c <= 'z' = [c]
  | c >= 'A' && c <= 'Z' = [c]
  | c >= '0' && c <= '9' = [c]
  | c == '_' = [c]
  | otherwise = "U" ++ show (fromEnum c)

-- | Convert a string with illegal C# characters to a valid C# identifier.
-- Also escapes C# reserved keywords with @-prefix.
funString2String :: String -> String
funString2String s = escapeCSharpKeyword $ foldl fn "" s
        where fn acc c = acc ++ funChar2String c

-- | C# reserved keywords that need @-prefix when used as identifiers
csharpKeywords :: [String]
csharpKeywords = ["abstract","as","base","bool","break","byte","case","catch","char",
    "checked","class","const","continue","decimal","default","delegate","do","double",
    "else","enum","event","explicit","extern","false","finally","fixed","float","for",
    "foreach","goto","if","implicit","in","int","interface","internal","is","lock",
    "long","namespace","new","null","object","operator","out","override","params",
    "private","protected","public","readonly","ref","return","sbyte","sealed","short",
    "sizeof","stackalloc","static","string","struct","switch","this","throw","true",
    "try","typeof","uint","ulong","unchecked","unsafe","ushort","using","virtual",
    "void","volatile","while"]

escapeCSharpKeyword :: String -> String
escapeCSharpKeyword s
    | s `elem` csharpKeywords = "@" ++ s
    | otherwise = s

-- Type-aware literal conversion: wraps GHC literals in appropriate CONPRIM<T>
lit2CSharp :: Literal -> String
lit2CSharp (LitChar c) = "new CONPRIM<char>(" ++ csharpCharLiteral c ++ ")"
lit2CSharp (LitNumber LitNumInt n) = boxedIntLiteral n
lit2CSharp (LitNumber LitNumInt64 n) = "new CONPRIM<long>(" ++ csharpLongLiteral n ++ ")"
lit2CSharp (LitNumber LitNumWord n) = boxedWordLiteral n
lit2CSharp (LitNumber LitNumWord64 n) = "new CONPRIM<ulong>(" ++ csharpULongLiteral n ++ ")"
lit2CSharp (LitFloat r) = "new CONPRIM<float>(" ++ show (fromRational r :: Double) ++ "f)"
lit2CSharp (LitDouble r) = "new CONPRIM<double>(" ++ show (fromRational r :: Double) ++ "d)"
-- LitString is Addr#. In ordinary CLOSURE positions we model it as a
-- Haskell [Char]; raw primop positions use lit2CSharpRaw.
lit2CSharp (LitString bs) = "PRIMOPS.unpackCStringHash(\"" ++ escapeCSharpString (BS.unpack bs) ++ "\")"
lit2CSharp (LitNullAddr) = "null"
lit2CSharp l = "/* unknown literal: " ++ showGhc l ++ " */ null"
