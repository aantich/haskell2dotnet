{-# LANGUAGE ScopedTypeVariables, StandaloneDeriving, RecordWildCards, DataKinds #-}
{-
  JavaScript Backend for hsdotnet compiler.
  Generates ES module JavaScript from IRObj/IRExpr IR.
  Pipeline: STG → IR (Compiler.hs) → JS text (this file) → .mjs → Node.js / browser
-}

module JSGen (stgToJS, stgToJSWithIR, irToJS, generateJSFile) where

import Compiler
import GHC.Stg.Syntax
import GHC.Core (AltCon(..))
import GHC.Types.Var
import GHC.Core.DataCon
import GHC.Types.Literal
import GHC.Types.RepType (PrimRep(..))
import qualified Data.ByteString.Char8 as BS

import Data.List (isPrefixOf, isInfixOf)
import Data.List.Index (imapM, ifind)
import Data.Foldable (foldlM)
import Control.Monad (foldM)
import Control.Monad.State
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

------------------------------------------------------------------------
-- Inline JS Primop Types
------------------------------------------------------------------------

data JSInlinePrimop
    = JSBinaryOp String        -- "+", "-", "&", "|"
    | JSBinaryCmp String        -- "===", ">", "<", ">=", "<=", "!=="
    | JSUnaryOp String          -- "-", "~"
    | JSMathFn String           -- Math.fn(a)
    | JSMathFn2 String          -- Math.fn(a, b)
    | JSConv String             -- Math.trunc, Math.fround, or identity ""
    | JSShift String            -- "<<", ">>", ">>>"
    | JSWordBinOp String        -- like BinaryOp but >>> 0 on result
    | JSWordCmp String          -- unsigned comparison using >>> 0
    | JSFloatBinOp String       -- BinaryOp wrapped in Math.fround
    | JSNarrow String           -- narrowing expression template (e.g., "(x << 24) >> 24")
    | JSNotInlinable

jsInlinePrimopMap :: Map String JSInlinePrimop
jsInlinePrimopMap = Map.fromList
    -- Int# arithmetic
    [ ("PlusHash",       JSBinaryOp "+")
    , ("MinusHash",      JSBinaryOp "-")
    , ("StarHash",       JSBinaryOp "*")
    -- Int# comparisons
    , ("EqEqHash",       JSBinaryCmp "===")
    , ("SlashEqHash",    JSBinaryCmp "!==")
    , ("GTHash",         JSBinaryCmp ">")
    , ("GTEqHash",       JSBinaryCmp ">=")
    , ("LTHash",         JSBinaryCmp "<")
    , ("LTEqHash",       JSBinaryCmp "<=")
    , ("negateIntHash",  JSUnaryOp "-")
    -- Double# arithmetic
    , ("PlusHashHash",   JSBinaryOp "+")
    , ("MinusHashHash",  JSBinaryOp "-")
    , ("StarHashHash",   JSBinaryOp "*")
    , ("SlashHashHash",  JSBinaryOp "/")
    -- Double# comparisons
    , ("EqEqHashHash",   JSBinaryCmp "===")
    , ("SlashEqHashHash", JSBinaryCmp "!==")
    , ("GTHashHash",     JSBinaryCmp ">")
    , ("GTEqHashHash",   JSBinaryCmp ">=")
    , ("LTHashHash",     JSBinaryCmp "<")
    , ("LTEqHashHash",   JSBinaryCmp "<=")
    -- Double# math
    , ("negateDoubleHash", JSUnaryOp "-")
    , ("fabsDoubleHash", JSMathFn "abs")
    , ("expDoubleHash",  JSMathFn "exp")
    , ("logDoubleHash",  JSMathFn "log")
    , ("sqrtDoubleHash", JSMathFn "sqrt")
    , ("sinDoubleHash",  JSMathFn "sin")
    , ("cosDoubleHash",  JSMathFn "cos")
    , ("tanDoubleHash",  JSMathFn "tan")
    , ("asinDoubleHash", JSMathFn "asin")
    , ("acosDoubleHash", JSMathFn "acos")
    , ("atanDoubleHash", JSMathFn "atan")
    , ("StarStarHashHash", JSMathFn2 "pow")
    -- Word# arithmetic
    , ("plusWordHash",   JSWordBinOp "+")
    , ("minusWordHash",  JSWordBinOp "-")
    , ("timesWordHash",  JSWordBinOp "*")
    -- Word# comparisons (use >>> 0 for unsigned)
    , ("gtWordHash",     JSWordCmp ">")
    , ("geWordHash",     JSWordCmp ">=")
    , ("eqWordHash",     JSWordCmp "===")
    , ("neWordHash",     JSWordCmp "!==")
    , ("ltWordHash",     JSWordCmp "<")
    , ("leWordHash",     JSWordCmp "<=")
    -- Bitwise Int#
    , ("andIHash",       JSBinaryOp "&")
    , ("orIHash",        JSBinaryOp "|")
    , ("xorIHash",       JSBinaryOp "^")
    , ("notIHash",       JSUnaryOp "~")
    -- Bitwise Word#
    , ("andHash",        JSWordBinOp "&")
    , ("orHash",         JSWordBinOp "|")
    , ("xorHash",        JSWordBinOp "^")
    , ("notHash",        JSUnaryOp "~")  -- result is ~x >>> 0 handled separately
    -- Shifts (Int#)
    , ("uncheckedIShiftLHash",  JSShift "<<")
    , ("uncheckedIShiftRAHash", JSShift ">>")
    , ("uncheckedIShiftRLHash", JSShift ">>>")
    -- Shifts (Word#)
    , ("uncheckedShiftLHash",   JSShift "<<")
    , ("uncheckedShiftRLHash",  JSShift ">>>")
    -- Char# comparisons
    , ("gtCharHash",     JSBinaryCmp ">")
    , ("geCharHash",     JSBinaryCmp ">=")
    , ("eqCharHash",     JSBinaryCmp "===")
    , ("neCharHash",     JSBinaryCmp "!==")
    , ("ltCharHash",     JSBinaryCmp "<")
    , ("leCharHash",     JSBinaryCmp "<=")
    -- Char# conversions
    , ("ordHash",        JSNotInlinable)  -- complex: typeof check
    , ("chrHash",        JSNotInlinable)  -- String.fromCharCode
    -- Float# arithmetic
    , ("plusFloatHash",    JSFloatBinOp "+")
    , ("minusFloatHash",   JSFloatBinOp "-")
    , ("timesFloatHash",   JSFloatBinOp "*")
    , ("divideFloatHash",  JSFloatBinOp "/")
    , ("negateFloatHash",  JSUnaryOp "-")  -- wrapped in fround
    , ("fabsFloatHash",    JSMathFn "abs")
    -- Float# comparisons
    , ("gtFloatHash",     JSBinaryCmp ">")
    , ("geFloatHash",     JSBinaryCmp ">=")
    , ("eqFloatHash",     JSBinaryCmp "===")
    , ("neFloatHash",     JSBinaryCmp "!==")
    , ("ltFloatHash",     JSBinaryCmp "<")
    , ("leFloatHash",     JSBinaryCmp "<=")
    -- Conversions
    , ("int2DoubleHash",   JSConv "")
    , ("double2IntHash",   JSConv "Math.trunc")
    , ("int2FloatHash",    JSConv "Math.fround")
    , ("float2IntHash",    JSConv "Math.trunc")
    , ("float2DoubleHash", JSConv "")
    , ("double2FloatHash", JSConv "Math.fround")
    , ("int2WordHash",     JSConv "")  -- >>> 0 semantics
    , ("word2IntHash",     JSConv "")  -- | 0 semantics
    -- Narrowing
    , ("narrow8IntHash",   JSNarrow "((X << 24) >> 24)")
    , ("narrow16IntHash",  JSNarrow "((X << 16) >> 16)")
    , ("narrow32IntHash",  JSNarrow "(X | 0)")
    , ("narrow8WordHash",  JSNarrow "(X & 0xFF)")
    , ("narrow16WordHash", JSNarrow "(X & 0xFFFF)")
    , ("narrow32WordHash", JSNarrow "(X >>> 0)")
    ]

-- | Generate inline JS for a primop
emitJSInlinePrimop :: JSInlinePrimop -> [StgArg] -> SM (Maybe String)
emitJSInlinePrimop (JSBinaryOp op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM(" ++ aCode ++ ".ENTER.Val " ++ op ++ " " ++ bCode ++ ".ENTER.Val)"
emitJSInlinePrimop (JSBinaryCmp op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM(" ++ aCode ++ ".ENTER.Val " ++ op ++ " " ++ bCode ++ ".ENTER.Val ? 1 : 0)"
emitJSInlinePrimop (JSUnaryOp op) [a] = do
    aCode <- convertStgArgJS a
    return $ Just $ "new CONPRIM(" ++ op ++ aCode ++ ".ENTER.Val)"
emitJSInlinePrimop (JSMathFn fn) [a] = do
    aCode <- convertStgArgJS a
    return $ Just $ "new CONPRIM(Math." ++ fn ++ "(" ++ aCode ++ ".ENTER.Val))"
emitJSInlinePrimop (JSMathFn2 fn) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM(Math." ++ fn ++ "(" ++ aCode ++ ".ENTER.Val, " ++ bCode ++ ".ENTER.Val))"
emitJSInlinePrimop (JSConv "") [a] = do
    aCode <- convertStgArgJS a
    return $ Just $ "new CONPRIM(" ++ aCode ++ ".ENTER.Val)"
emitJSInlinePrimop (JSConv fn) [a] = do
    aCode <- convertStgArgJS a
    return $ Just $ "new CONPRIM(" ++ fn ++ "(" ++ aCode ++ ".ENTER.Val))"
emitJSInlinePrimop (JSShift op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM(" ++ aCode ++ ".ENTER.Val " ++ op ++ " " ++ bCode ++ ".ENTER.Val)"
emitJSInlinePrimop (JSWordBinOp op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM((" ++ aCode ++ ".ENTER.Val " ++ op ++ " " ++ bCode ++ ".ENTER.Val) >>> 0)"
emitJSInlinePrimop (JSWordCmp op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM((" ++ aCode ++ ".ENTER.Val >>> 0) " ++ op ++ " (" ++ bCode ++ ".ENTER.Val >>> 0) ? 1 : 0)"
emitJSInlinePrimop (JSFloatBinOp op) [a, b] = do
    aCode <- convertStgArgJS a
    bCode <- convertStgArgJS b
    return $ Just $ "new CONPRIM(Math.fround(" ++ aCode ++ ".ENTER.Val " ++ op ++ " " ++ bCode ++ ".ENTER.Val))"
emitJSInlinePrimop (JSNarrow template) [a] = do
    aCode <- convertStgArgJS a
    let expr = replaceX template (aCode ++ ".ENTER.Val")
    return $ Just $ "new CONPRIM(" ++ expr ++ ")"
  where
    replaceX [] _ = []
    replaceX ('X':cs) val = val ++ replaceX cs val
    replaceX (c:cs) val = c : replaceX cs val
emitJSInlinePrimop JSNotInlinable _ = return Nothing
emitJSInlinePrimop _ _ = return Nothing  -- arity mismatch

------------------------------------------------------------------------
-- JSable typeclass — mirrors CSharpable
------------------------------------------------------------------------

class JSable a where
    toJS :: a -> SM String

instance JSable a => JSable (Maybe a) where
    toJS Nothing = return ""
    toJS (Just x) = toJS x

------------------------------------------------------------------------
-- IRObj → JS
------------------------------------------------------------------------

instance JSable IRObj where
    toJS (STRINGLIT v bs) = do
        ins <- checkTopLevel >>= pure . not
        let prefix = if ins then "let " else ""
        stab (prefix ++ funString2JS v ++ " = PRIMOPS.unpackCStringHash(\"" ++ escapeJSString (BS.unpack bs) ++ "\");\n")
    toJS (CON v n1 tag ar) = do
        ins <- checkTopLevel >>= pure . not
        let prefix = if ins then "let " else ""
        let vn = funString2JS v
        case primBoxTypeJS n1 of
            Just _ -> do
                s1 <- primBoxArgJS ar
                stab (prefix ++ vn ++ " = " ++ s1 ++ "; /* " ++ funString2JS n1 ++ " */\n")
            Nothing -> do
                s1 <- conArgs2JSLookup ar
                stab (prefix ++ vn ++ " = new CON(" ++ show tag ++ ", " ++ s1 ++ "); /* " ++ funString2JS n1 ++ " */\n")
    toJS e@(FUN n fv ar c) = genJSClosure n fv ar c "FUN"
    toJS e@(ONCE n fv ar c) = genJSClosure n fv ar c "THUNK"
    toJS e@(THUNK n fv ar c) = genJSClosure n fv ar c "THUNK"
    toJS (SELECTOR n idx) = do
        let n' = funString2JS n
        stab (n' ++ " = new FUN([], 1, (__freeVars, __args) => {\n"
            ++ "    return __args[0].ENTER.Vals[" ++ show idx ++ "];\n"
            ++ "});\n")
    toJS (CONWRAPPER n tag arity) = do
        let n' = funString2JS n
        if arity == 0
            then stab (n' ++ " = new CON(" ++ show tag ++ ", []);\n")
            else stab (n' ++ " = new FUN([], " ++ show arity ++ ", (__freeVars, __args) => {\n"
                ++ "    return new CON(" ++ show tag ++ ", [...__args]);\n"
                ++ "});\n")

-- | Generate a JS closure (FUN or THUNK)
genJSClosure :: IdName -> Args -> Args -> IRExpr -> String -> SM String
genJSClosure n fv ar c con = genJSClosureWithReturn n fv ar c con (not $ isACaseOrLet c)

genJSClosureWithReturn :: IdName -> Args -> Args -> IRExpr -> String -> Bool -> SM String
genJSClosureWithReturn n fv ar c con addRet = genJSClosureFull True n fv ar c con addRet

genJSClosureFull :: Bool -> IdName -> Args -> Args -> IRExpr -> String -> Bool -> SM String
genJSClosureFull addVar n fv ar c con addRet = do
    ins <- checkTopLevel >>= pure . not
    s0 <- varargs2JSLookup fv
    let prefix = if addVar && ins then "let " else ""
    let n' = funString2JS n
    let isFun = con == "FUN"
    let arityStr = show (length ar)
    -- Unique freeVars variable name
    fvName <- if null fv then return "__freeVars" else freshFreeVarsName
    fvDecl <- if null fv then return ""
              else stab ("let " ++ fvName ++ " = " ++ s0 ++ ";\n")
    let fvRef = if null fv then "CLOSURE.EMPTY" else fvName
    -- FUN: new FUN(fvRef, arity, (__freeVars, __args) => { ... })
    -- THUNK: new THUNK(fvRef, (__freeVars) => { ... })
    let ctorOpen = if isFun
            then prefix ++ n' ++ " = new FUN(" ++ fvRef ++ ", " ++ arityStr ++ ", (__freeVars, __args)"
            else prefix ++ n' ++ " = new THUNK(" ++ fvRef ++ ", (__freeVars)"
    s1 <- stab (ctorOpen ++ " => {\n")
    incTab
    -- For FUN: unpack __args into named local variables
    argUnpack <- if isFun
        then do
            let names = map (funString2JS . var2IdName) ar
                -- Deduplicate: for void-rep args that share a name, skip all but the first
                deduped = dedup [] names (zip [0..] ar)
            fmap concat $ mapM (\(i, v, _) -> stab ("let " ++ funString2JS (var2IdName v) ++ " = __args[" ++ show i ++ "];\n")) deduped
        else return ""
    -- Inside the lambda, freeVars are accessed via __freeVars[i]
    s2 <- withFreeVars "__freeVars" fv (toJS c)
    if addRet then do
        r1 <- stab "return "
        decTab
        s3 <- stab "});\n"
        return (fvDecl ++ s1 ++ argUnpack ++ r1 ++ s2 ++ ";\n" ++ s3)
    else do
        decTab
        s3 <- stab "});\n"
        return (fvDecl ++ s1 ++ argUnpack ++ s2 ++ "\n" ++ s3)

------------------------------------------------------------------------
-- IRExpr → JS
------------------------------------------------------------------------

instance JSable IRExpr where
    toJS (RAWSTG e) = return $ "/* [NOT IMPLEMENTED] " ++ showGhc e ++ " */ null"
    toJS (VAR v) = lookupFreeVarJS v
    toJS (LITERAL l) = return $ lit2JS l
    toJS (FUNCALL n1 args) = do
        case jsKnownFunction n1 of
            Just (primop, arity) | length args == arity -> do
                s <- args2JSLookup args
                pure (primop ++ s)
            _ -> do
                fn <- lookupFreeVarJS n1
                s <- conArgs2JSLookup args
                pure ("STG.APPLY(" ++ fn ++ ", " ++ s ++ ")")
    toJS (CONCALL n1 tag args) = do
        let n = funString2JS n1
        case primBoxTypeJS n1 of
            Just _ -> do
                s <- primBoxArgJS args
                pure (s ++ " /* " ++ n ++ " */")
            Nothing -> do
                s <- conArgs2JSLookup args
                pure ("new CON(" ++ show tag ++ ", " ++ s ++ ") /* " ++ n ++ " */")
    toJS (PRIMOP n1 args) = do
        let method = funString2JS n1
        case Map.lookup method jsInlinePrimopMap of
            Just iprim -> do
                result <- emitJSInlinePrimop iprim args
                case result of
                    Just code -> pure $ "/* inline: " ++ method ++ " */ " ++ code
                    Nothing -> fallbackJS method
            Nothing -> fallbackJS method
      where
        fallbackJS m = args2JSLookup args >>= \s -> pure ("PRIMOPS." ++ m ++ s)
    toJS (PRIMCALL n1 args) = args2JSLookup args >>= \s -> pure ("/* [PRIMCALL] */ PRIMOPS." ++ n ++ s) where n = funString2JS n1
    toJS (FOREIGNCALL n1 args) = do
        s <- args2JSLookup args
        let n = funString2JS n1
        case jsKnownForeignCall n of
            Just gen -> pure (gen s)
            Nothing  -> pure ("/* [FOREIGN] " ++ n ++ " */ null")
    toJS (UNBOXED_TUPLE args) = do
        s <- conArgs2JSLookup args
        pure ("new UNBOXED_TUPLE(" ++ s ++ ")")
    -- let binding
    toJS (LET o e) = do
        s2 <- toJS o
        s1 <- if isACaseOrLet e
              then toJS e >>= stab
              else toJS e >>= \x -> stab ("return " ++ x ++ ";")
        return ("\n" ++ s2 ++ s1)
    -- LETREC: forward-declare all bindings, then assign, then backpatch freeVars, then evaluate body
    toJS (LETREC bindings e) = do
        decls <- mapM jsForwardDecl bindings
        assigns <- mapM jsLetrecAssign bindings
        -- Backpatch: fix freeVar slots that captured null due to forward references
        patches <- fmap concat $ mapM (jsLetrecBackpatch letrecNames) bindings
        s1 <- if isACaseOrLet e
              then toJS e >>= stab
              else toJS e >>= \x -> stab ("return " ++ x ++ ";")
        return ("\n" ++ concat decls ++ concat assigns ++ patches ++ s1)
        where
            letrecNames = map (funString2JS . name) bindings
            jsForwardDecl obj = stab ("let " ++ funString2JS (name obj) ++ " = null;\n")
            jsLetrecAssign (CON v n1 tag ar) = case primBoxTypeJS n1 of
                Just _ -> primBoxArgJS ar >>= \s1 -> stab (funString2JS v ++ " = " ++ s1 ++ ";\n")
                Nothing -> conArgs2JSLookup ar >>= \s1 -> stab (funString2JS v ++ " = new CON(" ++ show tag ++ ", " ++ s1 ++ ");\n")
            jsLetrecAssign obj = genJSClosureFull False (name obj) (freeVars obj) (args obj) (code obj) (jsConName obj) (not $ isACaseOrLet (code obj))
            jsConName (FUN {}) = "FUN"
            jsConName (THUNK {}) = "THUNK"
            jsConName (ONCE {}) = "THUNK"
            jsConName _ = "CLOSURE"
            -- For FUN/THUNK/ONCE, patch _freeVars slots that reference other LETREC bindings
            jsLetrecBackpatch names (CON {}) = return ""
            jsLetrecBackpatch names (STRINGLIT {}) = return ""
            jsLetrecBackpatch names (SELECTOR {}) = return ""
            jsLetrecBackpatch names (CONWRAPPER {}) = return ""
            jsLetrecBackpatch names obj = do
                let n' = funString2JS (name obj)
                    fv = freeVars obj
                    patchSlots = [ (i, funString2JS (var2IdName v))
                                 | (i, v) <- zip [0..] fv
                                 , funString2JS (var2IdName v) `elem` names ]
                if null patchSlots then return ""
                else fmap concat $ mapM (\(i, vn) ->
                    stab (n' ++ "._freeVars[" ++ show i ++ "] = " ++ vn ++ ";\n")) patchSlots
    -- case: only default
    toJS (CASEDEFAULT n e re altType) = do
        s1 <- processCaseEvalJS n e
        s2 <- if isACaseOrLet re then
                    do toJS re >>= stab
              else do toJS re >>= \x -> stab ("return " ++ x ++ ";")
        return ("/* [CASEDEFAULT][" ++ showGhc altType ++ "] */"  ++ "\n" ++ s1 ++ s2)
    toJS (CASESIMPLE n e (con, bndrs, re) altType) = do
        s1 <- processCaseEvalJS n e
        s2 <- if isACaseOrLet re then
                do toJS re >>= stab
              else do toJS re >>= \x -> stab ("return " ++ x ++ ";")
        s3 <- altToPatternMatchConJS bndrs (funString2JS n) altType con >>= pure . (foldl (++) "")
        return ("/* [CASESIMPLE][" ++ showGhc altType ++ "] */" ++ (altConToCommentJS con bndrs) ++ "\n" ++ s1 ++ s3 ++ s2)
    toJS (CASE n e def cases altType) = do
        s2 <- processCaseEvalJS n e
        let switchExpr = jsCaseSwitchExpr n altType
        s6 <- stab ("switch (" ++ switchExpr ++ ") {\n")
        incTab
        s3 <- altsToJS n cases altType
        s5 <- case def of
            Nothing -> do
                s4 <- stab "default:\n"
                incTab
                throwSt <- stab "throw new Error(\"Non-exhaustive case\");\n"
                decTab
                return (s4 ++ throwSt)
            Just defExpr -> do
                s4 <- stab "default:\n"
                incTab
                defBody <- if isACaseOrLet defExpr then
                        toJS defExpr >>= stab
                    else toJS defExpr >>= \x -> stab ("return " ++ x ++ ";")
                decTab
                return (s4 ++ defBody ++ "\n")
        decTab
        s7 <- stab "}"
        return ("/* [CASE][" ++ showGhc altType ++ "] */\n" ++ s2 ++ s6 ++ s3 ++ s5 ++ s7)

------------------------------------------------------------------------
-- HELPER FUNCTIONS
------------------------------------------------------------------------

-- | JS switch expression based on AltType
jsCaseSwitchExpr :: String -> AltType -> String
jsCaseSwitchExpr n (AlgAlt _)        = funString2JS n ++ ".__CONSTAG__"
jsCaseSwitchExpr n (PrimAlt _)       = funString2JS n ++ ".Val"
jsCaseSwitchExpr n (MultiValAlt _)   = funString2JS n
jsCaseSwitchExpr n PolyAlt           = funString2JS n

-- | Case scrutinee evaluation
processCaseEvalJS :: String -> IRExpr -> SM String
processCaseEvalJS n e@(PRIMOP _ _) = toJS e >>= \x -> stab ("let " ++ funString2JS n ++ " = " ++ x ++ ";\n")
processCaseEvalJS n e
    | isACaseOrLet e = do
        x <- toJS e
        stab ("let " ++ funString2JS n ++ " = (() => {" ++ x ++ "})();\n")
    | otherwise = toJS e >>= \x -> stab ("let " ++ funString2JS n ++ " = STG.EVAL(" ++ x ++ ");\n")

-- | Pattern match destructuring for JS
altToPatternMatchJS :: [String] -> String -> AltType -> SM [String]
altToPatternMatchJS bndrs vname (AlgAlt _) = imapM (fn vname) bndrs
        where fn vn i b = stab ("let " ++ funString2JS b ++ " = " ++ vn ++ ".Vals[" ++ show i ++ "];\n")
altToPatternMatchJS bndrs vname (PrimAlt _) = return []
altToPatternMatchJS bndrs vname (MultiValAlt _) = imapM (fn vname) bndrs
        where fn vn i b = stab ("let " ++ funString2JS b ++ " = " ++ vn ++ ".Fields[" ++ show i ++ "];\n")
altToPatternMatchJS bndrs vname _ = imapM (fn vname) bndrs
        where fn vn i b = stab ("let " ++ funString2JS b ++ " = " ++ vn ++ ".Vals[" ++ show i ++ "];\n")

-- | Prim box pattern match — the scrutinee IS a CONPRIM, just alias it
altToPatternMatchPrimBoxJS :: [String] -> String -> SM [String]
altToPatternMatchPrimBoxJS [b] vname =
    sequence [stab ("let " ++ funString2JS b ++ " = " ++ vname ++ ";\n")]
altToPatternMatchPrimBoxJS bndrs vname = altToPatternMatchJS bndrs vname (AlgAlt undefined)

-- | Pattern match that checks for prim boxing constructors first
altToPatternMatchConJS :: [String] -> String -> AltType -> AltCon -> SM [String]
altToPatternMatchConJS bndrs vname altType (DataAlt dc) =
    case primBoxTypeJS (showGhc dc) of
        Just _ -> altToPatternMatchPrimBoxJS bndrs vname
        Nothing -> altToPatternMatchJS bndrs vname altType
altToPatternMatchConJS bndrs vname altType _ = altToPatternMatchJS bndrs vname altType

-- | Generate JS switch cases
altsToJS :: String -> [(AltCon, [String], IRExpr)] -> AltType -> SM String
altsToJS n alts altType = foldM (altToJS (funString2JS n) altType) "" alts

altToJS :: String -> AltType -> String -> (AltCon, [String], IRExpr) -> SM String
altToJS n altType acc (altCon, bndrs, ex) = do
    s1 <- stab (altConToJS altCon bndrs altType ++ ":\n")
    incTab
    exprRes <- if isACaseOrLet ex then
        do toJS ex >>= stab
      else do toJS ex >>= \x -> stab ("return " ++ x ++ ";")
    let s2 = exprRes ++ "\n"
    s3 <- altToPatternMatchConJS bndrs n altType altCon >>= pure . (foldl (++) "")
    decTab
    return (acc ++ s1 ++ s3 ++ s2)

-- | Convert AltCon to JS case label
altConToJS :: AltCon -> [String] -> AltType -> String
altConToJS (LitAlt lit) _ (PrimAlt _) = "case " ++ lit2JSRaw lit
altConToJS (LitAlt lit) _ _ = "case " ++ showGhc lit
altConToJS (DataAlt dc) bndrs _ = "case /* " ++ showGhc dc ++ show bndrs ++ " */ " ++ show (dataConTag dc)

-- | Comment for documentation
altConToCommentJS :: AltCon -> [String] -> String
altConToCommentJS (DataAlt dc) bndrs = "/* " ++ showGhc dc ++ show bndrs ++ " */ "
altConToCommentJS (LitAlt lit) _ = "/* " ++ showGhc lit ++ " */"

------------------------------------------------------------------------
-- Variable / argument conversion
------------------------------------------------------------------------

-- | Convert a StgArg with free var lookup (for JS)
convertStgArgJS :: StgArg -> SM String
convertStgArgJS (StgLitArg lit) = pure $ lit2JS lit
convertStgArgJS (StgVarArg x)  = case jsKnownNullaryCon (stripModulePrefix (var2IdName x)) of
    Just js -> pure js
    Nothing -> lookupFreeVarJS (var2IdName x)

-- | Known nullary constructors
jsKnownNullaryCon :: String -> Maybe String
jsKnownNullaryCon "[]"    = Just "new CON(1, CLOSURE.EMPTY) /* [] */"
jsKnownNullaryCon "True"  = Just "new CON(2, CLOSURE.EMPTY) /* True */"
jsKnownNullaryCon "False" = Just "new CON(1, CLOSURE.EMPTY) /* False */"
jsKnownNullaryCon "()"    = Just "new CON(1, CLOSURE.EMPTY) /* () */"
jsKnownNullaryCon "void#" = Just "STATE_TOKEN.Instance /* void# */"
jsKnownNullaryCon "realWorld#" = Just "STATE_TOKEN.Instance /* realWorld# */"
jsKnownNullaryCon _       = Nothing

-- | Lookup a variable, resolving to __freeVars[i] if captured
lookupFreeVarJS :: String -> SM String
lookupFreeVarJS name = do
    freeVars <- readFreeVars
    fvName <- getFreeVarsName
    let fv = ifind (\i el -> name == var2IdName el) freeVars
    return $ maybe (funString2JS name) (\(i,_) -> fvName ++ "[" ++ show i ++ "]") fv

-- | Raw arg conversion (no CONPRIM wrapping)
convertStgArgRawJS :: StgArg -> SM String
convertStgArgRawJS (StgLitArg lit) = pure $ lit2JSRaw lit
convertStgArgRawJS (StgVarArg x)  = case jsKnownNullaryCon (stripModulePrefix (var2IdName x)) of
    Just js -> pure js
    Nothing -> lookupFreeVarJS (var2IdName x)

-- | Generic arg lookup helper
jsLookupArgs :: String -> String -> String -> (a -> SM String) -> [a] -> SM String
jsLookupArgs emptyCase _open _close _convert [] = pure emptyCase
jsLookupArgs _emptyCase open close convert (x:xs) = do
    s1 <- convert x
    s2 <- foldlM fn (open ++ s1) xs
    return (s2 ++ close)
    where fn acc v = do
            s1 <- convert v
            return (acc ++ ", " ++ s1)

-- Prim box args
primArgs2JSLookup :: [StgArg] -> SM String
primArgs2JSLookup = jsLookupArgs "" "" "" convertStgArgRawJS

-- Free vars for closure construction
varargs2JSLookup :: Args -> SM String
varargs2JSLookup = jsLookupArgs "CLOSURE.EMPTY" "[" "]" (\x -> lookupFreeVarJS (var2IdName x))

-- CON constructor args
conArgs2JSLookup :: [StgArg] -> SM String
conArgs2JSLookup = jsLookupArgs "CLOSURE.EMPTY" "[" "]" convertStgArgJS

-- Function call args
args2JSLookup :: [StgArg] -> SM String
args2JSLookup = jsLookupArgs "()" "(" ")" convertStgArgJS

------------------------------------------------------------------------
-- Primitive boxing
------------------------------------------------------------------------

-- | Check if constructor is a known prim box (I#, C#, etc.)
-- JS uses a single untyped CONPRIM class
primBoxTypeJS :: String -> Maybe String
primBoxTypeJS "I#" = Just "int"
primBoxTypeJS "C#" = Just "char"
primBoxTypeJS "D#" = Just "double"
primBoxTypeJS "F#" = Just "float"
primBoxTypeJS "W#" = Just "uint"
primBoxTypeJS _    = Nothing

-- | Generate prim box argument for JS
primBoxArgJS :: [StgArg] -> SM String
primBoxArgJS [StgLitArg lit] = pure ("new CONPRIM(" ++ lit2JSRaw lit ++ ")")
primBoxArgJS [StgVarArg x] = lookupFreeVarJS (showGhc x)
primBoxArgJS args = do
    s <- primArgs2JSLookup args
    pure ("new CONPRIM(" ++ s ++ ")")

------------------------------------------------------------------------
-- knownFunction table
------------------------------------------------------------------------

-- | Known functions map — exact lookup
jsKnownFunctionMap :: Map String (String, Int)
jsKnownFunctionMap = Map.fromList
    [ ("putStrLn",           ("PRIMOPS.putStrLnHash_IO", 2))
    , ("putStr",             ("PRIMOPS.putStrHash_IO", 2))
    , ("getLine",            ("PRIMOPS.getLineHash_IO", 1))
    , ("hFlush",             ("PRIMOPS.hFlushHash_IO", 1))
    , ("unpackCString",      ("PRIMOPS.unpackCStringHash", 1))
    , ("appendString",       ("PRIMOPS.appendStringHash", 2))
    -- JS interop (added in Phase 2)
    , ("jsNew",              ("JSOPS.New", 2))
    , ("jsGet",              ("JSOPS.GetProp", 3))
    , ("jsSet",              ("JSOPS.SetProp", 4))
    , ("jsSetStr",           ("JSOPS.SetPropStr", 4))
    , ("jsSetInt",           ("JSOPS.SetPropInt", 4))
    , ("jsCall",             ("JSOPS.Call", 3))
    , ("jsCallStr",          ("JSOPS.CallStr", 4))
    , ("jsCallInt",          ("JSOPS.CallInt", 4))
    , ("jsToString",         ("JSOPS.ToString", 2))
    , ("jsOn",               ("JSOPS.Subscribe", 4))
    , ("jsGlobal'",          ("JSOPS.Global", 2))
    , ("jsCallback'",        ("JSOPS.Callback", 2))
    , ("jsGetStr",           ("JSOPS.GetPropStr", 3))
    , ("jsGetInt",           ("JSOPS.GetPropInt", 3))
    , ("jsGetBool",          ("JSOPS.GetPropBool", 3))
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

-- | Prefix fallback for GHC-suffixed names
jsKnownFunctionPrefixes :: [(String, (String, Int))]
jsKnownFunctionPrefixes =
    [ ("jsSetStr",           ("JSOPS.SetPropStr", 4))
    , ("jsSetInt",           ("JSOPS.SetPropInt", 4))
    , ("jsSet",              ("JSOPS.SetProp", 4))
    , ("jsCallStr",          ("JSOPS.CallStr", 4))
    , ("jsCallInt",          ("JSOPS.CallInt", 4))
    , ("jsCall",             ("JSOPS.Call", 3))
    , ("jsToString",         ("JSOPS.ToString", 2))
    , ("jsGetStr",           ("JSOPS.GetPropStr", 3))
    , ("jsGetInt",           ("JSOPS.GetPropInt", 3))
    , ("jsGetBool",          ("JSOPS.GetPropBool", 3))
    , ("jsGet",              ("JSOPS.GetProp", 3))
    , ("jsNew",              ("JSOPS.New", 2))
    , ("jsOn",               ("JSOPS.Subscribe", 4))
    , ("jsGlobal'",          ("JSOPS.Global", 2))
    , ("jsCallback'",        ("JSOPS.Callback", 2))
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

-- | Lookup known function (same strategy as CSharpGen)
jsKnownFunction :: String -> Maybe (String, Int)
jsKnownFunction n =
    let stripped = stripGhcSuffix (stripModulePrefix n)
    in case Map.lookup stripped jsKnownFunctionMap of
        Just x  -> Just x
        Nothing -> case filter (\(prefix, _) -> prefix `isPrefixOf` stripped) jsKnownFunctionPrefixes of
            ((_, x):_) -> Just x
            []         -> Nothing

-- | Known foreign calls for JS
jsKnownForeignCall :: String -> Maybe (String -> String)
jsKnownForeignCall "hs_free_stable_ptr" = Just $ \_ -> "/* hs_free_stable_ptr: no-op */ null"
jsKnownForeignCall "hs_free_fun_ptr"    = Just $ \_ -> "/* hs_free_fun_ptr: no-op */ null"
jsKnownForeignCall n
    | "unpackCString" `isInfixOf` n = Just $ \s -> "PRIMOPS.unpackCStringHash" ++ s
    | otherwise = Nothing

------------------------------------------------------------------------
-- Literal conversion
------------------------------------------------------------------------

-- | Type-aware literal → JS (boxed in CONPRIM)
lit2JS :: Literal -> String
lit2JS (LitChar c) = "new CONPRIM(\"" ++ escapeJSChar c ++ "\")"
lit2JS (LitNumber LitNumInt n) = "new CONPRIM(" ++ show n ++ ")"
lit2JS (LitNumber LitNumInt64 n) = "new CONPRIM(" ++ show n ++ ")"
lit2JS (LitNumber LitNumWord n) = "new CONPRIM(" ++ show n ++ ")"
lit2JS (LitNumber LitNumWord64 n) = "new CONPRIM(" ++ show n ++ ")"
lit2JS (LitFloat r) = "new CONPRIM(" ++ show (fromRational r :: Double) ++ ")"
lit2JS (LitDouble r) = "new CONPRIM(" ++ show (fromRational r :: Double) ++ ")"
-- LitString is Addr# — raw bytes, emitted as JS string
lit2JS (LitString bs) = "\"" ++ escapeJSString (BS.unpack bs) ++ "\""
lit2JS (LitNullAddr) = "null"
lit2JS l = "/* unknown literal: " ++ showGhc l ++ " */ null"

-- | Raw literal (no CONPRIM wrapping) for case labels
lit2JSRaw :: Literal -> String
lit2JSRaw (LitNumber LitNumInt n) = show n
lit2JSRaw (LitNumber LitNumInt64 n) = show n
lit2JSRaw (LitNumber LitNumWord n) = show n
lit2JSRaw (LitNumber LitNumWord64 n) = show n
lit2JSRaw (LitChar c) = "\"" ++ escapeJSChar c ++ "\""
lit2JSRaw (LitFloat r) = show (fromRational r :: Double)
lit2JSRaw (LitDouble r) = show (fromRational r :: Double)
lit2JSRaw (LitNullAddr) = "null"
lit2JSRaw l = showGhc l

-- | Deduplicate argument names — skip later args with the same name (void-rep phantom args)
dedup :: [String] -> [String] -> [(Int, a)] -> [(Int, a, String)]
dedup _ [] [] = []
dedup seen (n:ns) ((i,v):ivs)
    | n `elem` seen = dedup seen ns ivs  -- skip duplicate
    | otherwise = (i, v, n) : dedup (n:seen) ns ivs
dedup _ _ _ = []

------------------------------------------------------------------------
-- Identifier sanitization
------------------------------------------------------------------------

-- | Convert illegal chars to JS-safe identifier parts
funChar2JS :: Char -> String
funChar2JS '+' = "Plus"
funChar2JS '-' = "Minus"
funChar2JS '*' = "Star"
funChar2JS '=' = "Eq"
funChar2JS '>' = "GT"
funChar2JS '<' = "LT"
funChar2JS '.' = "Dot"
funChar2JS ':' = "Colon"
funChar2JS '$' = "DLR"
funChar2JS '#' = "Hash"
funChar2JS '&' = "Amp"
funChar2JS '|' = "Pipe"
funChar2JS '^' = "Caret"
funChar2JS '!' = "Bang"
funChar2JS '~' = "Tilde"
funChar2JS '/' = "Slash"
funChar2JS '%' = "Pct"
funChar2JS '@' = "At"
funChar2JS '?' = "Ques"
funChar2JS '\\' = "Bslash"
funChar2JS '(' = "LP"
funChar2JS ')' = "RP"
funChar2JS ',' = "Com"
funChar2JS ' ' = "_"
funChar2JS '{' = "LB"
funChar2JS '}' = "RB"
funChar2JS ';' = "Semi"
funChar2JS '[' = "_"
funChar2JS ']' = "_"
funChar2JS '\'' = "Prime"
funChar2JS c
  | c >= 'a' && c <= 'z' = [c]
  | c >= 'A' && c <= 'Z' = [c]
  | c >= '0' && c <= '9' = [c]
  | c == '_' = [c]
  | otherwise = "U" ++ show (fromEnum c)

-- | Convert a string to a valid JS identifier
funString2JS :: String -> String
funString2JS s = escapeJSKeyword $ foldl fn "" s
        where fn acc c = acc ++ funChar2JS c

-- | JS reserved words — prefix with $ to avoid conflicts
jsKeywords :: [String]
jsKeywords = ["abstract","arguments","await","boolean","break","byte","case","catch",
    "char","class","const","continue","debugger","default","delete","do","double",
    "else","enum","eval","export","extends","false","final","finally","float","for",
    "function","goto","if","implements","import","in","instanceof","int","interface",
    "let","long","native","new","null","package","private","protected","public",
    "return","short","static","super","switch","synchronized","this","throw","throws",
    "transient","true","try","typeof","undefined","var","void","volatile","while",
    "with","yield"]

escapeJSKeyword :: String -> String
escapeJSKeyword s
    | s `elem` jsKeywords = "$" ++ s
    | otherwise = s

------------------------------------------------------------------------
-- String escaping
------------------------------------------------------------------------

escapeJSString :: String -> String
escapeJSString [] = []
escapeJSString ('\\':cs) = '\\' : '\\' : escapeJSString cs
escapeJSString ('"':cs) = '\\' : '"' : escapeJSString cs
escapeJSString ('\n':cs) = '\\' : 'n' : escapeJSString cs
escapeJSString ('\r':cs) = '\\' : 'r' : escapeJSString cs
escapeJSString ('\t':cs) = '\\' : 't' : escapeJSString cs
escapeJSString ('\0':cs) = '\\' : '0' : escapeJSString cs
escapeJSString (c:cs) = c : escapeJSString cs

escapeJSChar :: Char -> String
escapeJSChar '\\' = "\\\\"
escapeJSChar '"' = "\\\""
escapeJSChar '\n' = "\\n"
escapeJSChar '\r' = "\\r"
escapeJSChar '\t' = "\\t"
escapeJSChar '\0' = "\\0"
escapeJSChar c = [c]

------------------------------------------------------------------------
-- Main entry points
------------------------------------------------------------------------

-- | Compile STG program to JS text lines
stgToJS :: [CgStgTopBinding] -> TextProgram
stgToJS stgp = evalState (mapM toJS (stgToIR stgp)) initialCompilerState

-- | Compile STG program + additional synthetic IR to JS text lines
stgToJSWithIR :: [CgStgTopBinding] -> IRProgram -> TextProgram
stgToJSWithIR stgp extraIR = evalState (mapM toJS (stgToIR stgp ++ extraIR)) initialCompilerState

-- | Compile IR program directly to JS text (post-DCE entry point)
irToJS :: IRProgram -> TextProgram
irToJS ir = evalState (mapM toJS ir) initialCompilerState

-- | External package stubs (ghc-prim, ghc-bignum) — symbols from packages we don't compile.
-- These are injected at the top of the generated file so all references resolve.
jsExternalStubs :: [String]
jsExternalStubs =
    [ "// === External package stubs (ghc-prim, ghc-bignum) ==="
    , ""
    , "// --- GHC.Types: Ordering constructors ---"
    , "var GHCDotTypesDotLT = new CON(1, []);"
    , "var GHCDotTypesDotEQ = new CON(2, []);"
    , "var GHCDotTypesDotGT = new CON(3, []);"
    , "// GHC.Types: runtime rep constructors (used by Typeable)"
    , "var GHCDotTypesDotLifted = new CON(1, []);"
    , "var GHCDotTypesDotUnlifted = new CON(2, []);"
    , "var GHCDotTypesDotDoubleElemRep = new CON(1, []);"
    , "var GHCDotTypesDotInt8ElemRep = new CON(1, []);"
    , "var GHCDotTypesDotVec2 = new CON(1, []);"
    , "var GHCDotTypesDotVec64 = new CON(1, []);"
    , ""
    , "// --- GHC.Classes: class method selectors ---"
    , "// Eq class dict layout: [==, /=]"
    , "var GHCDotClassesDotEqEq = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[0]);"
    , "var GHCDotClassesDotSlashEq = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[1]);"
    , "// Ord class dict layout: [$fEq, compare, <, <=, >, >=, max, min]"
    , "var GHCDotClassesDotDLRp1Ord = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[0]);"
    , "var GHCDotClassesDotcompare = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[1]);"
    , "var GHCDotClassesDotLT = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[2]);"
    , "var GHCDotClassesDotLTEq = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[3]);"
    , "var GHCDotClassesDotGT = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[4]);"
    , "var GHCDotClassesDotGTEq = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[5]);"
    , "var GHCDotClassesDotmax = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[6]);"
    , "var GHCDotClassesDotmin = new FUN([], 1, (fv, args) => args[0].ENTER.Vals[7]);"
    , ""
    , "// --- GHC.Classes: boolean operators and primitives ---"
    , "var GHCDotClassesDotnot = new FUN([], 1, (fv, args) => PRIMOPS.ghcNot(args[0]));"
    , "var GHCDotClassesDotAmpAmp = new FUN([], 2, (fv, args) => PRIMOPS.ghcAndBool(args[0], args[1]));"
    , "var GHCDotClassesDotPipePipe = new FUN([], 2, (fv, args) => PRIMOPS.ghcOrBool(args[0], args[1]));"
    , "var GHCDotClassesDotLPPctPctRP = new FUN([], 2, (fv, args) => {"
    , "    // (%%): internal constraint-passing, just return second arg"
    , "    return args[1];"
    , "});"
    , "// divInt#/modInt# variants"
    , "var GHCDotClassesDotdivModIntHash = new FUN([], 2, (fv, args) => {"
    , "    const a = args[0].ENTER.Val, b = args[1].ENTER.Val;"
    , "    let q = Math.floor(a / b), r = ((a % b) + b) % b;"
    , "    return new UNBOXED_TUPLE([new CONPRIM(q), new CONPRIM(r)]);"
    , "});"
    , "var GHCDotClassesDotdivInt8Hash = new FUN([], 2, (fv, args) => new CONPRIM(Math.floor(args[0].ENTER.Val / args[1].ENTER.Val)));"
    , "var GHCDotClassesDotmodInt8Hash = new FUN([], 2, (fv, args) => { const a = args[0].ENTER.Val, b = args[1].ENTER.Val; return new CONPRIM(((a % b) + b) % b); });"
    , "var GHCDotClassesDotdivInt16Hash = GHCDotClassesDotdivInt8Hash;"
    , "var GHCDotClassesDotmodInt16Hash = GHCDotClassesDotmodInt8Hash;"
    , "var GHCDotClassesDotdivInt32Hash = GHCDotClassesDotdivInt8Hash;"
    , "var GHCDotClassesDotmodInt32Hash = GHCDotClassesDotmodInt8Hash;"
    , "var GHCDotClassesDotdivModInt16Hash = GHCDotClassesDotdivModIntHash;"
    , "var GHCDotClassesDotdivModInt32Hash = GHCDotClassesDotdivModIntHash;"
    , "var GHCDotClassesDotdivModInt8Hash = GHCDotClassesDotdivModIntHash;"
    , ""
    , "// --- GHC.Classes: Eq/Ord dict instances ---"
    , "// Helper: build Eq dict from JS comparison"
    , "function mkEqDict(eq) {"
    , "    const eqFn = new FUN([], 2, (fv, args) => eq(args[0], args[1]) ? new CON(2, []) : new CON(1, []));"
    , "    const neFn = new FUN([], 2, (fv, args) => eq(args[0], args[1]) ? new CON(1, []) : new CON(2, []));"
    , "    return new CON(1, [eqFn, neFn]);"
    , "}"
    , "function mkOrdDict(eqDict, cmp) {"
    , "    const cmpFn  = new FUN([], 2, (fv, args) => { const r = cmp(args[0], args[1]); return r < 0 ? GHCDotTypesDotLT : r > 0 ? GHCDotTypesDotGT : GHCDotTypesDotEQ; });"
    , "    const ltFn   = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) < 0 ? new CON(2, []) : new CON(1, []));"
    , "    const leFn   = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) <= 0 ? new CON(2, []) : new CON(1, []));"
    , "    const gtFn   = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) > 0 ? new CON(2, []) : new CON(1, []));"
    , "    const geFn   = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) >= 0 ? new CON(2, []) : new CON(1, []));"
    , "    const maxFn  = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) >= 0 ? args[0].ENTER : args[1].ENTER);"
    , "    const minFn  = new FUN([], 2, (fv, args) => cmp(args[0], args[1]) <= 0 ? args[0].ENTER : args[1].ENTER);"
    , "    return new CON(1, [eqDict, cmpFn, ltFn, leFn, gtFn, geFn, maxFn, minFn]);"
    , "}"
    , "const _cmpVal = (a, b) => { const x = a.ENTER.Val, y = b.ENTER.Val; return x < y ? -1 : x > y ? 1 : 0; };"
    , "const _eqVal = (a, b) => a.ENTER.Val === b.ENTER.Val;"
    , "var GHCDotClassesDotDLRfEqInt = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqWord = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqChar = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqFloat = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqDouble = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqBool = mkEqDict((a, b) => a.ENTER.__CONSTAG__ === b.ENTER.__CONSTAG__);"
    , "var GHCDotClassesDotDLRfEqOrdering = mkEqDict((a, b) => a.ENTER.__CONSTAG__ === b.ENTER.__CONSTAG__);"
    , "var GHCDotClassesDotDLRfEqTyCon = mkEqDict(_eqVal);"
    , "var GHCDotClassesDotDLRfEqList = new FUN([], 1, (fv, args) => {"
    , "    // $fEq[] takes an Eq dict for elements"
    , "    const elemEq = args[0];"
    , "    const eqFn = new FUN([], 2, (fv2, args2) => {"
    , "        let xs = args2[0].ENTER, ys = args2[1].ENTER;"
    , "        while (xs instanceof CON && xs.__CONSTAG__ === 2 && ys instanceof CON && ys.__CONSTAG__ === 2) {"
    , "            const eq = STG.APPLY(STG.APPLY(GHCDotClassesDotEqEq, [elemEq]), [xs.Vals[0], ys.Vals[0]]);"
    , "            if (eq.ENTER.__CONSTAG__ !== 2) return new CON(1, []);"
    , "            xs = xs.Vals[1].ENTER; ys = ys.Vals[1].ENTER;"
    , "        }"
    , "        return (xs instanceof CON && xs.__CONSTAG__ === 1 && ys instanceof CON && ys.__CONSTAG__ === 1) ? new CON(2, []) : new CON(1, []);"
    , "    });"
    , "    const neFn = new FUN([], 2, (fv2, args2) => {"
    , "        const r = STG.APPLY(eqFn, [args2[0], args2[1]]);"
    , "        return r.ENTER.__CONSTAG__ === 2 ? new CON(1, []) : new CON(2, []);"
    , "    });"
    , "    return new CON(1, [eqFn, neFn]);"
    , "});"
    , "var GHCDotClassesDotDLRfOrdInt = mkOrdDict(GHCDotClassesDotDLRfEqInt, _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdWord = mkOrdDict(GHCDotClassesDotDLRfEqWord, _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdChar = mkOrdDict(GHCDotClassesDotDLRfEqChar, _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdFloat = mkOrdDict(GHCDotClassesDotDLRfEqFloat, _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdDouble = mkOrdDict(GHCDotClassesDotDLRfEqDouble, _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdBool = mkOrdDict(GHCDotClassesDotDLRfEqBool, (a, b) => a.ENTER.__CONSTAG__ - b.ENTER.__CONSTAG__);"
    , "var GHCDotClassesDotDLRfOrdOrdering = mkOrdDict(GHCDotClassesDotDLRfEqOrdering, (a, b) => a.ENTER.__CONSTAG__ - b.ENTER.__CONSTAG__);"
    , "var GHCDotClassesDotDLRfOrdSolo = mkOrdDict(mkEqDict(_eqVal), _cmpVal);"
    , "var GHCDotClassesDotDLRfOrdList = new FUN([], 1, (fv, args) => mkOrdDict(STG.APPLY(GHCDotClassesDotDLRfEqList, [STG.APPLY(GHCDotClassesDotDLRp1Ord, [args[0]])]), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPRP = mkOrdDict(mkEqDict((a, b) => new CON(2, [])), (a, b) => 0);"
    -- Tuple Ord instances (all delegate to component comparison)
    , "var GHCDotClassesDotDLRfOrdLPComRP = new FUN([], 2, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComRP = new FUN([], 3, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComRP = new FUN([], 4, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComRP = new FUN([], 5, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComRP = new FUN([], 6, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComRP = new FUN([], 7, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComRP = new FUN([], 8, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComRP = new FUN([], 9, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComRP = new FUN([], 10, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComComRP = new FUN([], 11, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComRP = new FUN([], 12, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComRP = new FUN([], 13, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComComRP = new FUN([], 14, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , "var GHCDotClassesDotDLRfOrdLPComComComComComComComComComComComComComComRP = new FUN([], 15, (fv, args) => mkOrdDict(mkEqDict(_eqVal), _cmpVal));"
    , ""
    , "// --- GHC.Magic ---"
    , "var GHCDotMagicDotrunRWHash = new FUN([], 2, (fv, args) => STG.APPLY(args[0], [STATE_TOKEN.Instance]));"
    , ""
    , "// --- GHC.Prim ---"
    , "var GHCDotPrimDotproxyHash = new CON(1, []);"  -- proxy# is a phantom value
    , "var GHCDotPrimDotLPHashHashRP = new CON(1, []);"  -- (##) void tuple
    , "var GHCDotPrimDotExtDotgetThreadAllocationCounterHash = new FUN([], 1, (fv, args) => new UNBOXED_TUPLE([new CONPRIM(0)]));"
    , "var GHCDotPrimDotPtrEqDotsameMutVarHash = new FUN([], 2, (fv, args) => new CONPRIM(args[0] === args[1] ? 1 : 0));"
    , "var GHCDotPrimDotPtrEqDotsameMVarHash = new FUN([], 2, (fv, args) => new CONPRIM(args[0] === args[1] ? 1 : 0));"
    , "var GHCDotPrimDotPtrEqDotsameMutableArrayHash = new FUN([], 2, (fv, args) => new CONPRIM(args[0] === args[1] ? 1 : 0));"
    , "var GHCDotPrimDotPtrEqDotsameTVarHash = new FUN([], 2, (fv, args) => new CONPRIM(args[0] === args[1] ? 1 : 0));"
    , ""
    , "// --- GHC.Num.BigNat ---"
    , "var GHCDotNumDotBigNatDotbigNatIndexHash = new FUN([], 2, (fv, args) => new CONPRIM(0));"
    , "var GHCDotNumDotBigNatDotunBigNat = new FUN([], 1, (fv, args) => args[0].ENTER);"
    , ""
    , "// --- Lazy stub generator for $tc* type constructor reps and ghc-bignum ---"
    , "// These are only evaluated if Typeable is used at runtime"
    , "function _tcStub(name) { return new THUNK([], () => { throw new Error('ghc-prim stub: ' + name + ' not implemented'); }); }"
    , "function _fnStub(name, arity) { const a = new Array(arity).fill(null); return new FUN([], arity, (fv, args) => { throw new Error('ghc-prim stub: ' + name + ' not implemented'); }); }"
    ]
    -- GHC.Types $tc* reps
    ++ map (\n -> "var GHCDotTypesDotDLRtc" ++ n ++ " = _tcStub('GHC.Types.$tc" ++ n ++ "');")
        [ "Bool", "Char", "FUN", "IO", "List", "RuntimeRep", "Symbol", "TYPE"
        , "PrimeAddrRep", "PrimeBoxedRep", "PrimeColon", "PrimeDoubleElemRep", "PrimeDoubleRep"
        , "PrimeFloatElemRep", "PrimeFloatRep"
        , "PrimeInt8ElemRep", "PrimeInt8Rep", "PrimeInt16ElemRep", "PrimeInt16Rep"
        , "PrimeInt32ElemRep", "PrimeInt32Rep", "PrimeInt64ElemRep", "PrimeInt64Rep"
        , "PrimeIntRep", "PrimeLifted", "PrimeMany"
        , "PrimeSumRep", "PrimeTupleRep", "PrimeUnlifted"
        , "PrimeVec2", "PrimeVec4", "PrimeVec8", "PrimeVec16", "PrimeVec32", "PrimeVec64", "PrimeVecRep"
        , "PrimeWord8ElemRep", "PrimeWord8Rep", "PrimeWord16ElemRep", "PrimeWord16Rep"
        , "PrimeWord32ElemRep", "PrimeWord32Rep", "PrimeWord64ElemRep", "PrimeWord64Rep", "PrimeWordRep"
        ]
    -- Other $tc* reps from various modules
    ++ map (\(m, n) -> "var " ++ m ++ "DotDLRtc" ++ n ++ " = _tcStub('" ++ m ++ ".$tc" ++ n ++ "');")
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
        , ("GHCDotIODotFD", "FD")
        , ("GHCDotIODotHandleDotLockDotCommon", "FileLockingNotSupported")
        , ("GHCDotTupleDotPrim", "LPRP")
        , ("GHCDotNumDotNatural", "Natural")
        ]
    -- GHC.Num.Integer / GHC.Num.Natural functions
    ++ [ "// --- ghc-bignum: Integer operations ---" ]
    ++ map (\n -> "var GHCDotNumDotIntegerDot" ++ n ++ " = new FUN([], 2, (fv, args) => PRIMOPS." ++ n ++ "(args[0], args[1]));")
        [ "integerAdd", "integerSub", "integerMul", "integerQuot", "integerRem"
        , "integerDiv", "integerMod", "integerAnd", "integerOr", "integerXor"
        , "integerShiftL", "integerShiftR" ]
    ++ map (\n -> "var GHCDotNumDotIntegerDot" ++ n ++ " = new FUN([], 1, (fv, args) => PRIMOPS." ++ n ++ "(args[0]));")
        [ "integerNegate", "integerAbs", "integerSignum", "integerFromInt", "integerToInt" ]
    ++ map (\n -> "var GHCDotNumDotIntegerDot" ++ n ++ " = new FUN([], 2, (fv, args) => PRIMOPS." ++ n ++ "(args[0], args[1]));")
        [ "integerEq", "integerNe", "integerLt", "integerLe", "integerGt", "integerGe", "integerCompare" ]
    ++ [ "var GHCDotNumDotIntegerDotintegerFromIntHash = new FUN([], 1, (fv, args) => PRIMOPS.integerFromIntHash(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerToIntHash = new FUN([], 1, (fv, args) => PRIMOPS.integerToIntHash(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerEncodeDoubleHash = new FUN([], 2, (fv, args) => PRIMOPS.integerEncodeDoubleHash(args[0], args[1]));"
       , "var GHCDotNumDotIntegerDotintegerDecodeDoubleHash = new FUN([], 1, (fv, args) => { const v = Number(PRIMOPS._unboxInteger(args[0])); return new UNBOXED_TUPLE([new CONPRIM(v), new CONPRIM(0)]); });"
       , "var GHCDotNumDotIntegerDotintegerToDoubleHash = new FUN([], 1, (fv, args) => PRIMOPS.integerToDoubleHash(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerEncodeFloatHash = new FUN([], 2, (fv, args) => PRIMOPS.integerEncodeFloatHash(args[0], args[1]));"
       , "var GHCDotNumDotIntegerDotintegerToFloatHash = new FUN([], 1, (fv, args) => PRIMOPS.integerToFloatHash(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerComplement = new FUN([], 1, (fv, args) => PRIMOPS._boxInteger(~PRIMOPS._unboxInteger(args[0])));"
       , "var GHCDotNumDotIntegerDotintegerBitHash = new FUN([], 1, (fv, args) => PRIMOPS._boxInteger(1n << BigInt(args[0].ENTER.Val)));"
       , "var GHCDotNumDotIntegerDotintegerTestBitHash = new FUN([], 2, (fv, args) => { const n = PRIMOPS._unboxInteger(args[0]); const i = BigInt(args[1].ENTER.Val); return new CONPRIM((n >> i) & 1n ? 1 : 0); });"
       , "var GHCDotNumDotIntegerDotintegerPopCountHash = _fnStub('integerPopCount#', 1);"
       , "var GHCDotNumDotIntegerDotintegerToNatural = new FUN([], 1, (fv, args) => PRIMOPS.integerToNatural(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerToNaturalClamp = new FUN([], 1, (fv, args) => PRIMOPS.integerToNatural(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerToNaturalThrow = new FUN([], 1, (fv, args) => PRIMOPS.integerToNatural(args[0]));"
       , "var GHCDotNumDotIntegerDotDLRfEqInteger = mkEqDict((a, b) => PRIMOPS._unboxInteger(a) === PRIMOPS._unboxInteger(b));"
       , "var GHCDotNumDotIntegerDotDLRfOrdInteger = mkOrdDict(GHCDotNumDotIntegerDotDLRfEqInteger, (a, b) => { const x = Number(PRIMOPS._unboxInteger(a)), y = Number(PRIMOPS._unboxInteger(b)); return x < y ? -1 : x > y ? 1 : 0; });"
       ]
    -- GHC.Num.Natural functions
    ++ [ "// --- ghc-bignum: Natural operations ---" ]
    ++ map (\n -> "var GHCDotNumDotNaturalDot" ++ n ++ " = new FUN([], 2, (fv, args) => PRIMOPS." ++ n ++ "(args[0], args[1]));")
        [ "naturalAdd", "naturalSub", "naturalMul", "naturalQuot", "naturalRem"
        , "naturalEq", "naturalNe", "naturalLt", "naturalLe", "naturalGt", "naturalGe", "naturalCompare" ]
    ++ map (\n -> "var GHCDotNumDotNaturalDot" ++ n ++ " = new FUN([], 1, (fv, args) => PRIMOPS." ++ n ++ "(args[0]));")
        [ "naturalFromInt", "naturalToInt" ]
    ++ [ "var GHCDotNumDotNaturalDotnaturalToWordHash = new FUN([], 1, (fv, args) => PRIMOPS.naturalToWordHash(args[0]));"
       , "var GHCDotNumDotNaturalDotnaturalFromWord = new FUN([], 1, (fv, args) => PRIMOPS.naturalFromWordHash(args[0]));"
       , "var GHCDotNumDotNaturalDotnaturalFromWordHash = new FUN([], 1, (fv, args) => PRIMOPS.naturalFromWordHash(args[0]));"
       , "var GHCDotNumDotNaturalDotnaturalFromWordList = _fnStub('naturalFromWordList', 1);"
       , "var GHCDotNumDotNaturalDotnaturalToInteger = new FUN([], 1, (fv, args) => PRIMOPS.naturalToInteger(args[0]));"
       , "var GHCDotNumDotNaturalDotnaturalAnd = new FUN([], 2, (fv, args) => PRIMOPS._boxNatural(PRIMOPS._unboxNatural(args[0]) & PRIMOPS._unboxNatural(args[1])));"
       , "var GHCDotNumDotNaturalDotnaturalBitHash = new FUN([], 1, (fv, args) => PRIMOPS._boxNatural(1n << BigInt(args[0].ENTER.Val)));"
       , "var GHCDotNumDotNaturalDotnaturalCheck = new FUN([], 1, (fv, args) => args[0].ENTER);"
       , "var GHCDotNumDotNaturalDotnaturalClearBit = _fnStub('naturalClearBit', 2);"
       , "var GHCDotNumDotNaturalDotnaturalComplementBit = _fnStub('naturalComplementBit', 2);"
       , "var GHCDotNumDotNaturalDotnaturalIsPowerOf2Hash = _fnStub('naturalIsPowerOf2#', 1);"
       , "var GHCDotNumDotNaturalDotnaturalLog2Hash = _fnStub('naturalLog2#', 1);"
       , "var GHCDotNumDotNaturalDotnaturalLogBaseHash = _fnStub('naturalLogBase#', 2);"
       , "var GHCDotNumDotNaturalDotnaturalLogBaseWordHash = _fnStub('naturalLogBaseWord#', 2);"
       , "var GHCDotNumDotNaturalDotnaturalOr = new FUN([], 2, (fv, args) => PRIMOPS._boxNatural(PRIMOPS._unboxNatural(args[0]) | PRIMOPS._unboxNatural(args[1])));"
       , "var GHCDotNumDotNaturalDotnaturalPopCountHash = _fnStub('naturalPopCount#', 1);"
       , "var GHCDotNumDotNaturalDotnaturalPowMod = _fnStub('naturalPowMod', 3);"
       , "var GHCDotNumDotNaturalDotnaturalSetBit = _fnStub('naturalSetBit', 2);"
       , "var GHCDotNumDotNaturalDotnaturalShiftL = new FUN([], 2, (fv, args) => PRIMOPS._boxNatural(PRIMOPS._unboxNatural(args[0]) << BigInt(PRIMOPS._unboxNatural(args[1]))));"
       , "var GHCDotNumDotNaturalDotnaturalShiftR = new FUN([], 2, (fv, args) => PRIMOPS._boxNatural(PRIMOPS._unboxNatural(args[0]) >> BigInt(PRIMOPS._unboxNatural(args[1]))));"
       , "var GHCDotNumDotNaturalDotnaturalSizeInBaseHash = _fnStub('naturalSizeInBase#', 2);"
       , "var GHCDotNumDotNaturalDotnaturalSubThrow = new FUN([], 2, (fv, args) => PRIMOPS.naturalSub(args[0], args[1]));"
       , "var GHCDotNumDotNaturalDotnaturalSubUnsafe = new FUN([], 2, (fv, args) => PRIMOPS.naturalSub(args[0], args[1]));"
       , "var GHCDotNumDotNaturalDotnaturalTestBitHash = _fnStub('naturalTestBit#', 2);"
       , "var GHCDotNumDotNaturalDotnaturalToAddr = _fnStub('naturalToAddr', 3);"
       , "var GHCDotNumDotNaturalDotnaturalXor = new FUN([], 2, (fv, args) => PRIMOPS._boxNatural(PRIMOPS._unboxNatural(args[0]) ^ PRIMOPS._unboxNatural(args[1])));"
       , "var GHCDotNumDotNaturalDotDLRfEqNatural = mkEqDict((a, b) => PRIMOPS._unboxNatural(a) === PRIMOPS._unboxNatural(b));"
       , "var GHCDotNumDotNaturalDotDLRfOrdNatural = mkOrdDict(GHCDotNumDotNaturalDotDLRfEqNatural, (a, b) => { const x = Number(PRIMOPS._unboxNatural(a)), y = Number(PRIMOPS._unboxNatural(b)); return x < y ? -1 : x > y ? 1 : 0; });"
       , "var GHCDotNumDotNaturalDotDLRtcNatural = _tcStub('GHC.Num.Natural.$tcNatural');"
       , ""
       , "// --- Additional ghc-bignum: Integer ---"
       , "var GHCDotNumDotIntegerDotintegerZero = new CONPRIM(0);"
       , "var GHCDotNumDotIntegerDotintegerFromNatural = new FUN([], 1, (fv, args) => PRIMOPS.naturalToInteger(args[0]));"
       , "var GHCDotNumDotIntegerDotintegerFromWordHash = new FUN([], 1, (fv, args) => new CONPRIM(args[0].ENTER instanceof CONPRIM ? Math.abs(args[0].ENTER.Val) : 0));"
       , "var GHCDotNumDotIntegerDotintegerFromWord64Hash = new FUN([], 1, (fv, args) => new CONPRIM(args[0].ENTER instanceof CONPRIM ? Math.abs(args[0].ENTER.Val) : 0));"
       , "var GHCDotNumDotIntegerDotintegerToWordHash = new FUN([], 1, (fv, args) => new CONPRIM(Number(PRIMOPS._unboxInteger(args[0])) >>> 0));"
       , "var GHCDotNumDotIntegerDotintegerToWord64Hash = new FUN([], 1, (fv, args) => new CONPRIM(Math.abs(Number(PRIMOPS._unboxInteger(args[0])))));"
       , "var GHCDotNumDotIntegerDotintegerEqHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) === PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerNeHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) !== PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerLtHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) < PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerLeHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) <= PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerGtHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) > PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerGeHash = new FUN([], 2, (fv, args) => new CONPRIM(PRIMOPS._unboxInteger(args[0]) >= PRIMOPS._unboxInteger(args[1]) ? 1 : 0));"
       , "var GHCDotNumDotIntegerDotintegerShiftLHash = new FUN([], 2, (fv, args) => PRIMOPS._boxInteger(PRIMOPS._unboxInteger(args[0]) << BigInt(args[1].ENTER.Val)));"
       , "var GHCDotNumDotIntegerDotintegerShiftRHash = new FUN([], 2, (fv, args) => PRIMOPS._boxInteger(PRIMOPS._unboxInteger(args[0]) >> BigInt(args[1].ENTER.Val)));"
       , "var GHCDotNumDotIntegerDotintegerQuotRemHash = new FUN([], 2, (fv, args) => { const a = PRIMOPS._unboxInteger(args[0]), b = PRIMOPS._unboxInteger(args[1]); return new UNBOXED_TUPLE([PRIMOPS._boxInteger(a / b), PRIMOPS._boxInteger(a % b)]); });"
       , "var GHCDotNumDotIntegerDotintegerDivModHash = new FUN([], 2, (fv, args) => { const a = PRIMOPS._unboxInteger(args[0]), b = PRIMOPS._unboxInteger(args[1]); let q = a / b, r = a % b; if (r !== 0n && ((r ^ b) < 0n)) { q = q - 1n; r = r + b; } return new UNBOXED_TUPLE([PRIMOPS._boxInteger(q), PRIMOPS._boxInteger(r)]); });"
       , "var GHCDotNumDotIntegerDotintegerTestBit = new FUN([], 2, (fv, args) => { const n = PRIMOPS._unboxInteger(args[0]); const i = Number(PRIMOPS._unboxInteger(args[1])); return ((n >> BigInt(i)) & 1n) ? new CON(2, []) : new CON(1, []); });"
       , "var GHCDotNumDotIntegerDotintegerLog2Hash = _fnStub('integerLog2#', 1);"
       , "var GHCDotNumDotIntegerDotintegerLogBaseHash = _fnStub('integerLogBase#', 2);"
       , "var GHCDotNumDotIntegerDotintegerIsPowerOf2Hash = _fnStub('integerIsPowerOf2#', 1);"
       , ""
       , "// --- Additional ghc-bignum: Natural ---"
       , "var GHCDotNumDotNaturalDotnaturalZero = new CONPRIM(0);"
       , "var GHCDotNumDotNaturalDotnaturalNegate = new FUN([], 1, (fv, args) => { throw new Error('naturalNegate: Natural cannot be negative'); });"
       , "var GHCDotNumDotNaturalDotnaturalSignum = new FUN([], 1, (fv, args) => new CONPRIM(PRIMOPS._unboxNatural(args[0]) > 0n ? 1 : 0));"
       , "var GHCDotNumDotNaturalDotnaturalToWord = new FUN([], 1, (fv, args) => PRIMOPS.naturalToWordHash(args[0]));"
       , "var GHCDotNumDotNaturalDotnaturalPopCount = new FUN([], 1, (fv, args) => { let n = PRIMOPS._unboxNatural(args[0]), c = 0n; while (n > 0n) { c += n & 1n; n >>= 1n; } return new CONPRIM(Number(c)); });"
       , "var GHCDotNumDotNaturalDotnaturalTestBit = new FUN([], 2, (fv, args) => { const n = PRIMOPS._unboxNatural(args[0]); const i = Number(PRIMOPS._unboxNatural(args[1])); return ((n >> BigInt(i)) & 1n) ? new CON(2, []) : new CON(1, []); });"
       , "var GHCDotNumDotNaturalDotnaturalGcd = new FUN([], 2, (fv, args) => { let a = PRIMOPS._unboxNatural(args[0]), b = PRIMOPS._unboxNatural(args[1]); while (b > 0n) { const t = b; b = a % b; a = t; } return PRIMOPS._boxNatural(a); });"
       , "var GHCDotNumDotNaturalDotnaturalLcm = new FUN([], 2, (fv, args) => { let a = PRIMOPS._unboxNatural(args[0]), b = PRIMOPS._unboxNatural(args[1]); if (a === 0n || b === 0n) return new CONPRIM(0); let g = a, h = b; while (h > 0n) { const t = h; h = g % h; g = t; } return PRIMOPS._boxNatural(a / g * b); });"
       , "var GHCDotNumDotNaturalDotnaturalQuotRem = new FUN([], 2, (fv, args) => { const a = PRIMOPS._unboxNatural(args[0]), b = PRIMOPS._unboxNatural(args[1]); return new UNBOXED_TUPLE([PRIMOPS._boxNatural(a / b), PRIMOPS._boxNatural(a % b)]); });"
       , ""
       , "// --- Additional $tc stubs ---"
       , "var GHCDotIODotExceptionDotDLRtcIOException = _tcStub('GHC.IO.Exception.$tcIOException');"
       , "var GHCDotIODotExceptionDotDLRtcSomeAsyncException = _tcStub('GHC.IO.Exception.$tcSomeAsyncException');"
       ]

-- | Wrap generated JS lines in ES module with imports + entry point
generateJSFile :: [String] -> String
generateJSFile jsLines = unlines $
    [ "// Auto-generated by hsdotnet compiler (JS backend)"
    , "import { CLOSURE, FUN, PAP, CON, CONPRIM, THUNK, UNBOXED_TUPLE,"
    , "         STATE_TOKEN, STG, MUTVAR } from './stg.mjs';"
    , "import { PRIMOPS } from './primops.mjs';"
    , "import { JSOPS, JS_REF } from './jsops.mjs';"
    , ""
    ] ++
    jsExternalStubs ++
    [ ""
    , "// --- Top-level bindings ---"
    ] ++
    map (\l -> "var " ++ l) jsLines ++
    [ ""
    , "// --- IO overrides (replace Handle-based IO with direct PRIMOPS) ---"
    ] ++
    jsIOOverrides ++
    [ ""
    , "// --- Entry point ---"
    , "STG.RunMain(" ++ findJSMainName jsLines ++ ");"
    ]

-- | Find the main binding name in generated code
findJSMainName :: [String] -> String
findJSMainName [] = "main"
findJSMainName (l:ls) =
    let nm = takeWhile (/= ' ') l
    in if endsWith "main" nm then nm else findJSMainName ls
    where endsWith suffix s = drop (length s - length suffix) s == suffix

-- | IO overrides — replace Handle-based IO with direct PRIMOPS calls.
-- These are emitted AFTER compiled bindings to override them.
jsIOOverrides :: [String]
jsIOOverrides =
    [ "// Override putStr/putStrLn to bypass Handle buffering (uses foreign imports we can't implement)"
    , "// Declare with var in case DCE removed the original declarations"
    , "var SystemDotIODotputStr = new FUN([], 1, (fv, args) => {"
    , "    return new FUN([], 1, (fv2, args2) => {"
    , "        PRIMOPS.putStrHash(args[0]);"
    , "        return new UNBOXED_TUPLE([new CON(1, [])]);"
    , "    });"
    , "});"
    , "var SystemDotIODotputStrLn = new FUN([], 1, (fv, args) => {"
    , "    return new FUN([], 1, (fv2, args2) => {"
    , "        PRIMOPS.putStrLnHash(args[0]);"
    , "        return new UNBOXED_TUPLE([new CON(1, [])]);"
    , "    });"
    , "});"
    , "// Override hPutStr/hPutStrLn too (called by putStr/putStrLn via compiled code)"
    , "var GHCDotIODotHandleDotTextDothPutStr = new FUN([], 2, (fv, args) => {"
    , "    return new FUN([], 1, (fv2, args2) => {"
    , "        PRIMOPS.putStrHash(args[1]);"
    , "        return new UNBOXED_TUPLE([new CON(1, [])]);"
    , "    });"
    , "});"
    , "var GHCDotIODotHandleDotTextDothPutStrLn = new FUN([], 2, (fv, args) => {"
    , "    return new FUN([], 1, (fv2, args2) => {"
    , "        PRIMOPS.putStrLnHash(args[1]);"
    , "        return new UNBOXED_TUPLE([new CON(1, [])]);"
    , "    });"
    , "});"
    ]
