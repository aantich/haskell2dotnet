{-# LANGUAGE ScopedTypeVariables, StandaloneDeriving, RecordWildCards, DataKinds #-}
{-
  IL Backend for hsdotnet compiler.
  Generates .NET CIL assembly text from DotNetObj/DotNetExpr IR.
  Pipeline: STG → IR (Compiler.hs) → IL text (this file) → ilasm → .dll
-}

module ILGen (generateILFile, stgToIL) where

import Compiler
import GHC.Stg.Syntax
import GHC.Core (AltCon(..))
import GHC.Types.Var
import GHC.Core.DataCon
import GHC.Types.Literal
import GHC.Types.RepType (PrimRep(..))
import qualified Data.ByteString.Char8 as BS

import Data.List (isPrefixOf, isInfixOf)
import Data.List.Index (ifind)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Control.Monad.State
import Data.Char (ord, isAlphaNum)

------------------------------------------------------------------------
-- IL Type Constants
------------------------------------------------------------------------
rtsNs :: String
rtsNs = "SuperstringSolutions.HSNet.STG"

closureType :: String
closureType = "class [rts]" ++ rtsNs ++ ".CLOSURE"

closureArrayType :: String
closureArrayType = closureType ++ "[]"

funType :: String
funType = "class [rts]" ++ rtsNs ++ ".FUN"

thunkType :: String
thunkType = "class [rts]" ++ rtsNs ++ ".THUNK"

conType :: String
conType = "class [rts]" ++ rtsNs ++ ".CON"

papType :: String
papType = "class [rts]" ++ rtsNs ++ ".PAP"

stgClass :: String
stgClass = "[rts]" ++ rtsNs ++ ".STG"

primopsClass :: String
primopsClass = "[rts]" ++ rtsNs ++ ".PRIMOPS"

dotnetClass :: String
dotnetClass = "[rts]" ++ rtsNs ++ ".DOTNET"

conprimType :: String -> String
conprimType t = "class [rts]" ++ rtsNs ++ ".CONPRIM`1<" ++ t ++ ">"

unboxedTupleType :: String
unboxedTupleType = "class [rts]" ++ rtsNs ++ ".UNBOXED_TUPLE"

stateTokenType :: String
stateTokenType = "class [rts]" ++ rtsNs ++ ".STATE_TOKEN"

-- Module class name in generated IL
moduleClass :: String
moduleClass = "HsGenerated.Module"

------------------------------------------------------------------------
-- IL State Monad
------------------------------------------------------------------------
data ILState = ILState
    { ilIndent       :: Int
    , ilFreeVars     :: [Var]          -- current free var scope
    , ilFreeVarsName :: String         -- IL arg name for freeVars
    , ilLocals       :: [(String, String)]  -- (name, IL type) collected during codegen
    , ilLabelCounter :: Int
    , ilMethodCounter :: Int           -- for unique nested method names
    , ilTopLevelArities :: Map String Int  -- name -> arity for direct calls
    , ilInTailPosition :: Bool
    -- Collected outputs (two-pass: body first, then header)
    , ilNestedMethods :: [String]      -- nested methods generated during body codegen
    }

type ILM = State ILState

initialILState :: Map String Int -> ILState
initialILState arities = ILState
    { ilIndent = 2  -- inside the class
    , ilFreeVars = []
    , ilFreeVarsName = "__freeVars"
    , ilLocals = []
    , ilLabelCounter = 0
    , ilMethodCounter = 0
    , ilTopLevelArities = arities
    , ilInTailPosition = True
    , ilNestedMethods = []
    }

------------------------------------------------------------------------
-- ILM helpers
------------------------------------------------------------------------

-- Indentation
ilTab :: ILM String
ilTab = gets (flip replicate ' ' . ilIndent)

emit :: String -> ILM String
emit s = do
    t <- ilTab
    return (t ++ s ++ "\n")

emitRaw :: String -> ILM String
emitRaw s = return (s ++ "\n")

incIndent :: ILM ()
incIndent = modify (\s -> s { ilIndent = ilIndent s + 2 })

decIndent :: ILM ()
decIndent = modify (\s -> s { ilIndent = ilIndent s - 2 })

-- Labels
freshLabel :: String -> ILM String
freshLabel prefix = do
    s <- get
    let n = ilLabelCounter s
    put s { ilLabelCounter = n + 1 }
    return (prefix ++ "_" ++ show n)

-- Nested method names
freshMethodName :: String -> ILM String
freshMethodName base = do
    s <- get
    let n = ilMethodCounter s
    put s { ilMethodCounter = n + 1 }
    return (base ++ "__nested_" ++ show n)

-- Locals
addLocal :: String -> String -> ILM ()
addLocal name typ = modify (\s -> s { ilLocals = (name, typ) : ilLocals s })

clearLocals :: ILM ()
clearLocals = modify (\s -> s { ilLocals = [] })

getLocals :: ILM [(String, String)]
getLocals = gets ilLocals

-- Free vars
ilPushFreeVars :: [Var] -> ILM ()
ilPushFreeVars fv = modify (\s -> s { ilFreeVars = fv })

ilPopFreeVars :: ILM ()
ilPopFreeVars = modify (\s -> s { ilFreeVars = [] })

ilReadFreeVars :: ILM [Var]
ilReadFreeVars = gets ilFreeVars

ilWithFreeVars :: [Var] -> ILM a -> ILM a
ilWithFreeVars fv action = do
    saved <- ilReadFreeVars
    ilPushFreeVars fv
    result <- action
    ilPushFreeVars saved
    return result

-- Tail position
withTailPos :: Bool -> ILM a -> ILM a
withTailPos tp action = do
    saved <- gets ilInTailPosition
    modify (\s -> s { ilInTailPosition = tp })
    result <- action
    modify (\s -> s { ilInTailPosition = saved })
    return result

inTailPosition :: ILM Bool
inTailPosition = gets ilInTailPosition

-- Nested methods collector
addNestedMethod :: String -> ILM ()
addNestedMethod m = modify (\s -> s { ilNestedMethods = ilNestedMethods s ++ [m] })

clearNestedMethods :: ILM ()
clearNestedMethods = modify (\s -> s { ilNestedMethods = [] })

getNestedMethods :: ILM [String]
getNestedMethods = gets ilNestedMethods

------------------------------------------------------------------------
-- Name Sanitization for IL
------------------------------------------------------------------------
-- IL identifiers: always quote to avoid keyword conflicts (add, double, etc.)
-- Single quotes are the IL escaping mechanism for identifiers
ilName :: String -> String
ilName s = "'" ++ s ++ "'"

-- For field/method references in IL instructions
ilFieldRef :: String -> String
ilFieldRef n = closureType ++ " " ++ moduleClass ++ "::" ++ ilName n

ilMethodRef :: String -> String
ilMethodRef n = closureType ++ " " ++ moduleClass ++ "::" ++ ilName (n ++ "__body")

------------------------------------------------------------------------
-- Variable Lookup (same logic as CSharpGen but for IL)
------------------------------------------------------------------------

-- Lookup a variable: free var → ldarg+ldelem, local → ldloc, top-level → ldsfld
ilLookupVar :: String -> ILM String
ilLookupVar name = do
    fvs <- ilReadFreeVars
    let fv = ifind (\_ el -> name == var2IdName el) fvs
    case fv of
        Just (i, _) -> do
            -- Free variable: load from freeVars array
            return $ concat
                [ "ldarg __freeVars\n"
                , "ldc.i4 " ++ show i ++ "\n"
                , "ldelem.ref"
                ]
        Nothing -> case ilKnownNullaryCon name of
            Just il -> return il
            Nothing -> do
                -- Check if it's a local variable in the current method
                locals <- getLocals
                let cleanName = funString2IL name
                if any (\(n, _) -> n == cleanName) locals
                    then return $ "ldloc " ++ ilName cleanName
                    else return $ "ldsfld " ++ ilFieldRef cleanName

-- Known nullary constructors
ilKnownNullaryCon :: String -> Maybe String
ilKnownNullaryCon "[]"    = Just $ "ldc.i4 1\nldc.i4 0\nnewarr " ++ closureType ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
ilKnownNullaryCon "True"  = Just $ "ldc.i4 2\nldc.i4 0\nnewarr " ++ closureType ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
ilKnownNullaryCon "False" = Just $ "ldc.i4 1\nldc.i4 0\nnewarr " ++ closureType ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
ilKnownNullaryCon "()"    = Just $ "ldc.i4 1\nldc.i4 0\nnewarr " ++ closureType ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
ilKnownNullaryCon "void#" = Just $ "ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance"
ilKnownNullaryCon "realWorld#" = Just $ "ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance"
ilKnownNullaryCon _ = Nothing

-- Convert an StgArg to IL instructions
ilConvertArg :: StgArg -> ILM String
ilConvertArg (StgLitArg lit) = return $ ilLiteral lit
ilConvertArg (StgVarArg x) = case ilKnownNullaryCon (ilStripModulePrefix (var2IdName x)) of
    Just il -> return il
    Nothing -> ilLookupVar (var2IdName x)

-- Convert an StgArg to raw (unboxed) IL value
ilConvertArgRaw :: StgArg -> ILM String
ilConvertArgRaw (StgLitArg lit) = return $ ilLiteralRaw lit
ilConvertArgRaw (StgVarArg x) = case ilKnownNullaryCon (ilStripModulePrefix (var2IdName x)) of
    Just il -> return il
    Nothing -> ilLookupVar (var2IdName x)

------------------------------------------------------------------------
-- Literal Conversion
------------------------------------------------------------------------

-- Boxed literal (wrapped in CONPRIM)
ilLiteral :: Literal -> String
ilLiteral (LitChar c) = "ldc.i4 " ++ show (ord c) ++ "\nnewobj instance void " ++ conprimType "char" ++ "::.ctor(!0)"
ilLiteral (LitNumber LitNumInt n) = "ldc.i4 " ++ show n ++ "\nnewobj instance void " ++ conprimType "int32" ++ "::.ctor(!0)"
ilLiteral (LitNumber LitNumInt64 n) = "ldc.i8 " ++ show n ++ "\nnewobj instance void " ++ conprimType "int64" ++ "::.ctor(!0)"
ilLiteral (LitNumber LitNumWord n) = "ldc.i4 " ++ show n ++ "\nnewobj instance void " ++ conprimType "uint32" ++ "::.ctor(!0)"
ilLiteral (LitNumber LitNumWord64 n) = "ldc.i8 " ++ show n ++ "\nnewobj instance void " ++ conprimType "uint64" ++ "::.ctor(!0)"
ilLiteral (LitFloat r) = "ldc.r4 " ++ show (fromRational r :: Float) ++ "\nnewobj instance void " ++ conprimType "float32" ++ "::.ctor(!0)"
ilLiteral (LitDouble r) = "ldc.r8 " ++ show (fromRational r :: Double) ++ "\nnewobj instance void " ++ conprimType "float64" ++ "::.ctor(!0)"
ilLiteral (LitString bs) = "ldstr " ++ show (BS.unpack bs)
ilLiteral LitNullAddr = "ldnull"
ilLiteral l = "// unknown literal: " ++ showGhc l ++ "\nldnull"

-- Raw literal (unboxed value on IL stack)
ilLiteralRaw :: Literal -> String
ilLiteralRaw (LitChar c) = "ldc.i4 " ++ show (ord c)
ilLiteralRaw (LitNumber LitNumInt n) = "ldc.i4 " ++ show n
ilLiteralRaw (LitNumber LitNumInt64 n) = "ldc.i8 " ++ show n
ilLiteralRaw (LitNumber LitNumWord n) = "ldc.i4 " ++ show n
ilLiteralRaw (LitNumber LitNumWord64 n) = "ldc.i8 " ++ show n
ilLiteralRaw (LitFloat r) = "ldc.r4 " ++ show (fromRational r :: Float)
ilLiteralRaw (LitDouble r) = "ldc.r8 " ++ show (fromRational r :: Double)
ilLiteralRaw (LitString bs) = "ldstr " ++ show (BS.unpack bs)
ilLiteralRaw LitNullAddr = "ldnull"
ilLiteralRaw l = "// unknown literal: " ++ showGhc l ++ "\nldc.i4 0"

------------------------------------------------------------------------
-- Name conversion (IL version of funString2String)
------------------------------------------------------------------------
funChar2IL :: Char -> String
funChar2IL '+' = "Plus"
funChar2IL '-' = "Minus"
funChar2IL '*' = "Star"
funChar2IL '=' = "Eq"
funChar2IL '>' = "GT"
funChar2IL '<' = "LT"
funChar2IL '.' = "Dot"
funChar2IL ':' = "Colon"
funChar2IL '$' = "DLR"
funChar2IL '#' = "Hash"
funChar2IL '[' = "_"
funChar2IL ']' = "_"
funChar2IL '\'' = "P"
funChar2IL c = [c]

funString2IL :: String -> String
funString2IL s = concatMap funChar2IL s

------------------------------------------------------------------------
-- Known Functions (mirrors CSharpGen.knownFunction)
------------------------------------------------------------------------

-- | Strip module prefix from a qualified name (e.g., "DotNet.putStrLn" → "putStrLn").
ilStripModulePrefix :: String -> String
ilStripModulePrefix s = case break (== '.') (reverse s) of
    (rname, _:_) | not (null rname) -> reverse rname
    _                               -> s
    where break _ [] = ([], [])
          break p (x:xs) | p x       = ([], x:xs)
                         | otherwise = let (a, b) = break p xs in (x:a, b)

-- | Strip GHC-generated suffixes from a name (e.g., _sXXX, _rXXX).
ilStripGhcSuffix :: String -> String
ilStripGhcSuffix s = go s ""
    where
        go [] acc = acc
        go ('_':c:rest) acc
            | c `elem` "srcdwt" && all (`elem` "0123456789") rest = acc
            | otherwise = go rest (acc ++ ['_', c])
        go (c:rest) acc = go rest (acc ++ [c])

-- | Known functions table — exact match lookup.
ilKnownFunctionMap :: Map String (String, Int)
ilKnownFunctionMap = Map.fromList
    [ ("putStrLn",           ("putStrLnHash_IO", 2))
    , ("putStr",             ("putStrHash_IO", 2))
    , ("getLine",            ("getLineHash_IO", 1))
    , ("hFlush",             ("hFlushHash_IO", 1))
    , ("unpackCString",      ("unpackCStringHash", 1))
    , ("appendString",       ("appendStringHash", 2))
    -- .NET interop
    , ("dotnetNew",          ("DOTNET_New", 2))
    , ("dotnetGet",          ("DOTNET_GetProp", 3))
    , ("dotnetSetStr",       ("DOTNET_SetPropStr", 4))
    , ("dotnetSetInt",       ("DOTNET_SetPropInt", 4))
    , ("dotnetSet",          ("DOTNET_SetProp", 4))
    , ("dotnetCallStr",      ("DOTNET_CallStr", 4))
    , ("dotnetCall",         ("DOTNET_Call", 3))
    , ("dotnetToString",     ("DOTNET_ToString", 2))
    , ("dotnetOn",           ("DOTNET_Subscribe", 4))
    , ("dotnetAddChild",     ("DOTNET_AddChild", 3))
    , ("dotnetRunAvalonia",  ("DOTNET_RunAvalonia", 2))
    , ("dotnetRunApp",       ("DOTNET_RunApp", 3))
    -- V2: class extension
    , ("dotnetSetOverride",  ("DOTNET_SetOverride", 4))
    , ("dotnetCallBase",     ("DOTNET_CallBase", 3))
    -- Binding generator: multi-arg calls, typed getters, static calls
    , ("dotnetCallRef",      ("DOTNET_CallRef", 4))
    , ("dotnetCallInt",      ("DOTNET_CallInt", 4))
    , ("dotnetCallArgs",     ("DOTNET_CallArgs", 5))
    , ("dotnetGetStr",       ("DOTNET_GetPropStr", 3))
    , ("dotnetGetInt",       ("DOTNET_GetPropInt", 3))
    , ("dotnetGetBool",      ("DOTNET_GetPropBool", 3))
    , ("dotnetNewStr",       ("DOTNET_NewStr", 3))
    , ("dotnetCallStatic",   ("DOTNET_CallStatic", 3))
    , ("dotnetCallStaticStr",("DOTNET_CallStaticStr", 4))
    ]

-- | Prefixes to try when exact match fails (ordered: longer prefixes first)
ilKnownFunctionPrefixes :: [(String, (String, Int))]
ilKnownFunctionPrefixes =
    [ ("dotnetCallStaticStr",("DOTNET_CallStaticStr", 4))
    , ("dotnetCallStatic",   ("DOTNET_CallStatic", 3))
    , ("dotnetSetOverride",  ("DOTNET_SetOverride", 4))
    , ("dotnetCallBase",     ("DOTNET_CallBase", 3))
    , ("dotnetCallRef",      ("DOTNET_CallRef", 4))
    , ("dotnetCallInt",      ("DOTNET_CallInt", 4))
    , ("dotnetCallArgs",     ("DOTNET_CallArgs", 5))
    , ("dotnetGetStr",       ("DOTNET_GetPropStr", 3))
    , ("dotnetGetInt",       ("DOTNET_GetPropInt", 3))
    , ("dotnetGetBool",      ("DOTNET_GetPropBool", 3))
    , ("dotnetNewStr",       ("DOTNET_NewStr", 3))
    , ("dotnetRunAvalonia",  ("DOTNET_RunAvalonia", 2))
    , ("dotnetRunApp",       ("DOTNET_RunApp", 3))
    , ("dotnetAddChild",     ("DOTNET_AddChild", 3))
    , ("dotnetSetStr",       ("DOTNET_SetPropStr", 4))
    , ("dotnetSetInt",       ("DOTNET_SetPropInt", 4))
    , ("dotnetSet",          ("DOTNET_SetProp", 4))
    , ("dotnetCallStr",      ("DOTNET_CallStr", 4))
    , ("dotnetCall",         ("DOTNET_Call", 3))
    , ("dotnetToString",     ("DOTNET_ToString", 2))
    , ("dotnetGet",          ("DOTNET_GetProp", 3))
    , ("dotnetNew",          ("DOTNET_New", 2))
    , ("dotnetOn",           ("DOTNET_Subscribe", 4))
    , ("unpackCString",      ("unpackCStringHash", 1))
    , ("appendString",       ("appendStringHash", 2))
    , ("putStrLn",           ("putStrLnHash_IO", 2))
    , ("putStr",             ("putStrHash_IO", 2))
    , ("getLine",            ("getLineHash_IO", 1))
    , ("hFlush",             ("hFlushHash_IO", 1))
    ]

ilKnownFunction :: String -> Maybe (String, Int)
ilKnownFunction n =
    let stripped = ilStripGhcSuffix (ilStripModulePrefix n)
    in
    -- 1. Try exact match after stripping module prefix + GHC suffix
    case Map.lookup stripped ilKnownFunctionMap of
        Just x  -> Just x
        -- 2. Fall back to prefix matching on stripped name
        Nothing -> case filter (\(prefix, _) -> prefix `isPrefixOf` stripped) ilKnownFunctionPrefixes of
            ((_, x):_) -> Just x
            []         -> Nothing

-- Resolve known function to full IL call signature
-- Special cases: unpackCStringHash takes string, not CLOSURE
-- DOTNET_ methods use the dotnetClass instead of primopsClass
ilKnownFunctionSig :: String -> Int -> String
ilKnownFunctionSig "unpackCStringHash" _ =
    closureType ++ " " ++ primopsClass ++ "::unpackCStringHash(string)"
ilKnownFunctionSig method nargs
    | "DOTNET_" `isPrefixOf` method =
        let realMethod = drop 7 method  -- strip "DOTNET_"
        in closureType ++ " " ++ dotnetClass ++ "::" ++ realMethod ++ "(" ++ args ++ ")"
    | otherwise =
        closureType ++ " " ++ primopsClass ++ "::" ++ method ++ "(" ++ args ++ ")"
    where args = intercalateComma (replicate nargs closureType)

-- Known foreign calls
ilKnownForeignCall :: String -> Maybe String
ilKnownForeignCall "hs_free_stable_ptr" = Just "ldnull"
ilKnownForeignCall "hs_free_fun_ptr"    = Just "ldnull"
ilKnownForeignCall n
    | "unpackCString" `isInfixOf` n = Just "unpackCStringHash"
    | otherwise = Nothing

------------------------------------------------------------------------
-- Primitive boxing types (mirrors CSharpGen.primBoxType)
------------------------------------------------------------------------
ilPrimBoxType :: String -> Maybe String
ilPrimBoxType "I#" = Just "int32"
ilPrimBoxType "C#" = Just "char"
ilPrimBoxType "D#" = Just "float64"
ilPrimBoxType "F#" = Just "float32"
ilPrimBoxType "W#" = Just "uint32"
ilPrimBoxType _    = Nothing

------------------------------------------------------------------------
-- Helper: build CLOSURE[] array on IL stack
------------------------------------------------------------------------
-- Emits IL to create a new CLOSURE[] with elements from the given code generators
ilBuildArray :: [ILM String] -> ILM String
ilBuildArray [] = return $ "ldc.i4 0\nnewarr " ++ closureType
ilBuildArray elems = do
    let n = length elems
    parts <- mapM (\(i, gen) -> do
        val <- gen
        return $ concat
            [ "dup\n"
            , "ldc.i4 " ++ show i ++ "\n"
            , val ++ "\n"
            , "stelem.ref"
            ]) (zip [0..] elems)
    return $ "ldc.i4 " ++ show n ++ "\nnewarr " ++ closureType ++ "\n" ++ unlines' parts

-- Build array from StgArgs
ilBuildArgArray :: [StgArg] -> ILM String
ilBuildArgArray args = ilBuildArray (map ilConvertArg args)

-- Build array from Var list (for freeVars)
ilBuildVarArray :: [Var] -> ILM String
ilBuildVarArray [] = return $ "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
ilBuildVarArray vars = ilBuildArray (map (\v -> ilLookupVar (var2IdName v)) vars)

------------------------------------------------------------------------
-- Utility
------------------------------------------------------------------------
intercalateComma :: [String] -> String
intercalateComma [] = ""
intercalateComma [x] = x
intercalateComma (x:xs) = x ++ ", " ++ intercalateComma xs

unlines' :: [String] -> String
unlines' = concatMap (\s -> s ++ "\n")

-- Indent every non-empty line of a multi-line string
indentBlock :: Int -> String -> String
indentBlock n = unlines . map (\l -> if null l then "" else replicate n ' ' ++ l) . lines

------------------------------------------------------------------------
-- ILable typeclass
------------------------------------------------------------------------
class ILable a where
    toIL :: a -> ILM String

------------------------------------------------------------------------
-- ILable DotNetExpr — Expression Generation
------------------------------------------------------------------------
-- Each expression generates IL that leaves one CLOSURE on the stack

instance ILable DotNetExpr where
    toIL (RAWSTG _) = return "// [NOT IMPLEMENTED] RAWSTG\nldnull"
    toIL (VAR v) = ilLookupVar v
    toIL (LITERAL l) = return $ ilLiteral l
    toIL (UNBOXED_TUPLE args) = do
        arr <- ilBuildArgArray args
        return $ arr ++ "\nnewobj instance void " ++ unboxedTupleType ++ "::.ctor(" ++ closureArrayType ++ ")"

    toIL (FUNCALL n1 args) = do
        case ilKnownFunction n1 of
            Just (method, arity) | length args == arity -> do
                -- Known function with matching arity → direct PRIMOPS call
                argCode <- mapM ilConvertArg args
                let sig = ilKnownFunctionSig method (length args)
                return $ unlines' argCode ++ "call " ++ sig
            _ -> do
                -- Check for direct call optimization
                arities <- gets ilTopLevelArities
                let cleanName = funString2IL n1
                case Map.lookup cleanName arities of
                    Just arity | arity == length args -> do
                        -- Direct call: bypass STG.APPLY
                        -- Top-level freeVars are always CLOSURE.EMPTY
                        let emptyFvs = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
                        argsArr <- ilBuildArgArray args
                        tail' <- emitTailPrefix
                        let sig = closureType ++ " " ++ moduleClass ++ "::" ++ ilName (cleanName ++ "__body") ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
                        return $ emptyFvs ++ "\n" ++ argsArr ++ "\n" ++ tail' ++ "call " ++ sig
                    _ -> do
                        -- Unknown function → STG.APPLY
                        fnCode <- ilLookupVar n1
                        argsArr <- ilBuildArgArray args
                        tail' <- emitTailPrefix
                        let sig = closureType ++ " " ++ stgClass ++ "::APPLY(" ++ closureType ++ ", " ++ closureArrayType ++ ")"
                        return $ fnCode ++ "\n" ++ argsArr ++ "\n" ++ tail' ++ "call " ++ sig

    toIL (CONCALL n1 tag args) = do
        let n = funString2IL n1
        case ilPrimBoxType n1 of
            Just ilType -> ilPrimBoxArg ilType args
            Nothing -> do
                arr <- ilBuildArgArray args
                return $ "ldc.i4 " ++ show tag ++ "\n" ++ arr ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ") // " ++ n

    toIL (PRIMOP n1 args) = do
        argCode <- mapM ilConvertArg args
        let method = funString2IL n1
        let sig = closureType ++ " " ++ primopsClass ++ "::" ++ method ++ "(" ++ intercalateComma (replicate (length args) closureType) ++ ")"
        return $ unlines' argCode ++ "call " ++ sig

    toIL (PRIMCALL n1 args) = do
        argCode <- mapM ilConvertArg args
        return $ unlines' argCode ++ "// [PRIMCALL] " ++ n1 ++ "\nldnull"

    toIL (FOREIGNCALL n1 args) = do
        let n = funString2IL n1
        case ilKnownForeignCall n of
            Just "ldnull" -> return $ "ldnull // foreign no-op: " ++ n
            Just method -> do
                argCode <- mapM ilConvertArg args
                let sig = closureType ++ " " ++ primopsClass ++ "::" ++ method ++ "(" ++ intercalateComma (replicate (length args) closureType) ++ ")"
                return $ unlines' argCode ++ "call " ++ sig
            Nothing -> return $ "// [FOREIGN] " ++ n ++ "\nldnull"

    -- LET: generate binding, then body
    toIL (LET obj bodyExpr) = do
        let vn = funString2IL (name obj)
        addLocal vn closureType
        objCode <- withTailPos False $ toILObj obj
        bodyCode <- toIL bodyExpr
        return $ "// let " ++ vn ++ "\n" ++ objCode ++ "\nstloc " ++ ilName vn ++ "\n" ++ bodyCode

    -- LETREC: forward-declare all as null, assign, then body
    toIL (LETREC bindings bodyExpr) = do
        -- Declare locals
        let names = map (funString2IL . name) bindings
        mapM_ (\n -> addLocal n closureType) names
        let decls = concatMap (\n -> "ldnull\nstloc " ++ ilName n ++ "\n") names
        -- Assign
        assigns <- withTailPos False $ mapM (\obj -> do
            code <- toILObj obj
            return $ code ++ "\nstloc " ++ ilName (funString2IL (name obj)) ++ "\n"
            ) bindings
        bodyCode <- toIL bodyExpr
        return $ "// letrec\n" ++ decls ++ concat assigns ++ bodyCode

    -- CASEDEFAULT: eval scrutinee, bind, then body
    toIL (CASEDEFAULT n e re _altType) = do
        let vn = funString2IL n
        addLocal vn closureType
        scrutCode <- withTailPos False $ toILEval e
        bodyCode <- toIL re
        return $ "// case default " ++ vn ++ "\n" ++ scrutCode ++ "\nstloc " ++ ilName vn ++ "\n" ++ bodyCode

    -- CASESIMPLE: eval, destructure single alt, body
    toIL (CASESIMPLE n e (con, bndrs, re) altType) = do
        let vn = funString2IL n
        addLocal vn closureType
        scrutCode <- withTailPos False $ toILEval e
        destr <- ilDestructure bndrs vn altType con
        bodyCode <- toIL re
        return $ "// case simple " ++ vn ++ "\n" ++ scrutCode ++ "\nstloc " ++ ilName vn ++ "\n" ++ destr ++ bodyCode

    -- CASE: eval, switch on tag/value
    toIL (CASE n e def cases altType) = do
        let vn = funString2IL n
        addLocal vn closureType
        scrutCode <- withTailPos False $ toILEval e
        -- Generate switch
        switchCode <- ilGenSwitch vn cases def altType
        return $ "// case " ++ vn ++ "\n" ++ scrutCode ++ "\nstloc " ++ ilName vn ++ "\n" ++ switchCode

------------------------------------------------------------------------
-- IL evaluation helper
------------------------------------------------------------------------
-- For case scrutinee: if primop, just generate code; otherwise wrap in STG.EVAL
toILEval :: DotNetExpr -> ILM String
toILEval e@(PRIMOP _ _) = toIL e
toILEval e = do
    code <- toIL e
    let evalSig = closureType ++ " " ++ stgClass ++ "::EVAL(" ++ closureType ++ ")"
    return $ code ++ "\ncall " ++ evalSig

------------------------------------------------------------------------
-- Tail call prefix
------------------------------------------------------------------------
emitTailPrefix :: ILM String
emitTailPrefix = do
    tp <- inTailPosition
    return $ if tp then "tail.\n" else ""

------------------------------------------------------------------------
-- Prim box argument for IL
------------------------------------------------------------------------
ilPrimBoxArg :: String -> [StgArg] -> ILM String
ilPrimBoxArg ilType [StgLitArg lit] =
    return $ ilLiteralRaw lit ++ "\nnewobj instance void " ++ conprimType ilType ++ "::.ctor(!0)"
ilPrimBoxArg _ilType [StgVarArg x] = do
    -- Variable is already a CONPRIM, just load it
    case ilKnownNullaryCon (ilStripModulePrefix (var2IdName x)) of
        Just il -> return il
        Nothing -> ilLookupVar (var2IdName x)
ilPrimBoxArg ilType args = do
    -- Fallback: load first arg raw
    code <- ilConvertArgRaw (head args)
    return $ code ++ "\nnewobj instance void " ++ conprimType ilType ++ "::.ctor(!0)"

------------------------------------------------------------------------
-- Case destructuring
------------------------------------------------------------------------
ilDestructure :: [String] -> String -> AltType -> AltCon -> ILM String
ilDestructure bndrs vn altType (DataAlt dc) = case ilPrimBoxType (showGhc dc) of
    Just _csType -> ilDestructurePrimBox bndrs vn
    Nothing      -> ilDestructureByAltType bndrs vn altType
ilDestructure bndrs vn altType _ = ilDestructureByAltType bndrs vn altType

ilDestructurePrimBox :: [String] -> String -> ILM String
ilDestructurePrimBox [b] vn = do
    let bn = funString2IL b
    addLocal bn closureType
    return $ "ldloc " ++ ilName vn ++ "\nstloc " ++ ilName bn ++ "\n"
ilDestructurePrimBox _ _ = return ""

ilDestructureByAltType :: [String] -> String -> AltType -> ILM String
ilDestructureByAltType bndrs vn (AlgAlt _) = ilDestructureCON bndrs vn
ilDestructureByAltType _ _ (PrimAlt _) = return ""  -- scrutinee IS the value
ilDestructureByAltType bndrs vn (MultiValAlt _) = ilDestructureUnboxedTuple bndrs vn
ilDestructureByAltType bndrs vn _ = ilDestructureCON bndrs vn

ilDestructureCON :: [String] -> String -> ILM String
ilDestructureCON bndrs vn = do
    parts <- mapM (\(i, b) -> do
        let bn = funString2IL b
        addLocal bn closureType
        return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conType ++ "\ncallvirt instance " ++ closureArrayType ++ " " ++ conType ++ "::get_Vals()\nldc.i4 " ++ show i ++ "\nldelem.ref\nstloc " ++ ilName bn ++ "\n"
        ) (zip [0..] bndrs)
    return $ concat parts

ilDestructureUnboxedTuple :: [String] -> String -> ILM String
ilDestructureUnboxedTuple bndrs vn = do
    parts <- mapM (\(i, b) -> do
        let bn = funString2IL b
        addLocal bn closureType
        return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ unboxedTupleType ++ "\nldfld " ++ closureArrayType ++ " " ++ unboxedTupleType ++ "::Fields\nldc.i4 " ++ show i ++ "\nldelem.ref\nstloc " ++ ilName bn ++ "\n"
        ) (zip [0..] bndrs)
    return $ concat parts

------------------------------------------------------------------------
-- Case switch generation
------------------------------------------------------------------------
ilGenSwitch :: String -> [(AltCon, [String], DotNetExpr)] -> Maybe DotNetExpr -> AltType -> ILM String
ilGenSwitch vn cases mdef altType = do
    endLabel <- freshLabel "CASE_END"
    -- Generate switch expression (get tag/value on stack)
    switchExpr <- ilCaseSwitchExpr vn altType
    -- Generate labels for each case
    caseLabels <- mapM (\(i, _) -> freshLabel ("CASE_ALT_" ++ show i)) (zip [0..] cases)
    defLabel <- freshLabel "CASE_DEFAULT"
    -- Build switch table for AlgAlt (tag-based)
    -- For PrimAlt, use sequential if-else
    branchCode <- case altType of
        AlgAlt _ -> ilGenAlgSwitch switchExpr cases caseLabels defLabel endLabel vn altType mdef
        PrimAlt _ -> ilGenPrimSwitch switchExpr cases caseLabels defLabel endLabel vn altType mdef
        _ -> ilGenAlgSwitch switchExpr cases caseLabels defLabel endLabel vn altType mdef
    return branchCode

ilCaseSwitchExpr :: String -> AltType -> ILM String
ilCaseSwitchExpr vn (AlgAlt _) =
    return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conType ++ "\nldfld int32 " ++ conType ++ "::__CONSTAG__"
ilCaseSwitchExpr vn (PrimAlt IntRep) =
    return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conprimType "int32" ++ "\ncallvirt instance !0 " ++ conprimType "int32" ++ "::get_Val()"
ilCaseSwitchExpr vn (PrimAlt WordRep) =
    return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conprimType "uint32" ++ "\ncallvirt instance !0 " ++ conprimType "uint32" ++ "::get_Val()"
ilCaseSwitchExpr vn (PrimAlt DoubleRep) =
    return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conprimType "float64" ++ "\ncallvirt instance !0 " ++ conprimType "float64" ++ "::get_Val()"
ilCaseSwitchExpr vn _ =
    return $ "ldloc " ++ ilName vn ++ "\ncastclass " ++ conprimType "int32" ++ "\ncallvirt instance !0 " ++ conprimType "int32" ++ "::get_Val()"

-- Algebraic switch (on constructor tag)
ilGenAlgSwitch :: String -> [(AltCon, [String], DotNetExpr)] -> [String] -> String -> String -> String -> AltType -> Maybe DotNetExpr -> ILM String
ilGenAlgSwitch switchExpr cases caseLabels defLabel endLabel vn altType mdef = do
    -- Emit branches using brtrue/beq for each case
    branches <- mapM (\((altCon, bndrs, ex), label) -> do
        destr <- ilDestructureByAltType bndrs vn altType
        bodyCode <- toIL ex
        let tag = altConToTag altCon
        return (tag, label, destr ++ bodyCode)
        ) (zip cases caseLabels)
    -- Emit: load tag, compare with each case
    let branchTests = concatMap (\(tag, label, _) ->
            switchExpr ++ "\nldc.i4 " ++ show tag ++ "\nbeq " ++ label ++ "\n"
            ) branches
    -- Default
    defCode <- case mdef of
            Just defExpr -> do
                code <- toIL defExpr
                return $ defLabel ++ ":\n" ++ code ++ "\nbr " ++ endLabel ++ "\n"
            Nothing ->
                return $ defLabel ++ ":\nnewobj instance void [System.Runtime]System.Exception::.ctor()\nthrow\n"
    -- Branch bodies
    let bodies = concatMap (\(_, label, body) ->
            label ++ ":\n" ++ body ++ "\nbr " ++ endLabel ++ "\n"
            ) branches
    -- Local for result
    resultLocal <- freshLabel "case_result"
    addLocal resultLocal closureType
    return $ branchTests ++ "br " ++ defLabel ++ "\n" ++ bodies ++ defCode ++ endLabel ++ ":\n"

-- Prim switch (sequential comparisons)
ilGenPrimSwitch :: String -> [(AltCon, [String], DotNetExpr)] -> [String] -> String -> String -> String -> AltType -> Maybe DotNetExpr -> ILM String
ilGenPrimSwitch switchExpr cases caseLabels defLabel endLabel vn altType mdef = do
    branches <- mapM (\((altCon, bndrs, ex), label) -> do
        bodyCode <- toIL ex
        let litVal = altConToILLitRaw altCon
        return (litVal, label, bodyCode)
        ) (zip cases caseLabels)
    let branchTests = concatMap (\(litVal, label, _) ->
            switchExpr ++ "\n" ++ litVal ++ "\nbeq " ++ label ++ "\n"
            ) branches
    defCode <- case mdef of
            Just defExpr -> do
                code <- toIL defExpr
                return $ defLabel ++ ":\n" ++ code ++ "\nbr " ++ endLabel ++ "\n"
            Nothing ->
                return $ defLabel ++ ":\nnewobj instance void [System.Runtime]System.Exception::.ctor()\nthrow\n"
    let bodies = concatMap (\(_, label, body) ->
            label ++ ":\n" ++ body ++ "\nbr " ++ endLabel ++ "\n"
            ) branches
    return $ branchTests ++ "br " ++ defLabel ++ "\n" ++ bodies ++ defCode ++ endLabel ++ ":\n"

altConToTag :: AltCon -> Int
altConToTag (DataAlt dc) = dataConTag dc
altConToTag (LitAlt _) = 0  -- shouldn't happen for AlgAlt
altConToTag DEFAULT = 0

altConToILLitRaw :: AltCon -> String
altConToILLitRaw (LitAlt lit) = ilLiteralRaw lit
altConToILLitRaw _ = "ldc.i4 0"

------------------------------------------------------------------------
-- Generate IL for a DotNetObj (used in LET/LETREC context)
-- Returns IL code that leaves a CLOSURE value on the stack
------------------------------------------------------------------------
toILObj :: DotNetObj -> ILM String
toILObj (STRINGLIT _ bs) = do
    return $ "ldstr " ++ show (BS.unpack bs) ++ "\ncall " ++ closureType ++ " " ++ primopsClass ++ "::unpackCStringHash(string)"

toILObj (CON _ n1 tag ar) = case ilPrimBoxType n1 of
    Just ilType -> ilPrimBoxArg ilType ar
    Nothing -> do
        arr <- ilBuildArgArray ar
        return $ "ldc.i4 " ++ show tag ++ "\n" ++ arr ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"

toILObj obj@(FUN n fv ar c) = do
    -- Generate nested static method for the body
    let cleanName = funString2IL n
    methodName <- freshMethodName cleanName
    bodyCode <- ilGenClosureMethod methodName fv ar c True
    addNestedMethod bodyCode
    -- Build freeVars array
    fvArr <- ilBuildVarArray fv
    -- Create FUN: new FUN(freeVars, arity, bodyMethodRef)
    -- IL: load freeVars, load arity, create delegate from ldftn, newobj FUN
    let arity = length ar
    let delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
    return $ fvArr ++ "\nldc.i4 " ++ show arity
        ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
        ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
        ++ "\nnewobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")"

toILObj obj@(THUNK n fv _ c) = do
    let cleanName = funString2IL n
    methodName <- freshMethodName cleanName
    bodyCode <- ilGenClosureMethod methodName fv [] c False
    addNestedMethod bodyCode
    fvArr <- ilBuildVarArray fv
    let delegateType = "class [System.Runtime]System.Func`2<" ++ closureArrayType ++ ", " ++ closureType ++ ">"
    return $ fvArr
        ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ")"
        ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
        ++ "\nnewobj instance void " ++ thunkType ++ "::.ctor(" ++ closureArrayType ++ ", " ++ delegateType ++ ")"

toILObj obj@(ONCE n fv _ c) = toILObj (THUNK n fv [] c)  -- ONCE treated as THUNK

------------------------------------------------------------------------
-- Generate a static method for a FUN/THUNK body
------------------------------------------------------------------------
ilGenClosureMethod :: String -> [Var] -> [Var] -> DotNetExpr -> Bool -> ILM String
ilGenClosureMethod methodName fv args bodyExpr isFun = do
    -- Save state
    savedLocals <- getLocals
    savedFvs <- ilReadFreeVars
    savedTail <- gets ilInTailPosition
    clearLocals
    modify (\s -> s { ilInTailPosition = True })

    -- Generate body with freeVars in scope
    let argUnpack = if isFun
            then concatMap (\(i, v) ->
                let vn = funString2IL (var2IdName v)
                in "ldarg __args\nldc.i4 " ++ show i ++ "\nldelem.ref\nstloc " ++ ilName vn ++ "\n"
                ) (zip [0..] args)
            else ""
    let argLocals = if isFun
            then map (\v -> (funString2IL (var2IdName v), closureType)) args
            else []
    mapM_ (\(n,t) -> addLocal n t) argLocals

    bodyCode <- ilWithFreeVars fv (toIL bodyExpr)

    locals <- getLocals

    -- Build method
    let sig = if isFun
            then closureType ++ " " ++ ilName methodName ++ "(" ++ closureArrayType ++ " __freeVars, " ++ closureArrayType ++ " __args) cil managed"
            else closureType ++ " " ++ ilName methodName ++ "(" ++ closureArrayType ++ " __freeVars) cil managed"
    let localsDecl = if null locals then ""
            else "  .locals init (\n" ++ intercalateComma (map (\(n,t) -> "    " ++ t ++ " " ++ ilName n) locals) ++ "\n  )\n"
    let method = unlines
            [ ".method public static hidebysig " ++ sig ++ " {"
            , localsDecl
            , indentBlock 2 argUnpack
            , indentBlock 2 bodyCode
            , "  ret"
            , "}"
            ]

    -- Restore state
    modify (\s -> s { ilLocals = savedLocals, ilFreeVars = savedFvs, ilInTailPosition = savedTail })
    return method

------------------------------------------------------------------------
-- Top-level object IL generation (for fields + .cctor)
------------------------------------------------------------------------
data TopLevelIL = TopLevelIL
    { tlField  :: String    -- .field declaration
    , tlInit   :: String    -- .cctor init code
    , tlMethod :: String    -- body method (if FUN/THUNK)
    }

genTopLevelIL :: DotNetObj -> ILM TopLevelIL
genTopLevelIL (STRINGLIT n bs) = do
    let cleanName = funString2IL n
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName
    let initCode = "ldstr " ++ show (BS.unpack bs) ++ "\ncall " ++ closureType ++ " " ++ primopsClass ++ "::unpackCStringHash(string)\nstsfld " ++ ilFieldRef cleanName
    return $ TopLevelIL field initCode ""

genTopLevelIL (CON n n1 tag ar) = do
    let cleanName = funString2IL n
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName
    initCode <- case ilPrimBoxType n1 of
        Just ilType -> do
            code <- ilPrimBoxArg ilType ar
            return $ code ++ "\nstsfld " ++ ilFieldRef cleanName
        Nothing -> do
            arr <- ilBuildArgArray ar
            return $ "ldc.i4 " ++ show tag ++ "\n" ++ arr ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\nstsfld " ++ ilFieldRef cleanName
    return $ TopLevelIL field initCode ""

genTopLevelIL obj@(FUN n fv ar c) = do
    let cleanName = funString2IL n
    let methodName = cleanName ++ "__body"
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName

    -- Generate body method
    clearLocals
    clearNestedMethods
    bodyMethod <- ilGenClosureMethod methodName fv ar c True
    nestedMethods <- getNestedMethods
    clearNestedMethods

    -- Generate .cctor init
    let arity = length ar
    let fvInit = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"  -- top-level has no free vars
    let delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
    let initCode = fvInit ++ "\nldc.i4 " ++ show arity
            ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
            ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
            ++ "\nnewobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef cleanName

    return $ TopLevelIL field initCode (bodyMethod ++ "\n" ++ unlines nestedMethods)

genTopLevelIL obj@(THUNK n fv _ c) = do
    let cleanName = funString2IL n
    let methodName = cleanName ++ "__body"
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName

    clearLocals
    clearNestedMethods
    bodyMethod <- ilGenClosureMethod methodName fv [] c False
    nestedMethods <- getNestedMethods
    clearNestedMethods

    let fvInit = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
    let delegateType = "class [System.Runtime]System.Func`2<" ++ closureArrayType ++ ", " ++ closureType ++ ">"
    let initCode = fvInit
            ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ")"
            ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
            ++ "\nnewobj instance void " ++ thunkType ++ "::.ctor(" ++ closureArrayType ++ ", " ++ delegateType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef cleanName

    return $ TopLevelIL field initCode (bodyMethod ++ "\n" ++ unlines nestedMethods)

genTopLevelIL obj@(ONCE n fv _ c) = genTopLevelIL (THUNK n fv [] c)

------------------------------------------------------------------------
-- Hot-Path Helpers
------------------------------------------------------------------------
tailApplyHelper :: String
tailApplyHelper = unlines
    [ ".method public static hidebysig " ++ closureType ++ " TailApply(" ++ closureType ++ " f, " ++ closureArrayType ++ " args) cil managed {"
    , "  .locals init ("
    , "    " ++ closureType ++ " entered"
    , "  )"
    , "  ldarg f"
    , "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()"
    , "  stloc entered"
    , "  ldloc entered"
    , "  isinst " ++ funType
    , "  brfalse CHECK_PAP"
    , "  ldloc entered"
    , "  castclass " ++ funType
    , "  ldarg args"
    , "  tail."
    , "  callvirt instance " ++ closureType ++ " " ++ funType ++ "::Call(" ++ closureArrayType ++ ")"
    , "  ret"
    , "CHECK_PAP:"
    , "  ldloc entered"
    , "  isinst " ++ papType
    , "  brfalse APPLY_ERROR"
    , "  ldloc entered"
    , "  castclass " ++ papType
    , "  ldarg args"
    , "  tail."
    , "  callvirt instance " ++ closureType ++ " " ++ papType ++ "::Call(" ++ closureArrayType ++ ")"
    , "  ret"
    , "APPLY_ERROR:"
    , "  ldstr \"TailApply: not a function\""
    , "  newobj instance void [System.Runtime]System.Exception::.ctor(string)"
    , "  throw"
    , "}"
    ]

------------------------------------------------------------------------
-- Build top-level arity map from DotNetProgram
------------------------------------------------------------------------
buildArityMap :: DotNetProgram -> Map String Int
buildArityMap = foldl addEntry Map.empty
    where
        addEntry m (FUN n _ ar _) = Map.insert (funString2IL n) (length ar) m
        addEntry m _ = m

------------------------------------------------------------------------
-- Main entry points
------------------------------------------------------------------------

-- Convert STG bindings to DotNetProgram (reusing Compiler.hs)
stgToIL :: [CgStgTopBinding] -> DotNetProgram
stgToIL = stg2DotNet

-- Generate complete .il file from DotNetProgram
generateILFile :: DotNetProgram -> String
generateILFile program =
    let arities = buildArityMap program
        st = initialILState arities
        (topLevels, _finalState) = runState (mapM genTopLevelIL program) st
        fields = map tlField topLevels
        inits = map tlInit topLevels
        methods = map tlMethod topLevels
        mainName = findILMainName program
    in assemblyFile fields methods inits mainName

-- | Find the main binding name (module-qualified, e.g., "Example.main")
findILMainName :: DotNetProgram -> String
findILMainName [] = "main"
findILMainName (obj:rest) =
    let n = name obj
    in if ilEndsWith "main" n then n else findILMainName rest
    where ilEndsWith suffix s = drop (max 0 (length s - length suffix)) s == suffix

assemblyFile :: [String] -> [String] -> [String] -> String -> String
assemblyFile fields methods inits mainName = unlines $
    [ "// Auto-generated by hsdotnet compiler — IL backend"
    , ".assembly extern System.Runtime {"
    , "  .publickeytoken = (B0 3F 5F 7F 11 D5 0A 3A)"
    , "}"
    , ".assembly extern System.Linq.Expressions {}"
    , ".assembly extern rts {}"
    , "// Avalonia assembly references (needed for .NET interop with GUI)"
    , ".assembly extern Avalonia.Base {}"
    , ".assembly extern Avalonia.Controls {}"
    , ".assembly extern Avalonia.Desktop {}"
    , ".assembly extern Avalonia.Themes.Simple {}"
    , ".assembly Generated {"
    , "  .ver 1:0:0:0"
    , "}"
    , ".module Generated.dll"
    , ""
    , ".class public abstract auto ansi sealed beforefieldinit " ++ moduleClass
    , "  extends [System.Runtime]System.Object"
    , "{"
    , ""
    , "// ========== Static Fields =========="
    ] ++
    map (\f -> "  " ++ f) fields ++
    [ ""
    , "// ========== Body Methods =========="
    ] ++
    map (\m -> indentBlock 2 m) (filter (not . null) methods) ++
    [ ""
    , "// ========== Hot-Path Helpers =========="
    , indentBlock 2 tailApplyHelper
    , ""
    , "// ========== Static Initializer =========="
    , "  .method private specialname rtspecialname static void .cctor() cil managed {"
    ] ++
    map (\i -> indentBlock 4 i) inits ++
    [ "    ret"
    , "  }"
    , ""
    , "// ========== Entry Point =========="
    , "  .method public static void Main(string[] args) cil managed {"
    , "    .entrypoint"
    , "    ldsfld " ++ ilFieldRef (funString2IL mainName)
    , "    call void " ++ stgClass ++ "::RunMain(" ++ closureType ++ ")"
    , "    ret"
    , "  }"
    , ""
    , "} // end class " ++ moduleClass
    ]
