{-# LANGUAGE ScopedTypeVariables, StandaloneDeriving, RecordWildCards, DataKinds #-}
{-
  IL Backend for hsdotnet compiler.
  Generates .NET CIL assembly text from IRObj/IRExpr IR.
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
-- Inline Primop Types
------------------------------------------------------------------------

data PrimType = PrimInt | PrimWord | PrimDouble | PrimFloat | PrimChar
    deriving (Eq, Show)

data InlinePrimop
    = BinaryArith PrimType String    -- arg type, IL opcode (add/sub/mul/and/or/xor)
    | BinaryCmp PrimType String      -- arg type, IL compare (ceq/cgt/clt)
    | BinaryCmpNeg PrimType String   -- compare then negate (for >=, <=, /=)
    | UnaryOp PrimType String        -- arg type, IL opcode (neg/not)
    | UnaryMath String               -- System.Math method name (Exp, Sin, etc.)
    | BinaryMath String              -- System.Math binary (Pow)
    | Conv PrimType PrimType         -- from -> to type conversion
    | ShiftOp PrimType String        -- shift opcode (shl/shr/shr.un)
    | Narrow String                  -- IL conv instruction (conv.i1, conv.u1, etc.)
    | NotInlinable                   -- fall back to RTS call

primTypeToIL :: PrimType -> String
primTypeToIL PrimInt    = "int32"
primTypeToIL PrimWord   = "unsigned int32"
primTypeToIL PrimDouble = "float64"
primTypeToIL PrimFloat  = "float32"
primTypeToIL PrimChar   = "char"

primTypeToConprim :: PrimType -> String
primTypeToConprim PrimInt    = conprimType "int32"
primTypeToConprim PrimWord   = conprimType "unsigned int32"
primTypeToConprim PrimDouble = conprimType "float64"
primTypeToConprim PrimFloat  = conprimType "float32"
primTypeToConprim PrimChar   = conprimType "char"

-- | Unbox: load CLOSURE, ENTER, cast to CONPRIM<T>, load Val field
ilUnbox :: PrimType -> String -> String
ilUnbox pt code = code ++ "\ncallvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()"
    ++ "\ncastclass " ++ primTypeToConprim pt
    ++ "\ncallvirt instance !0 " ++ primTypeToConprim pt ++ "::get_Val()"

-- | Rebox: wrap raw value in new CONPRIM<T>
ilRebox :: PrimType -> String
ilRebox pt = "newobj instance void " ++ primTypeToConprim pt ++ "::.ctor(!0)"

-- | Rebox comparison result as CONPRIM<int32>
ilReboxInt :: String
ilReboxInt = ilRebox PrimInt

-- | IL conversion opcode for type conversions
ilConvOpcode :: PrimType -> PrimType -> String
ilConvOpcode PrimInt    PrimDouble = "conv.r8"
ilConvOpcode PrimInt    PrimFloat  = "conv.r4"
ilConvOpcode PrimInt    PrimWord   = "conv.u4"
ilConvOpcode PrimInt    PrimChar   = "conv.u2"
ilConvOpcode PrimWord   PrimInt    = "conv.i4"
ilConvOpcode PrimDouble PrimInt    = "conv.i4"
ilConvOpcode PrimDouble PrimFloat  = "conv.r4"
ilConvOpcode PrimFloat  PrimInt    = "conv.i4"
ilConvOpcode PrimFloat  PrimDouble = "conv.r8"
ilConvOpcode PrimChar   PrimInt    = "conv.i4"
ilConvOpcode _ _ = "nop // unknown conv"

inlinePrimopMap :: Map String InlinePrimop
inlinePrimopMap = Map.fromList
    -- Int# arithmetic
    [ ("PlusHash",       BinaryArith PrimInt "add")
    , ("MinusHash",      BinaryArith PrimInt "sub")
    , ("StarHash",       BinaryArith PrimInt "mul")
    -- Int# comparisons
    , ("EqEqHash",       BinaryCmp PrimInt "ceq")
    , ("SlashEqHash",    BinaryCmpNeg PrimInt "ceq")
    , ("GTHash",         BinaryCmp PrimInt "cgt")
    , ("GTEqHash",       BinaryCmpNeg PrimInt "clt")
    , ("LTHash",         BinaryCmp PrimInt "clt")
    , ("LTEqHash",       BinaryCmpNeg PrimInt "cgt")
    , ("negateIntHash",  UnaryOp PrimInt "neg")
    -- Double# arithmetic
    , ("PlusHashHash",   BinaryArith PrimDouble "add")
    , ("MinusHashHash",  BinaryArith PrimDouble "sub")
    , ("StarHashHash",   BinaryArith PrimDouble "mul")
    , ("SlashHashHash",  BinaryArith PrimDouble "div")
    -- Double# comparisons
    , ("EqEqHashHash",   BinaryCmp PrimDouble "ceq")
    , ("SlashEqHashHash", BinaryCmpNeg PrimDouble "ceq")
    , ("GTHashHash",     BinaryCmp PrimDouble "cgt")
    , ("GTEqHashHash",   BinaryCmpNeg PrimDouble "clt")
    , ("LTHashHash",     BinaryCmp PrimDouble "clt")
    , ("LTEqHashHash",   BinaryCmpNeg PrimDouble "cgt")
    -- Double# math
    , ("negateDoubleHash", UnaryOp PrimDouble "neg")
    , ("fabsDoubleHash", UnaryMath "Abs")
    , ("expDoubleHash",  UnaryMath "Exp")
    , ("logDoubleHash",  UnaryMath "Log")
    , ("sqrtDoubleHash", UnaryMath "Sqrt")
    , ("sinDoubleHash",  UnaryMath "Sin")
    , ("cosDoubleHash",  UnaryMath "Cos")
    , ("tanDoubleHash",  UnaryMath "Tan")
    , ("asinDoubleHash", UnaryMath "Asin")
    , ("acosDoubleHash", UnaryMath "Acos")
    , ("atanDoubleHash", UnaryMath "Atan")
    , ("StarStarHashHash", BinaryMath "Pow")
    -- Word# arithmetic
    , ("plusWordHash",   BinaryArith PrimWord "add")
    , ("minusWordHash",  BinaryArith PrimWord "sub")
    , ("timesWordHash",  BinaryArith PrimWord "mul")
    -- Word# comparisons
    , ("gtWordHash",     BinaryCmp PrimWord "cgt.un")
    , ("geWordHash",     BinaryCmpNeg PrimWord "clt.un")
    , ("eqWordHash",     BinaryCmp PrimWord "ceq")
    , ("neWordHash",     BinaryCmpNeg PrimWord "ceq")
    , ("ltWordHash",     BinaryCmp PrimWord "clt.un")
    , ("leWordHash",     BinaryCmpNeg PrimWord "cgt.un")
    -- Bitwise Int#
    , ("andIHash",       BinaryArith PrimInt "and")
    , ("orIHash",        BinaryArith PrimInt "or")
    , ("xorIHash",       BinaryArith PrimInt "xor")
    , ("notIHash",       UnaryOp PrimInt "not")
    -- Bitwise Word#
    , ("andHash",        BinaryArith PrimWord "and")
    , ("orHash",         BinaryArith PrimWord "or")
    , ("xorHash",        BinaryArith PrimWord "xor")
    , ("notHash",        UnaryOp PrimWord "not")
    -- Shifts (Int#)
    , ("uncheckedIShiftLHash",  ShiftOp PrimInt "shl")
    , ("uncheckedIShiftRAHash", ShiftOp PrimInt "shr")
    , ("uncheckedIShiftRLHash", ShiftOp PrimInt "shr.un")
    -- Shifts (Word#)
    , ("uncheckedShiftLHash",   ShiftOp PrimWord "shl")
    , ("uncheckedShiftRLHash",  ShiftOp PrimWord "shr.un")
    -- Char# comparisons
    , ("gtCharHash",     BinaryCmp PrimChar "cgt")
    , ("geCharHash",     BinaryCmpNeg PrimChar "clt")
    , ("eqCharHash",     BinaryCmp PrimChar "ceq")
    , ("neCharHash",     BinaryCmpNeg PrimChar "ceq")
    , ("ltCharHash",     BinaryCmp PrimChar "clt")
    , ("leCharHash",     BinaryCmpNeg PrimChar "cgt")
    -- Char# conversions
    , ("ordHash",        Conv PrimChar PrimInt)
    , ("chrHash",        Conv PrimInt PrimChar)
    -- Float# arithmetic
    , ("plusFloatHash",    BinaryArith PrimFloat "add")
    , ("minusFloatHash",   BinaryArith PrimFloat "sub")
    , ("timesFloatHash",   BinaryArith PrimFloat "mul")
    , ("divideFloatHash",  BinaryArith PrimFloat "div")
    , ("negateFloatHash",  UnaryOp PrimFloat "neg")
    , ("fabsFloatHash",    UnaryMath "Abs")
    -- Float# comparisons
    , ("gtFloatHash",     BinaryCmp PrimFloat "cgt")
    , ("geFloatHash",     BinaryCmpNeg PrimFloat "clt")
    , ("eqFloatHash",     BinaryCmp PrimFloat "ceq")
    , ("neFloatHash",     BinaryCmpNeg PrimFloat "ceq")
    , ("ltFloatHash",     BinaryCmp PrimFloat "clt")
    , ("leFloatHash",     BinaryCmpNeg PrimFloat "cgt")
    -- Conversions
    , ("int2DoubleHash",   Conv PrimInt PrimDouble)
    , ("double2IntHash",   Conv PrimDouble PrimInt)
    , ("int2FloatHash",    Conv PrimInt PrimFloat)
    , ("float2IntHash",    Conv PrimFloat PrimInt)
    , ("float2DoubleHash", Conv PrimFloat PrimDouble)
    , ("double2FloatHash", Conv PrimDouble PrimFloat)
    , ("int2WordHash",     Conv PrimInt PrimWord)
    , ("word2IntHash",     Conv PrimWord PrimInt)
    -- Narrowing
    , ("narrow8IntHash",   Narrow "conv.i1")
    , ("narrow16IntHash",  Narrow "conv.i2")
    , ("narrow32IntHash",  Narrow "nop")
    , ("narrow8WordHash",  Narrow "conv.u1")
    , ("narrow16WordHash", Narrow "conv.u2")
    , ("narrow32WordHash", Narrow "nop")
    ]

-- | Generate inline IL for a primop, or Nothing to fall back to RTS call
emitInlinePrimop :: InlinePrimop -> [StgArg] -> ILM (Maybe String)
emitInlinePrimop (BinaryArith pt opcode) [a, b] = do
    aCode <- ilConvertArg a
    bCode <- ilConvertArg b
    return $ Just $ ilUnbox pt aCode ++ "\n" ++ ilUnbox pt bCode
        ++ "\n" ++ opcode ++ "\n" ++ ilRebox pt
emitInlinePrimop (BinaryCmp pt opcode) [a, b] = do
    aCode <- ilConvertArg a
    bCode <- ilConvertArg b
    return $ Just $ ilUnbox pt aCode ++ "\n" ++ ilUnbox pt bCode
        ++ "\n" ++ opcode ++ "\n" ++ ilReboxInt
emitInlinePrimop (BinaryCmpNeg pt opcode) [a, b] = do
    aCode <- ilConvertArg a
    bCode <- ilConvertArg b
    return $ Just $ ilUnbox pt aCode ++ "\n" ++ ilUnbox pt bCode
        ++ "\n" ++ opcode ++ "\nldc.i4.0\nceq\n" ++ ilReboxInt
emitInlinePrimop (UnaryOp pt opcode) [a] = do
    aCode <- ilConvertArg a
    return $ Just $ ilUnbox pt aCode ++ "\n" ++ opcode ++ "\n" ++ ilRebox pt
emitInlinePrimop (UnaryMath fn) [a] = do
    aCode <- ilConvertArg a
    return $ Just $ ilUnbox PrimDouble aCode
        ++ "\ncall float64 [System.Runtime]System.Math::" ++ fn ++ "(float64)"
        ++ "\n" ++ ilRebox PrimDouble
emitInlinePrimop (BinaryMath fn) [a, b] = do
    aCode <- ilConvertArg a
    bCode <- ilConvertArg b
    return $ Just $ ilUnbox PrimDouble aCode ++ "\n" ++ ilUnbox PrimDouble bCode
        ++ "\ncall float64 [System.Runtime]System.Math::" ++ fn ++ "(float64, float64)"
        ++ "\n" ++ ilRebox PrimDouble
emitInlinePrimop (Conv from to) [a] = do
    aCode <- ilConvertArg a
    return $ Just $ ilUnbox from aCode
        ++ "\n" ++ ilConvOpcode from to ++ "\n" ++ ilRebox to
emitInlinePrimop (ShiftOp pt opcode) [a, b] = do
    aCode <- ilConvertArg a
    bCode <- ilConvertArg b
    -- Shift amount is always Int#
    return $ Just $ ilUnbox pt aCode ++ "\n" ++ ilUnbox PrimInt bCode
        ++ "\n" ++ opcode ++ "\n" ++ ilRebox pt
emitInlinePrimop (Narrow conv) [a] = do
    aCode <- ilConvertArg a
    let convCode = if conv == "nop" then "" else "\n" ++ conv
    return $ Just $ ilUnbox PrimInt aCode ++ convCode ++ "\n" ++ ilRebox PrimInt
emitInlinePrimop NotInlinable _ = return Nothing
emitInlinePrimop _ _ = return Nothing  -- arity mismatch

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
funChar2IL '&' = "Amp"
funChar2IL '|' = "Pipe"
funChar2IL '^' = "Caret"
funChar2IL '!' = "Bang"
funChar2IL '~' = "Tilde"
funChar2IL '/' = "Slash"
funChar2IL '%' = "Pct"
funChar2IL '@' = "At"
funChar2IL '?' = "Ques"
funChar2IL '\\' = "Bslash"
funChar2IL '(' = "LP"
funChar2IL ')' = "RP"
funChar2IL ',' = "Com"
funChar2IL ' ' = "_"
funChar2IL '{' = "LB"
funChar2IL '}' = "RB"
funChar2IL ';' = "Semi"
funChar2IL '[' = "_"
funChar2IL ']' = "_"
funChar2IL '\'' = "Prime"
funChar2IL c
  | c >= 'a' && c <= 'z' = [c]
  | c >= 'A' && c <= 'Z' = [c]
  | c >= '0' && c <= '9' = [c]
  | c == '_' = [c]
  | otherwise = "U" ++ show (fromEnum c)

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
    -- ghc-prim: GHC.Classes (Eq/Ord class methods and boolean ops)
    , ("not",                ("ghcNot", 1))
    , ("&&",                 ("ghcAndBool", 2))
    , ("||",                 ("ghcOrBool", 2))
    , ("eqInt",              ("ghcEqInt", 2))
    , ("neInt",              ("ghcNeInt", 2))
    , ("ltInt",              ("ghcLtInt", 2))
    , ("leInt",              ("ghcLeInt", 2))
    , ("gtInt",              ("ghcGtInt", 2))
    , ("geInt",              ("ghcGeInt", 2))
    , ("eqWord",             ("ghcEqWord", 2))
    , ("neWord",             ("ghcNeWord", 2))
    , ("ltWord",             ("ghcLtWord", 2))
    , ("leWord",             ("ghcLeWord", 2))
    , ("gtWord",             ("ghcGtWord", 2))
    , ("geWord",             ("ghcGeWord", 2))
    , ("eqChar",             ("ghcEqChar", 2))
    , ("neChar",             ("ghcNeChar", 2))
    , ("eqFloat",            ("ghcEqFloat", 2))
    , ("eqDouble",           ("ghcEqDouble", 2))
    , ("divInt#",            ("ghcDivIntHash", 2))
    , ("modInt#",            ("ghcModIntHash", 2))
    -- ghc-prim: GHC.Types
    , ("isTrue#",            ("isTrueHash", 1))
    -- ghc-bignum: Integer operations
    , ("integerAdd",         ("integerAdd", 2))
    , ("integerSub",         ("integerSub", 2))
    , ("integerMul",         ("integerMul", 2))
    , ("integerNegate",      ("integerNegate", 1))
    , ("integerAbs",         ("integerAbs", 1))
    , ("integerSignum",      ("integerSignum", 1))
    , ("integerQuot",        ("integerQuot", 2))
    , ("integerRem",         ("integerRem", 2))
    , ("integerDiv",         ("integerDiv", 2))
    , ("integerMod",         ("integerMod", 2))
    , ("integerEq",          ("integerEq", 2))
    , ("integerNe",          ("integerNe", 2))
    , ("integerLt",          ("integerLt", 2))
    , ("integerLe",          ("integerLe", 2))
    , ("integerGt",          ("integerGt", 2))
    , ("integerGe",          ("integerGe", 2))
    , ("integerCompare",     ("integerCompare", 2))
    , ("integerFromInt",     ("integerFromInt", 1))
    , ("integerFromInt#",    ("integerFromIntHash", 1))
    , ("integerToInt",       ("integerToInt", 1))
    , ("integerToInt#",      ("integerToIntHash", 1))
    , ("integerAnd",         ("integerAnd", 2))
    , ("integerOr",          ("integerOr", 2))
    , ("integerXor",         ("integerXor", 2))
    , ("integerShiftL",      ("integerShiftL", 2))
    , ("integerShiftR",      ("integerShiftR", 2))
    , ("integerEncodeDouble#", ("integerEncodeDoubleHash", 2))
    , ("integerToDouble#",   ("integerToDoubleHash", 1))
    , ("integerEncodeFloat#",("integerEncodeFloatHash", 2))
    , ("integerToFloat#",    ("integerToFloatHash", 1))
    -- ghc-bignum: Natural operations
    , ("naturalAdd",         ("naturalAdd", 2))
    , ("naturalSub",         ("naturalSub", 2))
    , ("naturalMul",         ("naturalMul", 2))
    , ("naturalQuot",        ("naturalQuot", 2))
    , ("naturalRem",         ("naturalRem", 2))
    , ("naturalEq",          ("naturalEq", 2))
    , ("naturalNe",          ("naturalNe", 2))
    , ("naturalLt",          ("naturalLt", 2))
    , ("naturalLe",          ("naturalLe", 2))
    , ("naturalGt",          ("naturalGt", 2))
    , ("naturalGe",          ("naturalGe", 2))
    , ("naturalCompare",     ("naturalCompare", 2))
    , ("naturalFromInt",     ("naturalFromInt", 1))
    , ("naturalToInt",       ("naturalToInt", 1))
    , ("naturalToWord#",     ("naturalToWordHash", 1))
    , ("naturalFromWord#",   ("naturalFromWordHash", 1))
    , ("integerToNatural",   ("integerToNatural", 1))
    , ("naturalToInteger",   ("naturalToInteger", 1))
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
    -- ghc-prim and ghc-bignum prefixes
    , ("integerEncodeDouble", ("integerEncodeDoubleHash", 2))
    , ("integerEncodeFloat",  ("integerEncodeFloatHash", 2))
    , ("integerToDouble",    ("integerToDoubleHash", 1))
    , ("integerToFloat",     ("integerToFloatHash", 1))
    , ("integerFromInt",     ("integerFromIntHash", 1))
    , ("integerToInt",       ("integerToIntHash", 1))
    , ("naturalToWord",      ("naturalToWordHash", 1))
    , ("naturalFromWord",    ("naturalFromWordHash", 1))
    , ("integerAdd",         ("integerAdd", 2))
    , ("integerSub",         ("integerSub", 2))
    , ("integerMul",         ("integerMul", 2))
    , ("integerNegate",      ("integerNegate", 1))
    , ("integerAbs",         ("integerAbs", 1))
    , ("integerSignum",      ("integerSignum", 1))
    , ("integerQuot",        ("integerQuot", 2))
    , ("integerRem",         ("integerRem", 2))
    , ("integerDiv",         ("integerDiv", 2))
    , ("integerMod",         ("integerMod", 2))
    , ("integerEq",          ("integerEq", 2))
    , ("integerNe",          ("integerNe", 2))
    , ("integerLt",          ("integerLt", 2))
    , ("integerLe",          ("integerLe", 2))
    , ("integerGt",          ("integerGt", 2))
    , ("integerGe",          ("integerGe", 2))
    , ("integerCompare",     ("integerCompare", 2))
    , ("naturalAdd",         ("naturalAdd", 2))
    , ("naturalSub",         ("naturalSub", 2))
    , ("naturalMul",         ("naturalMul", 2))
    , ("naturalQuot",        ("naturalQuot", 2))
    , ("naturalRem",         ("naturalRem", 2))
    , ("naturalEq",          ("naturalEq", 2))
    , ("naturalNe",          ("naturalNe", 2))
    , ("naturalLt",          ("naturalLt", 2))
    , ("naturalLe",          ("naturalLe", 2))
    , ("naturalGt",          ("naturalGt", 2))
    , ("naturalGe",          ("naturalGe", 2))
    , ("naturalCompare",     ("naturalCompare", 2))
    , ("naturalFromInt",     ("naturalFromInt", 1))
    , ("naturalToInt",       ("naturalToInt", 1))
    , ("integerToNatural",   ("integerToNatural", 1))
    , ("naturalToInteger",   ("naturalToInteger", 1))
    , ("isTrue#",            ("isTrueHash", 1))
    , ("divInt#",            ("ghcDivIntHash", 2))
    , ("modInt#",            ("ghcModIntHash", 2))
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
-- ILable IRExpr — Expression Generation
------------------------------------------------------------------------
-- Each expression generates IL that leaves one CLOSURE on the stack

instance ILable IRExpr where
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
                -- Skip direct call for IO-overridden functions (must go through field)
                arities <- gets ilTopLevelArities
                let cleanName = funString2IL n1
                let ioOverrideNames = ["SystemDotIODotputStr", "SystemDotIODotputStrLn"
                                      , "GHCDotIODotHandleDotTextDothPutStr", "GHCDotIODotHandleDotTextDothPutStrLn"]
                case Map.lookup cleanName arities of
                    Just arity | arity == length args && cleanName `notElem` ioOverrideNames -> do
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
        let method = funString2IL n1
        -- Try inline primop first
        case Map.lookup method inlinePrimopMap of
            Just iprim -> do
                result <- emitInlinePrimop iprim args
                case result of
                    Just code -> return $ "// inline: " ++ method ++ "\n" ++ code
                    Nothing -> fallbackPrimopCall method args
            Nothing -> fallbackPrimopCall method args
      where
        fallbackPrimopCall m as = do
            argCode <- mapM ilConvertArg as
            let sig = closureType ++ " " ++ primopsClass ++ "::" ++ m ++ "(" ++ intercalateComma (replicate (length as) closureType) ++ ")"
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

    -- LETREC: forward-declare all as null, assign, backpatch freeVars, then body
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
        -- Backpatch: fix freeVar slots that captured null due to forward references
        let patches = concatMap (ilLetrecBackpatch names) bindings
        bodyCode <- toIL bodyExpr
        return $ "// letrec\n" ++ decls ++ concat assigns ++ patches ++ bodyCode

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
    -- CASE branches are NOT in tail position (they branch to a merge label, not ret)
    toIL (CASE n e def cases altType) = do
        let vn = funString2IL n
        addLocal vn closureType
        scrutCode <- withTailPos False $ toILEval e
        -- Generate switch (branches not in tail position due to br CASE_END)
        switchCode <- withTailPos False $ ilGenSwitch vn cases def altType
        return $ "// case " ++ vn ++ "\n" ++ scrutCode ++ "\nstloc " ++ ilName vn ++ "\n" ++ switchCode

------------------------------------------------------------------------
-- LETREC backpatching: fix freeVar slots referencing sibling LETREC bindings
------------------------------------------------------------------------
ilLetrecBackpatch :: [String] -> IRObj -> String
ilLetrecBackpatch _names (CON {}) = ""
ilLetrecBackpatch _names (STRINGLIT {}) = ""
ilLetrecBackpatch _names (SELECTOR {}) = ""
ilLetrecBackpatch _names (CONWRAPPER {}) = ""
ilLetrecBackpatch names obj =
    let n' = funString2IL (name obj)
        fv = freeVars obj
        patchSlots = [ (i, funString2IL (var2IdName v))
                     | (i, v) <- zip [0..] fv
                     , funString2IL (var2IdName v) `elem` names ]
        -- Determine if FUN or THUNK for cast type
        castType = case obj of
            FUN {} -> funType
            _      -> thunkType
        freeVarsGetter = case obj of
            FUN {} -> "callvirt instance " ++ closureArrayType ++ " " ++ funType ++ "::get_FreeVars()"
            _      -> "callvirt instance " ++ closureArrayType ++ " " ++ thunkType ++ "::get_FreeVars()"
    in if null patchSlots then ""
       else concatMap (\(i, vn) ->
            "// backpatch " ++ n' ++ "._freeVars[" ++ show i ++ "] = " ++ vn ++ "\n"
            ++ "ldloc " ++ ilName n' ++ "\n"
            ++ "castclass " ++ castType ++ "\n"
            ++ freeVarsGetter ++ "\n"
            ++ "ldc.i4 " ++ show i ++ "\n"
            ++ "ldloc " ++ ilName vn ++ "\n"
            ++ "stelem.ref\n"
            ) patchSlots

------------------------------------------------------------------------
-- IL evaluation helper
------------------------------------------------------------------------
-- For case scrutinee: if primop, just generate code; otherwise wrap in STG.EVAL
toILEval :: IRExpr -> ILM String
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
ilGenSwitch :: String -> [(AltCon, [String], IRExpr)] -> Maybe IRExpr -> AltType -> ILM String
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
ilGenAlgSwitch :: String -> [(AltCon, [String], IRExpr)] -> [String] -> String -> String -> String -> AltType -> Maybe IRExpr -> ILM String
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
ilGenPrimSwitch :: String -> [(AltCon, [String], IRExpr)] -> [String] -> String -> String -> String -> AltType -> Maybe IRExpr -> ILM String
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
-- Generate IL for a IRObj (used in LET/LETREC context)
-- Returns IL code that leaves a CLOSURE value on the stack
------------------------------------------------------------------------
toILObj :: IRObj -> ILM String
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

-- SELECTOR and CONWRAPPER are handled by genTopLevelIL directly (not via toILObj)
toILObj (SELECTOR _ _) = return "// SELECTOR: should not reach toILObj"
toILObj (CONWRAPPER _ _ _) = return "// CONWRAPPER: should not reach toILObj"

------------------------------------------------------------------------
-- Generate a static method for a FUN/THUNK body
------------------------------------------------------------------------
ilGenClosureMethod :: String -> [Var] -> [Var] -> IRExpr -> Bool -> ILM String
ilGenClosureMethod methodName fv args bodyExpr isFun = do
    -- Save state
    savedLocals <- getLocals
    savedFvs <- ilReadFreeVars
    savedTail <- gets ilInTailPosition
    clearLocals
    modify (\s -> s { ilInTailPosition = True })

    -- Generate body with freeVars in scope
    -- Deduplicate args: void-rep phantom args can share the same name (e.g. "void").
    -- Skip duplicates — they are never referenced in the body.
    let dedupArgs seen [] = []
        dedupArgs seen ((i, v):rest) =
            let vn = funString2IL (var2IdName v)
            in if vn `elem` seen
               then dedupArgs seen rest
               else (i, v, vn) : dedupArgs (vn : seen) rest
        dedupedArgs = if isFun then dedupArgs [] (zip [0..] args) else []
    let argUnpack = concatMap (\(i, _v, vn) ->
                "ldarg __args\nldc.i4 " ++ show i ++ "\nldelem.ref\nstloc " ++ ilName vn ++ "\n"
                ) dedupedArgs
    let argLocals = map (\(_i, _v, vn) -> (vn, closureType)) dedupedArgs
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

genTopLevelIL :: IRObj -> ILM TopLevelIL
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

genTopLevelIL (SELECTOR n idx) = do
    let cleanName = funString2IL n
    let methodName = cleanName ++ "__sel"
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName

    clearLocals
    clearNestedMethods

    -- Generate selector body method: takes dict via args[0], returns Vals[idx]
    let bodyMethod = ".method private static " ++ closureType ++ " " ++ ilName methodName
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  castclass " ++ conType ++ "\n"
            ++ "  callvirt instance " ++ closureArrayType ++ " " ++ conType ++ "::get_Vals()\n"
            ++ "  ldc.i4 " ++ show idx ++ "\n  ldelem.ref\n"
            ++ "  ret\n}\n"

    let fvInit = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
    let delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
    let initCode = fvInit ++ "\nldc.i4 1"
            ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
            ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
            ++ "\nnewobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef cleanName

    return $ TopLevelIL field initCode bodyMethod

genTopLevelIL (CONWRAPPER n tag arity) = do
    let cleanName = funString2IL n
    let field = ".field public static " ++ closureType ++ " " ++ ilName cleanName

    clearLocals
    clearNestedMethods

    if arity == 0
        then do
            let initCode = "ldc.i4 " ++ show tag
                    ++ "\nldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
                    ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
                    ++ "\nstsfld " ++ ilFieldRef cleanName
            return $ TopLevelIL field initCode ""
        else do
            let methodName = cleanName ++ "__wrap"
            let bodyMethod = ".method private static " ++ closureType ++ " " ++ ilName methodName
                    ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
                    ++ "  .maxstack 8\n"
                    ++ "  ldc.i4 " ++ show tag ++ "\n"
                    ++ "  ldarg.1\n"
                    ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
                    ++ "  ret\n}\n"
            let fvInit = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
            let delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
            let initCode = fvInit ++ "\nldc.i4 " ++ show arity
                    ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
                    ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
                    ++ "\nnewobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")"
                    ++ "\nstsfld " ++ ilFieldRef cleanName
            return $ TopLevelIL field initCode bodyMethod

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
-- Build top-level arity map from IRProgram
------------------------------------------------------------------------
buildArityMap :: IRProgram -> Map String Int
buildArityMap = foldl addEntry Map.empty
    where
        addEntry m (FUN n _ ar _) = Map.insert (funString2IL n) (length ar) m
        addEntry m _ = m

------------------------------------------------------------------------
-- External Stubs (ghc-prim, ghc-bignum — same as jsExternalStubs but in IL)
------------------------------------------------------------------------

-- | Helper: generate a static field + .cctor init for a CON with given tag and empty vals
ilStubCON :: String -> Int -> (String, String)
ilStubCON stubName tag =
    let field = ".field public static " ++ closureType ++ " " ++ ilName stubName
        initCode = "ldc.i4 " ++ show tag
            ++ "\nldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
            ++ "\nnewobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef stubName
    in (field, initCode)

-- | Helper: generate a static field + .cctor init for a CONPRIM<long> stub
ilStubCONPRIM :: String -> String -> (String, String)
ilStubCONPRIM stubName val =
    let field = ".field public static " ++ closureType ++ " " ++ ilName stubName
        initCode = val
            ++ "\nnewobj instance void " ++ conprimType "int64" ++ "::.ctor(!0)"
            ++ "\nstsfld " ++ ilFieldRef stubName
    in (field, initCode)

-- | Helper: generate a FUN stub with a body method
ilStubFUN :: String -> Int -> String -> (String, String, String)
ilStubFUN stubName arity bodyIL =
    let field = ".field public static " ++ closureType ++ " " ++ ilName stubName
        methodName = stubName ++ "__stub"
        bodyMethod = ".method private static " ++ closureType ++ " " ++ ilName methodName
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ bodyIL
            ++ "  ret\n}\n"
        delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
        initCode = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
            ++ "\nldc.i4 " ++ show arity
            ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")"
            ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
            ++ "\nnewobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef stubName
    in (field, initCode, bodyMethod)

-- | Helper: generate a THUNK stub that throws (for $tc* type constructor reps)
ilStubTHUNK :: String -> String -> (String, String, String)
ilStubTHUNK stubName errorMsg =
    let field = ".field public static " ++ closureType ++ " " ++ ilName stubName
        methodName = stubName ++ "__thk"
        bodyMethod = ".method private static " ++ closureType ++ " " ++ ilName methodName
            ++ "(" ++ closureArrayType ++ " fv) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldstr " ++ show errorMsg ++ "\n"
            ++ "  newobj instance void [System.Runtime]System.Exception::.ctor(string)\n"
            ++ "  throw\n}\n"
        delegateType = "class [System.Runtime]System.Func`2<" ++ closureArrayType ++ ", " ++ closureType ++ ">"
        initCode = "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY"
            ++ "\nldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ")"
            ++ "\nnewobj instance void " ++ delegateType ++ "::.ctor(object, native int)"
            ++ "\nnewobj instance void " ++ thunkType ++ "::.ctor(" ++ closureArrayType ++ ", " ++ delegateType ++ ")"
            ++ "\nstsfld " ++ ilFieldRef stubName
    in (field, initCode, bodyMethod)

-- | Helper: generate a FUN that acts as a selector (extracts Vals[i] from dict)
ilStubSelectorFUN :: String -> Int -> (String, String, String)
ilStubSelectorFUN stubName idx =
    let bodyIL = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  castclass " ++ conType ++ "\n"
            ++ "  callvirt instance " ++ closureArrayType ++ " " ++ conType ++ "::get_Vals()\n"
            ++ "  ldc.i4 " ++ show idx ++ "\n  ldelem.ref\n"
    in ilStubFUN stubName 1 bodyIL

-- | Helper: generate a FUN that calls a PRIMOPS method with N args from args[]
ilStubPrimopsFUN :: String -> String -> Int -> (String, String, String)
ilStubPrimopsFUN stubName primopMethod arity =
    let loadArgs = concatMap (\i -> "  ldarg.1\n  ldc.i4 " ++ show i ++ "\n  ldelem.ref\n") [0..arity-1]
        sig = closureType ++ " " ++ primopsClass ++ "::" ++ primopMethod ++ "(" ++ intercalateComma (replicate arity closureType) ++ ")"
        bodyIL = loadArgs ++ "  call " ++ sig ++ "\n"
    in ilStubFUN stubName arity bodyIL

-- | All external stubs for the IL backend
-- Returns (fields, inits, methods) to splice into the assembly
ilExternalStubs :: ([String], [String], [String])
ilExternalStubs =
    let
        -- GHC.Types: Ordering constructors
        conStubs =
            [ ilStubCON "GHCDotTypesDotLT" 1
            , ilStubCON "GHCDotTypesDotEQ" 2
            , ilStubCON "GHCDotTypesDotGT" 3
            -- Runtime rep constructors
            , ilStubCON "GHCDotTypesDotLifted" 1
            , ilStubCON "GHCDotTypesDotUnlifted" 2
            , ilStubCON "GHCDotTypesDotDoubleElemRep" 1
            , ilStubCON "GHCDotTypesDotInt8ElemRep" 1
            , ilStubCON "GHCDotTypesDotVec2" 1
            , ilStubCON "GHCDotTypesDotVec64" 1
            ]
        conFields = map fst conStubs
        conInits = map snd conStubs

        -- GHC.Classes: class method selectors
        selectorStubs =
            [ ilStubSelectorFUN "GHCDotClassesDotEqEq" 0       -- == from Eq dict
            , ilStubSelectorFUN "GHCDotClassesDotSlashEq" 1    -- /= from Eq dict
            , ilStubSelectorFUN "GHCDotClassesDotDLRp1Ord" 0   -- $p1Ord: Eq dict from Ord
            , ilStubSelectorFUN "GHCDotClassesDotcompare" 1
            , ilStubSelectorFUN "GHCDotClassesDotLT" 2         -- < from Ord
            , ilStubSelectorFUN "GHCDotClassesDotLTEq" 3
            , ilStubSelectorFUN "GHCDotClassesDotGT" 4
            , ilStubSelectorFUN "GHCDotClassesDotGTEq" 5
            , ilStubSelectorFUN "GHCDotClassesDotmax" 6
            , ilStubSelectorFUN "GHCDotClassesDotmin" 7
            ]
        selFields = map (\(f,_,_) -> f) selectorStubs
        selInits = map (\(_,i,_) -> i) selectorStubs
        selMethods = map (\(_,_,m) -> m) selectorStubs

        -- GHC.Classes: boolean operators
        boolStubs =
            [ ilStubPrimopsFUN "GHCDotClassesDotnot" "ghcNot" 1
            , ilStubPrimopsFUN "GHCDotClassesDotAmpAmp" "ghcAndBool" 2
            , ilStubPrimopsFUN "GHCDotClassesDotPipePipe" "ghcOrBool" 2
            ]
        -- (%%): constraint passing, just return second arg
        lpPctBody = "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
        lpPctStub = ilStubFUN "GHCDotClassesDotLPPctPctRP" 2 lpPctBody

        -- divModInt# variants
        divModStubs =
            [ ilStubPrimopsFUN "GHCDotClassesDotdivModIntHash" "ghcDivIntHash" 2   -- simplified
            , ilStubPrimopsFUN "GHCDotClassesDotdivInt8Hash" "ghcDivIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotmodInt8Hash" "ghcModIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotdivInt16Hash" "ghcDivIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotmodInt16Hash" "ghcModIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotdivInt32Hash" "ghcDivIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotmodInt32Hash" "ghcModIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotdivModInt16Hash" "ghcDivIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotdivModInt32Hash" "ghcDivIntHash" 2
            , ilStubPrimopsFUN "GHCDotClassesDotdivModInt8Hash" "ghcDivIntHash" 2
            ]
        allBoolStubs = boolStubs ++ [lpPctStub] ++ divModStubs
        boolFields = map (\(f,_,_) -> f) allBoolStubs
        boolInits = map (\(_,i,_) -> i) allBoolStubs
        boolMethods = map (\(_,_,m) -> m) allBoolStubs

        -- GHC.Classes: Eq/Ord dict instances
        -- Simple Eq dicts: CON(1, [eqFn, neFn])
        -- We create the eq/ne FUNs as separate methods then construct CON dicts
        eqDictStubs = concatMap mkIlEqDict
            [ "GHCDotClassesDotDLRfEqInt"
            , "GHCDotClassesDotDLRfEqWord"
            , "GHCDotClassesDotDLRfEqChar"
            , "GHCDotClassesDotDLRfEqFloat"
            , "GHCDotClassesDotDLRfEqDouble"
            ]
        eqBoolStub = mkIlEqTagDict "GHCDotClassesDotDLRfEqBool"
        eqOrdStub = mkIlEqTagDict "GHCDotClassesDotDLRfEqOrdering"
        eqTyConStub = mkIlEqDict "GHCDotClassesDotDLRfEqTyCon"

        -- Ord dict instances
        ordDictStubs = concatMap mkIlOrdDict
            [ ("GHCDotClassesDotDLRfOrdInt", "GHCDotClassesDotDLRfEqInt")
            , ("GHCDotClassesDotDLRfOrdWord", "GHCDotClassesDotDLRfEqWord")
            , ("GHCDotClassesDotDLRfOrdChar", "GHCDotClassesDotDLRfEqChar")
            , ("GHCDotClassesDotDLRfOrdFloat", "GHCDotClassesDotDLRfEqFloat")
            , ("GHCDotClassesDotDLRfOrdDouble", "GHCDotClassesDotDLRfEqDouble")
            ]
        ordBoolStub = mkIlOrdTagDict "GHCDotClassesDotDLRfOrdBool" "GHCDotClassesDotDLRfEqBool"
        ordOrdStub = mkIlOrdTagDict "GHCDotClassesDotDLRfOrdOrdering" "GHCDotClassesDotDLRfEqOrdering"

        -- Tuple Ord instances — simplified stubs
        ordTupleStubs = concatMap (\(n, ar) -> mkIlOrdTupleDict n ar)
            [ ("GHCDotClassesDotDLRfOrdLPRP", 0)
            , ("GHCDotClassesDotDLRfOrdSolo", 0)
            , ("GHCDotClassesDotDLRfOrdLPComRP", 2)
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

        allDictEntries = eqDictStubs ++ eqBoolStub ++ eqOrdStub ++ eqTyConStub
                      ++ ordDictStubs ++ ordBoolStub ++ ordOrdStub ++ ordTupleStubs
        dictFields = [ f | (f, _, _) <- allDictEntries ]
        dictInits = [ i | (_, i, _) <- allDictEntries ]
        dictMethods = [ m | (_, _, m) <- allDictEntries, not (null m) ]

        -- GHC.Magic: runRW#
        runRWBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance\n"
            ++ "  stelem.ref\n"
            ++ "  call " ++ closureType ++ " " ++ stgClass ++ "::APPLY(" ++ closureType ++ ", " ++ closureArrayType ++ ")\n"
        runRWStub = ilStubFUN "GHCDotMagicDotrunRWHash" 2 runRWBody

        -- GHC.Prim stubs
        primConStubs =
            [ ilStubCON "GHCDotPrimDotproxyHash" 1
            , ilStubCON "GHCDotPrimDotLPHashHashRP" 1
            ]
        -- getThreadAllocationCounter#
        getThreadAllocBody = "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldc.i4.0\n  newobj instance void " ++ conprimType "int32" ++ "::.ctor(!0)\n  stelem.ref\n"
            ++ "  newobj instance void " ++ unboxedTupleType ++ "::.ctor(" ++ closureArrayType ++ ")\n"
        getThreadAllocStub = ilStubFUN "GHCDotPrimDotExtDotgetThreadAllocationCounterHash" 1 getThreadAllocBody

        -- sameMutVar#, sameMVar#, etc.
        sameRefBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
            ++ "  ceq\n  newobj instance void " ++ conprimType "int32" ++ "::.ctor(!0)\n"
        sameRefStubs =
            [ ilStubFUN "GHCDotPrimDotPtrEqDotsameMutVarHash" 2 sameRefBody
            , ilStubFUN "GHCDotPrimDotPtrEqDotsameMVarHash" 2 sameRefBody
            , ilStubFUN "GHCDotPrimDotPtrEqDotsameMutableArrayHash" 2 sameRefBody
            , ilStubFUN "GHCDotPrimDotPtrEqDotsameTVarHash" 2 sameRefBody
            ]

        -- bigNat stubs
        bigNatBody0 = "  ldc.i4.0\n  newobj instance void " ++ conprimType "int32" ++ "::.ctor(!0)\n"
        bigNatIdBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
        bigNatStubs =
            [ ilStubFUN "GHCDotNumDotBigNatDotbigNatIndexHash" 2 bigNatBody0
            , ilStubFUN "GHCDotNumDotBigNatDotunBigNat" 1 bigNatIdBody
            ]

        -- isTrue# stub
        isTrueStub = ilStubPrimopsFUN "GHCDotPrimDotisTrueHash" "isTrueHash" 1

        -- Collect all FUN-like stubs (field, init, method triples)
        funTriples = [runRWStub, getThreadAllocStub, isTrueStub]
                  ++ sameRefStubs ++ bigNatStubs
        funFields = map (\(f,_,_) -> f) funTriples
        funInits = map (\(_,i,_) -> i) funTriples
        funMethods = map (\(_,_,m) -> m) funTriples

        -- $tc* type constructor reps (lazy stubs)
        tcGHCTypes = map (\n -> ilStubTHUNK ("GHCDotTypesDotDLRtc" ++ n) ("ghc-prim stub: GHC.Types.$tc" ++ n ++ " not implemented"))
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
        tcOther = map (\(m, n) -> ilStubTHUNK (m ++ "DotDLRtc" ++ n) (m ++ ".$tc" ++ n ++ " not implemented"))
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
            , ("GHCDotIODotException", "IOException"), ("GHCDotIODotException", "SomeAsyncException")
            ]
        allTcStubs = tcGHCTypes ++ tcOther
        tcFields = map (\(f,_,_) -> f) allTcStubs
        tcInits = map (\(_,i,_) -> i) allTcStubs
        tcMethods = map (\(_,_,m) -> m) allTcStubs

        -- Integer operations
        intBin2 = [ "integerAdd", "integerSub", "integerMul", "integerQuot", "integerRem"
                  , "integerDiv", "integerMod", "integerAnd", "integerOr", "integerXor"
                  , "integerShiftL", "integerShiftR" ]
        intUn1 = [ "integerNegate", "integerAbs", "integerSignum", "integerFromInt", "integerToInt" ]
        intCmp2 = [ "integerEq", "integerNe", "integerLt", "integerLe", "integerGt", "integerGe", "integerCompare" ]
        intMisc = [ ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerFromIntHash" "integerFromIntHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToIntHash" "integerToIntHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerEncodeDoubleHash" "integerEncodeDoubleHash" 2
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToDoubleHash" "integerToDoubleHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerEncodeFloatHash" "integerEncodeFloatHash" 2
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToFloatHash" "integerToFloatHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToNatural" "integerToNatural" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToNaturalClamp" "integerToNatural" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToNaturalThrow" "integerToNatural" 1
                  , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerFromNatural" "naturalToInteger" 1
                  ]
        integerStubs = map (\n -> ilStubPrimopsFUN ("GHCDotNumDotIntegerDot" ++ n) n 2) intBin2
                    ++ map (\n -> ilStubPrimopsFUN ("GHCDotNumDotIntegerDot" ++ n) n 1) intUn1
                    ++ map (\n -> ilStubPrimopsFUN ("GHCDotNumDotIntegerDot" ++ n) n 2) intCmp2
                    ++ intMisc
        -- integerZero
        intZero = ilStubCONPRIM "GHCDotNumDotIntegerDotintegerZero" "ldc.i8 0"

        -- Natural operations
        natBin2 = [ "naturalAdd", "naturalSub", "naturalMul", "naturalQuot", "naturalRem"
                  , "naturalEq", "naturalNe", "naturalLt", "naturalLe", "naturalGt", "naturalGe", "naturalCompare" ]
        natUn1 = [ "naturalFromInt", "naturalToInt" ]
        natMisc = [ ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalToWordHash" "naturalToWordHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalFromWord" "naturalFromWordHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalFromWordHash" "naturalFromWordHash" 1
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalToInteger" "naturalToInteger" 1
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalSubThrow" "naturalSub" 2
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalSubUnsafe" "naturalSub" 2
                  , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalCheck" "naturalFromInt" 1  -- identity passthrough
                  ]
        naturalStubs = map (\n -> ilStubPrimopsFUN ("GHCDotNumDotNaturalDot" ++ n) n 2) natBin2
                    ++ map (\n -> ilStubPrimopsFUN ("GHCDotNumDotNaturalDot" ++ n) n 1) natUn1
                    ++ natMisc
        natZero = ilStubCONPRIM "GHCDotNumDotNaturalDotnaturalZero" "ldc.i8 0"

        -- Additional Integer# comparison primops (return Int# not Bool)
        intHashCmps =
            [ ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerEqHash" "integerEq" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerNeHash" "integerNe" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerLtHash" "integerLt" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerLeHash" "integerLe" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerGtHash" "integerGt" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerGeHash" "integerGe" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerShiftLHash" "integerShiftL" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerShiftRHash" "integerShiftR" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerFromWordHash" "integerFromIntHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerFromWord64Hash" "integerFromIntHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToWordHash" "integerToIntHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerToWord64Hash" "integerToIntHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerComplement" "integerNegate" 1
            ]

        -- Eq/Ord for Integer/Natural
        intEqOrd =
            [ ilStubPrimopsFUN "GHCDotNumDotIntegerDotDLRfEqInteger" "integerEq" 2      -- simplified
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotDLRfOrdInteger" "integerCompare" 2 -- simplified
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotDLRfEqNatural" "naturalEq" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotDLRfOrdNatural" "naturalCompare" 2
            ]

        -- Additional Integer hash/bit operations
        intHashOps =
            [ ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerBitHash" "integerBitHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerDecodeDoubleHash" "integerDecodeDoubleHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerDivModHash" "integerDivModHash" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerIsPowerOf2Hash" "integerIsPowerOf2Hash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerLog2Hash" "integerLog2Hash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerLogBaseHash" "integerLogBaseHash" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerPopCountHash" "integerPopCountHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerQuotRemHash" "integerQuotRemHash" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerTestBit" "integerTestBit" 2
            , ilStubPrimopsFUN "GHCDotNumDotIntegerDotintegerTestBitHash" "integerTestBitHash" 2
            ]

        -- Additional Natural operations
        natExtraOps =
            [ ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalAnd" "naturalAnd" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalBitHash" "naturalBitHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalClearBit" "naturalClearBit" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalComplementBit" "naturalComplementBit" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalFromWordList" "naturalFromWordList" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalGcd" "naturalGcd" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalLcm" "naturalLcm" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalNegate" "naturalNegate" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalOr" "naturalOr" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalPopCount" "naturalPopCount" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalPopCountHash" "naturalPopCountHash" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalPowMod" "naturalPowMod" 3
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalQuotRem" "naturalQuotRem" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalSetBit" "naturalSetBit" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalShiftL" "naturalShiftL" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalShiftR" "naturalShiftR" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalSignum" "naturalSignum" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalTestBit" "naturalTestBit" 2
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalToWord" "naturalToWord" 1
            , ilStubPrimopsFUN "GHCDotNumDotNaturalDotnaturalXor" "naturalXor" 2
            ]

        -- Collect all integer/natural stubs
        allIntNatStubs = integerStubs ++ naturalStubs ++ intHashCmps ++ intEqOrd
                      ++ intHashOps ++ natExtraOps
        intNatFields = [fst intZero, fst natZero] ++ map (\(f,_,_) -> f) allIntNatStubs
        intNatInits = [snd intZero, snd natZero] ++ map (\(_,i,_) -> i) allIntNatStubs
        intNatMethods = map (\(_,_,m) -> m) allIntNatStubs

        -- $fEqList stub (simplified: just a FUN that returns a CON dict)
        eqListBody = "  ldc.i4 1\n  ldc.i4 2\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  stelem.ref\n"
            ++ "  dup\n  ldc.i4 1\n  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  stelem.ref\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
        eqListStub = ilStubFUN "GHCDotClassesDotDLRfEqList" 1 eqListBody
        ordListBody = "  ldc.i4 1\n  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  stelem.ref\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
        ordListStub = ilStubFUN "GHCDotClassesDotDLRfOrdList" 1 ordListBody

        -- Combine all
        listStubs = [eqListStub, ordListStub]
        listFields = map (\(f,_,_) -> f) listStubs
        listInits = map (\(_,i,_) -> i) listStubs
        listMethods = map (\(_,_,m) -> m) listStubs

        primConFields = map fst primConStubs
        primConInits = map snd primConStubs

        -- GHC.Types: additional stubs
        -- $tc'__ type constructor rep
        tcPrimeUnder = ilStubTHUNK "GHCDotTypesDotDLRtcPrime__" "ghc-prim stub: GHC.Types.$tc'__ not implemented"
        -- coercible_sel, eq_sel, heq_sel: identity FUNs (return args[0])
        identityBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
        ghcTypesExtraStubs =
            [ ilStubFUN "GHCDotTypesDotcoercible_sel" 1 identityBody  -- Coercible class selector
            , ilStubFUN "GHCDotTypesDoteq_sel" 1 identityBody         -- (~#) type equality selector
            , ilStubFUN "GHCDotTypesDotheq_sel" 1 identityBody        -- (~~) type equality selector
            ]
        ghcTypesExtraFields = map (\(f,_,_) -> f) ghcTypesExtraStubs
        ghcTypesExtraInits = map (\(_,i,_) -> i) ghcTypesExtraStubs
        ghcTypesExtraMethods = map (\(_,_,m) -> m) ghcTypesExtraStubs
        (tcPrimeF, tcPrimeI, tcPrimeM) = tcPrimeUnder

        allFields = conFields ++ selFields ++ boolFields ++ dictFields
                 ++ funFields ++ primConFields ++ tcFields ++ intNatFields ++ listFields
                 ++ ghcTypesExtraFields ++ [tcPrimeF]
        allInits = conInits ++ selInits ++ boolInits ++ dictInits
                ++ funInits ++ primConInits ++ tcInits ++ intNatInits ++ listInits
                ++ ghcTypesExtraInits ++ [tcPrimeI]
        allMethods = selMethods ++ boolMethods ++ dictMethods
                  ++ funMethods ++ tcMethods ++ intNatMethods ++ listMethods
                  ++ ghcTypesExtraMethods ++ [tcPrimeM]
    in (allFields, allInits, allMethods)

-- | Create an Eq dict stub: CON(1, [eqFn, neFn]) where eq uses PRIMOPS comparison
mkIlEqDict :: String -> [(String, String, String)]
mkIlEqDict dictName =
    let eqBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ceq\n"
            ++ "  brfalse.s EQFALSE\n  ldc.i4 2\n  br.s EQDONE\nEQFALSE: ldc.i4 1\nEQDONE:\n"
            ++ "  ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
        neBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ceq\n"
            ++ "  brfalse.s NEFALSE\n  ldc.i4 1\n  br.s NEDONE\nNEFALSE: ldc.i4 2\nNEDONE:\n"
            ++ "  ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
        (eqF, eqI, eqM) = ilStubFUN (dictName ++ "__eq") 2 eqBody
        (neF, neI, neM) = ilStubFUN (dictName ++ "__ne") 2 neBody
        -- The dict itself is a CON(1, [eqFn, neFn])
        dictField = ".field public static " ++ closureType ++ " " ++ ilName dictName
        dictInit = "ldc.i4 1\nldc.i4 2\nnewarr " ++ closureType ++ "\n"
            ++ "dup\nldc.i4.0\nldsfld " ++ ilFieldRef (dictName ++ "__eq") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 1\nldsfld " ++ ilFieldRef (dictName ++ "__ne") ++ "\nstelem.ref\n"
            ++ "newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
            ++ "stsfld " ++ ilFieldRef dictName
    in [(eqF, eqI, eqM), (neF, neI, neM), (dictField, dictInit, "")]

-- | Eq dict for tag-based comparison (Bool, Ordering)
mkIlEqTagDict :: String -> [(String, String, String)]
mkIlEqTagDict dictName =
    -- Simplified: reuse same pattern but compare __CONSTAG__
    mkIlEqDict dictName  -- ceq on CLOSURE references works OK for tag-based types too

-- | Create an Ord dict stub: CON(1, [eqDict, cmpFn, ltFn, leFn, gtFn, geFn, maxFn, minFn])
-- Simplified: all method slots point to compare-based FUNs
mkIlOrdDict :: (String, String) -> [(String, String, String)]
mkIlOrdDict (dictName, eqDictName) =
    let -- compare: returns LT/EQ/GT CON
        cmpBody = "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ceq\n  brtrue.s CMP_EQ\n"
            ++ "  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n"
            ++ "  callvirt instance " ++ closureType ++ " " ++ closureType ++ "::get_ENTER()\n"
            ++ "  cgt\n  brtrue.s CMP_GT\n"
            ++ "  ldc.i4 1\n  ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n  ret\n"
            ++ "CMP_EQ: ldc.i4 2\n  ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n  ret\n"
            ++ "CMP_GT: ldc.i4 3\n  ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "  newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
        (cmpF, cmpI, cmpM) = ilStubFUN (dictName ++ "__cmp") 2 cmpBody
        -- For lt/le/gt/ge/max/min, just point to compare (simplified)
        -- The dict CON
        dictField = ".field public static " ++ closureType ++ " " ++ ilName dictName
        dictInit = "ldc.i4 1\nldc.i4 8\nnewarr " ++ closureType ++ "\n"
            ++ "dup\nldc.i4.0\nldsfld " ++ ilFieldRef eqDictName ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 1\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 2\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 3\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 4\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 5\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 6\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "dup\nldc.i4 7\nldsfld " ++ ilFieldRef (dictName ++ "__cmp") ++ "\nstelem.ref\n"
            ++ "newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
            ++ "stsfld " ++ ilFieldRef dictName
    in [(cmpF, cmpI, cmpM), (dictField, dictInit, "")]

-- | Ord dict for tag-based types
mkIlOrdTagDict :: String -> String -> [(String, String, String)]
mkIlOrdTagDict dictName eqDictName = mkIlOrdDict (dictName, eqDictName)

-- | Simplified tuple Ord dict stubs
mkIlOrdTupleDict :: String -> Int -> [(String, String, String)]
mkIlOrdTupleDict dictName _arity =
    let -- Simplified: return a CON dict with compare-based ordering
        field = ".field public static " ++ closureType ++ " " ++ ilName dictName
        initCode = "ldc.i4 1\nldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
            ++ "newobj instance void " ++ conType ++ "::.ctor(int32, " ++ closureArrayType ++ ")\n"
            ++ "stsfld " ++ ilFieldRef dictName
    in [(field, initCode, "")]

------------------------------------------------------------------------
-- IO Overrides (replace Handle-based IO with direct PRIMOPS calls)
------------------------------------------------------------------------

-- | IO overrides for the IL backend
-- Returns (fields, inits, methods) — field declarations + init code + methods
ilIOOverrides :: ([String], [String], [String])
ilIOOverrides =
    let
        -- putStr override: FUN(arity=1) → inner FUN(arity=1) → PRIMOPS.putStrHash_IO
        putStrInner = ".method private static " ++ closureType ++ " 'SystemDotIODotputStr__inner'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldarg.0\n  ldc.i4.0\n  ldelem.ref\n"  -- freeVars[0] = the string
            ++ "  ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance\n"
            ++ "  call " ++ closureType ++ " " ++ primopsClass ++ "::putStrHash_IO(" ++ closureType ++ ", " ++ closureType ++ ")\n"
            ++ "  ret\n}\n"
        putStrOuter = ".method private static " ++ closureType ++ " 'SystemDotIODotputStr__outer'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  stelem.ref\n"  -- fv = [str]
            ++ "  ldc.i4 1\n"
            ++ "  ldnull\n  ldftn " ++ closureType ++ " " ++ moduleClass ++ "::'SystemDotIODotputStr__inner'(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")\n"
            ++ "  newobj instance void class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">::.ctor(object, native int)\n"
            ++ "  newobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">)\n"
            ++ "  ret\n}\n"
        putStrInit = mkIOOverrideInit "SystemDotIODotputStr" "SystemDotIODotputStr__outer" 1

        -- putStrLn override: same pattern
        putStrLnInner = ".method private static " ++ closureType ++ " 'SystemDotIODotputStrLn__inner'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldarg.0\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance\n"
            ++ "  call " ++ closureType ++ " " ++ primopsClass ++ "::putStrLnHash_IO(" ++ closureType ++ ", " ++ closureType ++ ")\n"
            ++ "  ret\n}\n"
        putStrLnOuter = ".method private static " ++ closureType ++ " 'SystemDotIODotputStrLn__outer'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4.0\n  ldelem.ref\n  stelem.ref\n"
            ++ "  ldc.i4 1\n"
            ++ "  ldnull\n  ldftn " ++ closureType ++ " " ++ moduleClass ++ "::'SystemDotIODotputStrLn__inner'(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")\n"
            ++ "  newobj instance void class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">::.ctor(object, native int)\n"
            ++ "  newobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">)\n"
            ++ "  ret\n}\n"
        putStrLnInit = mkIOOverrideInit "SystemDotIODotputStrLn" "SystemDotIODotputStrLn__outer" 1

        -- hPutStr override: FUN(arity=2) → inner FUN(arity=1) → PRIMOPS.putStrHash_IO (ignores handle)
        hPutStrInner = ".method private static " ++ closureType ++ " 'GHCDotIODotHandleDotTextDothPutStr__inner'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldarg.0\n  ldc.i4.0\n  ldelem.ref\n"  -- freeVars[0] = the string
            ++ "  ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance\n"
            ++ "  call " ++ closureType ++ " " ++ primopsClass ++ "::putStrHash_IO(" ++ closureType ++ ", " ++ closureType ++ ")\n"
            ++ "  ret\n}\n"
        hPutStrOuter = ".method private static " ++ closureType ++ " 'GHCDotIODotHandleDotTextDothPutStr__outer'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n  stelem.ref\n"  -- fv = [str] (args[1], skip handle)
            ++ "  ldc.i4 1\n"
            ++ "  ldnull\n  ldftn " ++ closureType ++ " " ++ moduleClass ++ "::'GHCDotIODotHandleDotTextDothPutStr__inner'(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")\n"
            ++ "  newobj instance void class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">::.ctor(object, native int)\n"
            ++ "  newobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">)\n"
            ++ "  ret\n}\n"
        hPutStrInit = mkIOOverrideInit "GHCDotIODotHandleDotTextDothPutStr" "GHCDotIODotHandleDotTextDothPutStr__outer" 2

        -- hPutStrLn override
        hPutStrLnInner = ".method private static " ++ closureType ++ " 'GHCDotIODotHandleDotTextDothPutStrLn__inner'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldarg.0\n  ldc.i4.0\n  ldelem.ref\n"
            ++ "  ldsfld " ++ stateTokenType ++ " [rts]" ++ rtsNs ++ ".STATE_TOKEN::Instance\n"
            ++ "  call " ++ closureType ++ " " ++ primopsClass ++ "::putStrLnHash_IO(" ++ closureType ++ ", " ++ closureType ++ ")\n"
            ++ "  ret\n}\n"
        hPutStrLnOuter = ".method private static " ++ closureType ++ " 'GHCDotIODotHandleDotTextDothPutStrLn__outer'"
            ++ "(" ++ closureArrayType ++ " fv, " ++ closureArrayType ++ " args) cil managed {\n"
            ++ "  .maxstack 8\n"
            ++ "  ldc.i4 1\n  newarr " ++ closureType ++ "\n"
            ++ "  dup\n  ldc.i4.0\n  ldarg.1\n  ldc.i4 1\n  ldelem.ref\n  stelem.ref\n"
            ++ "  ldc.i4 1\n"
            ++ "  ldnull\n  ldftn " ++ closureType ++ " " ++ moduleClass ++ "::'GHCDotIODotHandleDotTextDothPutStrLn__inner'(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")\n"
            ++ "  newobj instance void class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">::.ctor(object, native int)\n"
            ++ "  newobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">)\n"
            ++ "  ret\n}\n"
        hPutStrLnInit = mkIOOverrideInit "GHCDotIODotHandleDotTextDothPutStrLn" "GHCDotIODotHandleDotTextDothPutStrLn__outer" 2

        allFields = [ ".field public static " ++ closureType ++ " " ++ ilName n
                    | n <- ["SystemDotIODotputStr", "SystemDotIODotputStrLn"
                           , "GHCDotIODotHandleDotTextDothPutStr", "GHCDotIODotHandleDotTextDothPutStrLn"] ]
        allInits = [putStrInit, putStrLnInit, hPutStrInit, hPutStrLnInit]
        allMethods = [putStrInner, putStrOuter, putStrLnInner, putStrLnOuter
                     , hPutStrInner, hPutStrOuter, hPutStrLnInner, hPutStrLnOuter]
    in (allFields, allInits, allMethods)

-- | Helper: generate .cctor init code that constructs a FUN and stores it in a field (overriding)
mkIOOverrideInit :: String -> String -> Int -> String
mkIOOverrideInit fieldName methodName arity =
    let delegateType = "class [System.Runtime]System.Func`3<" ++ closureArrayType ++ ", " ++ closureArrayType ++ ", " ++ closureType ++ ">"
    in "// IO override: " ++ fieldName ++ "\n"
        ++ "ldsfld " ++ closureArrayType ++ " [rts]" ++ rtsNs ++ ".CLOSURE::EMPTY\n"
        ++ "ldc.i4 " ++ show arity ++ "\n"
        ++ "ldnull\nldftn " ++ closureType ++ " " ++ moduleClass ++ "::" ++ ilName methodName ++ "(" ++ closureArrayType ++ ", " ++ closureArrayType ++ ")\n"
        ++ "newobj instance void " ++ delegateType ++ "::.ctor(object, native int)\n"
        ++ "newobj instance void " ++ funType ++ "::.ctor(" ++ closureArrayType ++ ", int32, " ++ delegateType ++ ")\n"
        ++ "stsfld " ++ ilFieldRef fieldName

------------------------------------------------------------------------
-- Main entry points
------------------------------------------------------------------------

-- Convert STG bindings to IRProgram (reusing Compiler.hs)
stgToIL :: [CgStgTopBinding] -> IRProgram
stgToIL = stgToIR

-- Generate complete .il file from IRProgram
generateILFile :: IRProgram -> String
generateILFile program =
    let arities = buildArityMap program
        st = initialILState arities
        (topLevels, _finalState) = runState (mapM genTopLevelIL program) st
        fields = map tlField topLevels
        inits = map tlInit topLevels
        methods = map tlMethod topLevels
        mainName = findILMainName program
        -- Get external stubs and IO overrides
        (stubFields, stubInits, stubMethods) = ilExternalStubs
        (overrideFields, overrideInits, overrideMethods) = ilIOOverrides
        -- Deduplicate: only include stub FIELDS not already compiled.
        -- Inits and methods are safe to always include (inits just overwrite, methods are unique).
        -- The three stub lists (fields, inits, methods) are NOT aligned 1:1 since some stubs
        -- produce (field, init) pairs without methods, so we cannot use zip3.
        compiledILNames = map (ilName . funString2IL . name) program
        extractQuotedName f = let w = words f in if length w >= 5 then last w else ""
        isNewField f = extractQuotedName f `notElem` compiledILNames
        dedupStubFields = filter isNewField stubFields
        dedupOverrideFields = filter isNewField overrideFields
        -- All inits and methods are included (no dedup needed — methods have unique names,
        -- and init code for already-compiled fields is harmless as a re-assignment)
    in assemblyFile (fields ++ dedupStubFields ++ dedupOverrideFields) (methods ++ stubMethods ++ overrideMethods) (inits ++ stubInits ++ overrideInits) mainName

-- | Find the main binding name (module-qualified, e.g., "Example.main")
findILMainName :: IRProgram -> String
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
