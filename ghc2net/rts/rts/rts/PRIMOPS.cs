using System;
using System.Text;

namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// Primitive operations - corresponds to GHC.Prim
    /// All primops operate on unboxed values (CONPRIM<T>.Val) and return boxed results.
    /// Naming: GHC primop "foo#" becomes "fooHash" via the compiler's funString2String.
    /// </summary>
    public static class PRIMOPS
    {
        // ============================================================
        // Int# arithmetic
        // ============================================================
        public static CLOSURE PlusHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE MinusHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE StarHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE quotIntHash(CLOSURE a, CLOSURE b)
        {
            int divisor = ((CONPRIM<int>)b.ENTER).Val;
            if (divisor == 0)
                throw new Exception("quotInt#: division by zero");
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val / divisor);
        }

        public static CLOSURE remIntHash(CLOSURE a, CLOSURE b)
        {
            int divisor = ((CONPRIM<int>)b.ENTER).Val;
            if (divisor == 0)
                throw new Exception("remInt#: division by zero");
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val % divisor);
        }

        public static CLOSURE negateIntHash(CLOSURE a)
        {
            return new CONPRIM<int>(-((CONPRIM<int>)a.ENTER).Val);
        }

        // ============================================================
        // Int# comparisons — return Int# (0 or 1), not Bool
        // GHC primops return Int# for comparisons
        // ============================================================
        // ==#  (Int# equality) → becomes EqEqHash via funString2String
        public static CLOSURE EqEqHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val == ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // ==## (Double# equality) → becomes EqEqHashHash via funString2String
        // Keep old name as alias for backward compatibility
        public static CLOSURE EqHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val == ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE EqEqHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val == ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE GTHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val > ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE LTHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val < ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE GTEqHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val >= ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE LTEqHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val <= ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // /=# (Int# not-equal) → SlashEqHash
        public static CLOSURE SlashEqHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val != ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Double# arithmetic
        // ============================================================
        public static CLOSURE PlusHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<double>(((CONPRIM<double>)a.ENTER).Val + ((CONPRIM<double>)b.ENTER).Val);
        }

        public static CLOSURE MinusHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<double>(((CONPRIM<double>)a.ENTER).Val - ((CONPRIM<double>)b.ENTER).Val);
        }

        public static CLOSURE StarHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<double>(((CONPRIM<double>)a.ENTER).Val * ((CONPRIM<double>)b.ENTER).Val);
        }

        public static CLOSURE SlashHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<double>(((CONPRIM<double>)a.ENTER).Val / ((CONPRIM<double>)b.ENTER).Val);
        }

        // ============================================================
        // Double# comparisons
        // ============================================================
        public static CLOSURE GTHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val > ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE GTEqHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val >= ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE LTHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val < ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE LTEqHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val <= ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE SlashEqHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<double>)a.ENTER).Val != ((CONPRIM<double>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Double# math
        // ============================================================
        public static CLOSURE negateDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(-((CONPRIM<double>)a.ENTER).Val);
        }

        public static CLOSURE fabsDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Abs(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE expDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Exp(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE logDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Log(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE sqrtDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Sqrt(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE sinDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Sin(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE cosDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Cos(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE tanDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Tan(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE asinDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Asin(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE acosDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Acos(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE atanDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Atan(((CONPRIM<double>)a.ENTER).Val));
        }

        public static CLOSURE StarStarHashHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<double>(Math.Pow(((CONPRIM<double>)a.ENTER).Val, ((CONPRIM<double>)b.ENTER).Val));
        }

        // ============================================================
        // Word# arithmetic
        // ============================================================
        public static CLOSURE plusWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val + ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE minusWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val - ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE timesWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val * ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE quotWordHash(CLOSURE a, CLOSURE b)
        {
            uint divisor = ((CONPRIM<uint>)b.ENTER).Val;
            if (divisor == 0)
                throw new Exception("quotWord#: division by zero");
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val / divisor);
        }

        public static CLOSURE remWordHash(CLOSURE a, CLOSURE b)
        {
            uint divisor = ((CONPRIM<uint>)b.ENTER).Val;
            if (divisor == 0)
                throw new Exception("remWord#: division by zero");
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val % divisor);
        }

        // ============================================================
        // Word# comparisons
        // ============================================================
        public static CLOSURE gtWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val > ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE geWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val >= ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE eqWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val == ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE neWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val != ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE ltWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val < ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE leWordHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val <= ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Word# conversions
        // ============================================================
        public static CLOSURE word2IntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<uint>)a.ENTER).Val);
        }

        public static CLOSURE int2WordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)((CONPRIM<int>)a.ENTER).Val);
        }

        // ============================================================
        // Bitwise Int#
        // ============================================================
        public static CLOSURE andIHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val & ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE orIHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val | ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE xorIHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val ^ ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE notIHash(CLOSURE a)
        {
            return new CONPRIM<int>(~((CONPRIM<int>)a.ENTER).Val);
        }

        // ============================================================
        // Bitwise Word#
        // ============================================================
        public static CLOSURE andHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val & ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE orHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val | ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE xorHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val ^ ((CONPRIM<uint>)b.ENTER).Val);
        }

        public static CLOSURE notHash(CLOSURE a)
        {
            return new CONPRIM<uint>(~((CONPRIM<uint>)a.ENTER).Val);
        }

        // ============================================================
        // Shifts
        // ============================================================
        public static CLOSURE uncheckedIShiftLHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val << ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE uncheckedIShiftRAHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE uncheckedIShiftRLHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)((uint)((CONPRIM<int>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val));
        }

        public static CLOSURE uncheckedShiftLHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val << ((CONPRIM<int>)b.ENTER).Val);
        }

        public static CLOSURE uncheckedShiftRLHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val);
        }

        // ============================================================
        // Char# comparisons
        // ============================================================
        public static CLOSURE gtCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val > ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE geCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val >= ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE eqCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val == ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE neCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val != ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE ltCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val < ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE leCharHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<char>)a.ENTER).Val <= ((CONPRIM<char>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Char# conversions
        // ============================================================
        public static CLOSURE ordHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<char>)a.ENTER).Val);
        }

        public static CLOSURE chrHash(CLOSURE a)
        {
            return new CONPRIM<char>((char)((CONPRIM<int>)a.ENTER).Val);
        }

        // ============================================================
        // Float# arithmetic
        // ============================================================
        public static CLOSURE plusFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<float>(((CONPRIM<float>)a.ENTER).Val + ((CONPRIM<float>)b.ENTER).Val);
        }

        public static CLOSURE minusFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<float>(((CONPRIM<float>)a.ENTER).Val - ((CONPRIM<float>)b.ENTER).Val);
        }

        public static CLOSURE timesFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<float>(((CONPRIM<float>)a.ENTER).Val * ((CONPRIM<float>)b.ENTER).Val);
        }

        public static CLOSURE divideFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<float>(((CONPRIM<float>)a.ENTER).Val / ((CONPRIM<float>)b.ENTER).Val);
        }

        public static CLOSURE negateFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>(-((CONPRIM<float>)a.ENTER).Val);
        }

        public static CLOSURE fabsFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>(Math.Abs(((CONPRIM<float>)a.ENTER).Val));
        }

        // ============================================================
        // Float# comparisons
        // ============================================================
        public static CLOSURE gtFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val > ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE geFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val >= ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE eqFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val == ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE neFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val != ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE ltFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val < ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        public static CLOSURE leFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<float>)a.ENTER).Val <= ((CONPRIM<float>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Float# conversions
        // ============================================================
        public static CLOSURE float2IntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<float>)a.ENTER).Val);
        }

        public static CLOSURE int2FloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)((CONPRIM<int>)a.ENTER).Val);
        }

        public static CLOSURE float2DoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>((double)((CONPRIM<float>)a.ENTER).Val);
        }

        public static CLOSURE double2FloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)((CONPRIM<double>)a.ENTER).Val);
        }

        // ============================================================
        // Conversion primops
        // ============================================================
        public static CLOSURE int2DoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>((double)((CONPRIM<int>)a.ENTER).Val);
        }

        public static CLOSURE double2IntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<double>)a.ENTER).Val);
        }

        // ============================================================
        // Narrowing primops
        // ============================================================
        public static CLOSURE narrow8IntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(sbyte)((CONPRIM<int>)a.ENTER).Val);
        }

        public static CLOSURE narrow16IntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(short)((CONPRIM<int>)a.ENTER).Val);
        }

        public static CLOSURE narrow32IntHash(CLOSURE a)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val);
        }

        public static CLOSURE narrow8WordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)(byte)((CONPRIM<uint>)a.ENTER).Val);
        }

        public static CLOSURE narrow16WordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)(ushort)((CONPRIM<uint>)a.ENTER).Val);
        }

        public static CLOSURE narrow32WordHash(CLOSURE a)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val);
        }

        // ============================================================
        // tagToEnum# — converts Int# tag to a constructor (used for Bool etc.)
        // Returns CON with the given tag and no fields
        // ============================================================
        public static CLOSURE tagToEnumHash(CLOSURE a)
        {
            int tag = ((CONPRIM<int>)a.ENTER).Val;
            // GHC tags are 0-based, our CON tags are 1-based
            return new CON(tag + 1, CLOSURE.EMPTY);
        }

        // ============================================================
        // seq# — forces evaluation, returns value
        // ============================================================
        public static CLOSURE seqHash(CLOSURE a, CLOSURE token)
        {
            var evaluated = a.ENTER; // force evaluation
            // GHC CodeGen strips void-rep State# from (# State#, a #) → Solo# a
            return new UNBOXED_TUPLE(new CLOSURE[] { evaluated });
        }

        // ============================================================
        // MutVar# primops
        // ============================================================
        public static CLOSURE newMutVarHash(CLOSURE val, CLOSURE state)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new MUTVAR(val) });
        }

        public static CLOSURE readMutVarHash(CLOSURE mv, CLOSURE state)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { ((MUTVAR)mv.ENTER).Value });
        }

        public static CLOSURE writeMutVarHash(CLOSURE mv, CLOSURE val, CLOSURE state)
        {
            ((MUTVAR)mv.ENTER).Value = val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        public static CLOSURE sameMutVarHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(ReferenceEquals(a.ENTER, b.ENTER) ? 1 : 0);
        }

        // ============================================================
        // String operations
        // ============================================================
        public static CLOSURE unpackCStringHash(string s)
        {
            // Build a Haskell list of Char from a C# string
            CLOSURE result = new CON(1, new CLOSURE[0]); // []
            for (int i = s.Length - 1; i >= 0; i--)
            {
                result = new CON(2, new CLOSURE[] { new CONPRIM<char>(s[i]), result }); // (:)
            }
            return result;
        }

        public static CLOSURE unpackCStringHash(CLOSURE s)
        {
            // Some bootstrap paths already model Addr# literals as packed
            // [Char] closures. Treat those as already unpacked.
            return s.ENTER;
        }

        public static CLOSURE unpackCStringUtf8Hash(string s)
        {
            // C# strings are already Unicode, so same as unpackCStringHash
            return unpackCStringHash(s);
        }

        public static CLOSURE unpackCStringUtf8Hash(CLOSURE s)
        {
            return unpackCStringHash(s);
        }

        // ============================================================
        // IO operations
        // ============================================================
        public static CLOSURE putStrHash(CLOSURE s)
        {
            // Walk the Haskell list and print each char
            CLOSURE current = s.ENTER;
            while (current is CON con && con.__CONSTAG__ == 2) // (:)
            {
                var ch = (CONPRIM<char>)con.Vals[0].ENTER;
                Console.Write(ch.Val);
                current = con.Vals[1].ENTER;
            }
            return new CON(1, CLOSURE.EMPTY); // () unit
        }

        public static CLOSURE putStrLnHash(CLOSURE s)
        {
            putStrHash(s);
            Console.WriteLine();
            return new CON(1, CLOSURE.EMPTY); // () unit
        }

        // ============================================================
        // IO-aware primops (receive State# token, return unboxed tuple)
        // ============================================================

        // IO-aware primops return UNBOXED_TUPLE with only non-void fields.
        // GHC's CodeGen pass strips State# (void-rep) from unboxed tuples,
        // so (# State#, a #) becomes Solo# a at runtime — just the result value.

        // putStr# with IO threading
        public static CLOSURE putStrHash_IO(CLOSURE s, CLOSURE state)
        {
            putStrHash(s);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        // putStrLn# with IO threading
        public static CLOSURE putStrLnHash_IO(CLOSURE s, CLOSURE state)
        {
            putStrLnHash(s);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        // getLine — reads a line from stdin, returns [Char]
        public static CLOSURE getLineHash_IO(CLOSURE state)
        {
            string line = Console.ReadLine() ?? "";
            CLOSURE result = unpackCStringHash(line);
            return new UNBOXED_TUPLE(new CLOSURE[] { result });
        }

        // hFlush stdout — flush console output
        public static CLOSURE hFlushHash_IO(CLOSURE handle, CLOSURE state)
        {
            Console.Out.Flush();
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) /* () */ });
        }

        public static CLOSURE hFlushHash_IO(CLOSURE handle)
        {
            return new FUN(CLOSURE.EMPTY, 1, (fv, args) => hFlushHash_IO(handle, args[0]));
        }

        // appendString — concatenate two [Char] lists (implements ++)
        public static CLOSURE appendStringHash(CLOSURE xs, CLOSURE ys)
        {
            // Walk xs to find its end, build reversed list, then rebuild prepending to ys
            var chars = new System.Collections.Generic.List<CLOSURE>();
            CLOSURE current = xs.ENTER;
            while (current is CON con && con.__CONSTAG__ == 2)
            {
                chars.Add(con.Vals[0]);
                current = con.Vals[1].ENTER;
            }
            // Build result from back: start with ys, prepend chars in reverse
            CLOSURE result = ys;
            for (int i = chars.Count - 1; i >= 0; i--)
            {
                result = new CON(2, new CLOSURE[] { chars[i], result });
            }
            return result;
        }

        // ============================================================
        // Error and exceptions
        // ============================================================

        /// <summary>
        /// error# — abort with an error message.
        /// Walks a [Char] list to build the message string.
        /// </summary>
        public static CLOSURE errorHash(CLOSURE msg)
        {
            throw new HaskellException(msg, "error: " + ClosureListToString(msg));
        }

        /// <summary>
        /// raise# — raise an exception value (for catch# to handle)
        /// </summary>
        public static CLOSURE raiseHash(CLOSURE exception)
        {
            throw new HaskellException(exception);
        }

        /// <summary>
        /// catch# :: IO a -> (SomeException -> IO a) -> State# -> (# State#, a #)
        /// </summary>
        public static CLOSURE catchHash(CLOSURE io, CLOSURE handler, CLOSURE state)
        {
            try
            {
                return STG.APPLY(io, new CLOSURE[] { state });
            }
            catch (HaskellException ex)
            {
                return STG.APPLY(handler, new CLOSURE[] { ex.Value, state });
            }
        }

        // ============================================================
        // ghc-prim: GHC.Classes — boolean ops, Eq/Ord on unboxed types
        // ============================================================

        private static CON _True = new CON(2, new CLOSURE[] { });   // True = tag 2
        private static CON _False = new CON(1, new CLOSURE[] { });  // False = tag 1

        public static CLOSURE ghcNot(CLOSURE x)
        {
            var v = x.ENTER;
            return (v is CON con && con.__CONSTAG__ == 2) ? _False : _True;
        }

        public static CLOSURE ghcAndBool(CLOSURE x, CLOSURE y)
        {
            var vx = x.ENTER;
            if (vx is CON con && con.__CONSTAG__ == 2) return y.ENTER; // True && y = y
            return _False;
        }

        public static CLOSURE ghcOrBool(CLOSURE x, CLOSURE y)
        {
            var vx = x.ENTER;
            if (vx is CON con && con.__CONSTAG__ == 1) return y.ENTER; // False || y = y
            return _True;
        }

        // Int comparisons (boxed → unbox → compare → boxed Bool)
        public static CLOSURE ghcEqInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val == ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcNeInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val != ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcLtInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val < ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcLeInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val <= ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcGtInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val > ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcGeInt(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val >= ((CONPRIM<long>)y.ENTER).Val ? _True : _False;

        // Word comparisons
        public static CLOSURE ghcEqWord(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val == ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcNeWord(CLOSURE x, CLOSURE y) => ((CONPRIM<long>)x.ENTER).Val != ((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcLtWord(CLOSURE x, CLOSURE y) => (ulong)((CONPRIM<long>)x.ENTER).Val < (ulong)((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcLeWord(CLOSURE x, CLOSURE y) => (ulong)((CONPRIM<long>)x.ENTER).Val <= (ulong)((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcGtWord(CLOSURE x, CLOSURE y) => (ulong)((CONPRIM<long>)x.ENTER).Val > (ulong)((CONPRIM<long>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcGeWord(CLOSURE x, CLOSURE y) => (ulong)((CONPRIM<long>)x.ENTER).Val >= (ulong)((CONPRIM<long>)y.ENTER).Val ? _True : _False;

        // Char comparisons
        public static CLOSURE ghcEqChar(CLOSURE x, CLOSURE y) => ((CONPRIM<char>)x.ENTER).Val == ((CONPRIM<char>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcNeChar(CLOSURE x, CLOSURE y) => ((CONPRIM<char>)x.ENTER).Val != ((CONPRIM<char>)y.ENTER).Val ? _True : _False;

        // Float/Double equality
        public static CLOSURE ghcEqFloat(CLOSURE x, CLOSURE y) => ((CONPRIM<double>)x.ENTER).Val == ((CONPRIM<double>)y.ENTER).Val ? _True : _False;
        public static CLOSURE ghcEqDouble(CLOSURE x, CLOSURE y) => ((CONPRIM<double>)x.ENTER).Val == ((CONPRIM<double>)y.ENTER).Val ? _True : _False;

        // divInt# and modInt# (Euclidean division)
        public static CLOSURE ghcDivIntHash(CLOSURE x, CLOSURE y)
        {
            long a = ((CONPRIM<long>)x.ENTER).Val, b = ((CONPRIM<long>)y.ENTER).Val;
            return new CONPRIM<long>((long)Math.Floor((double)a / b));
        }
        public static CLOSURE ghcModIntHash(CLOSURE x, CLOSURE y)
        {
            long a = ((CONPRIM<long>)x.ENTER).Val, b = ((CONPRIM<long>)y.ENTER).Val;
            long r = a % b;
            if (r != 0 && ((r ^ b) < 0)) r += b;
            return new CONPRIM<long>(r);
        }

        // isTrue# — converts unboxed Int# (0 or 1) to boxed Bool
        public static CLOSURE isTrueHash(CLOSURE x)
        {
            var v = x.ENTER;
            if (v is CONPRIM<long> p) return p.Val != 0 ? _True : _False;
            if (v is CONPRIM<int> pi) return pi.Val != 0 ? _True : _False;
            return _True;
        }

        // ============================================================
        // ghc-bignum: Integer operations (using System.Numerics.BigInteger)
        // ============================================================

        private static long UnboxInteger(CLOSURE x)
        {
            var v = x.ENTER;
            if (v is CONPRIM<long> p) return p.Val;
            if (v is CON con)
            {
                if (con.__CONSTAG__ == 1) return ((CONPRIM<long>)con.Vals[0].ENTER).Val; // IS
                if (con.__CONSTAG__ == 2) return ((CONPRIM<long>)con.Vals[0].ENTER).Val; // IP
                if (con.__CONSTAG__ == 3) return -((CONPRIM<long>)con.Vals[0].ENTER).Val; // IN
            }
            return 0;
        }
        private static CLOSURE BoxInteger(long n) => new CONPRIM<long>(n);

        public static CLOSURE integerAdd(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) + UnboxInteger(y));
        public static CLOSURE integerSub(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) - UnboxInteger(y));
        public static CLOSURE integerMul(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) * UnboxInteger(y));
        public static CLOSURE integerNegate(CLOSURE x) => BoxInteger(-UnboxInteger(x));
        public static CLOSURE integerAbs(CLOSURE x) => BoxInteger(Math.Abs(UnboxInteger(x)));
        public static CLOSURE integerSignum(CLOSURE x) => BoxInteger(Math.Sign(UnboxInteger(x)));

        public static CLOSURE integerQuot(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) / UnboxInteger(y));
        public static CLOSURE integerRem(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) % UnboxInteger(y));
        public static CLOSURE integerDiv(CLOSURE x, CLOSURE y)
        {
            long a = UnboxInteger(x), b = UnboxInteger(y);
            long q = a / b;
            if ((a % b != 0) && ((a ^ b) < 0)) q--;
            return BoxInteger(q);
        }
        public static CLOSURE integerMod(CLOSURE x, CLOSURE y)
        {
            long a = UnboxInteger(x), b = UnboxInteger(y);
            long r = a % b;
            if (r != 0 && ((r ^ b) < 0)) r += b;
            return BoxInteger(r);
        }

        // Integer comparisons → boxed Bool
        public static CLOSURE integerEq(CLOSURE x, CLOSURE y) => UnboxInteger(x) == UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerNe(CLOSURE x, CLOSURE y) => UnboxInteger(x) != UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerLt(CLOSURE x, CLOSURE y) => UnboxInteger(x) < UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerLe(CLOSURE x, CLOSURE y) => UnboxInteger(x) <= UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerGt(CLOSURE x, CLOSURE y) => UnboxInteger(x) > UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerGe(CLOSURE x, CLOSURE y) => UnboxInteger(x) >= UnboxInteger(y) ? _True : _False;
        public static CLOSURE integerCompare(CLOSURE x, CLOSURE y)
        {
            long a = UnboxInteger(x), b = UnboxInteger(y);
            int cmp = a.CompareTo(b);
            // LT=1, EQ=2, GT=3
            return new CON(cmp == 0 ? 2 : cmp < 0 ? 1 : 3, new CLOSURE[] { });
        }

        // Integer ↔ Int conversions
        public static CLOSURE integerFromInt(CLOSURE x) => new CONPRIM<long>(((CONPRIM<long>)x.ENTER).Val);
        public static CLOSURE integerFromIntHash(CLOSURE x) => new CONPRIM<long>(x.ENTER is CONPRIM<long> p ? p.Val : 0);
        public static CLOSURE integerToInt(CLOSURE x) => new CONPRIM<long>(UnboxInteger(x));
        public static CLOSURE integerToIntHash(CLOSURE x) => new CONPRIM<long>(UnboxInteger(x));

        // Integer bitwise
        public static CLOSURE integerAnd(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) & UnboxInteger(y));
        public static CLOSURE integerOr(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) | UnboxInteger(y));
        public static CLOSURE integerXor(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) ^ UnboxInteger(y));
        public static CLOSURE integerShiftL(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) << (int)UnboxInteger(y));
        public static CLOSURE integerShiftR(CLOSURE x, CLOSURE y) => BoxInteger(UnboxInteger(x) >> (int)UnboxInteger(y));

        // Integer ↔ Double/Float
        public static CLOSURE integerEncodeDoubleHash(CLOSURE x, CLOSURE y) => new CONPRIM<double>((double)UnboxInteger(x) * Math.Pow(2, ((CONPRIM<long>)y.ENTER).Val));
        public static CLOSURE integerToDoubleHash(CLOSURE x) => new CONPRIM<double>((double)UnboxInteger(x));
        public static CLOSURE integerEncodeFloatHash(CLOSURE x, CLOSURE y) => new CONPRIM<double>((float)UnboxInteger(x) * (float)Math.Pow(2, ((CONPRIM<long>)y.ENTER).Val));
        public static CLOSURE integerToFloatHash(CLOSURE x) => new CONPRIM<double>((float)UnboxInteger(x));

        // ============================================================
        // ghc-bignum: Natural operations
        // ============================================================

        private static long UnboxNatural(CLOSURE x)
        {
            var v = x.ENTER;
            if (v is CONPRIM<long> p) return Math.Abs(p.Val);
            if (v is CON con)
            {
                if (con.__CONSTAG__ == 1) return ((CONPRIM<long>)con.Vals[0].ENTER).Val; // NS
                if (con.__CONSTAG__ == 2) return ((CONPRIM<long>)con.Vals[0].ENTER).Val; // NB
            }
            return 0;
        }
        private static CLOSURE BoxNatural(long n) => new CONPRIM<long>(n < 0 ? 0 : n);

        public static CLOSURE naturalAdd(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) + UnboxNatural(y));
        public static CLOSURE naturalSub(CLOSURE x, CLOSURE y)
        {
            long a = UnboxNatural(x), b = UnboxNatural(y);
            if (a < b) throw new HaskellException(null, "naturalSub: underflow");
            return BoxNatural(a - b);
        }
        public static CLOSURE naturalMul(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) * UnboxNatural(y));
        public static CLOSURE naturalQuot(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) / UnboxNatural(y));
        public static CLOSURE naturalRem(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) % UnboxNatural(y));

        public static CLOSURE naturalEq(CLOSURE x, CLOSURE y) => UnboxNatural(x) == UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalNe(CLOSURE x, CLOSURE y) => UnboxNatural(x) != UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalLt(CLOSURE x, CLOSURE y) => UnboxNatural(x) < UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalLe(CLOSURE x, CLOSURE y) => UnboxNatural(x) <= UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalGt(CLOSURE x, CLOSURE y) => UnboxNatural(x) > UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalGe(CLOSURE x, CLOSURE y) => UnboxNatural(x) >= UnboxNatural(y) ? _True : _False;
        public static CLOSURE naturalCompare(CLOSURE x, CLOSURE y)
        {
            long a = UnboxNatural(x), b = UnboxNatural(y);
            int cmp = a.CompareTo(b);
            return new CON(cmp == 0 ? 2 : cmp < 0 ? 1 : 3, new CLOSURE[] { });
        }

        public static CLOSURE naturalFromInt(CLOSURE x) => new CONPRIM<long>(Math.Abs(((CONPRIM<long>)x.ENTER).Val));
        public static CLOSURE naturalToInt(CLOSURE x) => new CONPRIM<long>(UnboxNatural(x));
        public static CLOSURE naturalToWordHash(CLOSURE x) => new CONPRIM<long>(UnboxNatural(x));
        public static CLOSURE naturalFromWordHash(CLOSURE x) => new CONPRIM<long>(x.ENTER is CONPRIM<long> p ? Math.Abs(p.Val) : 0);
        public static CLOSURE integerToNatural(CLOSURE x) { long n = UnboxInteger(x); return BoxNatural(n < 0 ? 0 : n); }
        public static CLOSURE naturalToInteger(CLOSURE x) => BoxInteger(UnboxNatural(x));

        // Integer: additional operations
        public static CLOSURE integerBitHash(CLOSURE x)
        {
            long n = UnboxInteger(x);
            if (n < 0 || n > 62) return BoxInteger(0);
            return BoxInteger(1L << (int)n);
        }
        public static CLOSURE integerDecodeDoubleHash(CLOSURE x)
        {
            // Returns (# mantissa, exponent #)
            double d = (double)UnboxInteger(x);
            if (d == 0.0) return new UNBOXED_TUPLE(new CLOSURE[] { BoxInteger(0), new CONPRIM<long>(0) });
            long bits = BitConverter.DoubleToInt64Bits(d);
            int exponent = (int)((bits >> 52) & 0x7FFL) - 1023 - 52;
            long mantissa = (bits & 0xFFFFFFFFFFFFFL) | 0x10000000000000L;
            if (d < 0) mantissa = -mantissa;
            return new UNBOXED_TUPLE(new CLOSURE[] { BoxInteger(mantissa), new CONPRIM<long>(exponent) });
        }
        public static CLOSURE integerDivModHash(CLOSURE x, CLOSURE y)
        {
            long a = UnboxInteger(x), b = UnboxInteger(y);
            long q = a / b;
            long r = a % b;
            if (r != 0 && ((r ^ b) < 0)) { q--; r += b; }
            return new UNBOXED_TUPLE(new CLOSURE[] { BoxInteger(q), BoxInteger(r) });
        }
        public static CLOSURE integerIsPowerOf2Hash(CLOSURE x)
        {
            long n = UnboxInteger(x);
            if (n <= 0) return new CONPRIM<long>(0);
            return new CONPRIM<long>((n & (n - 1)) == 0 ? 1 : 0);
        }
        public static CLOSURE integerLog2Hash(CLOSURE x)
        {
            long n = UnboxInteger(x);
            if (n <= 0) return new CONPRIM<long>(0);
            int log = 0;
            while (n > 1) { n >>= 1; log++; }
            return new CONPRIM<long>(log);
        }
        public static CLOSURE integerLogBaseHash(CLOSURE b, CLOSURE x)
        {
            long bv = UnboxInteger(b), xv = UnboxInteger(x);
            if (bv <= 1 || xv <= 0) return new CONPRIM<long>(0);
            return new CONPRIM<long>((long)(Math.Log(xv) / Math.Log(bv)));
        }
        public static CLOSURE integerPopCountHash(CLOSURE x)
        {
            long n = UnboxInteger(x);
            // Count set bits
            ulong u = (ulong)n;
            int count = 0;
            while (u != 0) { count++; u &= (u - 1); }
            return new CONPRIM<long>(count);
        }
        public static CLOSURE integerQuotRemHash(CLOSURE x, CLOSURE y)
        {
            long a = UnboxInteger(x), b = UnboxInteger(y);
            return new UNBOXED_TUPLE(new CLOSURE[] { BoxInteger(a / b), BoxInteger(a % b) });
        }
        public static CLOSURE integerTestBit(CLOSURE x, CLOSURE y)
        {
            long n = UnboxInteger(x), bit = UnboxInteger(y);
            if (bit < 0 || bit > 62) return _False;
            return ((n >> (int)bit) & 1) == 1 ? _True : _False;
        }
        public static CLOSURE integerTestBitHash(CLOSURE x, CLOSURE y)
        {
            long n = UnboxInteger(x), bit = UnboxInteger(y);
            if (bit < 0 || bit > 62) return new CONPRIM<long>(0);
            return new CONPRIM<long>(((n >> (int)bit) & 1));
        }

        // Natural: additional operations
        public static CLOSURE naturalAnd(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) & UnboxNatural(y));
        public static CLOSURE naturalBitHash(CLOSURE x)
        {
            long n = UnboxNatural(x);
            if (n < 0 || n > 62) return BoxNatural(0);
            return BoxNatural(1L << (int)n);
        }
        public static CLOSURE naturalClearBit(CLOSURE x, CLOSURE y)
        {
            long n = UnboxNatural(x), bit = UnboxNatural(y);
            if (bit < 0 || bit > 62) return BoxNatural(n);
            return BoxNatural(n & ~(1L << (int)bit));
        }
        public static CLOSURE naturalComplementBit(CLOSURE x, CLOSURE y)
        {
            long n = UnboxNatural(x), bit = UnboxNatural(y);
            if (bit < 0 || bit > 62) return BoxNatural(n);
            return BoxNatural(n ^ (1L << (int)bit));
        }
        public static CLOSURE naturalFromWordList(CLOSURE x) => BoxNatural(0); // stub: word list not supported
        public static CLOSURE naturalGcd(CLOSURE x, CLOSURE y)
        {
            long a = UnboxNatural(x), b = UnboxNatural(y);
            while (b != 0) { long t = b; b = a % b; a = t; }
            return BoxNatural(Math.Abs(a));
        }
        public static CLOSURE naturalLcm(CLOSURE x, CLOSURE y)
        {
            long a = UnboxNatural(x), b = UnboxNatural(y);
            if (a == 0 || b == 0) return BoxNatural(0);
            return BoxNatural(Math.Abs(a / Gcd(a, b) * b));
        }
        private static long Gcd(long a, long b) { while (b != 0) { long t = b; b = a % b; a = t; } return Math.Abs(a); }
        public static CLOSURE naturalNegate(CLOSURE x)
        {
            throw new HaskellException(null, "naturalNegate: Natural cannot be negated");
        }
        public static CLOSURE naturalOr(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) | UnboxNatural(y));
        public static CLOSURE naturalPopCount(CLOSURE x)
        {
            ulong u = (ulong)UnboxNatural(x);
            int count = 0;
            while (u != 0) { count++; u &= (u - 1); }
            return BoxNatural(count);
        }
        public static CLOSURE naturalPopCountHash(CLOSURE x)
        {
            ulong u = (ulong)UnboxNatural(x);
            int count = 0;
            while (u != 0) { count++; u &= (u - 1); }
            return new CONPRIM<long>(count);
        }
        public static CLOSURE naturalPowMod(CLOSURE b, CLOSURE e, CLOSURE m)
        {
            long bv = UnboxNatural(b), ev = UnboxNatural(e), mv = UnboxNatural(m);
            if (mv == 1) return BoxNatural(0);
            if (mv == 0) throw new HaskellException(null, "naturalPowMod: modulus is zero");
            long result = 1;
            bv = bv % mv;
            while (ev > 0)
            {
                if ((ev & 1) == 1) result = result * bv % mv;
                ev >>= 1;
                bv = bv * bv % mv;
            }
            return BoxNatural(result);
        }
        public static CLOSURE naturalQuotRem(CLOSURE x, CLOSURE y)
        {
            long a = UnboxNatural(x), b = UnboxNatural(y);
            return new UNBOXED_TUPLE(new CLOSURE[] { BoxNatural(a / b), BoxNatural(a % b) });
        }
        public static CLOSURE naturalSetBit(CLOSURE x, CLOSURE y)
        {
            long n = UnboxNatural(x), bit = UnboxNatural(y);
            if (bit < 0 || bit > 62) return BoxNatural(n);
            return BoxNatural(n | (1L << (int)bit));
        }
        public static CLOSURE naturalShiftL(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) << (int)UnboxNatural(y));
        public static CLOSURE naturalShiftR(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) >> (int)UnboxNatural(y));
        public static CLOSURE naturalSignum(CLOSURE x) => BoxNatural(UnboxNatural(x) == 0 ? 0 : 1);
        public static CLOSURE naturalTestBit(CLOSURE x, CLOSURE y)
        {
            long n = UnboxNatural(x), bit = UnboxNatural(y);
            if (bit < 0 || bit > 62) return _False;
            return ((n >> (int)bit) & 1) == 1 ? _True : _False;
        }
        public static CLOSURE naturalToWord(CLOSURE x) => new CONPRIM<long>(UnboxNatural(x));
        public static CLOSURE naturalXor(CLOSURE x, CLOSURE y) => BoxNatural(UnboxNatural(x) ^ UnboxNatural(y));

        // ============================================================
        // Sized integer arithmetic: Int8#
        // ============================================================
        public static CLOSURE plusInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)(((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE subInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)(((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE timesInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)(((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE quotInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)(((CONPRIM<int>)a.ENTER).Val / ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE remInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)(((CONPRIM<int>)a.ENTER).Val % ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE negateInt8Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(sbyte)(-((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE quotRemInt8Hash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val, bv = ((CONPRIM<int>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>((int)(sbyte)(av / bv)), new CONPRIM<int>((int)(sbyte)(av % bv)) });
        }
        public static CLOSURE uncheckedShiftRLInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(sbyte)((((CONPRIM<int>)a.ENTER).Val & 0xFF) >> ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE int8ToIntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(sbyte)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE intToInt8Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(sbyte)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE int8ToWord8Hash(CLOSURE a)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val & 0xFF);
        }
        public static CLOSURE word8ToInt8Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(sbyte)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE eqInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val == (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val >= (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val > (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val <= (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val < (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neInt8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((sbyte)((CONPRIM<int>)a.ENTER).Val != (sbyte)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Sized integer arithmetic: Int16#
        // ============================================================
        public static CLOSURE plusInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)(((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE subInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)(((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE timesInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)(((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE quotInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)(((CONPRIM<int>)a.ENTER).Val / ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE remInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)(((CONPRIM<int>)a.ENTER).Val % ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE negateInt16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(short)(-((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE quotRemInt16Hash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val, bv = ((CONPRIM<int>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>((int)(short)(av / bv)), new CONPRIM<int>((int)(short)(av % bv)) });
        }
        public static CLOSURE uncheckedShiftRLInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)(short)((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) >> ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE int16ToIntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(short)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE intToInt16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(short)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE int16ToWord16Hash(CLOSURE a)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val & 0xFFFF);
        }
        public static CLOSURE word16ToInt16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(short)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE word16ToWordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFFFF));
        }
        public static CLOSURE wordToWord16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(((CONPRIM<uint>)a.ENTER).Val & 0xFFFF));
        }
        public static CLOSURE eqInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val == (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val >= (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val > (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val <= (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val < (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neInt16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((short)((CONPRIM<int>)a.ENTER).Val != (short)((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Sized integer arithmetic: Int32#
        // ============================================================
        public static CLOSURE plusInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE subInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE timesInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE quotInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val / ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE remInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val % ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE negateInt32Hash(CLOSURE a)
        {
            return new CONPRIM<int>(-((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE quotRemInt32Hash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val, bv = ((CONPRIM<int>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(av / bv), new CONPRIM<int>(av % bv) });
        }
        public static CLOSURE uncheckedShiftRLInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((int)((uint)((CONPRIM<int>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val));
        }
        public static CLOSURE int32ToIntHash(CLOSURE a)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE intToInt32Hash(CLOSURE a)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE int32ToWord32Hash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE word32ToInt32Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<uint>)a.ENTER).Val);
        }
        public static CLOSURE word32ToWordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)((CONPRIM<uint>)a.ENTER).Val);
        }
        public static CLOSURE wordToWord32Hash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)((CONPRIM<uint>)a.ENTER).Val);
        }
        public static CLOSURE eqInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val == ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val >= ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val > ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val <= ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val < ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neInt32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<int>)a.ENTER).Val != ((CONPRIM<int>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Sized integer arithmetic: Int64#
        // ============================================================
        public static CLOSURE plusInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val + ((CONPRIM<long>)b.ENTER).Val);
        }
        public static CLOSURE subInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val - ((CONPRIM<long>)b.ENTER).Val);
        }
        public static CLOSURE timesInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val * ((CONPRIM<long>)b.ENTER).Val);
        }
        public static CLOSURE quotInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val / ((CONPRIM<long>)b.ENTER).Val);
        }
        public static CLOSURE remInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val % ((CONPRIM<long>)b.ENTER).Val);
        }
        public static CLOSURE negateInt64Hash(CLOSURE a)
        {
            return new CONPRIM<long>(-((CONPRIM<long>)a.ENTER).Val);
        }
        public static CLOSURE int64ToIntHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)((CONPRIM<long>)a.ENTER).Val);
        }
        public static CLOSURE intToInt64Hash(CLOSURE a)
        {
            return new CONPRIM<long>((long)((CONPRIM<int>)a.ENTER).Val);
        }
        public static CLOSURE int64ToWord64Hash(CLOSURE a)
        {
            return new CONPRIM<ulong>((ulong)((CONPRIM<long>)a.ENTER).Val);
        }
        public static CLOSURE word64ToInt64Hash(CLOSURE a)
        {
            return new CONPRIM<long>((long)((CONPRIM<ulong>)a.ENTER).Val);
        }
        public static CLOSURE eqInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val == ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val != ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val >= ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val > ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val <= ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltInt64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<long>)a.ENTER).Val < ((CONPRIM<long>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE uncheckedIShiftL64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val << ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE uncheckedIShiftRA64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<long>(((CONPRIM<long>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val);
        }

        // ============================================================
        // Sized unsigned arithmetic: Word8#
        // ============================================================
        public static CLOSURE plusWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val) & 0xFF);
        }
        public static CLOSURE subWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val) & 0xFF);
        }
        public static CLOSURE timesWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val) & 0xFF);
        }
        public static CLOSURE quotWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) / (((CONPRIM<int>)b.ENTER).Val & 0xFF));
        }
        public static CLOSURE remWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) % (((CONPRIM<int>)b.ENTER).Val & 0xFF));
        }
        public static CLOSURE quotRemWord8Hash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val & 0xFF, bv = ((CONPRIM<int>)b.ENTER).Val & 0xFF;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(av / bv), new CONPRIM<int>(av % bv) });
        }
        public static CLOSURE andWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & ((CONPRIM<int>)b.ENTER).Val) & 0xFF);
        }
        public static CLOSURE word8ToWordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFF));
        }
        public static CLOSURE wordToWord8Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(((CONPRIM<uint>)a.ENTER).Val & 0xFF));
        }
        public static CLOSURE eqWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) == (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }
        public static CLOSURE geWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) >= (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }
        public static CLOSURE gtWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) > (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }
        public static CLOSURE leWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) <= (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }
        public static CLOSURE ltWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) < (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }
        public static CLOSURE neWord8Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFF) != (((CONPRIM<int>)b.ENTER).Val & 0xFF) ? 1 : 0);
        }

        // ============================================================
        // Sized unsigned arithmetic: Word16#
        // ============================================================
        public static CLOSURE plusWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val + ((CONPRIM<int>)b.ENTER).Val) & 0xFFFF);
        }
        public static CLOSURE subWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val - ((CONPRIM<int>)b.ENTER).Val) & 0xFFFF);
        }
        public static CLOSURE timesWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val * ((CONPRIM<int>)b.ENTER).Val) & 0xFFFF);
        }
        public static CLOSURE quotWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) / (((CONPRIM<int>)b.ENTER).Val & 0xFFFF));
        }
        public static CLOSURE remWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) % (((CONPRIM<int>)b.ENTER).Val & 0xFFFF));
        }
        public static CLOSURE quotRemWord16Hash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val & 0xFFFF, bv = ((CONPRIM<int>)b.ENTER).Val & 0xFFFF;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(av / bv), new CONPRIM<int>(av % bv) });
        }
        public static CLOSURE andWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & ((CONPRIM<int>)b.ENTER).Val) & 0xFFFF);
        }
        public static CLOSURE eqWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) == (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }
        public static CLOSURE geWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) >= (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }
        public static CLOSURE gtWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) > (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }
        public static CLOSURE leWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) <= (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }
        public static CLOSURE ltWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) < (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }
        public static CLOSURE neWord16Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) != (((CONPRIM<int>)b.ENTER).Val & 0xFFFF) ? 1 : 0);
        }

        // ============================================================
        // Sized unsigned arithmetic: Word32#
        // ============================================================
        public static CLOSURE plusWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val + ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE subWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val - ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE timesWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val * ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE quotWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val / ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE remWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val % ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE quotRemWord32Hash(CLOSURE a, CLOSURE b)
        {
            uint av = ((CONPRIM<uint>)a.ENTER).Val, bv = ((CONPRIM<uint>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<uint>(av / bv), new CONPRIM<uint>(av % bv) });
        }
        public static CLOSURE andWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(((CONPRIM<uint>)a.ENTER).Val & ((CONPRIM<uint>)b.ENTER).Val);
        }
        public static CLOSURE eqWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val == ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val >= ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val > ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val <= ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val < ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neWord32Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<uint>)a.ENTER).Val != ((CONPRIM<uint>)b.ENTER).Val ? 1 : 0);
        }

        // ============================================================
        // Sized unsigned arithmetic: Word64#
        // ============================================================
        public static CLOSURE plusWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val + ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE subWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val - ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE timesWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val * ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE quotWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val / ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE remWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val % ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE word64ToWordHash(CLOSURE a)
        {
            return new CONPRIM<uint>((uint)((CONPRIM<ulong>)a.ENTER).Val);
        }
        public static CLOSURE wordToWord64Hash(CLOSURE a)
        {
            return new CONPRIM<ulong>((ulong)((CONPRIM<uint>)a.ENTER).Val);
        }
        public static CLOSURE eqWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val == ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE neWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val != ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE geWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val >= ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE gtWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val > ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE leWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val <= ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE ltWord64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(((CONPRIM<ulong>)a.ENTER).Val < ((CONPRIM<ulong>)b.ENTER).Val ? 1 : 0);
        }
        public static CLOSURE uncheckedShiftL64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val << ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE uncheckedShiftRL64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val >> ((CONPRIM<int>)b.ENTER).Val);
        }
        public static CLOSURE and64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val & ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE or64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val | ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE xor64Hash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<ulong>(((CONPRIM<ulong>)a.ENTER).Val ^ ((CONPRIM<ulong>)b.ENTER).Val);
        }
        public static CLOSURE not64Hash(CLOSURE a)
        {
            return new CONPRIM<ulong>(~((CONPRIM<ulong>)a.ENTER).Val);
        }

        // ============================================================
        // Float# extended trig & math
        // ============================================================
        public static CLOSURE expFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Exp(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE logFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Log(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE sqrtFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Sqrt(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE sinFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Sin(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE cosFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Cos(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE tanFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Tan(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE asinFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Asin(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE acosFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Acos(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE atanFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Atan(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE sinhFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Sinh(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE coshFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Cosh(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE tanhFloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)Math.Tanh(((CONPRIM<float>)a.ENTER).Val));
        }
        public static CLOSURE asinhFloatHash(CLOSURE a)
        {
            double v = ((CONPRIM<float>)a.ENTER).Val;
            return new CONPRIM<float>((float)Math.Log(v + Math.Sqrt(v * v + 1)));
        }
        public static CLOSURE acoshFloatHash(CLOSURE a)
        {
            double v = ((CONPRIM<float>)a.ENTER).Val;
            return new CONPRIM<float>((float)Math.Log(v + Math.Sqrt(v * v - 1)));
        }
        public static CLOSURE atanhFloatHash(CLOSURE a)
        {
            double v = ((CONPRIM<float>)a.ENTER).Val;
            return new CONPRIM<float>((float)(0.5 * Math.Log((1 + v) / (1 - v))));
        }
        public static CLOSURE powerFloatHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<float>((float)Math.Pow(((CONPRIM<float>)a.ENTER).Val, ((CONPRIM<float>)b.ENTER).Val));
        }
        public static CLOSURE expm1FloatHash(CLOSURE a)
        {
            double v = ((CONPRIM<float>)a.ENTER).Val;
            return new CONPRIM<float>((float)(Math.Exp(v) - 1.0));
        }
        public static CLOSURE log1pFloatHash(CLOSURE a)
        {
            double v = ((CONPRIM<float>)a.ENTER).Val;
            return new CONPRIM<float>((float)Math.Log(1.0 + v));
        }
        public static CLOSURE decodeFloat_IntHash(CLOSURE a)
        {
            float f = ((CONPRIM<float>)a.ENTER).Val;
            if (f == 0.0f || float.IsInfinity(f) || float.IsNaN(f))
                return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
            byte[] bytes = BitConverter.GetBytes(f);
            uint bits = BitConverter.ToUInt32(bytes, 0);
            int sign = ((bits >> 31) != 0) ? -1 : 1;
            int exp = (int)((bits >> 23) & 0xFF) - 150;
            int man = (int)((bits & 0x7FFFFF) | 0x800000);
            man *= sign;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(man), new CONPRIM<int>(exp) });
        }
        public static CLOSURE word2FloatHash(CLOSURE a)
        {
            return new CONPRIM<float>((float)((CONPRIM<uint>)a.ENTER).Val);
        }

        // ============================================================
        // Double# extended trig & math
        // ============================================================
        public static CLOSURE sinhDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Sinh(((CONPRIM<double>)a.ENTER).Val));
        }
        public static CLOSURE coshDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Cosh(((CONPRIM<double>)a.ENTER).Val));
        }
        public static CLOSURE tanhDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Tanh(((CONPRIM<double>)a.ENTER).Val));
        }
        public static CLOSURE asinhDoubleHash(CLOSURE a)
        {
            double v = ((CONPRIM<double>)a.ENTER).Val;
            return new CONPRIM<double>(Math.Log(v + Math.Sqrt(v * v + 1)));
        }
        public static CLOSURE acoshDoubleHash(CLOSURE a)
        {
            double v = ((CONPRIM<double>)a.ENTER).Val;
            return new CONPRIM<double>(Math.Log(v + Math.Sqrt(v * v - 1)));
        }
        public static CLOSURE atanhDoubleHash(CLOSURE a)
        {
            double v = ((CONPRIM<double>)a.ENTER).Val;
            return new CONPRIM<double>(0.5 * Math.Log((1 + v) / (1 - v)));
        }
        public static CLOSURE expm1DoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Exp(((CONPRIM<double>)a.ENTER).Val) - 1.0);
        }
        public static CLOSURE log1pDoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>(Math.Log(1.0 + ((CONPRIM<double>)a.ENTER).Val));
        }
        public static CLOSURE word2DoubleHash(CLOSURE a)
        {
            return new CONPRIM<double>((double)((CONPRIM<uint>)a.ENTER).Val);
        }

        // ============================================================
        // Bit operations: CLZ (count leading zeros)
        // ============================================================
        private static int Clz32(uint v)
        {
            if (v == 0) return 32;
            int n = 0;
            if ((v & 0xFFFF0000) == 0) { n += 16; v <<= 16; }
            if ((v & 0xFF000000) == 0) { n += 8; v <<= 8; }
            if ((v & 0xF0000000) == 0) { n += 4; v <<= 4; }
            if ((v & 0xC0000000) == 0) { n += 2; v <<= 2; }
            if ((v & 0x80000000) == 0) { n += 1; }
            return n;
        }

        public static CLOSURE clzHash(CLOSURE a)
        {
            return new CONPRIM<int>(Clz32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE clz8Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Clz32((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFF)) - 24);
        }
        public static CLOSURE clz16Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Clz32((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFFFF)) - 16);
        }
        public static CLOSURE clz32Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Clz32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE clz64Hash(CLOSURE a)
        {
            ulong v = ((CONPRIM<ulong>)a.ENTER).Val;
            uint hi = (uint)(v >> 32);
            return new CONPRIM<int>(hi != 0 ? Clz32(hi) : 32 + Clz32((uint)v));
        }

        // ============================================================
        // Bit operations: CTZ (count trailing zeros)
        // ============================================================
        private static int Ctz32(uint v)
        {
            if (v == 0) return 32;
            int c = 0;
            if ((v & 0xFFFF) == 0) { c += 16; v >>= 16; }
            if ((v & 0xFF) == 0) { c += 8; v >>= 8; }
            if ((v & 0xF) == 0) { c += 4; v >>= 4; }
            if ((v & 0x3) == 0) { c += 2; v >>= 2; }
            if ((v & 0x1) == 0) { c += 1; }
            return c;
        }

        public static CLOSURE ctzHash(CLOSURE a)
        {
            return new CONPRIM<int>(Ctz32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE ctz8Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Ctz32((uint)((((CONPRIM<int>)a.ENTER).Val & 0xFF) | 0x100)));
        }
        public static CLOSURE ctz16Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Ctz32((uint)((((CONPRIM<int>)a.ENTER).Val & 0xFFFF) | 0x10000)));
        }
        public static CLOSURE ctz32Hash(CLOSURE a)
        {
            return new CONPRIM<int>(Ctz32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE ctz64Hash(CLOSURE a)
        {
            ulong v = ((CONPRIM<ulong>)a.ENTER).Val;
            uint lo = (uint)v;
            return new CONPRIM<int>(lo != 0 ? Ctz32(lo) : 32 + Ctz32((uint)(v >> 32)));
        }

        // ============================================================
        // Bit operations: popCnt (population count)
        // ============================================================
        private static int PopCnt32(uint v)
        {
            v = v - ((v >> 1) & 0x55555555);
            v = (v & 0x33333333) + ((v >> 2) & 0x33333333);
            return (int)((((v + (v >> 4)) & 0x0F0F0F0F) * 0x01010101) >> 24);
        }

        public static CLOSURE popCntHash(CLOSURE a)
        {
            return new CONPRIM<int>(PopCnt32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE popCnt8Hash(CLOSURE a)
        {
            return new CONPRIM<int>(PopCnt32((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFF)));
        }
        public static CLOSURE popCnt16Hash(CLOSURE a)
        {
            return new CONPRIM<int>(PopCnt32((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFFFF)));
        }
        public static CLOSURE popCnt32Hash(CLOSURE a)
        {
            return new CONPRIM<int>(PopCnt32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE popCnt64Hash(CLOSURE a)
        {
            ulong v = ((CONPRIM<ulong>)a.ENTER).Val;
            return new CONPRIM<int>(PopCnt32((uint)v) + PopCnt32((uint)(v >> 32)));
        }

        // ============================================================
        // Bit operations: byteSwap
        // ============================================================
        private static uint ByteSwap16(uint v)
        {
            return ((v & 0xFF) << 8) | ((v >> 8) & 0xFF);
        }
        private static uint ByteSwap32(uint v)
        {
            return ((v & 0xFF) << 24) | (((v >> 8) & 0xFF) << 16) |
                   (((v >> 16) & 0xFF) << 8) | ((v >> 24) & 0xFF);
        }

        public static CLOSURE byteSwapHash(CLOSURE a)
        {
            return new CONPRIM<int>((int)ByteSwap32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE byteSwap16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)ByteSwap16((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFFFF)));
        }
        public static CLOSURE byteSwap32Hash(CLOSURE a)
        {
            return new CONPRIM<uint>(ByteSwap32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE byteSwap64Hash(CLOSURE a)
        {
            ulong v = ((CONPRIM<ulong>)a.ENTER).Val;
            uint lo = ByteSwap32((uint)v);
            uint hi = ByteSwap32((uint)(v >> 32));
            return new CONPRIM<ulong>((ulong)lo << 32 | hi);
        }

        // ============================================================
        // Bit operations: bitReverse
        // ============================================================
        private static uint BitReverse8(uint v)
        {
            v = ((v & 0x55) << 1) | ((v & 0xAA) >> 1);
            v = ((v & 0x33) << 2) | ((v & 0xCC) >> 2);
            return ((v & 0x0F) << 4) | ((v & 0xF0) >> 4);
        }
        private static uint BitReverse32(uint v)
        {
            v = ((v & 0x55555555) << 1) | ((v >> 1) & 0x55555555);
            v = ((v & 0x33333333) << 2) | ((v >> 2) & 0x33333333);
            v = ((v & 0x0F0F0F0F) << 4) | ((v >> 4) & 0x0F0F0F0F);
            return ByteSwap32(v);
        }

        public static CLOSURE bitReverse8Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)BitReverse8((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFF)));
        }
        public static CLOSURE bitReverse16Hash(CLOSURE a)
        {
            return new CONPRIM<int>((int)(BitReverse32((uint)(((CONPRIM<int>)a.ENTER).Val & 0xFFFF) << 16)));
        }
        public static CLOSURE bitReverse32Hash(CLOSURE a)
        {
            return new CONPRIM<uint>(BitReverse32((uint)((CONPRIM<int>)a.ENTER).Val));
        }
        public static CLOSURE bitReverse64Hash(CLOSURE a)
        {
            ulong v = ((CONPRIM<ulong>)a.ENTER).Val;
            uint lo = BitReverse32((uint)(v >> 32));
            uint hi = BitReverse32((uint)v);
            return new CONPRIM<ulong>((ulong)lo << 32 | hi);
        }

        // ============================================================
        // Addr# operations (stubs — Addr# not fully represented)
        // ============================================================
        public static CLOSURE addr2IntHash(CLOSURE a)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE int2AddrHash(CLOSURE a)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE plusAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE minusAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE remAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE eqAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE ltAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE gtAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE geAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE leAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE nullAddrHash()
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE indexCharOffAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<char>('\0');
        }
        public static CLOSURE indexIntOffAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE indexWordOffAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<uint>(0);
        }
        public static CLOSURE indexInt8OffAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE indexWord8OffAddrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE readCharOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<char>('\0') });
        }
        public static CLOSURE readIntOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readWordOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<uint>(0) });
        }
        public static CLOSURE readWord8OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readInt8OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readInt16OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readInt32OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readInt64OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<long>(0) });
        }
        public static CLOSURE readWord16OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readWord32OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<uint>(0) });
        }
        public static CLOSURE readWord64OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<ulong>(0) });
        }
        public static CLOSURE readFloatOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<float>(0) });
        }
        public static CLOSURE readDoubleOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<double>(0) });
        }
        public static CLOSURE readAddrOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE readWideCharOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<char>('\0') });
        }
        public static CLOSURE readStablePtrOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE writeCharOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeIntOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWordOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWord8OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeInt8OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeInt16OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeInt32OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeInt64OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWord16OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWord32OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWord64OffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeFloatOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeDoubleOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeAddrOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeWideCharOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE writeStablePtrOffAddrHash(CLOSURE buf, CLOSURE off, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }

        // ============================================================
        // ByteArray# operations
        // ============================================================
        public static CLOSURE newByteArrayHash(CLOSURE n, CLOSURE s)
        {
            int size = ((CONPRIM<int>)n.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new BYTEARRAY(size) });
        }
        public static CLOSURE newPinnedByteArrayHash(CLOSURE n, CLOSURE s)
        {
            return newByteArrayHash(n, s);
        }
        public static CLOSURE newAlignedPinnedByteArrayHash(CLOSURE n, CLOSURE align, CLOSURE s)
        {
            return newByteArrayHash(n, s);
        }
        public static CLOSURE sizeofByteArrayHash(CLOSURE a)
        {
            var ba = (BYTEARRAY)a.ENTER;
            return new CONPRIM<int>(ba.Data.Length);
        }
        public static CLOSURE sizeofMutableByteArrayHash(CLOSURE a)
        {
            return sizeofByteArrayHash(a);
        }
        public static CLOSURE getSizeofMutableByteArrayHash(CLOSURE a, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { sizeofByteArrayHash(a) });
        }
        public static CLOSURE indexWord8ArrayHash(CLOSURE a, CLOSURE i)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            return new CONPRIM<int>(ba.Data[idx]);
        }
        public static CLOSURE readWord8ArrayHash(CLOSURE a, CLOSURE i, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { indexWord8ArrayHash(a, i) });
        }
        public static CLOSURE writeWord8ArrayHash(CLOSURE a, CLOSURE i, CLOSURE v, CLOSURE s)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            int val = ((CONPRIM<int>)v.ENTER).Val;
            ba.Data[idx] = (byte)(val & 0xFF);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE indexIntArrayHash(CLOSURE a, CLOSURE i)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            return new CONPRIM<int>(BitConverter.ToInt32(ba.Data, idx * 4));
        }
        public static CLOSURE readIntArrayHash(CLOSURE a, CLOSURE i, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { indexIntArrayHash(a, i) });
        }
        public static CLOSURE writeIntArrayHash(CLOSURE a, CLOSURE i, CLOSURE v, CLOSURE s)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            int val = ((CONPRIM<int>)v.ENTER).Val;
            byte[] bytes = BitConverter.GetBytes(val);
            Array.Copy(bytes, 0, ba.Data, idx * 4, 4);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE indexCharArrayHash(CLOSURE a, CLOSURE i)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            return new CONPRIM<char>((char)ba.Data[idx]);
        }
        public static CLOSURE readCharArrayHash(CLOSURE a, CLOSURE i, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { indexCharArrayHash(a, i) });
        }
        public static CLOSURE writeCharArrayHash(CLOSURE a, CLOSURE i, CLOSURE v, CLOSURE s)
        {
            var ba = (BYTEARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            char val = ((CONPRIM<char>)v.ENTER).Val;
            ba.Data[idx] = (byte)val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE copyByteArrayHash(CLOSURE src, CLOSURE srcOff, CLOSURE dst, CLOSURE dstOff, CLOSURE n, CLOSURE s)
        {
            var srcBa = (BYTEARRAY)src.ENTER;
            var dstBa = (BYTEARRAY)dst.ENTER;
            int so = ((CONPRIM<int>)srcOff.ENTER).Val;
            int dof = ((CONPRIM<int>)dstOff.ENTER).Val;
            int len = ((CONPRIM<int>)n.ENTER).Val;
            Array.Copy(srcBa.Data, so, dstBa.Data, dof, len);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE copyMutableByteArrayHash(CLOSURE src, CLOSURE srcOff, CLOSURE dst, CLOSURE dstOff, CLOSURE n, CLOSURE s)
        {
            return copyByteArrayHash(src, srcOff, dst, dstOff, n, s);
        }
        public static CLOSURE unsafeFreezeByteArrayHash(CLOSURE a, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { a });
        }
        public static CLOSURE sameMutableByteArrayHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(ReferenceEquals(a.ENTER, b.ENTER) ? 1 : 0);
        }
        public static CLOSURE isByteArrayPinnedHash(CLOSURE a)
        {
            return new CONPRIM<int>(1); // all arrays are "pinned" in .NET
        }
        public static CLOSURE isMutableByteArrayPinnedHash(CLOSURE a)
        {
            return new CONPRIM<int>(1);
        }
        public static CLOSURE compareByteArraysHash(CLOSURE a, CLOSURE aOff, CLOSURE b, CLOSURE bOff, CLOSURE n)
        {
            var ba1 = (BYTEARRAY)a.ENTER;
            var ba2 = (BYTEARRAY)b.ENTER;
            int off1 = ((CONPRIM<int>)aOff.ENTER).Val;
            int off2 = ((CONPRIM<int>)bOff.ENTER).Val;
            int len = ((CONPRIM<int>)n.ENTER).Val;
            for (int i = 0; i < len; i++)
            {
                int cmp = ba1.Data[off1 + i].CompareTo(ba2.Data[off2 + i]);
                if (cmp != 0) return new CONPRIM<int>(cmp < 0 ? -1 : 1);
            }
            return new CONPRIM<int>(0);
        }
        public static CLOSURE byteArrayContentsHash(CLOSURE a)
        {
            return new CONPRIM<int>(0); // Addr# stub
        }
        public static CLOSURE mutableByteArrayContentsHash(CLOSURE a)
        {
            return new CONPRIM<int>(0); // Addr# stub
        }

        // ============================================================
        // Array# operations (boxed arrays)
        // ============================================================
        public static CLOSURE newArrayHash(CLOSURE n, CLOSURE init, CLOSURE s)
        {
            int size = ((CONPRIM<int>)n.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new HSARRAY(size, init) });
        }
        public static CLOSURE readArrayHash(CLOSURE a, CLOSURE i, CLOSURE s)
        {
            var arr = (HSARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { arr.Data[idx] });
        }
        public static CLOSURE writeArrayHash(CLOSURE a, CLOSURE i, CLOSURE v, CLOSURE s)
        {
            var arr = (HSARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            arr.Data[idx] = v;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE indexArrayHash(CLOSURE a, CLOSURE i)
        {
            var arr = (HSARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            return arr.Data[idx];
        }
        public static CLOSURE sizeofArrayHash(CLOSURE a)
        {
            var arr = (HSARRAY)a.ENTER;
            return new CONPRIM<int>(arr.Data.Length);
        }
        public static CLOSURE sizeofMutableArrayHash(CLOSURE a)
        {
            return sizeofArrayHash(a);
        }
        public static CLOSURE unsafeFreezeArrayHash(CLOSURE a, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { a });
        }
        public static CLOSURE unsafeThawArrayHash(CLOSURE a, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { a });
        }
        public static CLOSURE copyArrayHash(CLOSURE src, CLOSURE srcOff, CLOSURE dst, CLOSURE dstOff, CLOSURE n, CLOSURE s)
        {
            var srcArr = (HSARRAY)src.ENTER;
            var dstArr = (HSARRAY)dst.ENTER;
            int so = ((CONPRIM<int>)srcOff.ENTER).Val;
            int dof = ((CONPRIM<int>)dstOff.ENTER).Val;
            int len = ((CONPRIM<int>)n.ENTER).Val;
            Array.Copy(srcArr.Data, so, dstArr.Data, dof, len);
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE copyMutableArrayHash(CLOSURE src, CLOSURE srcOff, CLOSURE dst, CLOSURE dstOff, CLOSURE n, CLOSURE s)
        {
            return copyArrayHash(src, srcOff, dst, dstOff, n, s);
        }
        public static CLOSURE cloneArrayHash(CLOSURE a, CLOSURE off, CLOSURE n)
        {
            var arr = (HSARRAY)a.ENTER;
            int offset = ((CONPRIM<int>)off.ENTER).Val;
            int len = ((CONPRIM<int>)n.ENTER).Val;
            CLOSURE[] newData = new CLOSURE[len];
            Array.Copy(arr.Data, offset, newData, 0, len);
            return new HSARRAY(newData);
        }
        public static CLOSURE cloneMutableArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { cloneArrayHash(a, off, n) });
        }
        public static CLOSURE freezeArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { cloneArrayHash(a, off, n) });
        }
        public static CLOSURE thawArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { cloneArrayHash(a, off, n) });
        }
        public static CLOSURE casArrayHash(CLOSURE a, CLOSURE i, CLOSURE old, CLOSURE nw, CLOSURE s)
        {
            var arr = (HSARRAY)a.ENTER;
            int idx = ((CONPRIM<int>)i.ENTER).Val;
            CLOSURE current = arr.Data[idx];
            if (ReferenceEquals(current, old.ENTER))
            {
                arr.Data[idx] = nw;
                return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), nw }); // success
            }
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), current }); // failure
        }

        // SmallArray# (same as Array# for our purposes)
        public static CLOSURE newSmallArrayHash(CLOSURE n, CLOSURE init, CLOSURE s)
        {
            return newArrayHash(n, init, s);
        }
        public static CLOSURE readSmallArrayHash(CLOSURE a, CLOSURE i, CLOSURE s)
        {
            return readArrayHash(a, i, s);
        }
        public static CLOSURE writeSmallArrayHash(CLOSURE a, CLOSURE i, CLOSURE v, CLOSURE s)
        {
            return writeArrayHash(a, i, v, s);
        }
        public static CLOSURE indexSmallArrayHash(CLOSURE a, CLOSURE i)
        {
            return indexArrayHash(a, i);
        }
        public static CLOSURE sizeofSmallArrayHash(CLOSURE a)
        {
            return sizeofArrayHash(a);
        }
        public static CLOSURE sizeofSmallMutableArrayHash(CLOSURE a)
        {
            return sizeofArrayHash(a);
        }
        public static CLOSURE unsafeFreezeSmallArrayHash(CLOSURE a, CLOSURE s)
        {
            return unsafeFreezeArrayHash(a, s);
        }
        public static CLOSURE shrinkSmallMutableArrayHash(CLOSURE a, CLOSURE n, CLOSURE s)
        {
            // Stub: cannot actually shrink, just return
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE cloneSmallArrayHash(CLOSURE a, CLOSURE off, CLOSURE n)
        {
            return cloneArrayHash(a, off, n);
        }
        public static CLOSURE cloneSmallMutableArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return cloneMutableArrayHash(a, off, n, s);
        }
        public static CLOSURE freezeSmallArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return freezeArrayHash(a, off, n, s);
        }
        public static CLOSURE thawSmallArrayHash(CLOSURE a, CLOSURE off, CLOSURE n, CLOSURE s)
        {
            return thawArrayHash(a, off, n, s);
        }

        // ============================================================
        // MVar# operations (single-threaded: simple box semantics)
        // ============================================================
        public static CLOSURE newMVarHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new MVAR() });
        }
        public static CLOSURE takeMVarHash(CLOSURE mv, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            if (!m.Full) throw new Exception("takeMVar: MVar is empty (deadlock in single-threaded)");
            CLOSURE v = m.Value;
            m.Value = null;
            m.Full = false;
            return new UNBOXED_TUPLE(new CLOSURE[] { v });
        }
        public static CLOSURE putMVarHash(CLOSURE mv, CLOSURE val, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            m.Value = val;
            m.Full = true;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE readMVarHash(CLOSURE mv, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            if (!m.Full) throw new Exception("readMVar: MVar is empty");
            return new UNBOXED_TUPLE(new CLOSURE[] { m.Value });
        }
        public static CLOSURE tryTakeMVarHash(CLOSURE mv, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            if (!m.Full) return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
            CLOSURE v = m.Value;
            m.Value = null;
            m.Full = false;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), v });
        }
        public static CLOSURE tryPutMVarHash(CLOSURE mv, CLOSURE val, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            if (m.Full) return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
            m.Value = val;
            m.Full = true;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1) });
        }
        public static CLOSURE tryReadMVarHash(CLOSURE mv, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            if (!m.Full) return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), m.Value });
        }
        public static CLOSURE isEmptyMVarHash(CLOSURE mv, CLOSURE s)
        {
            var m = (MVAR)mv.ENTER;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(m.Full ? 0 : 1) });
        }

        // ============================================================
        // TVar# / STM operations (single-threaded stubs)
        // ============================================================
        public static CLOSURE newTVarHash(CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new TVAR(val) });
        }
        public static CLOSURE readTVarHash(CLOSURE tv, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { ((TVAR)tv.ENTER).Value });
        }
        public static CLOSURE readTVarIOHash(CLOSURE tv, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { ((TVAR)tv.ENTER).Value });
        }
        public static CLOSURE writeTVarHash(CLOSURE tv, CLOSURE val, CLOSURE s)
        {
            ((TVAR)tv.ENTER).Value = val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE atomicallyHash(CLOSURE action, CLOSURE s)
        {
            // Single-threaded: just run the action
            return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
        }
        public static CLOSURE catchSTMHash(CLOSURE action, CLOSURE handler, CLOSURE s)
        {
            try
            {
                return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
            }
            catch (HaskellException ex)
            {
                return STG.APPLY(STG.APPLY(handler.ENTER, new CLOSURE[] { ex.Value }).ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
            }
        }
        public static CLOSURE catchRetryHash(CLOSURE action, CLOSURE handler, CLOSURE s)
        {
            try
            {
                return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
            }
            catch
            {
                return STG.APPLY(handler.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
            }
        }
        public static CLOSURE retryHash(CLOSURE s)
        {
            throw new Exception("retry: STM retry in single-threaded runtime");
        }

        // ============================================================
        // Weak# operations
        // ============================================================
        public static CLOSURE mkWeakHash(CLOSURE key, CLOSURE val, CLOSURE finalizer, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new WEAK(key, val, finalizer) });
        }
        public static CLOSURE mkWeakNoFinalizerHash(CLOSURE key, CLOSURE val, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new WEAK(key, val, null) });
        }
        public static CLOSURE deRefWeakHash(CLOSURE w, CLOSURE s)
        {
            var weak = (WEAK)w.ENTER;
            if (weak.Alive) return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), weak.Value });
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
        }
        public static CLOSURE finalizeWeakHash(CLOSURE w, CLOSURE s)
        {
            var weak = (WEAK)w.ENTER;
            if (weak.Alive && weak.Finalizer != null)
            {
                weak.Alive = false;
                return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1), weak.Finalizer });
            }
            weak.Alive = false;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
        }
        public static CLOSURE addCFinalizerToWeakHash(CLOSURE a, CLOSURE b, CLOSURE c, CLOSURE d, CLOSURE w, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1) }); // stub: pretend success
        }
        public static CLOSURE touchHash(CLOSURE a, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE keepAliveHash(CLOSURE x, CLOSURE s, CLOSURE action)
        {
            return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
        }

        // ============================================================
        // StablePtr# operations
        // ============================================================
        private static System.Collections.Generic.List<CLOSURE> _stablePtrTable = new System.Collections.Generic.List<CLOSURE>();

        public static CLOSURE makeStablePtrHash(CLOSURE val, CLOSURE s)
        {
            int idx = _stablePtrTable.Count;
            _stablePtrTable.Add(val);
            return new UNBOXED_TUPLE(new CLOSURE[] { new STABLEPTR(val) });
        }
        public static CLOSURE deRefStablePtrHash(CLOSURE sp, CLOSURE s)
        {
            var stable = (STABLEPTR)sp.ENTER;
            return new UNBOXED_TUPLE(new CLOSURE[] { stable.Value ?? new CONPRIM<int>(0) });
        }
        public static CLOSURE freeStablePtrHash(CLOSURE sp, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) }); // no-op
        }
        public static CLOSURE eqStablePtrHash(CLOSURE a, CLOSURE b)
        {
            return new CONPRIM<int>(ReferenceEquals(a.ENTER, b.ENTER) ? 1 : 0);
        }

        // ============================================================
        // Thread operations (single-threaded stubs)
        // ============================================================
        private static int _nextThreadId = 1;

        public static CLOSURE forkHash(CLOSURE action, CLOSURE s)
        {
            // Single-threaded: just run the action (no real concurrency)
            try { STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance }); } catch { /* ignore child exceptions */ }
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(_nextThreadId++) });
        }
        public static CLOSURE forkOnHash(CLOSURE cpu, CLOSURE action, CLOSURE s)
        {
            return forkHash(action, s);
        }
        public static CLOSURE killThreadHash(CLOSURE tid, CLOSURE ex, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE yieldHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE myThreadIdHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(1) });
        }
        public static CLOSURE threadStatusHash(CLOSURE tid, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0), new CONPRIM<int>(0) });
        }
        public static CLOSURE labelThreadHash(CLOSURE tid, CLOSURE label, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE threadLabelHash(CLOSURE tid, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0), new CONPRIM<int>(0) });
        }
        public static CLOSURE isCurrentThreadBoundHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE noDuplicateHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE listThreadsHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) }); // empty list
        }
        public static CLOSURE setThreadAllocationCounterHash(CLOSURE n, CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }

        // ============================================================
        // Async exception masking (single-threaded: no-op stubs)
        // ============================================================
        public static CLOSURE maskAsyncExceptionsHash(CLOSURE action, CLOSURE s)
        {
            return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
        }
        public static CLOSURE maskUninterruptibleHash(CLOSURE action, CLOSURE s)
        {
            return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
        }
        public static CLOSURE unmaskAsyncExceptionsHash(CLOSURE action, CLOSURE s)
        {
            return STG.APPLY(action.ENTER, new CLOSURE[] { STATE_TOKEN.Instance });
        }
        public static CLOSURE getMaskingStateHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) }); // Unmasked
        }

        // ============================================================
        // Misc primops
        // ============================================================
        public static CLOSURE parHash(CLOSURE a)
        {
            return new CONPRIM<int>(0);
        }
        public static CLOSURE numSparksHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE getSparkHash(CLOSURE s)
        {
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
        }
        public static CLOSURE dataToTagHash(CLOSURE a)
        {
            var v = a.ENTER;
            if (v is CON con) return new CONPRIM<int>(con.__CONSTAG__ - 1);
            return new CONPRIM<int>(0);
        }
        public static CLOSURE raiseIOHash(CLOSURE ex, CLOSURE s)
        {
            throw new HaskellException(ex, "raiseIO#");
        }
        public static CLOSURE atomicModifyMutVar2Hash(CLOSURE mv, CLOSURE f, CLOSURE s)
        {
            CLOSURE oldVal = ((MUTVAR)mv.ENTER).Value;
            CLOSURE result = STG.APPLY(f.ENTER, new CLOSURE[] { oldVal });
            var pair = result.ENTER;
            if (pair is CON con && con.Vals.Length >= 2)
            {
                ((MUTVAR)mv.ENTER).Value = con.Vals[0];
                return new UNBOXED_TUPLE(new CLOSURE[] { oldVal, con.Vals[1] });
            }
            return new UNBOXED_TUPLE(new CLOSURE[] { oldVal, result });
        }
        public static CLOSURE atomicModifyMutVar_Hash(CLOSURE mv, CLOSURE f, CLOSURE s)
        {
            CLOSURE oldVal = ((MUTVAR)mv.ENTER).Value;
            CLOSURE newVal = STG.APPLY(f.ENTER, new CLOSURE[] { oldVal });
            ((MUTVAR)mv.ENTER).Value = newVal;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
        }
        public static CLOSURE quotRemIntHash(CLOSURE a, CLOSURE b)
        {
            int av = ((CONPRIM<int>)a.ENTER).Val, bv = ((CONPRIM<int>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(av / bv), new CONPRIM<int>(av % bv) });
        }
        public static CLOSURE quotRemWordHash(CLOSURE a, CLOSURE b)
        {
            uint av = ((CONPRIM<uint>)a.ENTER).Val, bv = ((CONPRIM<uint>)b.ENTER).Val;
            return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<uint>(av / bv), new CONPRIM<uint>(av % bv) });
        }
        public static CLOSURE divIntHash(CLOSURE x, CLOSURE y)
        {
            int a = ((CONPRIM<int>)x.ENTER).Val, b = ((CONPRIM<int>)y.ENTER).Val;
            int q = a / b;
            if ((a % b != 0) && ((a ^ b) < 0)) q--;
            return new CONPRIM<int>(q);
        }
        public static CLOSURE modIntHash(CLOSURE x, CLOSURE y)
        {
            int a = ((CONPRIM<int>)x.ENTER).Val, b = ((CONPRIM<int>)y.ENTER).Val;
            int r = a % b;
            if (r != 0 && ((r ^ b) < 0)) r += b;
            return new CONPRIM<int>(r);
        }

        // ============================================================
        // Helpers
        // ============================================================

        /// <summary>
        /// Walk a Haskell [Char] cons list and convert to C# string.
        /// </summary>
        public static string ClosureListToString(CLOSURE s)
        {
            var sb = new StringBuilder();
            CLOSURE current = s.ENTER;
            while (current is CON con && con.__CONSTAG__ == 2) // (:)
            {
                var ch = (CONPRIM<char>)con.Vals[0].ENTER;
                sb.Append(ch.Val);
                current = con.Vals[1].ENTER;
            }
            return sb.ToString();
        }
    }

}
