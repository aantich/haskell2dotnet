using System;

namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// Bidirectional marshalling between Haskell CLOSUREs and .NET objects.
    /// </summary>
    public static class Marshal
    {
        /// <summary>
        /// Convert a .NET object to a Haskell CLOSURE.
        /// Primitives become CONPRIM, objects become DOTNET_REF.
        /// </summary>
        public static CLOSURE ToHaskell(object val)
        {
            if (val == null)
                return new CON(1, CLOSURE.EMPTY); // ()
            if (val is int i)
                return new CONPRIM<int>(i);
            if (val is char c)
                return new CONPRIM<char>(c);
            if (val is double d)
                return new CONPRIM<double>(d);
            if (val is float f)
                return new CONPRIM<float>(f);
            if (val is bool b)
                return new CON(b ? 2 : 1, CLOSURE.EMPTY); // True=2, False=1
            if (val is string s)
                return PRIMOPS.unpackCStringHash(s);
            if (val is CLOSURE cl)
                return cl;
            // Default: wrap as DOTNET_REF
            return new DOTNET_REF(val);
        }

        /// <summary>
        /// Unwrap a Haskell CLOSURE to a .NET object.
        /// DOTNET_REF → inner object, CONPRIM → boxed value, etc.
        /// </summary>
        public static object FromHaskell(CLOSURE cl)
        {
            cl = cl.ENTER;
            if (cl is DOTNET_REF dref)
                return dref.Value;
            if (cl is CONPRIM<int> ci)
                return ci.Val;
            if (cl is CONPRIM<char> cc)
                return cc.Val;
            if (cl is CONPRIM<double> cd)
                return cd.Val;
            if (cl is CONPRIM<float> cf)
                return cf.Val;
            // [Char] list → string
            if (cl is CON con && con.__CONSTAG__ == 2)
                return HaskellListToString(cl);
            return cl;
        }

        /// <summary>
        /// Walk a Haskell [Char] cons list and convert to a C# string.
        /// </summary>
        public static string HaskellListToString(CLOSURE list)
        {
            return PRIMOPS.ClosureListToString(list);
        }

        /// <summary>
        /// Build a Haskell [Char] cons list from a C# string.
        /// </summary>
        public static CLOSURE StringToHaskellList(string s)
        {
            return PRIMOPS.unpackCStringHash(s);
        }

        /// <summary>
        /// Extract an int from a Haskell boxed Int (CONPRIM&lt;int&gt; / I# n).
        /// </summary>
        public static int HaskellIntToInt(CLOSURE cl)
        {
            cl = cl.ENTER;
            if (cl is CONPRIM<int> ci)
                return ci.Val;
            // Fallback: I# constructor wraps the value
            if (cl is CON con && con.__FIELDS__.Length > 0)
            {
                var inner = con.__FIELDS__[0].ENTER;
                if (inner is CONPRIM<int> ci2)
                    return ci2.Val;
            }
            throw new Exception("Marshal.HaskellIntToInt: expected CONPRIM<int>, got " + cl.GetType().Name);
        }

        /// <summary>
        /// Box a C# int into a Haskell Int (CONPRIM&lt;int&gt;).
        /// </summary>
        public static CLOSURE IntToHaskellInt(int val)
        {
            return new CONPRIM<int>(val);
        }
    }
}
