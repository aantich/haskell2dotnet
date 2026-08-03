using System;
namespace SuperstringSolutions.HSNet.STG
{
    /// <summary>
    /// Haskell exception — wraps a CLOSURE value for raise#/catch# semantics.
    /// </summary>
    public class HaskellException : Exception
    {
        public CLOSURE Value { get; }
        public HaskellException(CLOSURE value) : base("Haskell exception")
        {
            Value = value;
        }
        public HaskellException(CLOSURE value, string message) : base(message)
        {
            Value = value;
        }
    }

    // Heap objects - as per Push/Enter vs Eval/Apply paper

    // FUN - function closure
    // Free variables are passed explicitly to the code delegate (no C# closure capture needed).
    // Delegate signature: (freeVars, args) -> result
    public class FUN : CLOSURE
    {
        private CLOSURE[] freeVars;
        private Func<CLOSURE[], CLOSURE[], CLOSURE> code;
        private int arity;

        public int Arity => arity;
        public CLOSURE[] FreeVars => freeVars;

        public FUN(CLOSURE[] freeVars, int arity, Func<CLOSURE[], CLOSURE[], CLOSURE> code)
        {
            this.freeVars = freeVars;
            this.arity = arity;
            this.code = code;
        }

        public CLOSURE Call(CLOSURE[] xs)
        {
            if (xs.Length < arity)
            {
                // Under-application: create PAP
                return new PAP(this, xs);
            }
            else if (xs.Length == arity)
            {
                // Exact application
                return code(freeVars, xs);
            }
            else
            {
                // Over-application: call with arity args, apply result to rest
                var exactArgs = new CLOSURE[arity];
                var extraArgs = new CLOSURE[xs.Length - arity];
                Array.Copy(xs, 0, exactArgs, 0, arity);
                Array.Copy(xs, arity, extraArgs, 0, xs.Length - arity);
                CLOSURE result = code(freeVars, exactArgs);
                // Handle null result (foreign import stubs)
                if (result == null)
                    return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });
                // Apply remaining args using STG.APPLY (handles FUN, PAP, CON, etc.)
                return STG.APPLY(result, extraArgs);
            }
        }

        public override string ToString()
        {
            return "[FUN:" + arity + "]";
        }
    }

    // Partial application
    public class PAP : CLOSURE
    {
        protected FUN func;
        protected CLOSURE[] args;

        public PAP(FUN f, CLOSURE[] xs)
        {
            func = f;
            args = xs;
        }

        public CLOSURE Call(CLOSURE[] xs)
        {
            var combined = new CLOSURE[args.Length + xs.Length];
            args.CopyTo(combined, 0);
            xs.CopyTo(combined, args.Length);
            return func.Call(combined);
        }

        public override string ToString()
        {
            return "[PAP]" + func.ToString();
        }
    }

    // Saturated constructor
    public class CON : CLOSURE
    {
        public int __CONSTAG__ = 1;
        public CLOSURE[] Vals { get; }

        public CON(int constag, CLOSURE[] vals)
        {
            __CONSTAG__ = constag;
            Vals = vals;
        }

        public override string ToString()
        {
            string vls = "{";
            if (Vals != null)
            {
                foreach (var v in Vals)
                {
                    vls += v.ToString() + " ";
                }
            }
            vls += "}";
            return "[CON" + __CONSTAG__ + "] " + vls;
        }
    }

    // Boxed primitive type
    public class CONPRIM<A> : CLOSURE
    {
        public int __CONSTAG__ = 1;
        public A Val { get; }
        // Allow CONPRIM to be destructured like a single-field CON
        public CLOSURE[] Vals => new CLOSURE[] { this };

        public CONPRIM(A v)
        {
            Val = v;
        }

        public override string ToString()
        {
            return Val.ToString();
        }
    }

    // THUNK: suspended computation, memoized on first evaluation.
    // Free variables are passed explicitly to the code delegate.
    // Delegate signature: (freeVars) -> result
    public class THUNK : CLOSURE
    {
        private CLOSURE[] freeVars;
        private Func<CLOSURE[], CLOSURE> code;
        private CLOSURE val;
        private bool evaluating; // blackhole detection
        public CLOSURE[] FreeVars => freeVars;

        // Primary constructor: code thunk with explicit freeVars passing
        public THUNK(CLOSURE[] freeVars, Func<CLOSURE[], CLOSURE> code)
        {
            this.freeVars = freeVars;
            this.code = code;
            val = null;
            evaluating = false;
        }

        public override CLOSURE ENTER
        {
            get
            {
                if (val != null)
                    return val;

                if (evaluating)
                    throw new Exception("<<loop>> — infinite evaluation detected (blackhole)");

                evaluating = true;
                val = code(freeVars);
                evaluating = false;

                // Indirection shortcutting
                if (val is THUNK inner)
                    val = inner.ENTER;

                return val;
            }
        }

        public override CLOSURE EVAL()
        {
            return ENTER;
        }

        public override string ToString()
        {
            if (val != null)
                return val.ToString();
            return "[THUNK]";
        }
    }

    public class CLOSURE
    {
        public static readonly CLOSURE[] EMPTY = new CLOSURE[0];

        public virtual CLOSURE ENTER
        {
            get { return this; }
        }

        public virtual CLOSURE EVAL()
        {
            return this;
        }
    }

    // State# RealWorld — phantom token for IO threading
    public class STATE_TOKEN : CLOSURE
    {
        public static readonly STATE_TOKEN Instance = new STATE_TOKEN();
        public override string ToString() => "State#";
    }

    // Unboxed tuple — (# a, b, ... #)
    public class UNBOXED_TUPLE : CLOSURE
    {
        public CLOSURE[] Fields;
        public UNBOXED_TUPLE(CLOSURE[] fs) { Fields = fs; }
        public override string ToString()
        {
            return "(# " + string.Join(", ", Array.ConvertAll(Fields, f => f?.ToString() ?? "null")) + " #)";
        }
    }

    // MutVar# — mutable reference cell (for IORef etc.)
    public class MUTVAR : CLOSURE
    {
        public CLOSURE Value;
        public MUTVAR(CLOSURE initial) { Value = initial; }
        public override string ToString() => "[MUTVAR: " + (Value?.ToString() ?? "null") + "]";
    }

    // MVar# — synchronization box (single-threaded: simple value + full flag)
    public class MVAR : CLOSURE
    {
        public CLOSURE Value;
        public bool Full;
        public MVAR() { Value = null; Full = false; }
        public MVAR(CLOSURE initial) { Value = initial; Full = true; }
        public override string ToString() => "[MVAR: " + (Full ? Value?.ToString() ?? "null" : "empty") + "]";
    }

    // TVar# — transactional variable (simple box, single-threaded)
    public class TVAR : CLOSURE
    {
        public CLOSURE Value;
        public TVAR(CLOSURE initial) { Value = initial; }
        public override string ToString() => "[TVAR: " + (Value?.ToString() ?? "null") + "]";
    }

    // Weak# — weak reference (single-threaded: key, value, finalizer, alive flag)
    public class WEAK : CLOSURE
    {
        public CLOSURE Key;
        public CLOSURE Value;
        public CLOSURE Finalizer;
        public bool Alive;
        public WEAK(CLOSURE key, CLOSURE val, CLOSURE fin) { Key = key; Value = val; Finalizer = fin; Alive = true; }
        public override string ToString() => "[WEAK: " + (Alive ? "alive" : "dead") + "]";
    }

    // StablePtr# — stable pointer (identity wrapper, single-threaded)
    public class STABLEPTR : CLOSURE
    {
        public CLOSURE Value;
        public STABLEPTR(CLOSURE val) { Value = val; }
        public override string ToString() => "[STABLEPTR]";
    }

    // ByteArray# — unboxed byte array
    public class BYTEARRAY : CLOSURE
    {
        public byte[] Data;
        public BYTEARRAY(int size) { Data = new byte[size]; }
        public BYTEARRAY(byte[] data) { Data = data; }
        public override string ToString() => "[BYTEARRAY: " + Data.Length + " bytes]";
    }

    // Array# — boxed array of closures
    public class HSARRAY : CLOSURE
    {
        public CLOSURE[] Data;
        public HSARRAY(int size, CLOSURE init)
        {
            Data = new CLOSURE[size];
            for (int i = 0; i < size; i++) Data[i] = init;
        }
        public HSARRAY(CLOSURE[] data) { Data = data; }
        public override string ToString() => "[HSARRAY: " + Data.Length + " elements]";
    }

    // Static STG evaluation and application helpers
    public static class STG
    {
        public static CLOSURE EVAL(CLOSURE c)
        {
            if (c == null)
                throw new Exception("STG.EVAL: attempted to evaluate null closure");
            return c.ENTER;
        }

        // Run a Haskell main :: IO () action
        // IO a = State# RealWorld -> (# State# RealWorld, a #)
        public static void RunMain(CLOSURE mainIO)
        {
            CLOSURE result = APPLY(EVAL(mainIO), new CLOSURE[] { STATE_TOKEN.Instance });
            // result is UNBOXED_TUPLE — we ignore it (IO () returns unit)
        }

        // Apply a function closure to arguments
        // ENTER the function first (might be a thunk), then call
        public static CLOSURE APPLY(CLOSURE f, CLOSURE[] args)
        {
            if (f == null)
                return new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) });

            CLOSURE func = f.ENTER;

            // Self-referencing THUNK detection (foreign import stubs)
            int depth = 0;
            while (func is THUNK && depth < 3)
            {
                var prev = func;
                func = func.ENTER;
                if (ReferenceEquals(func, prev)) break;
                depth++;
            }
            // If still a THUNK after loop, it's a self-referencing stub
            // Return a variadic FUN that absorbs all arguments
            if (func is THUNK)
                return new FUN(CLOSURE.EMPTY, args.Length, (fv, a) => new UNBOXED_TUPLE(new CLOSURE[] { new CONPRIM<int>(0) }));

            if (func is FUN fun)
                return fun.Call(args);
            else if (func is PAP pap)
                return pap.Call(args);
            else if (func is CON)
                return func; // CON applied to args (e.g., IO continuation) — return as-is
            else if (func is UNBOXED_TUPLE)
                return func; // Already evaluated
            else if (func is CONPRIM<int> || func is CONPRIM<long> || func is CONPRIM<double>
                  || func is CONPRIM<float> || func is CONPRIM<char> || func is CONPRIM<uint>)
                return func; // Primitive value
            else
                throw new Exception("STG.APPLY: not a function! Got: " + func.GetType().Name + " = " + func.ToString());
        }
    }
}
