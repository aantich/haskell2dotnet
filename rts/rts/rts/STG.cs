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
                // Result must be a function — apply remaining args
                CLOSURE r = result.ENTER;
                if (r is FUN f)
                    return f.Call(extraArgs);
                else if (r is PAP p)
                    return p.Call(extraArgs);
                else
                    throw new Exception("Over-application: result is not a function! Got: " + r.GetType().Name);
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
            CLOSURE func = f.ENTER;
            if (func is FUN fun)
                return fun.Call(args);
            else if (func is PAP pap)
                return pap.Call(args);
            else
                throw new Exception("STG.APPLY: not a function! Got: " + func.GetType().Name);
        }
    }
}
