// stg.mjs — Core STG runtime for hsdotnet JS backend
// Port of rts/rts/rts/STG.cs to JavaScript ES modules

// ============================================================
// CLOSURE — base class for all heap objects
// ============================================================
export class CLOSURE {
    get ENTER() { return this; }
    EVAL() { return this; }
}
CLOSURE.EMPTY = [];

// ============================================================
// FUN — function closure
// ============================================================
export class FUN extends CLOSURE {
    constructor(freeVars, arity, code) {
        super();
        this._freeVars = freeVars;
        this._arity = arity;
        this._code = code;
    }

    get Arity() { return this._arity; }
    get FreeVars() { return this._freeVars; }

    Call(xs) {
        if (xs.length < this._arity) {
            // Under-application: create PAP
            return new PAP(this, xs);
        } else if (xs.length === this._arity) {
            // Exact application
            return this._code(this._freeVars, xs);
        } else {
            // Over-application: call with arity args, apply result to rest
            const exactArgs = xs.slice(0, this._arity);
            const extraArgs = xs.slice(this._arity);
            const result = this._code(this._freeVars, exactArgs);
            if (result == null) {
                // Function returned null/undefined — likely a foreign import stub
                // Return a stub UNBOXED_TUPLE for IO actions
                return new UNBOXED_TUPLE([new CONPRIM(0)]);
            }
            return STG.APPLY(result, extraArgs);
        }
    }

    toString() { return "[FUN:" + this._arity + "]"; }
}

// ============================================================
// PAP — partial application
// ============================================================
export class PAP extends CLOSURE {
    constructor(func, args) {
        super();
        this._func = func;
        this._args = args;
    }

    Call(xs) {
        const combined = [...this._args, ...xs];
        return this._func.Call(combined);
    }

    toString() { return "[PAP]" + this._func.toString(); }
}

// ============================================================
// CON — saturated constructor
// ============================================================
export class CON extends CLOSURE {
    constructor(constag, vals) {
        super();
        this.__CONSTAG__ = constag;
        this.Vals = vals;
    }

    toString() {
        let vls = "{";
        if (this.Vals) {
            for (const v of this.Vals) {
                vls += (v ? v.toString() : "null") + " ";
            }
        }
        vls += "}";
        return "[CON" + this.__CONSTAG__ + "] " + vls;
    }
}

// ============================================================
// CONPRIM — boxed primitive (single untyped class for JS)
// ============================================================
export class CONPRIM extends CLOSURE {
    constructor(val) {
        super();
        this.__CONSTAG__ = 1;
        this.Val = val;
        // Allow CONPRIM to be destructured like a single-field CON (e.g. I#(x), I32#(x))
        this.Vals = [this];
    }

    toString() { return String(this.Val); }
}

// ============================================================
// THUNK — suspended computation, memoized on first evaluation
// ============================================================
export class THUNK extends CLOSURE {
    constructor(freeVars, code) {
        super();
        this._freeVars = freeVars;
        this._code = code;
        this._val = null;
        this._evaluating = false;
    }

    get ENTER() {
        if (this._val !== null) return this._val;

        if (this._evaluating)
            throw new Error("<<loop>> — infinite evaluation detected (blackhole)");

        this._evaluating = true;
        this._val = this._code(this._freeVars);
        this._evaluating = false;

        // Indirection shortcutting
        if (this._val instanceof THUNK)
            this._val = this._val.ENTER;

        return this._val;
    }

    EVAL() { return this.ENTER; }

    toString() {
        if (this._val !== null) return this._val.toString();
        return "[THUNK]";
    }
}

// ============================================================
// MUTVAR — mutable reference cell (for IORef etc.)
// ============================================================
export class MUTVAR extends CLOSURE {
    constructor(initial) {
        super();
        this.Value = initial;
    }
    toString() { return "[MUTVAR: " + (this.Value ? this.Value.toString() : "null") + "]"; }
}

// ============================================================
// MVAR — synchronization primitive (single-threaded: simple box)
// ============================================================
export class MVAR extends CLOSURE {
    constructor() {
        super();
        this.Value = null;
        this.Full = false;
    }
    toString() { return "[MVAR: " + (this.Full ? this.Value : "empty") + "]"; }
}

// ============================================================
// TVAR — transactional variable (single-threaded: simple box)
// ============================================================
export class TVAR extends CLOSURE {
    constructor(initial) {
        super();
        this.Value = initial;
    }
    toString() { return "[TVAR: " + this.Value + "]"; }
}

// ============================================================
// WEAK — weak reference
// ============================================================
export class WEAK extends CLOSURE {
    constructor(key, value, finalizer) {
        super();
        this.Key = key;
        this.Value = value;
        this.Finalizer = finalizer;
        this.Alive = true;
    }
    toString() { return "[WEAK: " + (this.Alive ? "alive" : "dead") + "]"; }
}

// ============================================================
// STABLEPTR — stable pointer (identity wrapper)
// ============================================================
export class STABLEPTR extends CLOSURE {
    constructor(value) {
        super();
        this.Value = value;
    }
    toString() { return "[STABLEPTR]"; }
}

// ============================================================
// BYTEARRAY — unboxed byte array
// ============================================================
export class BYTEARRAY extends CLOSURE {
    constructor(buf) {
        super();
        this.Buf = buf; // Uint8Array
    }
    get Size() { return this.Buf.length; }
    toString() { return "[BYTEARRAY: " + this.Buf.length + " bytes]"; }
}

// ============================================================
// HSARRAY — boxed array of closures
// ============================================================
export class HSARRAY extends CLOSURE {
    constructor(arr) {
        super();
        this.Arr = arr; // Array of CLOSURE
    }
    get Size() { return this.Arr.length; }
    toString() { return "[ARRAY: " + this.Arr.length + " elems]"; }
}

// ============================================================
// STATE_TOKEN — phantom token for IO threading
// ============================================================
export class STATE_TOKEN extends CLOSURE {
    toString() { return "State#"; }
}
STATE_TOKEN.Instance = new STATE_TOKEN();

// ============================================================
// UNBOXED_TUPLE — (# a, b, ... #)
// ============================================================
export class UNBOXED_TUPLE extends CLOSURE {
    constructor(fields) {
        super();
        this.Fields = fields;
    }

    toString() {
        return "(# " + this.Fields.map(f => f ? f.toString() : "null").join(", ") + " #)";
    }
}

// ============================================================
// HaskellException
// ============================================================
export class HaskellException extends Error {
    constructor(value, message) {
        super(message || "Haskell exception");
        this.Value = value;
    }
}

// ============================================================
// STG — static evaluation and application helpers
// ============================================================
export class STG {
    static EVAL(c) {
        if (c == null)
            throw new Error("STG.EVAL: attempted to evaluate null closure");
        return c.ENTER;
    }

    static RunMain(mainIO) {
        const result = STG.APPLY(STG.EVAL(mainIO), [STATE_TOKEN.Instance]);
        // result is UNBOXED_TUPLE — we ignore it (IO () returns unit)
    }

    static APPLY(f, args) {
        if (f == null) {
            throw new Error("STG.APPLY: f is null. Likely an undefined symbol.");
        }
        let func = f.ENTER;
        // Follow indirections: a THUNK may evaluate to another THUNK
        let depth = 0;
        while (func instanceof THUNK && depth < 100) {
            const next = func.ENTER;
            if (next === func) {
                // Self-referencing stub (foreign import not implemented)
                // Create a variadic stub FUN: absorbs args one at a time,
                // returns UNBOXED_TUPLE([CONPRIM(0)]) when State# is received (IO action)
                const stubFn = new FUN([], 1, (fv, a) => {
                    if (a[0] instanceof STATE_TOKEN) {
                        return new UNBOXED_TUPLE([new CONPRIM(0)]);
                    }
                    return stubFn; // return self for further partial application
                });
                return stubFn.Call(args);
            }
            func = next;
            depth++;
        }
        if (func instanceof FUN) return func.Call(args);
        if (func instanceof PAP) return func.Call(args);
        // CON applied to args: constructor application or saturated return
        if (func instanceof CON) return func;
        // UNBOXED_TUPLE: already a completed IO result, just return it
        if (func instanceof UNBOXED_TUPLE) return func;
        // CONPRIM: already evaluated primitive, return it
        if (func instanceof CONPRIM) return func;
        throw new Error("STG.APPLY: not a function! Got: " + (func ? func.constructor.name : "null"));
    }
}
