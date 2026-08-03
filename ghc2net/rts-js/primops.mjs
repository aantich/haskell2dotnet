// primops.mjs — Primitive operations for hsdotnet JS backend
// Port of rts/rts/rts/PRIMOPS.cs to JavaScript

import { CLOSURE, CON, CONPRIM, UNBOXED_TUPLE, STATE_TOKEN, STG,
         HaskellException, MUTVAR, MVAR, TVAR, WEAK, STABLEPTR,
         BYTEARRAY, HSARRAY } from './stg.mjs';

const isNode = typeof process !== 'undefined' && process.versions && process.versions.node;

// Node.js fs for synchronous stdin reading
let _nodeFs = null;
if (isNode) {
    try { _nodeFs = await import('node:fs'); } catch (e) { /* browser */ }
}

// Browser output buffer (for environments without console line-by-line)
let _browserOutput = null;

export class PRIMOPS {

    // ============================================================
    // Int# arithmetic
    // ============================================================

    static PlusHash(a, b) {
        return new CONPRIM(a.ENTER.Val + b.ENTER.Val);
    }

    static MinusHash(a, b) {
        return new CONPRIM(a.ENTER.Val - b.ENTER.Val);
    }

    static StarHash(a, b) {
        return new CONPRIM(a.ENTER.Val * b.ENTER.Val);
    }

    static quotIntHash(a, b) {
        const divisor = b.ENTER.Val;
        if (divisor === 0) throw new Error("quotInt#: division by zero");
        return new CONPRIM(Math.trunc(a.ENTER.Val / divisor));
    }

    static remIntHash(a, b) {
        const divisor = b.ENTER.Val;
        if (divisor === 0) throw new Error("remInt#: division by zero");
        return new CONPRIM(a.ENTER.Val % divisor);
    }

    static negateIntHash(a) {
        return new CONPRIM(-a.ENTER.Val);
    }

    // ============================================================
    // Int# comparisons — return Int# (0 or 1)
    // ============================================================

    static EqEqHash(a, b) {
        return new CONPRIM(a.ENTER.Val === b.ENTER.Val ? 1 : 0);
    }

    static EqHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val === b.ENTER.Val ? 1 : 0);
    }

    static EqEqHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val === b.ENTER.Val ? 1 : 0);
    }

    static GTHash(a, b) {
        return new CONPRIM(a.ENTER.Val > b.ENTER.Val ? 1 : 0);
    }

    static LTHash(a, b) {
        return new CONPRIM(a.ENTER.Val < b.ENTER.Val ? 1 : 0);
    }

    static GTEqHash(a, b) {
        return new CONPRIM(a.ENTER.Val >= b.ENTER.Val ? 1 : 0);
    }

    static LTEqHash(a, b) {
        return new CONPRIM(a.ENTER.Val <= b.ENTER.Val ? 1 : 0);
    }

    static SlashEqHash(a, b) {
        return new CONPRIM(a.ENTER.Val !== b.ENTER.Val ? 1 : 0);
    }

    // ============================================================
    // Double# arithmetic
    // ============================================================

    static PlusHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val + b.ENTER.Val);
    }

    static MinusHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val - b.ENTER.Val);
    }

    static StarHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val * b.ENTER.Val);
    }

    static SlashHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val / b.ENTER.Val);
    }

    // ============================================================
    // Double# comparisons
    // ============================================================

    static GTHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val > b.ENTER.Val ? 1 : 0);
    }

    static GTEqHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val >= b.ENTER.Val ? 1 : 0);
    }

    static LTHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val < b.ENTER.Val ? 1 : 0);
    }

    static LTEqHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val <= b.ENTER.Val ? 1 : 0);
    }

    static SlashEqHashHash(a, b) {
        return new CONPRIM(a.ENTER.Val !== b.ENTER.Val ? 1 : 0);
    }

    // ============================================================
    // Double# math
    // ============================================================

    static negateDoubleHash(a) {
        return new CONPRIM(-a.ENTER.Val);
    }

    static fabsDoubleHash(a) {
        return new CONPRIM(Math.abs(a.ENTER.Val));
    }

    static expDoubleHash(a) {
        return new CONPRIM(Math.exp(a.ENTER.Val));
    }

    static logDoubleHash(a) {
        return new CONPRIM(Math.log(a.ENTER.Val));
    }

    static sqrtDoubleHash(a) {
        return new CONPRIM(Math.sqrt(a.ENTER.Val));
    }

    static sinDoubleHash(a) {
        return new CONPRIM(Math.sin(a.ENTER.Val));
    }

    static cosDoubleHash(a) {
        return new CONPRIM(Math.cos(a.ENTER.Val));
    }

    static tanDoubleHash(a) {
        return new CONPRIM(Math.tan(a.ENTER.Val));
    }

    static asinDoubleHash(a) {
        return new CONPRIM(Math.asin(a.ENTER.Val));
    }

    static acosDoubleHash(a) {
        return new CONPRIM(Math.acos(a.ENTER.Val));
    }

    static atanDoubleHash(a) {
        return new CONPRIM(Math.atan(a.ENTER.Val));
    }

    static StarStarHashHash(a, b) {
        return new CONPRIM(Math.pow(a.ENTER.Val, b.ENTER.Val));
    }

    // ============================================================
    // Word# arithmetic
    // ============================================================

    static plusWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val + b.ENTER.Val) >>> 0);
    }

    static minusWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val - b.ENTER.Val) >>> 0);
    }

    static timesWordHash(a, b) {
        return new CONPRIM(Math.imul(a.ENTER.Val, b.ENTER.Val) >>> 0);
    }

    static quotWordHash(a, b) {
        const divisor = b.ENTER.Val >>> 0;
        if (divisor === 0) throw new Error("quotWord#: division by zero");
        return new CONPRIM(((a.ENTER.Val >>> 0) / divisor) >>> 0);
    }

    static remWordHash(a, b) {
        const divisor = b.ENTER.Val >>> 0;
        if (divisor === 0) throw new Error("remWord#: division by zero");
        return new CONPRIM(((a.ENTER.Val >>> 0) % divisor) >>> 0);
    }

    // ============================================================
    // Word# comparisons
    // ============================================================

    static gtWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) > (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    static geWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) >= (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    static eqWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) === (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    static neWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) !== (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    static ltWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) < (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    static leWordHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> 0) <= (b.ENTER.Val >>> 0) ? 1 : 0);
    }

    // ============================================================
    // Word# conversions
    // ============================================================

    static word2IntHash(a) {
        return new CONPRIM(a.ENTER.Val | 0);
    }

    static int2WordHash(a) {
        return new CONPRIM(a.ENTER.Val >>> 0);
    }

    // ============================================================
    // Bitwise Int#
    // ============================================================

    static andIHash(a, b) {
        return new CONPRIM(a.ENTER.Val & b.ENTER.Val);
    }

    static orIHash(a, b) {
        return new CONPRIM(a.ENTER.Val | b.ENTER.Val);
    }

    static xorIHash(a, b) {
        return new CONPRIM(a.ENTER.Val ^ b.ENTER.Val);
    }

    static notIHash(a) {
        return new CONPRIM(~a.ENTER.Val);
    }

    // ============================================================
    // Bitwise Word#
    // ============================================================

    static andHash(a, b) {
        return new CONPRIM((a.ENTER.Val & b.ENTER.Val) >>> 0);
    }

    static orHash(a, b) {
        return new CONPRIM((a.ENTER.Val | b.ENTER.Val) >>> 0);
    }

    static xorHash(a, b) {
        return new CONPRIM((a.ENTER.Val ^ b.ENTER.Val) >>> 0);
    }

    static notHash(a) {
        return new CONPRIM((~a.ENTER.Val) >>> 0);
    }

    // ============================================================
    // Shifts
    // ============================================================

    static uncheckedIShiftLHash(a, b) {
        return new CONPRIM(a.ENTER.Val << b.ENTER.Val);
    }

    static uncheckedIShiftRAHash(a, b) {
        return new CONPRIM(a.ENTER.Val >> b.ENTER.Val);
    }

    static uncheckedIShiftRLHash(a, b) {
        return new CONPRIM(a.ENTER.Val >>> b.ENTER.Val);
    }

    static uncheckedShiftLHash(a, b) {
        return new CONPRIM((a.ENTER.Val << b.ENTER.Val) >>> 0);
    }

    static uncheckedShiftRLHash(a, b) {
        return new CONPRIM((a.ENTER.Val >>> b.ENTER.Val) >>> 0);
    }

    // ============================================================
    // Char# comparisons
    // ============================================================

    static gtCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val > b.ENTER.Val ? 1 : 0);
    }

    static geCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val >= b.ENTER.Val ? 1 : 0);
    }

    static eqCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val === b.ENTER.Val ? 1 : 0);
    }

    static neCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val !== b.ENTER.Val ? 1 : 0);
    }

    static ltCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val < b.ENTER.Val ? 1 : 0);
    }

    static leCharHash(a, b) {
        return new CONPRIM(a.ENTER.Val <= b.ENTER.Val ? 1 : 0);
    }

    // ============================================================
    // Char# conversions
    // ============================================================

    static chrHash(a) {
        return new CONPRIM(String.fromCharCode(a.ENTER.Val));
    }

    static ordHash(a) {
        const ch = a.ENTER.Val;
        return new CONPRIM(typeof ch === 'string' ? ch.charCodeAt(0) : ch);
    }

    // ============================================================
    // Float# arithmetic
    // ============================================================

    static plusFloatHash(a, b) {
        return new CONPRIM(Math.fround(a.ENTER.Val + b.ENTER.Val));
    }

    static minusFloatHash(a, b) {
        return new CONPRIM(Math.fround(a.ENTER.Val - b.ENTER.Val));
    }

    static timesFloatHash(a, b) {
        return new CONPRIM(Math.fround(a.ENTER.Val * b.ENTER.Val));
    }

    static divideFloatHash(a, b) {
        return new CONPRIM(Math.fround(a.ENTER.Val / b.ENTER.Val));
    }

    static negateFloatHash(a) {
        return new CONPRIM(Math.fround(-a.ENTER.Val));
    }

    static fabsFloatHash(a) {
        return new CONPRIM(Math.fround(Math.abs(a.ENTER.Val)));
    }

    // ============================================================
    // Float# comparisons
    // ============================================================

    static gtFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val > b.ENTER.Val ? 1 : 0);
    }

    static geFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val >= b.ENTER.Val ? 1 : 0);
    }

    static eqFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val === b.ENTER.Val ? 1 : 0);
    }

    static neFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val !== b.ENTER.Val ? 1 : 0);
    }

    static ltFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val < b.ENTER.Val ? 1 : 0);
    }

    static leFloatHash(a, b) {
        return new CONPRIM(a.ENTER.Val <= b.ENTER.Val ? 1 : 0);
    }

    // ============================================================
    // Float# conversions
    // ============================================================

    static float2IntHash(a) {
        return new CONPRIM(Math.trunc(a.ENTER.Val));
    }

    static int2FloatHash(a) {
        return new CONPRIM(Math.fround(a.ENTER.Val));
    }

    static float2DoubleHash(a) {
        return new CONPRIM(a.ENTER.Val);  // JS numbers are already double
    }

    static double2FloatHash(a) {
        return new CONPRIM(Math.fround(a.ENTER.Val));
    }

    // ============================================================
    // Conversion primops
    // ============================================================

    static int2DoubleHash(a) {
        return new CONPRIM(a.ENTER.Val);  // JS numbers are already doubles
    }

    static double2IntHash(a) {
        return new CONPRIM(Math.trunc(a.ENTER.Val));
    }

    // ============================================================
    // Narrowing primops
    // ============================================================

    static narrow8IntHash(a) {
        return new CONPRIM((a.ENTER.Val << 24) >> 24);
    }

    static narrow16IntHash(a) {
        return new CONPRIM((a.ENTER.Val << 16) >> 16);
    }

    static narrow32IntHash(a) {
        return new CONPRIM(a.ENTER.Val | 0);
    }

    static narrow8WordHash(a) {
        return new CONPRIM(a.ENTER.Val & 0xFF);
    }

    static narrow16WordHash(a) {
        return new CONPRIM(a.ENTER.Val & 0xFFFF);
    }

    static narrow32WordHash(a) {
        return new CONPRIM(a.ENTER.Val >>> 0);
    }

    // ============================================================
    // tagToEnum# — converts Int# tag to constructor
    // ============================================================

    static tagToEnumHash(a) {
        const tag = a.ENTER.Val;
        // GHC tags are 0-based, our CON tags are 1-based
        return new CON(tag + 1, CLOSURE.EMPTY);
    }

    // ============================================================
    // seq#
    // ============================================================

    static seqHash(a, token) {
        const evaluated = a.ENTER;
        return new UNBOXED_TUPLE([evaluated]);
    }

    // ============================================================
    // MutVar# primops
    // ============================================================

    static newMutVarHash(val, state) {
        return new UNBOXED_TUPLE([new MUTVAR(val)]);
    }

    static readMutVarHash(mv, state) {
        return new UNBOXED_TUPLE([mv.ENTER.Value]);
    }

    static writeMutVarHash(mv, val, state) {
        mv.ENTER.Value = val;
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    static sameMutVarHash(a, b) {
        return new CONPRIM(a.ENTER === b.ENTER ? 1 : 0);
    }

    // ============================================================
    // String operations
    // ============================================================

    static unpackCStringHash(s) {
        // Build a Haskell list of Char from a JS string
        let result = new CON(1, []);  // []
        for (let i = s.length - 1; i >= 0; i--) {
            result = new CON(2, [new CONPRIM(s[i]), result]);  // (:)
        }
        return result;
    }

    static unpackCStringUtf8Hash(s) {
        return PRIMOPS.unpackCStringHash(s);
    }

    // ============================================================
    // IO operations
    // ============================================================

    static putStrHash(s) {
        const str = PRIMOPS.ClosureListToString(s);
        if (isNode) {
            process.stdout.write(str);
        } else {
            // Browser: write to a pre element or console
            if (_browserOutput) {
                _browserOutput.textContent += str;
            } else {
                // Try to find or create an output element
                if (typeof document !== 'undefined') {
                    _browserOutput = document.getElementById('hs-output');
                    if (!_browserOutput) {
                        _browserOutput = document.createElement('pre');
                        _browserOutput.id = 'hs-output';
                        document.body.appendChild(_browserOutput);
                    }
                    _browserOutput.textContent += str;
                }
            }
        }
        return new CON(1, CLOSURE.EMPTY);  // ()
    }

    static putStrLnHash(s) {
        PRIMOPS.putStrHash(s);
        if (isNode) {
            process.stdout.write("\n");
        } else if (_browserOutput) {
            _browserOutput.textContent += "\n";
        }
        return new CON(1, CLOSURE.EMPTY);
    }

    // IO-aware versions (receive state token, return unboxed tuple)
    static putStrHash_IO(s, state) {
        PRIMOPS.putStrHash(s);
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    static putStrLnHash_IO(s, state) {
        PRIMOPS.putStrLnHash(s);
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    static getLineHash_IO(state) {
        let line = "";
        if (isNode && _nodeFs) {
            // Synchronous stdin read for Node.js
            const buf = Buffer.alloc(1024);
            try {
                const n = _nodeFs.readSync(0, buf, 0, buf.length);
                line = buf.toString('utf8', 0, n).replace(/\r?\n$/, '');
            } catch (e) {
                line = "";
            }
        } else if (typeof prompt === 'function') {
            line = prompt("Input:") || "";
        }
        const result = PRIMOPS.unpackCStringHash(line);
        return new UNBOXED_TUPLE([result]);
    }

    static hFlushHash_IO(handle, state) {
        // No-op in JS (stdout is unbuffered in browsers, auto-flushed in Node)
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    // appendString — concatenate two [Char] lists
    static appendStringHash(xs, ys) {
        const chars = [];
        let current = xs.ENTER;
        while (current instanceof CON && current.__CONSTAG__ === 2) {
            chars.push(current.Vals[0]);
            current = current.Vals[1].ENTER;
        }
        let result = ys;
        for (let i = chars.length - 1; i >= 0; i--) {
            result = new CON(2, [chars[i], result]);
        }
        return result;
    }

    // ============================================================
    // Error and exceptions
    // ============================================================

    static errorHash(msg) {
        throw new HaskellException(msg, "error: " + PRIMOPS.ClosureListToString(msg));
    }

    static raiseHash(exception) {
        throw new HaskellException(exception);
    }

    static catchHash(io, handler, state) {
        try {
            return STG.APPLY(io, [state]);
        } catch (e) {
            if (e instanceof HaskellException) {
                return STG.APPLY(handler, [e.Value, state]);
            }
            throw e;
        }
    }

    // ============================================================
    // ghc-prim: GHC.Classes — boolean ops, Eq/Ord on unboxed types
    // ============================================================

    static ghcNot(x) {
        const v = x.ENTER;
        // True = CON tag 2, False = CON tag 1
        return (v instanceof CON && v.__CONSTAG__ === 2) ? PRIMOPS._False : PRIMOPS._True;
    }

    static ghcAndBool(x, y) {
        const vx = x.ENTER;
        if (vx instanceof CON && vx.__CONSTAG__ === 2) return y.ENTER; // True && y = y
        return PRIMOPS._False; // False && _ = False
    }

    static ghcOrBool(x, y) {
        const vx = x.ENTER;
        if (vx instanceof CON && vx.__CONSTAG__ === 1) return y.ENTER; // False || y = y
        return PRIMOPS._True; // True || _ = True
    }

    // Int comparisons (boxed Int → unbox → compare → boxed Bool)
    static ghcEqInt(x, y) { return (x.ENTER.Val === y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcNeInt(x, y) { return (x.ENTER.Val !== y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcLtInt(x, y) { return (x.ENTER.Val < y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcLeInt(x, y) { return (x.ENTER.Val <= y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcGtInt(x, y) { return (x.ENTER.Val > y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcGeInt(x, y) { return (x.ENTER.Val >= y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }

    // Word comparisons (boxed Word → unbox → compare → boxed Bool)
    static ghcEqWord(x, y) { return (x.ENTER.Val === y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcNeWord(x, y) { return (x.ENTER.Val !== y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcLtWord(x, y) { return (x.ENTER.Val < y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcLeWord(x, y) { return (x.ENTER.Val <= y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcGtWord(x, y) { return (x.ENTER.Val > y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcGeWord(x, y) { return (x.ENTER.Val >= y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }

    // Char comparisons
    static ghcEqChar(x, y) { return (x.ENTER.Val === y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcNeChar(x, y) { return (x.ENTER.Val !== y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }

    // Float/Double equality
    static ghcEqFloat(x, y) { return (x.ENTER.Val === y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }
    static ghcEqDouble(x, y) { return (x.ENTER.Val === y.ENTER.Val) ? PRIMOPS._True : PRIMOPS._False; }

    // divInt# and modInt# (Euclidean division, different from quotInt#/remInt#)
    static ghcDivIntHash(x, y) {
        const a = x.ENTER.Val, b = y.ENTER.Val;
        return new CONPRIM(Math.floor(a / b));
    }
    static ghcModIntHash(x, y) {
        const a = x.ENTER.Val, b = y.ENTER.Val;
        return new CONPRIM(((a % b) + b) % b);
    }

    // isTrue# — converts unboxed Int# (0 or 1) to boxed Bool
    static isTrueHash(x) {
        const v = x.ENTER;
        const raw = (v instanceof CONPRIM) ? v.Val : v;
        return raw ? PRIMOPS._True : PRIMOPS._False;
    }

    // Pre-built True/False CON values
    static get _True()  { return new CON(2, []); }  // True = tag 2
    static get _False() { return new CON(1, []); }  // False = tag 1

    // ============================================================
    // ghc-bignum: Integer operations (using JS BigInt)
    // ============================================================

    // Helper: unbox Integer (CONPRIM wrapping BigInt or Number)
    static _unboxInteger(x) {
        const v = x.ENTER;
        if (v instanceof CONPRIM) return BigInt(v.Val);
        if (v instanceof CON) {
            // IS = tag 1 (small int), IP = tag 2 (positive), IN = tag 3 (negative)
            if (v.__CONSTAG__ === 1) return BigInt(v.Vals[0].ENTER.Val); // IS
            if (v.__CONSTAG__ === 2) return BigInt(v.Vals[0].ENTER.Val); // IP
            if (v.__CONSTAG__ === 3) return -BigInt(v.Vals[0].ENTER.Val); // IN
        }
        return BigInt(v);
    }
    static _boxInteger(n) { return new CONPRIM(Number(n)); }
    static _integerCmp(a, b) { return a < b ? -1 : a > b ? 1 : 0; }

    static integerAdd(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) + PRIMOPS._unboxInteger(y)); }
    static integerSub(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) - PRIMOPS._unboxInteger(y)); }
    static integerMul(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) * PRIMOPS._unboxInteger(y)); }
    static integerNegate(x) { return PRIMOPS._boxInteger(-PRIMOPS._unboxInteger(x)); }
    static integerAbs(x) { const n = PRIMOPS._unboxInteger(x); return PRIMOPS._boxInteger(n < 0n ? -n : n); }
    static integerSignum(x) { const n = PRIMOPS._unboxInteger(x); return PRIMOPS._boxInteger(n < 0n ? -1n : n > 0n ? 1n : 0n); }

    static integerQuot(x, y) {
        const a = PRIMOPS._unboxInteger(x), b = PRIMOPS._unboxInteger(y);
        // Truncated division (rounds toward zero)
        const q = a / b;
        return PRIMOPS._boxInteger(q);
    }
    static integerRem(x, y) {
        const a = PRIMOPS._unboxInteger(x), b = PRIMOPS._unboxInteger(y);
        return PRIMOPS._boxInteger(a % b);
    }
    static integerDiv(x, y) {
        const a = PRIMOPS._unboxInteger(x), b = PRIMOPS._unboxInteger(y);
        // Floor division
        let q = a / b;
        if ((a % b !== 0n) && ((a ^ b) < 0n)) q = q - 1n;
        return PRIMOPS._boxInteger(q);
    }
    static integerMod(x, y) {
        const a = PRIMOPS._unboxInteger(x), b = PRIMOPS._unboxInteger(y);
        let r = a % b;
        if (r !== 0n && ((r ^ b) < 0n)) r = r + b;
        return PRIMOPS._boxInteger(r);
    }

    // Integer comparisons → boxed Bool
    static integerEq(x, y) { return PRIMOPS._unboxInteger(x) === PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerNe(x, y) { return PRIMOPS._unboxInteger(x) !== PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerLt(x, y) { return PRIMOPS._unboxInteger(x) < PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerLe(x, y) { return PRIMOPS._unboxInteger(x) <= PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerGt(x, y) { return PRIMOPS._unboxInteger(x) > PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerGe(x, y) { return PRIMOPS._unboxInteger(x) >= PRIMOPS._unboxInteger(y) ? PRIMOPS._True : PRIMOPS._False; }
    static integerCompare(x, y) {
        const cmp = PRIMOPS._integerCmp(PRIMOPS._unboxInteger(x), PRIMOPS._unboxInteger(y));
        // LT=1, EQ=2, GT=3 (Ordering constructor tags)
        return new CON(cmp === 0 ? 2 : cmp < 0 ? 1 : 3, []);
    }

    // Integer ↔ Int conversions
    static integerFromInt(x)     { return new CONPRIM(x.ENTER.Val); }
    static integerFromIntHash(x) { return new CONPRIM(x.ENTER instanceof CONPRIM ? x.ENTER.Val : x.ENTER); }
    static integerToInt(x)       { return new CONPRIM(Number(PRIMOPS._unboxInteger(x))); }
    static integerToIntHash(x)   { return new CONPRIM(Number(PRIMOPS._unboxInteger(x))); }

    // Integer bitwise
    static integerAnd(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) & PRIMOPS._unboxInteger(y)); }
    static integerOr(x, y)  { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) | PRIMOPS._unboxInteger(y)); }
    static integerXor(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) ^ PRIMOPS._unboxInteger(y)); }
    static integerShiftL(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) << BigInt(PRIMOPS._unboxInteger(y))); }
    static integerShiftR(x, y) { return PRIMOPS._boxInteger(PRIMOPS._unboxInteger(x) >> BigInt(PRIMOPS._unboxInteger(y))); }

    // Integer ↔ Double/Float
    static integerEncodeDoubleHash(x, y) { return new CONPRIM(Number(PRIMOPS._unboxInteger(x)) * Math.pow(2, y.ENTER.Val)); }
    static integerToDoubleHash(x) { return new CONPRIM(Number(PRIMOPS._unboxInteger(x))); }
    static integerEncodeFloatHash(x, y) { return new CONPRIM(Math.fround(Number(PRIMOPS._unboxInteger(x)) * Math.pow(2, y.ENTER.Val))); }
    static integerToFloatHash(x) { return new CONPRIM(Math.fround(Number(PRIMOPS._unboxInteger(x)))); }

    // ============================================================
    // ghc-bignum: Natural operations
    // ============================================================

    static _unboxNatural(x) {
        const v = x.ENTER;
        if (v instanceof CONPRIM) return BigInt(Math.abs(Number(v.Val)));
        if (v instanceof CON) {
            if (v.__CONSTAG__ === 1) return BigInt(v.Vals[0].ENTER.Val); // NS (small)
            if (v.__CONSTAG__ === 2) return BigInt(v.Vals[0].ENTER.Val); // NB (big)
        }
        return BigInt(v);
    }
    static _boxNatural(n) { return new CONPRIM(Number(n < 0n ? 0n : n)); }

    static naturalAdd(x, y) { return PRIMOPS._boxNatural(PRIMOPS._unboxNatural(x) + PRIMOPS._unboxNatural(y)); }
    static naturalSub(x, y) {
        const a = PRIMOPS._unboxNatural(x), b = PRIMOPS._unboxNatural(y);
        if (a < b) throw new HaskellException(null, "naturalSub: underflow");
        return PRIMOPS._boxNatural(a - b);
    }
    static naturalMul(x, y) { return PRIMOPS._boxNatural(PRIMOPS._unboxNatural(x) * PRIMOPS._unboxNatural(y)); }
    static naturalQuot(x, y) { return PRIMOPS._boxNatural(PRIMOPS._unboxNatural(x) / PRIMOPS._unboxNatural(y)); }
    static naturalRem(x, y) { return PRIMOPS._boxNatural(PRIMOPS._unboxNatural(x) % PRIMOPS._unboxNatural(y)); }

    static naturalEq(x, y) { return PRIMOPS._unboxNatural(x) === PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalNe(x, y) { return PRIMOPS._unboxNatural(x) !== PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalLt(x, y) { return PRIMOPS._unboxNatural(x) < PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalLe(x, y) { return PRIMOPS._unboxNatural(x) <= PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalGt(x, y) { return PRIMOPS._unboxNatural(x) > PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalGe(x, y) { return PRIMOPS._unboxNatural(x) >= PRIMOPS._unboxNatural(y) ? PRIMOPS._True : PRIMOPS._False; }
    static naturalCompare(x, y) {
        const cmp = PRIMOPS._integerCmp(PRIMOPS._unboxNatural(x), PRIMOPS._unboxNatural(y));
        return new CON(cmp === 0 ? 2 : cmp < 0 ? 1 : 3, []);
    }

    static naturalFromInt(x) { return new CONPRIM(Math.abs(x.ENTER.Val)); }
    static naturalToInt(x) { return new CONPRIM(Number(PRIMOPS._unboxNatural(x))); }
    static naturalToWordHash(x) { return new CONPRIM(Number(PRIMOPS._unboxNatural(x)) >>> 0); }
    static naturalFromWordHash(x) { return new CONPRIM(x.ENTER instanceof CONPRIM ? (x.ENTER.Val >>> 0) : (x.ENTER >>> 0)); }
    static integerToNatural(x) { const n = PRIMOPS._unboxInteger(x); return PRIMOPS._boxNatural(n < 0n ? 0n : n); }
    static naturalToInteger(x) { return PRIMOPS._boxInteger(PRIMOPS._unboxNatural(x)); }

    // ============================================================
    // Sized integer arithmetic (Int8#, Int16#, Int32#, Int64#)
    // ============================================================

    // -- Int8# --
    static plusInt8Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) << 24 >> 24); }
    static subInt8Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) << 24 >> 24); }
    static timesInt8Hash(a, b) { return new CONPRIM((a.ENTER.Val * b.ENTER.Val) << 24 >> 24); }
    static quotInt8Hash(a, b)  { return new CONPRIM(Math.trunc(a.ENTER.Val / b.ENTER.Val) << 24 >> 24); }
    static remInt8Hash(a, b)   { return new CONPRIM((a.ENTER.Val % b.ENTER.Val) << 24 >> 24); }
    static negateInt8Hash(a)   { return new CONPRIM((-a.ENTER.Val) << 24 >> 24); }
    static quotRemInt8Hash(a, b) {
        const av = a.ENTER.Val, bv = b.ENTER.Val;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv) << 24 >> 24), new CONPRIM((av % bv) << 24 >> 24)]);
    }
    static uncheckedShiftRLInt8Hash(a, b) { return new CONPRIM(((a.ENTER.Val & 0xFF) >>> b.ENTER.Val) << 24 >> 24); }
    static int8ToIntHash(a) { return new CONPRIM(a.ENTER.Val << 24 >> 24); }
    static intToInt8Hash(a) { return new CONPRIM(a.ENTER.Val << 24 >> 24); }
    static int8ToWord8Hash(a) { return new CONPRIM(a.ENTER.Val & 0xFF); }
    static word8ToInt8Hash(a) { return new CONPRIM(a.ENTER.Val << 24 >> 24); }
    static eqInt8Hash(a, b) { return (a.ENTER.Val << 24 >> 24) === (b.ENTER.Val << 24 >> 24) ? 1 : 0; }
    static geInt8Hash(a, b) { return (a.ENTER.Val << 24 >> 24) >= (b.ENTER.Val << 24 >> 24) ? 1 : 0; }
    static gtInt8Hash(a, b) { return (a.ENTER.Val << 24 >> 24) >  (b.ENTER.Val << 24 >> 24) ? 1 : 0; }
    static leInt8Hash(a, b) { return (a.ENTER.Val << 24 >> 24) <= (b.ENTER.Val << 24 >> 24) ? 1 : 0; }
    static ltInt8Hash(a, b) { return (a.ENTER.Val << 24 >> 24) <  (b.ENTER.Val << 24 >> 24) ? 1 : 0; }

    // -- Int16# --
    static plusInt16Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) << 16 >> 16); }
    static subInt16Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) << 16 >> 16); }
    static timesInt16Hash(a, b) { return new CONPRIM((a.ENTER.Val * b.ENTER.Val) << 16 >> 16); }
    static quotInt16Hash(a, b)  { return new CONPRIM(Math.trunc(a.ENTER.Val / b.ENTER.Val) << 16 >> 16); }
    static remInt16Hash(a, b)   { return new CONPRIM((a.ENTER.Val % b.ENTER.Val) << 16 >> 16); }
    static negateInt16Hash(a)   { return new CONPRIM((-a.ENTER.Val) << 16 >> 16); }
    static quotRemInt16Hash(a, b) {
        const av = a.ENTER.Val, bv = b.ENTER.Val;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv) << 16 >> 16), new CONPRIM((av % bv) << 16 >> 16)]);
    }
    static uncheckedShiftRLInt16Hash(a, b) { return new CONPRIM(((a.ENTER.Val & 0xFFFF) >>> b.ENTER.Val) << 16 >> 16); }
    static int16ToIntHash(a) { return new CONPRIM(a.ENTER.Val << 16 >> 16); }
    static intToInt16Hash(a) { return new CONPRIM(a.ENTER.Val << 16 >> 16); }
    static int16ToWord16Hash(a) { return new CONPRIM(a.ENTER.Val & 0xFFFF); }
    static word16ToInt16Hash(a) { return new CONPRIM(a.ENTER.Val << 16 >> 16); }
    static word16ToWordHash(a) { return new CONPRIM(a.ENTER.Val & 0xFFFF); }
    static wordToWord16Hash(a) { return new CONPRIM(a.ENTER.Val & 0xFFFF); }
    static eqInt16Hash(a, b) { return (a.ENTER.Val << 16 >> 16) === (b.ENTER.Val << 16 >> 16) ? 1 : 0; }
    static geInt16Hash(a, b) { return (a.ENTER.Val << 16 >> 16) >= (b.ENTER.Val << 16 >> 16) ? 1 : 0; }
    static gtInt16Hash(a, b) { return (a.ENTER.Val << 16 >> 16) >  (b.ENTER.Val << 16 >> 16) ? 1 : 0; }
    static leInt16Hash(a, b) { return (a.ENTER.Val << 16 >> 16) <= (b.ENTER.Val << 16 >> 16) ? 1 : 0; }
    static ltInt16Hash(a, b) { return (a.ENTER.Val << 16 >> 16) <  (b.ENTER.Val << 16 >> 16) ? 1 : 0; }

    // -- Int32# --
    static plusInt32Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) | 0); }
    static subInt32Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) | 0); }
    static timesInt32Hash(a, b) { return new CONPRIM(Math.imul(a.ENTER.Val, b.ENTER.Val)); }
    static quotInt32Hash(a, b)  { return new CONPRIM(Math.trunc(a.ENTER.Val / b.ENTER.Val) | 0); }
    static remInt32Hash(a, b)   { return new CONPRIM((a.ENTER.Val % b.ENTER.Val) | 0); }
    static negateInt32Hash(a)   { return new CONPRIM((-a.ENTER.Val) | 0); }
    static quotRemInt32Hash(a, b) {
        const av = a.ENTER.Val, bv = b.ENTER.Val;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv) | 0), new CONPRIM((av % bv) | 0)]);
    }
    static uncheckedShiftRLInt32Hash(a, b) { return new CONPRIM((a.ENTER.Val >>> b.ENTER.Val) | 0); }
    static int32ToIntHash(a) { return new CONPRIM(a.ENTER.Val | 0); }
    static intToInt32Hash(a) { return new CONPRIM(a.ENTER.Val | 0); }
    static int32ToWord32Hash(a) { return new CONPRIM(a.ENTER.Val >>> 0); }
    static word32ToInt32Hash(a) { return new CONPRIM(a.ENTER.Val | 0); }
    static word32ToWordHash(a) { return new CONPRIM(a.ENTER.Val >>> 0); }
    static wordToWord32Hash(a) { return new CONPRIM(a.ENTER.Val >>> 0); }
    static eqInt32Hash(a, b) { return (a.ENTER.Val | 0) === (b.ENTER.Val | 0) ? 1 : 0; }
    static geInt32Hash(a, b) { return (a.ENTER.Val | 0) >= (b.ENTER.Val | 0) ? 1 : 0; }
    static gtInt32Hash(a, b) { return (a.ENTER.Val | 0) >  (b.ENTER.Val | 0) ? 1 : 0; }
    static leInt32Hash(a, b) { return (a.ENTER.Val | 0) <= (b.ENTER.Val | 0) ? 1 : 0; }
    static ltInt32Hash(a, b) { return (a.ENTER.Val | 0) <  (b.ENTER.Val | 0) ? 1 : 0; }

    // -- Int64# (using Number — loses precision beyond 2^53) --
    static plusInt64Hash(a, b)  { return new CONPRIM(a.ENTER.Val + b.ENTER.Val); }
    static subInt64Hash(a, b)   { return new CONPRIM(a.ENTER.Val - b.ENTER.Val); }
    static timesInt64Hash(a, b) { return new CONPRIM(a.ENTER.Val * b.ENTER.Val); }
    static quotInt64Hash(a, b)  { return new CONPRIM(Math.trunc(a.ENTER.Val / b.ENTER.Val)); }
    static remInt64Hash(a, b)   { return new CONPRIM(a.ENTER.Val % b.ENTER.Val); }
    static negateInt64Hash(a)   { return new CONPRIM(-a.ENTER.Val); }
    static int64ToIntHash(a)    { return new CONPRIM(a.ENTER.Val); }
    static intToInt64Hash(a)    { return new CONPRIM(a.ENTER.Val); }
    static int64ToWord64Hash(a) { return new CONPRIM(a.ENTER.Val >>> 0); }
    static word64ToInt64Hash(a) { return new CONPRIM(a.ENTER.Val); }
    static eqInt64Hash(a, b) { return a.ENTER.Val === b.ENTER.Val ? 1 : 0; }
    static neInt64Hash(a, b) { return a.ENTER.Val !== b.ENTER.Val ? 1 : 0; }
    static geInt64Hash(a, b) { return a.ENTER.Val >= b.ENTER.Val ? 1 : 0; }
    static gtInt64Hash(a, b) { return a.ENTER.Val >  b.ENTER.Val ? 1 : 0; }
    static leInt64Hash(a, b) { return a.ENTER.Val <= b.ENTER.Val ? 1 : 0; }
    static ltInt64Hash(a, b) { return a.ENTER.Val <  b.ENTER.Val ? 1 : 0; }
    static uncheckedIShiftL64Hash(a, b) { return new CONPRIM(a.ENTER.Val << b.ENTER.Val); }
    static uncheckedIShiftRA64Hash(a, b) { return new CONPRIM(a.ENTER.Val >> b.ENTER.Val); }

    // ============================================================
    // Sized unsigned arithmetic (Word8#, Word16#, Word32#, Word64#)
    // ============================================================

    // -- Word8# --
    static plusWord8Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) & 0xFF); }
    static subWord8Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) & 0xFF); }
    static timesWord8Hash(a, b) { return new CONPRIM((a.ENTER.Val * b.ENTER.Val) & 0xFF); }
    static quotWord8Hash(a, b)  { return new CONPRIM(Math.trunc((a.ENTER.Val & 0xFF) / (b.ENTER.Val & 0xFF))); }
    static remWord8Hash(a, b)   { return new CONPRIM((a.ENTER.Val & 0xFF) % (b.ENTER.Val & 0xFF)); }
    static quotRemWord8Hash(a, b) {
        const av = a.ENTER.Val & 0xFF, bv = b.ENTER.Val & 0xFF;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv)), new CONPRIM(av % bv)]);
    }
    static andWord8Hash(a, b) { return new CONPRIM((a.ENTER.Val & b.ENTER.Val) & 0xFF); }
    static word8ToWordHash(a) { return new CONPRIM(a.ENTER.Val & 0xFF); }
    static wordToWord8Hash(a) { return new CONPRIM(a.ENTER.Val & 0xFF); }
    static eqWord8Hash(a, b) { return (a.ENTER.Val & 0xFF) === (b.ENTER.Val & 0xFF) ? 1 : 0; }
    static geWord8Hash(a, b) { return (a.ENTER.Val & 0xFF) >= (b.ENTER.Val & 0xFF) ? 1 : 0; }
    static gtWord8Hash(a, b) { return (a.ENTER.Val & 0xFF) >  (b.ENTER.Val & 0xFF) ? 1 : 0; }
    static leWord8Hash(a, b) { return (a.ENTER.Val & 0xFF) <= (b.ENTER.Val & 0xFF) ? 1 : 0; }
    static ltWord8Hash(a, b) { return (a.ENTER.Val & 0xFF) <  (b.ENTER.Val & 0xFF) ? 1 : 0; }

    // -- Word16# --
    static plusWord16Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) & 0xFFFF); }
    static subWord16Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) & 0xFFFF); }
    static timesWord16Hash(a, b) { return new CONPRIM((a.ENTER.Val * b.ENTER.Val) & 0xFFFF); }
    static quotWord16Hash(a, b)  { return new CONPRIM(Math.trunc((a.ENTER.Val & 0xFFFF) / (b.ENTER.Val & 0xFFFF))); }
    static remWord16Hash(a, b)   { return new CONPRIM((a.ENTER.Val & 0xFFFF) % (b.ENTER.Val & 0xFFFF)); }
    static quotRemWord16Hash(a, b) {
        const av = a.ENTER.Val & 0xFFFF, bv = b.ENTER.Val & 0xFFFF;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv)), new CONPRIM(av % bv)]);
    }
    static andWord16Hash(a, b) { return new CONPRIM((a.ENTER.Val & b.ENTER.Val) & 0xFFFF); }
    static eqWord16Hash(a, b) { return (a.ENTER.Val & 0xFFFF) === (b.ENTER.Val & 0xFFFF) ? 1 : 0; }
    static geWord16Hash(a, b) { return (a.ENTER.Val & 0xFFFF) >= (b.ENTER.Val & 0xFFFF) ? 1 : 0; }
    static gtWord16Hash(a, b) { return (a.ENTER.Val & 0xFFFF) >  (b.ENTER.Val & 0xFFFF) ? 1 : 0; }
    static leWord16Hash(a, b) { return (a.ENTER.Val & 0xFFFF) <= (b.ENTER.Val & 0xFFFF) ? 1 : 0; }
    static ltWord16Hash(a, b) { return (a.ENTER.Val & 0xFFFF) <  (b.ENTER.Val & 0xFFFF) ? 1 : 0; }

    // -- Word32# --
    static plusWord32Hash(a, b)  { return new CONPRIM((a.ENTER.Val + b.ENTER.Val) >>> 0); }
    static subWord32Hash(a, b)   { return new CONPRIM((a.ENTER.Val - b.ENTER.Val) >>> 0); }
    static timesWord32Hash(a, b) { return new CONPRIM(Math.imul(a.ENTER.Val, b.ENTER.Val) >>> 0); }
    static quotWord32Hash(a, b)  { return new CONPRIM(Math.trunc((a.ENTER.Val >>> 0) / (b.ENTER.Val >>> 0))); }
    static remWord32Hash(a, b)   { return new CONPRIM((a.ENTER.Val >>> 0) % (b.ENTER.Val >>> 0)); }
    static quotRemWord32Hash(a, b) {
        const av = a.ENTER.Val >>> 0, bv = b.ENTER.Val >>> 0;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv)), new CONPRIM(av % bv)]);
    }
    static andWord32Hash(a, b) { return new CONPRIM((a.ENTER.Val & b.ENTER.Val) >>> 0); }
    static eqWord32Hash(a, b) { return (a.ENTER.Val >>> 0) === (b.ENTER.Val >>> 0) ? 1 : 0; }
    static geWord32Hash(a, b) { return (a.ENTER.Val >>> 0) >= (b.ENTER.Val >>> 0) ? 1 : 0; }
    static gtWord32Hash(a, b) { return (a.ENTER.Val >>> 0) >  (b.ENTER.Val >>> 0) ? 1 : 0; }
    static leWord32Hash(a, b) { return (a.ENTER.Val >>> 0) <= (b.ENTER.Val >>> 0) ? 1 : 0; }
    static ltWord32Hash(a, b) { return (a.ENTER.Val >>> 0) <  (b.ENTER.Val >>> 0) ? 1 : 0; }

    // -- Word64# (using Number — loses precision beyond 2^53) --
    static plusWord64Hash(a, b)  { return new CONPRIM(a.ENTER.Val + b.ENTER.Val); }
    static subWord64Hash(a, b)   { return new CONPRIM(a.ENTER.Val - b.ENTER.Val); }
    static timesWord64Hash(a, b) { return new CONPRIM(a.ENTER.Val * b.ENTER.Val); }
    static quotWord64Hash(a, b)  { return new CONPRIM(Math.trunc(a.ENTER.Val / b.ENTER.Val)); }
    static remWord64Hash(a, b)   { return new CONPRIM(a.ENTER.Val % b.ENTER.Val); }
    static word64ToWordHash(a)   { return new CONPRIM(a.ENTER.Val); }
    static wordToWord64Hash(a)   { return new CONPRIM(a.ENTER.Val); }
    static eqWord64Hash(a, b) { return a.ENTER.Val === b.ENTER.Val ? 1 : 0; }
    static neWord64Hash(a, b) { return a.ENTER.Val !== b.ENTER.Val ? 1 : 0; }
    static geWord64Hash(a, b) { return a.ENTER.Val >= b.ENTER.Val ? 1 : 0; }
    static gtWord64Hash(a, b) { return a.ENTER.Val >  b.ENTER.Val ? 1 : 0; }
    static leWord64Hash(a, b) { return a.ENTER.Val <= b.ENTER.Val ? 1 : 0; }
    static ltWord64Hash(a, b) { return a.ENTER.Val <  b.ENTER.Val ? 1 : 0; }
    static uncheckedShiftL64Hash(a, b)  { return new CONPRIM(a.ENTER.Val << b.ENTER.Val); }
    static uncheckedShiftRL64Hash(a, b) { return new CONPRIM(a.ENTER.Val >>> b.ENTER.Val); }
    static and64Hash(a, b)  { return new CONPRIM(a.ENTER.Val & b.ENTER.Val); }
    static or64Hash(a, b)   { return new CONPRIM(a.ENTER.Val | b.ENTER.Val); }
    static xor64Hash(a, b)  { return new CONPRIM(a.ENTER.Val ^ b.ENTER.Val); }
    static not64Hash(a)     { return new CONPRIM(~a.ENTER.Val); }

    // ============================================================
    // Float# trig & math (single precision via Math.fround)
    // ============================================================
    static expFloatHash(a)     { return new CONPRIM(Math.fround(Math.exp(a.ENTER.Val))); }
    static logFloatHash(a)     { return new CONPRIM(Math.fround(Math.log(a.ENTER.Val))); }
    static sqrtFloatHash(a)    { return new CONPRIM(Math.fround(Math.sqrt(a.ENTER.Val))); }
    static sinFloatHash(a)     { return new CONPRIM(Math.fround(Math.sin(a.ENTER.Val))); }
    static cosFloatHash(a)     { return new CONPRIM(Math.fround(Math.cos(a.ENTER.Val))); }
    static tanFloatHash(a)     { return new CONPRIM(Math.fround(Math.tan(a.ENTER.Val))); }
    static asinFloatHash(a)    { return new CONPRIM(Math.fround(Math.asin(a.ENTER.Val))); }
    static acosFloatHash(a)    { return new CONPRIM(Math.fround(Math.acos(a.ENTER.Val))); }
    static atanFloatHash(a)    { return new CONPRIM(Math.fround(Math.atan(a.ENTER.Val))); }
    static sinhFloatHash(a)    { return new CONPRIM(Math.fround(Math.sinh(a.ENTER.Val))); }
    static coshFloatHash(a)    { return new CONPRIM(Math.fround(Math.cosh(a.ENTER.Val))); }
    static tanhFloatHash(a)    { return new CONPRIM(Math.fround(Math.tanh(a.ENTER.Val))); }
    static asinhFloatHash(a)   { return new CONPRIM(Math.fround(Math.asinh(a.ENTER.Val))); }
    static acoshFloatHash(a)   { return new CONPRIM(Math.fround(Math.acosh(a.ENTER.Val))); }
    static atanhFloatHash(a)   { return new CONPRIM(Math.fround(Math.atanh(a.ENTER.Val))); }
    static powerFloatHash(a, b) { return new CONPRIM(Math.fround(Math.pow(a.ENTER.Val, b.ENTER.Val))); }
    static expm1FloatHash(a)   { return new CONPRIM(Math.fround(Math.expm1(a.ENTER.Val))); }
    static log1pFloatHash(a)   { return new CONPRIM(Math.fround(Math.log1p(a.ENTER.Val))); }
    static decodeFloat_IntHash(a) {
        // Returns (# Int#, Int# #) — (mantissa, exponent) in base 2
        const f = Math.fround(a.ENTER.Val);
        if (f === 0 || !isFinite(f)) return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]);
        const buf = new ArrayBuffer(4);
        new Float32Array(buf)[0] = f;
        const bits = new Uint32Array(buf)[0];
        const sign = (bits >>> 31) ? -1 : 1;
        let exp = ((bits >>> 23) & 0xFF) - 150;
        let man = (bits & 0x7FFFFF) | 0x800000;
        man *= sign;
        return new UNBOXED_TUPLE([new CONPRIM(man), new CONPRIM(exp)]);
    }
    static word2FloatHash(a)  { return new CONPRIM(Math.fround(a.ENTER.Val)); }

    // ============================================================
    // Double# trig & math
    // ============================================================
    static expm1DoubleHash(a)   { return new CONPRIM(Math.expm1(a.ENTER.Val)); }
    static log1pDoubleHash(a)   { return new CONPRIM(Math.log1p(a.ENTER.Val)); }
    static sinhDoubleHash(a)    { return new CONPRIM(Math.sinh(a.ENTER.Val)); }
    static coshDoubleHash(a)    { return new CONPRIM(Math.cosh(a.ENTER.Val)); }
    static tanhDoubleHash(a)    { return new CONPRIM(Math.tanh(a.ENTER.Val)); }
    static asinhDoubleHash(a)   { return new CONPRIM(Math.asinh(a.ENTER.Val)); }
    static acoshDoubleHash(a)   { return new CONPRIM(Math.acosh(a.ENTER.Val)); }
    static atanhDoubleHash(a)   { return new CONPRIM(Math.atanh(a.ENTER.Val)); }
    static word2DoubleHash(a)   { return new CONPRIM(a.ENTER.Val); }

    // ============================================================
    // Bit operations (clz, ctz, popCnt, byteSwap, bitReverse)
    // ============================================================
    static _clz32(v) { return Math.clz32(v); }
    static clzHash(a)   { return new CONPRIM(Math.clz32(a.ENTER.Val)); }
    static clz8Hash(a)  { return new CONPRIM(Math.clz32(a.ENTER.Val & 0xFF) - 24); }
    static clz16Hash(a) { return new CONPRIM(Math.clz32(a.ENTER.Val & 0xFFFF) - 16); }
    static clz32Hash(a) { return new CONPRIM(Math.clz32(a.ENTER.Val >>> 0)); }
    static clz64Hash(a) {
        const v = a.ENTER.Val;
        const hi = (v / 0x100000000) >>> 0;
        return new CONPRIM(hi ? Math.clz32(hi) : 32 + Math.clz32(v >>> 0));
    }
    static _ctz32(v) {
        if (v === 0) return 32;
        let c = 0; v = v >>> 0;
        if (!(v & 0xFFFF)) { c += 16; v >>>= 16; }
        if (!(v & 0xFF))   { c += 8;  v >>>= 8;  }
        if (!(v & 0xF))    { c += 4;  v >>>= 4;  }
        if (!(v & 0x3))    { c += 2;  v >>>= 2;  }
        if (!(v & 0x1))    { c += 1; }
        return c;
    }
    static ctzHash(a)   { return new CONPRIM(PRIMOPS._ctz32(a.ENTER.Val)); }
    static ctz8Hash(a)  { return new CONPRIM(PRIMOPS._ctz32((a.ENTER.Val & 0xFF) | 0x100)); }
    static ctz16Hash(a) { return new CONPRIM(PRIMOPS._ctz32((a.ENTER.Val & 0xFFFF) | 0x10000)); }
    static ctz32Hash(a) { return new CONPRIM(PRIMOPS._ctz32(a.ENTER.Val >>> 0)); }
    static ctz64Hash(a) {
        const v = a.ENTER.Val;
        const lo = v >>> 0;
        if (lo) return new CONPRIM(PRIMOPS._ctz32(lo));
        const hi = (v / 0x100000000) >>> 0;
        return new CONPRIM(32 + PRIMOPS._ctz32(hi));
    }
    static _popCnt32(v) {
        v = v - ((v >>> 1) & 0x55555555);
        v = (v & 0x33333333) + ((v >>> 2) & 0x33333333);
        return (((v + (v >>> 4)) & 0x0F0F0F0F) * 0x01010101) >>> 24;
    }
    static popCntHash(a)   { return new CONPRIM(PRIMOPS._popCnt32(a.ENTER.Val)); }
    static popCnt8Hash(a)  { return new CONPRIM(PRIMOPS._popCnt32(a.ENTER.Val & 0xFF)); }
    static popCnt16Hash(a) { return new CONPRIM(PRIMOPS._popCnt32(a.ENTER.Val & 0xFFFF)); }
    static popCnt32Hash(a) { return new CONPRIM(PRIMOPS._popCnt32(a.ENTER.Val >>> 0)); }
    static popCnt64Hash(a) {
        const v = a.ENTER.Val;
        return new CONPRIM(PRIMOPS._popCnt32(v >>> 0) + PRIMOPS._popCnt32((v / 0x100000000) >>> 0));
    }
    static _byteSwap16(v) { return ((v & 0xFF) << 8) | ((v >>> 8) & 0xFF); }
    static _byteSwap32(v) {
        return ((v & 0xFF) << 24) | (((v >>> 8) & 0xFF) << 16) |
               (((v >>> 16) & 0xFF) << 8) | ((v >>> 24) & 0xFF);
    }
    static byteSwapHash(a)   { return new CONPRIM(PRIMOPS._byteSwap32(a.ENTER.Val)); }
    static byteSwap16Hash(a) { return new CONPRIM(PRIMOPS._byteSwap16(a.ENTER.Val)); }
    static byteSwap32Hash(a) { return new CONPRIM(PRIMOPS._byteSwap32(a.ENTER.Val) >>> 0); }
    static byteSwap64Hash(a) {
        const v = a.ENTER.Val;
        const lo = PRIMOPS._byteSwap32(v >>> 0);
        const hi = PRIMOPS._byteSwap32((v / 0x100000000) >>> 0);
        return new CONPRIM(lo * 0x100000000 + (hi >>> 0));
    }
    static _bitReverse8(v) {
        v = ((v & 0x55) << 1) | ((v & 0xAA) >>> 1);
        v = ((v & 0x33) << 2) | ((v & 0xCC) >>> 2);
        return ((v & 0x0F) << 4) | ((v & 0xF0) >>> 4);
    }
    static _bitReverse32(v) {
        v = ((v & 0x55555555) << 1) | ((v >>> 1) & 0x55555555);
        v = ((v & 0x33333333) << 2) | ((v >>> 2) & 0x33333333);
        v = ((v & 0x0F0F0F0F) << 4) | ((v >>> 4) & 0x0F0F0F0F);
        return PRIMOPS._byteSwap32(v);
    }
    static bitReverse8Hash(a)  { return new CONPRIM(PRIMOPS._bitReverse8(a.ENTER.Val & 0xFF)); }
    static bitReverse16Hash(a) {
        return new CONPRIM(PRIMOPS._bitReverse32((a.ENTER.Val & 0xFFFF) << 16) >>> 0);
    }
    static bitReverse32Hash(a) { return new CONPRIM(PRIMOPS._bitReverse32(a.ENTER.Val) >>> 0); }
    static bitReverse64Hash(a) {
        const v = a.ENTER.Val;
        const lo = PRIMOPS._bitReverse32((v / 0x100000000) >>> 0);
        const hi = PRIMOPS._bitReverse32(v >>> 0);
        return new CONPRIM(lo * 0x100000000 + (hi >>> 0));
    }

    // ============================================================
    // Addr# operations (stub — Addr# not fully represented)
    // ============================================================
    static addr2IntHash(a)    { return new CONPRIM(0); }
    static int2AddrHash(a)    { return new CONPRIM(0); }
    static plusAddrHash(a, b) { return new CONPRIM((a.ENTER.Val || 0) + b.ENTER.Val); }
    static minusAddrHash(a, b) { return new CONPRIM((a.ENTER.Val || 0) - (b.ENTER.Val || 0)); }
    static remAddrHash(a, b)  { return new CONPRIM(0); }
    static eqAddrHash(a, b)   { return a.ENTER.Val === b.ENTER.Val ? 1 : 0; }
    static ltAddrHash(a, b)   { return (a.ENTER.Val || 0) < (b.ENTER.Val || 0) ? 1 : 0; }
    static indexInt8OffAddrHash(a, b)  { return new CONPRIM(0); }
    static indexWord8OffAddrHash(a, b) { return new CONPRIM(0); }
    static indexWordOffAddrHash(a, b)  { return new CONPRIM(0); }
    static readAddrOffAddrHash(buf, off, s)       { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readInt8OffAddrHash(buf, off, s)       { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readInt16OffAddrHash(buf, off, s)      { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readInt32OffAddrHash(buf, off, s)      { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readInt64OffAddrHash(buf, off, s)      { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWord8OffAddrHash(buf, off, s)      { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWord16OffAddrHash(buf, off, s)     { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWord32OffAddrHash(buf, off, s)     { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWord64OffAddrHash(buf, off, s)     { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readIntOffAddrHash(buf, off, s)        { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWordOffAddrHash(buf, off, s)       { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readFloatOffAddrHash(buf, off, s)      { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readDoubleOffAddrHash(buf, off, s)     { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readWideCharOffAddrHash(buf, off, s)   { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static readStablePtrOffAddrHash(buf, off, s)  { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static writeAddrOffAddrHash(buf, off, val, s)       { return new UNBOXED_TUPLE([]); }
    static writeInt8OffAddrHash(buf, off, val, s)       { return new UNBOXED_TUPLE([]); }
    static writeInt16OffAddrHash(buf, off, val, s)      { return new UNBOXED_TUPLE([]); }
    static writeInt32OffAddrHash(buf, off, val, s)      { return new UNBOXED_TUPLE([]); }
    static writeInt64OffAddrHash(buf, off, val, s)      { return new UNBOXED_TUPLE([]); }
    static writeWord8OffAddrHash(buf, off, val, s)      { return new UNBOXED_TUPLE([]); }
    static writeWord16OffAddrHash(buf, off, val, s)     { return new UNBOXED_TUPLE([]); }
    static writeWord32OffAddrHash(buf, off, val, s)     { return new UNBOXED_TUPLE([]); }
    static writeWord64OffAddrHash(buf, off, val, s)     { return new UNBOXED_TUPLE([]); }
    static writeIntOffAddrHash(buf, off, val, s)        { return new UNBOXED_TUPLE([]); }
    static writeWordOffAddrHash(buf, off, val, s)       { return new UNBOXED_TUPLE([]); }
    static writeFloatOffAddrHash(buf, off, val, s)      { return new UNBOXED_TUPLE([]); }
    static writeDoubleOffAddrHash(buf, off, val, s)     { return new UNBOXED_TUPLE([]); }
    static writeWideCharOffAddrHash(buf, off, val, s)   { return new UNBOXED_TUPLE([]); }
    static writeStablePtrOffAddrHash(buf, off, val, s)  { return new UNBOXED_TUPLE([]); }

    // ============================================================
    // ByteArray# operations
    // ============================================================
    static newByteArrayHash(n, s) {
        const size = typeof n === 'object' ? n.ENTER.Val : n;
        return new UNBOXED_TUPLE([new BYTEARRAY(new Uint8Array(size))]);
    }
    static newPinnedByteArrayHash(n, s) { return PRIMOPS.newByteArrayHash(n, s); }
    static newAlignedPinnedByteArrayHash(n, _align, s) { return PRIMOPS.newByteArrayHash(n, s); }
    static sizeofByteArrayHash(a)    { return new CONPRIM(a.ENTER.Size || a.ENTER.Buf?.length || 0); }
    static indexWord8ArrayHash(a, i) {
        const arr = a.ENTER;
        const idx = typeof i === 'object' ? i.ENTER.Val : i;
        return new CONPRIM(arr.Buf ? arr.Buf[idx] : 0);
    }
    static writeWord8ArrayHash(a, i, v, s) {
        const arr = a.ENTER;
        const idx = typeof i === 'object' ? i.ENTER.Val : i;
        const val = typeof v === 'object' ? v.ENTER.Val : v;
        if (arr.Buf) arr.Buf[idx] = val & 0xFF;
        return new UNBOXED_TUPLE([]);
    }
    static unsafeFreezeByteArrayHash(a, s) { return new UNBOXED_TUPLE([a]); }
    static byteArrayContentsHash(a)        { return new CONPRIM(0); /* Addr# stub */ }
    static mutableByteArrayContentsHash(a) { return new CONPRIM(0); /* Addr# stub */ }

    // ============================================================
    // Array# operations (boxed arrays)
    // ============================================================
    static newArrayHash(n, init, s) {
        const size = typeof n === 'object' ? n.ENTER.Val : n;
        const arr = new Array(size).fill(init);
        return new UNBOXED_TUPLE([new HSARRAY(arr)]);
    }
    static indexArrayHash(a, i) {
        const arr = a.ENTER;
        const idx = typeof i === 'object' ? i.ENTER.Val : i;
        return arr.Arr ? arr.Arr[idx] : new CONPRIM(0);
    }
    static readArrayHash(a, i, s) {
        const arr = a.ENTER;
        const idx = typeof i === 'object' ? i.ENTER.Val : i;
        return new UNBOXED_TUPLE([arr.Arr ? arr.Arr[idx] : new CONPRIM(0)]);
    }
    static writeArrayHash(a, i, v, s) {
        const arr = a.ENTER;
        const idx = typeof i === 'object' ? i.ENTER.Val : i;
        if (arr.Arr) arr.Arr[idx] = v;
        return new UNBOXED_TUPLE([]);
    }
    static sizeofArrayHash(a) {
        const arr = a.ENTER;
        return new CONPRIM(arr.Arr ? arr.Arr.length : 0);
    }
    static unsafeFreezeArrayHash(a, s) { return new UNBOXED_TUPLE([a]); }
    static unsafeThawArrayHash(a, s)   { return new UNBOXED_TUPLE([a]); }

    // ============================================================
    // MVar# operations (single-threaded: simple box semantics)
    // ============================================================
    static newMVarHash(s) {
        return new UNBOXED_TUPLE([new MVAR()]);
    }
    static takeMVarHash(mv, s) {
        const m = mv.ENTER;
        if (!m.Full) throw new Error("takeMVar: MVar is empty (deadlock in single-threaded)");
        const v = m.Value;
        m.Value = null;
        m.Full = false;
        return new UNBOXED_TUPLE([v]);
    }
    static putMVarHash(mv, val, s) {
        const m = mv.ENTER;
        m.Value = val;
        m.Full = true;
        return new UNBOXED_TUPLE([]);
    }
    static readMVarHash(mv, s) {
        const m = mv.ENTER;
        if (!m.Full) throw new Error("readMVar: MVar is empty");
        return new UNBOXED_TUPLE([m.Value]);
    }
    static tryTakeMVarHash(mv, s) {
        const m = mv.ENTER;
        if (!m.Full) return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]);
        const v = m.Value;
        m.Value = null;
        m.Full = false;
        return new UNBOXED_TUPLE([new CONPRIM(1), v]);
    }
    static tryPutMVarHash(mv, val, s) {
        const m = mv.ENTER;
        if (m.Full) return new UNBOXED_TUPLE([new CONPRIM(0)]);
        m.Value = val;
        m.Full = true;
        return new UNBOXED_TUPLE([new CONPRIM(1)]);
    }
    static tryReadMVarHash(mv, s) {
        const m = mv.ENTER;
        if (!m.Full) return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]);
        return new UNBOXED_TUPLE([new CONPRIM(1), m.Value]);
    }
    static isEmptyMVarHash(mv, s) {
        const m = mv.ENTER;
        return new UNBOXED_TUPLE([new CONPRIM(m.Full ? 0 : 1)]);
    }

    // ============================================================
    // TVar# / STM operations (single-threaded stubs)
    // ============================================================
    static newTVarHash(val, s) {
        return new UNBOXED_TUPLE([new TVAR(val)]);
    }
    static readTVarHash(tv, s) {
        return new UNBOXED_TUPLE([tv.ENTER.Value]);
    }
    static readTVarIOHash(tv, s) {
        return new UNBOXED_TUPLE([tv.ENTER.Value]);
    }
    static writeTVarHash(tv, val, s) {
        tv.ENTER.Value = val;
        return new UNBOXED_TUPLE([]);
    }
    static atomicallyHash(action, s) {
        // Single-threaded: just run the action
        return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
    }
    static catchSTMHash(action, handler, s) {
        try {
            return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
        } catch (e) {
            if (e instanceof HaskellException) {
                return STG.APPLY(STG.APPLY(handler.ENTER, [e.Value]).ENTER, [STATE_TOKEN.Instance]);
            }
            throw e;
        }
    }
    static catchRetryHash(action, handler, s) {
        try {
            return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
        } catch (e) {
            return STG.APPLY(handler.ENTER, [STATE_TOKEN.Instance]);
        }
    }
    static retryHash(s) {
        throw new Error("retry: STM retry in single-threaded runtime");
    }

    // ============================================================
    // Weak# operations
    // ============================================================
    static mkWeakHash(key, val, finalizer, s) {
        return new UNBOXED_TUPLE([new WEAK(key, val, finalizer)]);
    }
    static mkWeakNoFinalizerHash(key, val, s) {
        return new UNBOXED_TUPLE([new WEAK(key, val, null)]);
    }
    static deRefWeakHash(w, s) {
        const weak = w.ENTER;
        if (weak.Alive) return new UNBOXED_TUPLE([new CONPRIM(1), weak.Value]);
        return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]);
    }
    static finalizeWeakHash(w, s) {
        const weak = w.ENTER;
        if (weak.Alive && weak.Finalizer) {
            weak.Alive = false;
            return new UNBOXED_TUPLE([new CONPRIM(1), weak.Finalizer]);
        }
        weak.Alive = false;
        return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]);
    }
    static addCFinalizerToWeakHash(a, b, c, d, w, s) {
        return new UNBOXED_TUPLE([new CONPRIM(1)]); // stub: pretend success
    }
    static touchHash(a, s) { return new UNBOXED_TUPLE([]); }
    static keepAliveHash(x, s, action) {
        return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
    }

    // ============================================================
    // StablePtr# operations
    // ============================================================
    static _stablePtrTable = [];
    static makeStablePtrHash(val, s) {
        const idx = PRIMOPS._stablePtrTable.length;
        PRIMOPS._stablePtrTable.push(val);
        return new UNBOXED_TUPLE([new STABLEPTR(idx)]);
    }
    static deRefStablePtrHash(sp, s) {
        const idx = sp.ENTER instanceof STABLEPTR ? sp.ENTER.Value : sp.ENTER.Val;
        return new UNBOXED_TUPLE([PRIMOPS._stablePtrTable[idx] || new CONPRIM(0)]);
    }
    static eqStablePtrHash(a, b) {
        const av = a.ENTER instanceof STABLEPTR ? a.ENTER.Value : a.ENTER.Val;
        const bv = b.ENTER instanceof STABLEPTR ? b.ENTER.Value : b.ENTER.Val;
        return av === bv ? 1 : 0;
    }

    // ============================================================
    // Thread operations (single-threaded stubs)
    // ============================================================
    static _nextThreadId = 1;
    static forkHash(action, s) {
        // Single-threaded: just run the action (no real concurrency)
        try { STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]); } catch(e) { /* ignore child exceptions */ }
        return new UNBOXED_TUPLE([new CONPRIM(PRIMOPS._nextThreadId++)]);
    }
    static forkOnHash(cpu, action, s) { return PRIMOPS.forkHash(action, s); }
    static killThreadHash(tid, ex, s) { return new UNBOXED_TUPLE([]); }
    static yieldHash(s) { return new UNBOXED_TUPLE([]); }
    static myThreadIdHash(s) { return new UNBOXED_TUPLE([new CONPRIM(1)]); }
    static labelThreadHash(tid, label, s) { return new UNBOXED_TUPLE([]); }
    static threadLabelHash(tid, s) { return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0)]); }
    static threadStatusHash(tid, s) { return new UNBOXED_TUPLE([new CONPRIM(0), new CONPRIM(0), new CONPRIM(0)]); }
    static listThreadsHash(s) {
        // Return empty list
        return new UNBOXED_TUPLE([new CON(1, [])]);
    }
    static setThreadAllocationCounterHash(n, s) { return new UNBOXED_TUPLE([]); }

    // ============================================================
    // Async exception masking (single-threaded stubs)
    // ============================================================
    static maskAsyncExceptionsHash(action, s) {
        return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
    }
    static maskUninterruptibleHash(action, s) {
        return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
    }
    static unmaskAsyncExceptionsHash(action, s) {
        return STG.APPLY(action.ENTER, [STATE_TOKEN.Instance]);
    }
    static getMaskingStateHash(s) {
        return new UNBOXED_TUPLE([new CONPRIM(0)]); // Unmasked
    }

    // ============================================================
    // Misc primops
    // ============================================================
    static noDuplicateHash(s) { return new UNBOXED_TUPLE([]); }
    static parHash(a) { return new CONPRIM(0); }
    static numSparksHash(s) { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static getSparkHash(s) { return new UNBOXED_TUPLE([new CONPRIM(0)]); }
    static dataToTagHash(a) {
        const v = a.ENTER;
        if (v instanceof CON) return new CONPRIM(v.__CONSTAG__ - 1);
        return new CONPRIM(0);
    }
    static raiseIOHash(ex, s) { throw new HaskellException(ex, "raiseIO#"); }
    static atomicModifyMutVar2Hash(mv, f, s) {
        const oldVal = mv.ENTER.Value;
        const result = STG.APPLY(f.ENTER, [oldVal]);
        const pair = result.ENTER;
        if (pair instanceof CON && pair.Vals.length >= 2) {
            mv.ENTER.Value = pair.Vals[0];
            return new UNBOXED_TUPLE([oldVal, pair.Vals[1]]);
        }
        return new UNBOXED_TUPLE([oldVal, result]);
    }
    static atomicModifyMutVar_Hash(mv, f, s) {
        const oldVal = mv.ENTER.Value;
        const newVal = STG.APPLY(f.ENTER, [oldVal]);
        mv.ENTER.Value = newVal;
        return new UNBOXED_TUPLE([]);
    }
    static quotRemIntHash(a, b) {
        const av = a.ENTER.Val, bv = b.ENTER.Val;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv)), new CONPRIM(av % bv)]);
    }
    static quotRemWordHash(a, b) {
        const av = a.ENTER.Val >>> 0, bv = b.ENTER.Val >>> 0;
        return new UNBOXED_TUPLE([new CONPRIM(Math.trunc(av / bv)), new CONPRIM(av % bv)]);
    }

    // ============================================================
    // Helpers
    // ============================================================

    static ClosureListToString(s) {
        let result = "";
        let current = s.ENTER;
        while (current instanceof CON && current.__CONSTAG__ === 2) {
            const ch = current.Vals[0].ENTER;
            result += ch.Val;
            current = current.Vals[1].ENTER;
        }
        return result;
    }
}
