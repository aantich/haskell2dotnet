// marshal.mjs — Bidirectional CLOSURE ↔ JS value conversion
// Port of rts/rts/rts/Marshal.cs concepts to JavaScript

import { CLOSURE, CON, CONPRIM, FUN, PAP } from './stg.mjs';
import { PRIMOPS } from './primops.mjs';
import { JS_REF } from './jsops.mjs';

export class Marshal {

    // Convert a JS value to a Haskell CLOSURE
    static toHaskell(val) {
        if (val === null || val === undefined) {
            return new CON(1, CLOSURE.EMPTY);  // ()
        }
        if (typeof val === 'number') {
            return new CONPRIM(val);
        }
        if (typeof val === 'string') {
            return PRIMOPS.unpackCStringHash(val);
        }
        if (typeof val === 'boolean') {
            return new CON(val ? 2 : 1, CLOSURE.EMPTY);  // True=2, False=1
        }
        if (val instanceof CLOSURE) {
            return val;  // already a CLOSURE
        }
        // Wrap JS object as JS_REF
        return new JS_REF(val);
    }

    // Convert a Haskell CLOSURE to a JS value
    static fromHaskell(cl) {
        if (cl == null) return null;
        const entered = cl.ENTER;
        if (entered instanceof JS_REF) return entered.Value;
        if (entered instanceof CONPRIM) return entered.Val;
        if (entered instanceof CON) {
            // Check for [Char] (string) — tag 2 with two fields could be (:)
            if (entered.__CONSTAG__ === 2 && entered.Vals && entered.Vals.length === 2) {
                // Could be a Haskell string — try to convert
                try {
                    return PRIMOPS.ClosureListToString(entered);
                } catch (e) {
                    // Not a string list
                }
            }
            // Unit ()
            if (entered.__CONSTAG__ === 1 && (!entered.Vals || entered.Vals.length === 0)) {
                return null;
            }
        }
        return entered;
    }

    // Convert Haskell Int to JS number
    static haskellIntToInt(cl) {
        const entered = cl.ENTER;
        if (entered instanceof CONPRIM) return entered.Val;
        if (entered instanceof CON && entered.Vals && entered.Vals.length > 0) {
            return Marshal.haskellIntToInt(entered.Vals[0]);
        }
        return 0;
    }

    // Convert JS number to Haskell Int (CONPRIM)
    static intToHaskellInt(n) {
        return new CONPRIM(typeof n === 'number' ? Math.trunc(n) : 0);
    }
}
