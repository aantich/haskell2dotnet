// jsops.mjs — JS interop dispatch for hsdotnet JS backend
// Equivalent to rts/rts/rts/DotNetOps.cs but much simpler (JS is dynamic)

import { CLOSURE, CON, CONPRIM, FUN, UNBOXED_TUPLE, STATE_TOKEN, STG } from './stg.mjs';
import { PRIMOPS } from './primops.mjs';

// ============================================================
// JS_REF — wraps a native JS object as a CLOSURE
// ============================================================
export class JS_REF extends CLOSURE {
    constructor(value) {
        super();
        this.Value = value;
    }
    get ENTER() { return this; }
    toString() {
        return this.Value != null ? String(this.Value) : "[JS_REF:null]";
    }
}

// Lazy import to avoid circular dependency
let _Marshal = null;
function getMarshal() {
    if (!_Marshal) {
        // marshal.mjs imports jsops.mjs for JS_REF, so we dynamically import
        // Actually we inline the necessary conversions here to avoid circular deps
    }
    return _Marshal;
}

// ============================================================
// Marshal helpers (inlined to avoid circular dependency)
// ============================================================
function closureToString(cl) {
    return PRIMOPS.ClosureListToString(cl);
}

function closureToInt(cl) {
    const entered = cl.ENTER;
    if (entered instanceof CONPRIM) return entered.Val;
    if (entered instanceof CON && entered.Vals && entered.Vals.length > 0) {
        return closureToInt(entered.Vals[0]);
    }
    return 0;
}

function closureToBool(cl) {
    const entered = cl.ENTER;
    if (entered instanceof CON) return entered.__CONSTAG__ === 2;  // True=2, False=1
    if (entered instanceof CONPRIM) return !!entered.Val;
    return false;
}

function jsValueToHaskell(val) {
    if (val === null || val === undefined) return new CON(1, CLOSURE.EMPTY);  // ()
    if (typeof val === 'number') return new CONPRIM(val);
    if (typeof val === 'string') return PRIMOPS.unpackCStringHash(val);
    if (typeof val === 'boolean') return new CON(val ? 2 : 1, CLOSURE.EMPTY);
    if (val instanceof CLOSURE) return val;
    return new JS_REF(val);
}

function closureToJSValue(cl) {
    const entered = cl.ENTER;
    if (entered instanceof JS_REF) return entered.Value;
    if (entered instanceof CONPRIM) return entered.Val;
    return entered;
}

// ============================================================
// JSOPS — static methods for JS interop dispatch
// ============================================================
export class JSOPS {

    // Create a new JS object: new ClassName()
    static New(className, state) {
        const name = closureToString(className);
        let obj;
        // Try globalThis first
        const ctor = globalThis[name];
        if (typeof ctor === 'function') {
            obj = new ctor();
        } else {
            throw new Error("JSOPS.New: constructor not found: " + name);
        }
        return new UNBOXED_TUPLE([new JS_REF(obj)]);
    }

    // Get a property: obj[propName]
    static GetProp(target, propName, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        const val = obj[prop];
        return new UNBOXED_TUPLE([jsValueToHaskell(val)]);
    }

    // Set a property: obj[propName] = value (CLOSURE)
    static SetProp(target, propName, value, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        obj[prop] = closureToJSValue(value);
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    // Set a property to a string value
    static SetPropStr(target, propName, strVal, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        obj[prop] = closureToString(strVal);
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    // Set a property to an int value
    static SetPropInt(target, propName, intVal, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        obj[prop] = closureToInt(intVal);
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    // Call a 0-arg method: obj.methodName()
    static Call(target, methodName, state) {
        const obj = closureToJSValue(target);
        const method = closureToString(methodName);
        const result = obj[method]();
        return new UNBOXED_TUPLE([jsValueToHaskell(result)]);
    }

    // Call a method with a string arg: obj.methodName(strArg)
    static CallStr(target, methodName, strArg, state) {
        const obj = closureToJSValue(target);
        const method = closureToString(methodName);
        const arg = closureToString(strArg);
        const result = obj[method](arg);
        return new UNBOXED_TUPLE([jsValueToHaskell(result)]);
    }

    // Call a method with an int arg: obj.methodName(intArg)
    static CallInt(target, methodName, intArg, state) {
        const obj = closureToJSValue(target);
        const method = closureToString(methodName);
        const arg = closureToInt(intArg);
        const result = obj[method](arg);
        return new UNBOXED_TUPLE([jsValueToHaskell(result)]);
    }

    // Convert to string: String(obj)
    static ToString(target, state) {
        const obj = closureToJSValue(target);
        const str = String(obj);
        return new UNBOXED_TUPLE([PRIMOPS.unpackCStringHash(str)]);
    }

    // Get a string property: obj[propName] → [Char]
    static GetPropStr(target, propName, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        const val = String(obj[prop] || "");
        return new UNBOXED_TUPLE([PRIMOPS.unpackCStringHash(val)]);
    }

    // Get an int property: obj[propName] → Int
    static GetPropInt(target, propName, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        const val = Math.trunc(Number(obj[prop]) || 0);
        return new UNBOXED_TUPLE([new CONPRIM(val)]);
    }

    // Get a bool property: obj[propName] → Bool
    static GetPropBool(target, propName, state) {
        const obj = closureToJSValue(target);
        const prop = closureToString(propName);
        const val = !!obj[prop];
        return new UNBOXED_TUPLE([new CON(val ? 2 : 1, CLOSURE.EMPTY)]);
    }

    // Subscribe to an event
    // Tries: addEventListener (DOM), .on() (Node EventEmitter), .onX = (legacy)
    static Subscribe(target, eventName, handler, state) {
        const obj = closureToJSValue(target);
        const event = closureToString(eventName);

        const wrappedHandler = (jsEvent) => {
            const ref = jsEvent != null ? new JS_REF(jsEvent) : new CON(1, CLOSURE.EMPTY);
            try {
                STG.APPLY(handler, [ref, STATE_TOKEN.Instance]);
            } catch (e) {
                console.error("Haskell event handler error:", e);
            }
        };

        if (typeof obj.addEventListener === 'function') {
            // DOM-style events
            obj.addEventListener(event, wrappedHandler);
        } else if (typeof obj.on === 'function') {
            // Node EventEmitter
            obj.on(event, wrappedHandler);
        } else {
            // Legacy: obj.onclick = handler
            const legacyName = 'on' + event.toLowerCase();
            obj[legacyName] = wrappedHandler;
        }
        return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
    }

    // Access a global JS object: globalThis[name]
    static Global(name, state) {
        const n = closureToString(name);
        const obj = globalThis[n];
        if (obj === undefined) {
            throw new Error("JSOPS.Global: not found in globalThis: " + n);
        }
        return new UNBOXED_TUPLE([new JS_REF(obj)]);
    }

    // Wrap a Haskell function as a JS callback
    static Callback(handler, state) {
        const jsFunc = (...args) => {
            const arg = args.length > 0 ? jsValueToHaskell(args[0]) : new CON(1, CLOSURE.EMPTY);
            try {
                STG.APPLY(handler, [arg, STATE_TOKEN.Instance]);
            } catch (e) {
                console.error("Haskell callback error:", e);
            }
        };
        return new UNBOXED_TUPLE([new JS_REF(jsFunc)]);
    }
}
