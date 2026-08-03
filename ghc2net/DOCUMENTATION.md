# ghc2net Prototype Documentation

A compiler that transforms Haskell source code into .NET executables and JavaScript via GHC's STG intermediate representation. It uses GHC 9.6.7 as the frontend for parsing, typechecking, desugaring, and optimization, then generates C# source code, .NET CIL (Common Intermediate Language) assembly, and ES module JavaScript (Node.js + browser).

> **Project direction:** This document describes the current `ghc2net`
> prototype, including experimental mechanisms that are intentionally not part
> of the production architecture. The authoritative direction is the
> [production compiler design](../DESIGN.md), implemented in `haskell2net`, and
> its [staged implementation plan](../IMPLEMENTATION-PLAN.md).
> The dated [prototype reference matrix](REFERENCE-MATRIX.md) separates
> verified tests, documented demonstrations, and known semantic gaps.
> The prototype runtime pins its Avalonia packages to 11.3.17 so runtime and
> test builds resolve the same assemblies. Avalonia remains prototype-only
> runtime coupling; production interop is implemented later through static CLR
> metadata and direct CIL.

---

## Table of Contents

1. [Quick Start](#quick-start)
2. [Architecture Overview](#architecture-overview)
3. [Compilation Pipeline](#compilation-pipeline)
4. [Intermediate Representation](#intermediate-representation)
5. [C# Backend](#c-backend)
6. [IL Backend](#il-backend)
7. [JS Backend](#js-backend)
8. [Runtime System (RTS)](#runtime-system-rts)
9. [.NET Interop](#net-interop)
10. [JS Interop](#js-interop)
11. [Base Library](#base-library)
12. [Writing Haskell Programs](#writing-haskell-programs)
13. [knownFunction Dispatch](#knownfunction-dispatch)
14. [Testing](#testing)
15. [Debugging Guide](#debugging-guide)
16. [Extending the Compiler](#extending-the-compiler)
17. [Binding Generator](#binding-generator)
18. [Known Limitations](#known-limitations)
19. [File Reference](#file-reference)

---

## Quick Start

### Prerequisites

- [Stack](https://docs.haskellstack.org/) (Haskell build tool)
- [.NET SDK 10.0+](https://dotnet.microsoft.com/)
- [Mono](https://www.mono-project.com/) for `ilasm` (IL backend only): `brew install mono`

### Build & Run

```bash
# Build the compiler
stack build

# Write your Haskell program in Example.hs, then:
stack exec hsdotnet-exe

# Run via C# backend (debug/reference; generated C# compiles, full-base runtime still WIP)
cd output && dotnet run

# Run via IL backend
cd output && bash build-il.sh

# Run via JS backend (Node.js)
cd output && bash run-js.sh

# Run via JS backend (browser)
# Open output/index.html in a browser
```

### What Happens

1. The compiler reads `Example.hs` (and any modules it imports)
2. GHC compiles it through parsing, typechecking, desugaring, Core, and STG
3. Our compiler converts STG to an intermediate representation
4. Three files are generated:
   - `output/Generated.cs` — C# source (for debugging and the C# backend)
   - `output/Generated.il` — CIL assembly text (for the IL backend)
   - `output/generated.mjs` — ES module JavaScript (for Node.js and browser)
5. The JS and IL backends run the current Hello World program end-to-end. The C# backend is useful as a readable debug backend and now compiles the generated base-heavy C# program, but still has runtime semantic gaps around compiled `base` IO/encoding paths.

---

## Architecture Overview

```
                    ┌──────────────────────────────────────────┐
                    │            GHC 9.6.7 Frontend            │
                    │  Parse → Typecheck → Desugar → Core → STG│
                    └─────────────────┬────────────────────────┘
                                      │ [CgStgTopBinding]
                                      ▼
                    ┌──────────────────────────────────────────┐
                    │         Compiler.hs (STG → IR)           │
                    │    Simplify STG → IRObj / IRExpr          │
                    └──────┬────────────┬────────────┬─────────┘
                           │            │            │
              ┌────────────▼──┐   ┌─────▼────────┐  ┌▼───────────┐
              │  CSharpGen.hs │   │  ILGen.hs    │  │  JSGen.hs  │
              │  IR → C# text │   │  IR → CIL    │  │  IR → JS   │
              └────────┬──────┘   └──────┬───────┘  └──┬─────────┘
                       │                 │             │
              ┌────────▼──────┐   ┌──────▼───────┐  ┌──▼─────────┐
              │ Generated.cs  │   │ Generated.il │  │generated.mjs│
              │ + dotnet run  │   │ + ilasm→dll  │  │ + node/html │
              └────────┬──────┘   └──────┬───────┘  └──┬─────────┘
                       │                 │             │
                       ▼                 ▼             ▼
              ┌──────────────────────┐         ┌────────────────┐
              │  .NET Runtime + RTS  │         │  JS RTS (ESM)  │
              │  STG.cs, PRIMOPS.cs  │         │  stg.mjs, etc. │
              └──────────────────────┘         └────────────────┘
```

The system consists of five layers:

| Layer | File(s) | Purpose |
|-------|---------|---------|
| GHC Frontend | `app/Main.hs` | Parse, typecheck, desugar, optimize, compile to STG |
| STG → IR | `src/Compiler.hs` | Convert GHC's STG types to simplified `IRObj`/`IRExpr` |
| Code Generation | `src/CSharpGen.hs`, `src/ILGen.hs`, `src/JSGen.hs` | Convert IR to C#, IL, or JS text |
| .NET Runtime | `rts/rts/rts/*.cs` | STG machine semantics in C# |
| JS Runtime | `rts-js/*.mjs` | STG machine semantics in JavaScript (ES modules) |

---

## Compilation Pipeline

### Step 1: GHC Frontend (`app/Main.hs`)

The compiler loads `Example.hs` as a GHC target and discovers all imported modules via the module graph.

```haskell
-- Multi-module compilation
modGraph <- getModuleGraph
let homeSummaries = filter (\ms -> ms_hsc_src ms == HsSrcFile) (mgModSummaries modGraph)
allStgBinds <- fmap concat $ forM homeSummaries $ \modSum ->
    compileModuleToSTG env' dflags' logger modSum
```

For each module, GHC runs:
1. **parseModule** — Haskell source → parsed AST
2. **typecheckModule** — type inference and checking
3. **desugarModule** — desugar to GHC Core
4. **core2core** — Core optimization passes
5. **corePrepPgm** — Core preparation for STG conversion
6. **coreToStg** — Core → STG
7. **stg2stg** — STG optimization passes (CSE, eta reduction, call arity)

The result is a list of `CgStgTopBinding` values — GHC's CodeGen-pass STG bindings with free variable information attached.

### Step 2: STG → IR (`src/Compiler.hs`)

The compiler simplifies GHC's STG types into our own `IRObj` and `IRExpr` types (backend-agnostic IR).

**Filtering:** GHC generates many internal bindings for type representations (`$trModule`, `$tcBool`, `$krep`). These are filtered out. Typeclass-related bindings (`$f`, `$c`, `$d`, `$w`) are kept since they implement dictionary passing.

```haskell
stgToIR :: [CgStgTopBinding] -> IRProgram
stgToIR stg = extractStringLits stg ++ (stgProgram2IRProgram . simplifyStgToBare) stg
```

### Step 2.5: Dead Code Elimination (`src/Compiler.hs`)

After building the full IR, the compiler performs dead code elimination (DCE) via reachability analysis from `main`:

```haskell
let fullIR = stgToIR allStgBinds ++ syntheticIR   -- build IR once
let trimmedIR = eliminateDeadCode fullIR            -- DCE
```

DCE works by:
1. **Building a binding index** — maps each binding name to its `IRObj`
2. **Finding roots** — identifies `Main.main` and `:Main.main` entry points
3. **BFS reachability** — starting from roots, recursively follows all references (FUNCALLs, VARs, free variables, constructor args) to discover reachable bindings
4. **Filtering** — removes unreachable bindings from the IR

Name resolution uses fallback strategies (strip GHC suffixes like `_sXX`, strip module prefixes) to handle cross-module and GHC-mangled references.

For Hello World: **15,937 → ~2,142 bindings** (~7.4x reduction). External stubs (ghc-prim, ghc-bignum) are unaffected — they're hardcoded in each backend's codegen.

### Step 3: Code Generation

All three backends consume the same trimmed IR:

```haskell
let csLines = irToText trimmedIR                    -- C# from trimmed IR
let ilText = generateILFile trimmedIR               -- IL from trimmed IR
let jsLines = irToJS trimmedIR                      -- JS from trimmed IR
```

### Step 4: Execution

**C# backend:** `cd output && dotnet run` — compiles Generated.cs + RTS library. This currently reaches runtime execution but can fail in compiled `base` IO/encoding paths.

**IL backend:** `cd output && bash build-il.sh` — assembles Generated.il with `ilasm`, links with rts.dll, runs with `dotnet exec`.

**JS backend:** `cd output && bash run-js.sh` — copies RTS .mjs files alongside generated code, runs with `node generated.mjs`. For browser: open `output/index.html`.

---

## Intermediate Representation

The IR is defined in `src/Compiler.hs` and serves as the bridge between GHC's STG and our code generators.

### IRObj — Heap Objects

```haskell
data IRObj =
    FUN       { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr }
  | THUNK     { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr }
  | ONCE      { name :: IdName, freeVars :: Args, args :: Args, code :: IRExpr }
  | CON       { name :: IdName, conName :: String, conTag :: Int, conArgs :: [StgArg] }
  | STRINGLIT { name :: IdName, strBytes :: ByteString }
```

| Type | STG Origin | Description |
|------|-----------|-------------|
| `FUN` | `ReEntrant` closure | Function with known arity, can be called multiple times |
| `THUNK` | `Updatable` closure | Suspended computation, memoized on first evaluation |
| `ONCE` | `SingleEntry` closure | Thunk that's only entered once (optimization hint) |
| `CON` | Constructor application | Saturated constructor with tag and arguments |
| `STRINGLIT` | `StgTopStringLit` | Top-level string literal (C string bytes) |

### IRExpr — Expressions

```haskell
data IRExpr =
    RAWSTG CgStgExpr          -- Unhandled STG (fallback)
  | VAR IdName                 -- Variable reference
  | LITERAL Literal            -- GHC literal
  | FUNCALL IdName [StgArg]    -- Function application
  | CONCALL IdName Int [StgArg]-- Constructor application (name, tag, args)
  | PRIMOP IdName [StgArg]     -- Primitive operation
  | FOREIGNCALL IdName [StgArg]-- Foreign function call
  | UNBOXED_TUPLE [StgArg]    -- Unboxed tuple (# a, b #)
  | LET IRObj IRExpr           -- Let binding
  | LETREC [IRObj] IRExpr      -- Recursive let
  | CASEDEFAULT ...            -- Case with only a default branch
  | CASESIMPLE ...             -- Case with exactly one non-default branch
  | CASE ...                   -- General case with multiple branches
```

### Compiler State Monad

Code generation runs in a `State CompilerState` monad (`SM`):

```haskell
data CompilerState = CompilerState {
    stringAlign       :: Int,    -- Current indentation level
    isTopLevel        :: Bool,   -- Whether we're at top-level scope
    currentFreeVars   :: Args,   -- Active free variable context
    freeVarsCounter   :: Int,    -- For generating unique __fvN names
    currentFreeVarsName :: String -- Current free vars parameter name
}
```

---

## C# Backend

`src/CSharpGen.hs` converts IR to C# source text via the `CSharpable` typeclass.

### Generated Code Structure

```csharp
// output/Generated.cs
using System;
using SuperstringSolutions.HSNet.STG;

namespace HsGenerated
{
    public static class Module
    {
        // Each Haskell binding becomes a static CLOSURE field
        public static CLOSURE add = new FUN(CLOSURE.EMPTY, 2, (__freeVars, __args) => {
            var ds_s38 = __args[0];
            var ds_s39 = __args[1];
            // ... body
        });

        public static CLOSURE main = new THUNK(CLOSURE.EMPTY, (__freeVars) => {
            // ... IO action
        });

        public static void Main(string[] args) {
            STG.RunMain(Module.main);
        }
    }
}
```

### Free Variable Handling

Closures capture outer-scope variables via explicit `CLOSURE[]` arrays (no C# closure capture):

```csharp
// Haskell: let f x = x + captured_var
var __fv0 = new CLOSURE[] { captured_var };
f = new FUN(__fv0, 1, (__freeVars, __args) => {
    var x = __args[0];
    return PRIMOPS.PlusHash(__freeVars[0], x);  // __freeVars[0] = captured_var
});
```

The compiler uses index-based lookup (`ifind` from the `ilist` package) to map variable names to `__freeVars[i]` positions.

### Name Sanitization

Haskell identifiers containing operators are converted to valid C# names:

| Haskell | C# |
|---------|-----|
| `+#` | `PlusHash` |
| `==` | `EqEq` |
| `$fMyEqInt` | `DLRfMyEqInt` |
| `int` (keyword) | `@int` |

### Primitive Boxing

GHC's boxing constructors (`I#`, `C#`, `D#`, `F#`, `W#`) are translated to `CONPRIM<T>`:

```csharp
// Haskell: I# 42
new CONPRIM<int>(42)

// Haskell: C# 'x'
new CONPRIM<char>('x')
```

Large `Int#` and `Word#` literals are widened only when required by the literal value, so ordinary 32-bit-sized literals still use `CONPRIM<int>`/`CONPRIM<uint>` while values such as `minBound :: Int` and `maxBound :: Word` use `CONPRIM<long>`/`CONPRIM<ulong>`.

### Current C# Status

As of 2026-06-05, the C# backend:

- emits ASCII-safe escaped char and string literals via `LiteralEscapes`
- injects filtered external stubs for GHC.Types, GHC.Classes, ghc-prim, ghc-bignum, type constructor reps, and common dictionaries
- deduplicates repeated void-style lambda arguments before emitting local variables
- normalizes `IntRep` and `WordRep` case scrutinees through generated helper functions (`PrimLong`, `PrimUInt`)
- compiles the full generated Hello World C# output successfully

It does **not** yet run Hello World end-to-end. The current runtime failure is deeper than syntax/name generation: an algebraic `Bool`/list case in compiled `base` can receive an `UNBOXED_TUPLE`, which points to incomplete IO/action and FFI-stub semantics in the C# path.

---

## IL Backend

`src/ILGen.hs` generates .NET CIL assembly text directly — a more direct compilation path than going through C#. As of Phase 12 (2026-03-07), Hello World runs end-to-end on the IL/.NET backend, printing `Hello, World!` and `The answer is: 7`.

### Key IL Features

- **Tail call optimization:** `tail.` prefix on calls in tail position
- **Direct call optimization:** Known exact-arity top-level calls bypass `STG.APPLY` (disabled for IO-overridden functions to allow override replacement)
- **TailApply helper:** Hot-path method for efficient function application
- **Single-quoted names:** All IL identifiers are quoted (`'add'`, `'main'`) to avoid CIL keyword conflicts
- **External stubs:** `ilExternalStubs` provides GHC.Types constructors, GHC.Classes selectors/dicts, GHC.Magic, ghc-bignum Integer/Natural operations, tuple Ord instances (0-14 elements), `$tc` type constructor reps
- **IO overrides:** `ilIOOverrides` replaces putStr/putStrLn/hPutStr/hPutStrLn with direct PRIMOPS calls (bypasses Handle buffering which depends on foreign imports)
- **LETREC backpatching:** `ilLetrecBackpatch` patches freeVar slots for forward references in letrec bindings

### Generated IL Structure

```il
// output/Generated.il
.assembly extern System.Runtime { ... }
.assembly extern rts {}
.assembly Generated { .ver 1:0:0:0 }

.class public abstract sealed HsGenerated.Module extends [System.Runtime]System.Object {
    // Static fields for each binding
    .field public static class [rts]...CLOSURE 'add'

    // Body methods (FUN/THUNK delegates)
    .method public static hidebysig class ...CLOSURE 'add__body'(
        class ...CLOSURE[] __freeVars, class ...CLOSURE[] __args) cil managed {
        // IL body
    }

    // Static initializer
    .method private static void .cctor() cil managed {
        // Initialize all fields
    }

    // Entry point
    .method public static void Main(string[] args) cil managed {
        .entrypoint
        ldsfld ...CLOSURE HsGenerated.Module::'main'
        call void [rts]...STG::RunMain(class ...CLOSURE)
        ret
    }
}
```

### IL Build Process

```bash
# Build RTS as a .NET library
dotnet build rts/rts/rts/rts.csproj -c Release -o output/lib/

# Assemble IL to DLL (requires Mono's ilasm)
ilasm /dll /output=output/Generated.dll output/Generated.il

# Run
dotnet exec --runtimeconfig output/Generated.runtimeconfig.json output/Generated.dll
```

Note: `ilasm` comes from Mono (`brew install mono`), not the modern .NET SDK.

---

## JS Backend

`src/JSGen.hs` converts IR to JavaScript ES modules via the `JSable` typeclass. The generated code runs in both Node.js (16+) and browsers.

### Generated Code Structure

```javascript
// output/generated.mjs — Auto-generated by hsdotnet compiler
import { CLOSURE, FUN, PAP, CON, CONPRIM, THUNK, UNBOXED_TUPLE,
         STATE_TOKEN, STG } from './stg.mjs';
import { PRIMOPS } from './primops.mjs';
import { JSOPS, JS_REF } from './jsops.mjs';

// --- Top-level bindings ---
let ExampleDotmain = new FUN(CLOSURE.EMPTY, 1, (__freeVars, __args) => {
    let state = __args[0];
    return PRIMOPS.putStrLnHash_IO(PRIMOPS.unpackCStringHash("Hello!"), state);
});

// --- Entry point ---
STG.RunMain(ExampleDotmain);
```

### IR → JS Mapping

| IR Type | JS Output |
|---------|-----------|
| `FUN` | `new FUN([captured], arity, (__freeVars, __args) => { ... })` |
| `THUNK` | `new THUNK([captured], (__freeVars) => { ... })` |
| `CON` | `new CON(tag, [args...])` |
| `STRINGLIT` | `PRIMOPS.unpackCStringHash("...")` |
| `FUNCALL` (known, arity match) | `PRIMOPS.putStrLnHash_IO(s, state)` |
| `FUNCALL` (unknown/partial) | `STG.APPLY(fn, [arg1, arg2])` |
| `CONCALL` (primitive box) | `new CONPRIM(42)` |
| `CASE` (AlgAlt) | `switch (scrut.__CONSTAG__) { ... }` |
| `CASE` (PrimAlt) | `switch (scrut.Val) { ... }` |
| `LET` | `let x = ...; return body;` |
| `LETREC` | `let a = null; a = ...; return body;` |

### Key Differences from C# Backend

- **Single untyped `CONPRIM`**: JS is dynamically typed — no `CONPRIM<int>` vs `CONPRIM<char>` distinction
- **`let` declarations** instead of `var`
- **Arrow functions** `(__freeVars, __args) => { ... }` instead of C# lambda delegates
- **Array spread** `[...args1, ...args2]` instead of `new CLOSURE[] { }`
- **`$` prefix** for JS reserved words (`$default`, `$new`, `$class`, `$let`, `$const`, etc.)
- **IIFE pattern** `(() => { ... })()` for complex scrutinees

### JS Runtime System (`rts-js/`)

The JS RTS is a direct port of the C# RTS to ES module classes:

```
rts-js/
    stg.mjs        — CLOSURE, FUN, PAP, CON, CONPRIM, THUNK, STG, etc.
    primops.mjs    — Arithmetic, comparisons, strings, IO
    jsops.mjs      — JS interop dispatch (JS_REF, JSOPS)
    marshal.mjs    — Bidirectional CLOSURE ↔ JS conversion
    package.json   — { "type": "module" }
```

| C# Class | JS Class | Difference |
|-----------|----------|------------|
| `CLOSURE` | `CLOSURE` | `get ENTER()` uses JS getter syntax |
| `FUN` | `FUN` | `code` is plain function, not `Func<>` delegate |
| `PAP` | `PAP` | `[...this.args, ...moreArgs]` spread |
| `CON` | `CON` | Identical |
| `CONPRIM<T>` | `CONPRIM` | Single class (no generics) for any primitive |
| `THUNK` | `THUNK` | Same semantics (memoize + blackhole) |
| `STATE_TOKEN` | `STATE_TOKEN` | Singleton `STATE_TOKEN.Instance` |
| `DOTNET_REF` | `JS_REF` | Wraps native JS objects as CLOSUREs |

### Environment-Aware IO

PRIMOPS detects the runtime environment:

```javascript
const isNode = typeof process !== 'undefined' && process.versions?.node;

// putStr: works in both environments
static putStrHash_IO(s, state) {
    const str = PRIMOPS.ClosureListToString(s);
    if (isNode) process.stdout.write(str);
    else {
        const el = document.getElementById('hs-output');
        if (el) el.textContent += str;
    }
    return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
}
```

### Running JS Output

```bash
# Node.js
cd output && bash run-js.sh

# Browser — open output/index.html
# Console output goes to the #hs-output pre element
```

---

## Runtime System (RTS)

The RTS (`rts/rts/rts/*.cs`) implements STG machine semantics in C#. It is the foundation that generated code calls into.

### Core Type Hierarchy

```
CLOSURE (base class)
  ├── FUN          — function closure with arity
  ├── PAP          — partial application (FUN + accumulated args)
  ├── THUNK        — suspended computation with memoization
  ├── CON          — saturated data constructor (tag + fields)
  ├── CONPRIM<T>   — boxed primitive value (int, char, double, etc.)
  ├── UNBOXED_TUPLE — unboxed tuple (# a, b, ... #)
  ├── STATE_TOKEN  — phantom State# RealWorld token
  └── DOTNET_REF   — wrapped .NET object
```

### CLOSURE

The base class for all heap objects:

```csharp
public class CLOSURE {
    public static readonly CLOSURE[] EMPTY = Array.Empty<CLOSURE>();
    public virtual CLOSURE ENTER => this;   // Self-evaluating by default
    public virtual CLOSURE EVAL() => this;
}
```

### FUN — Function Closures

Functions store their free variables, arity, and a delegate:

```csharp
public class FUN : CLOSURE {
    public FUN(CLOSURE[] freeVars, int arity, Func<CLOSURE[], CLOSURE[], CLOSURE> code);
    public CLOSURE Call(CLOSURE[] args);
    // Call handles: exact → invoke, under → PAP, over → invoke + apply rest
}
```

### THUNK — Lazy Evaluation

Thunks are evaluated at most once, with memoization and blackhole detection:

```csharp
public class THUNK : CLOSURE {
    public THUNK(CLOSURE[] freeVars, Func<CLOSURE[], CLOSURE> code);
    public override CLOSURE ENTER {
        get {
            if (val != null) return val;          // Memoized
            if (evaluating) throw "<<loop>>";      // Blackhole
            evaluating = true;
            val = code(freeVars);
            evaluating = false;
            return val;
        }
    }
}
```

### STG — Static Helpers

```csharp
public static class STG {
    public static CLOSURE EVAL(CLOSURE c);                    // Force evaluation
    public static CLOSURE APPLY(CLOSURE f, CLOSURE[] args);   // Apply function to args
    public static void RunMain(CLOSURE mainIO);               // Entry point for IO main
}
```

### PRIMOPS — Primitive Operations

Maps GHC primops to C# implementations:

| Category | Operations |
|----------|-----------|
| Int# arithmetic | `PlusHash`, `MinusHash`, `StarHash`, `quotIntHash`, `remIntHash`, `negateIntHash`, `divIntHash`, `modIntHash`, `quotRemIntHash` |
| Int# comparisons | `EqEqHash`, `GTHash`, `LTHash`, `GTEqHash`, `LTEqHash`, `SlashEqHash` |
| Double# arithmetic | `PlusHashHash`, `MinusHashHash`, `StarHashHash`, `SlashHashHash` |
| Double# comparisons | `EqEqHashHash`, `GTHashHash`, `GTEqHashHash`, `LTHashHash`, `LTEqHashHash`, `SlashEqHashHash` |
| Double# math | `negateDoubleHash`, `fabsDoubleHash`, `expDoubleHash`, `logDoubleHash`, `sqrtDoubleHash`, `sinDoubleHash`, `cosDoubleHash`, `tanDoubleHash`, `asinDoubleHash`, `acosDoubleHash`, `atanDoubleHash`, `StarStarHashHash`, `sinhDoubleHash`, `coshDoubleHash`, `tanhDoubleHash`, `asinhDoubleHash`, `acoshDoubleHash`, `atanhDoubleHash`, `expm1DoubleHash`, `log1pDoubleHash`, `word2DoubleHash` |
| Word# arithmetic | `plusWordHash`, `minusWordHash`, `timesWordHash`, `quotWordHash`, `remWordHash`, `quotRemWordHash` |
| Word# comparisons | `gtWordHash`, `geWordHash`, `eqWordHash`, `neWordHash`, `ltWordHash`, `leWordHash` |
| Word# conversions | `word2IntHash`, `int2WordHash` |
| Bitwise Int# | `andIHash`, `orIHash`, `xorIHash`, `notIHash` |
| Bitwise Word# | `andHash`, `orHash`, `xorHash`, `notHash` |
| Shifts | `uncheckedIShiftLHash`, `uncheckedIShiftRAHash`, `uncheckedIShiftRLHash`, `uncheckedShiftLHash`, `uncheckedShiftRLHash` |
| Char# comparisons | `gtCharHash`, `geCharHash`, `eqCharHash`, `neCharHash`, `ltCharHash`, `leCharHash` |
| Char# conversions | `ordHash`, `chrHash` |
| Float# arithmetic | `plusFloatHash`, `minusFloatHash`, `timesFloatHash`, `divideFloatHash`, `negateFloatHash`, `fabsFloatHash` |
| Float# comparisons | `gtFloatHash`, `geFloatHash`, `eqFloatHash`, `neFloatHash`, `ltFloatHash`, `leFloatHash` |
| Float# conversions | `float2IntHash`, `int2FloatHash`, `float2DoubleHash`, `double2FloatHash`, `word2FloatHash` |
| Float# trig/math | `expFloatHash`, `logFloatHash`, `sqrtFloatHash`, `sinFloatHash`, `cosFloatHash`, `tanFloatHash`, `asinFloatHash`, `acosFloatHash`, `atanFloatHash`, `sinhFloatHash`, `coshFloatHash`, `tanhFloatHash`, `asinhFloatHash`, `acoshFloatHash`, `atanhFloatHash`, `powerFloatHash`, `expm1FloatHash`, `log1pFloatHash`, `decodeFloat_IntHash` |
| Conversions | `int2DoubleHash`, `double2IntHash` |
| Narrowing | `narrow8IntHash`, `narrow16IntHash`, `narrow32IntHash`, `narrow8WordHash`, `narrow16WordHash`, `narrow32WordHash` |
| Int8# | `plusInt8Hash`, `subInt8Hash`, `timesInt8Hash`, `quotInt8Hash`, `remInt8Hash`, `negateInt8Hash`, `quotRemInt8Hash`, comparisons, conversions (`int8ToIntHash`, `intToInt8Hash`, `int8ToWord8Hash`, `word8ToInt8Hash`) |
| Int16# | Same pattern as Int8# with 16-bit range, plus `word16ToWordHash`, `wordToWord16Hash` |
| Int32# | Same pattern as Int8# with 32-bit range, plus `word32ToWordHash`, `wordToWord32Hash` |
| Int64# | 64-bit signed arithmetic, comparisons, `uncheckedIShiftL64Hash`, `uncheckedIShiftRA64Hash`, `int64ToWord64Hash`, `word64ToInt64Hash` |
| Word8# | Unsigned 8-bit arithmetic, comparisons, `andWord8Hash`, `word8ToWordHash`, `wordToWord8Hash` |
| Word16# | Unsigned 16-bit arithmetic, comparisons, `andWord16Hash` |
| Word32# | Unsigned 32-bit arithmetic, comparisons, `andWord32Hash` |
| Word64# | Unsigned 64-bit arithmetic, comparisons, shifts (`uncheckedShiftL64Hash`, `uncheckedShiftRL64Hash`), `and64Hash`, `or64Hash`, `xor64Hash`, `not64Hash` |
| CLZ/CTZ | `clzHash`, `clz8Hash`, `clz16Hash`, `clz32Hash`, `clz64Hash`, `ctzHash`, `ctz8Hash`, `ctz16Hash`, `ctz32Hash`, `ctz64Hash` |
| PopCnt | `popCntHash`, `popCnt8Hash`, `popCnt16Hash`, `popCnt32Hash`, `popCnt64Hash` |
| ByteSwap | `byteSwapHash`, `byteSwap16Hash`, `byteSwap32Hash`, `byteSwap64Hash` |
| BitReverse | `bitReverse8Hash`, `bitReverse16Hash`, `bitReverse32Hash`, `bitReverse64Hash` |
| Addr# (stubs) | `addr2IntHash`, `int2AddrHash`, `plusAddrHash`, `minusAddrHash`, `eqAddrHash`, `ltAddrHash`, `gtAddrHash`, `geAddrHash`, `leAddrHash`, `nullAddrHash`, indexed/read/write off-addr variants |
| ByteArray# | `newByteArrayHash`, `newPinnedByteArrayHash`, `newAlignedPinnedByteArrayHash`, `sizeofByteArrayHash`, `sizeofMutableByteArrayHash`, `indexWord8ArrayHash`, `readWord8ArrayHash`, `writeWord8ArrayHash`, `indexIntArrayHash`, `readIntArrayHash`, `writeIntArrayHash`, `indexCharArrayHash`, `readCharArrayHash`, `writeCharArrayHash`, `copyByteArrayHash`, `copyMutableByteArrayHash`, `unsafeFreezeByteArrayHash`, `sameMutableByteArrayHash`, `isByteArrayPinnedHash`, `compareByteArraysHash`, `byteArrayContentsHash` |
| Array# | `newArrayHash`, `readArrayHash`, `writeArrayHash`, `indexArrayHash`, `sizeofArrayHash`, `sizeofMutableArrayHash`, `unsafeFreezeArrayHash`, `unsafeThawArrayHash`, `copyArrayHash`, `copyMutableArrayHash`, `cloneArrayHash`, `cloneMutableArrayHash`, `freezeArrayHash`, `thawArrayHash`, `casArrayHash` |
| SmallArray# | Same API as Array# via delegation (newSmallArrayHash, readSmallArrayHash, etc.) |
| MVar# | `newMVarHash`, `takeMVarHash`, `putMVarHash`, `readMVarHash`, `tryTakeMVarHash`, `tryPutMVarHash`, `tryReadMVarHash`, `isEmptyMVarHash` |
| TVar# / STM | `newTVarHash`, `readTVarHash`, `readTVarIOHash`, `writeTVarHash`, `atomicallyHash`, `catchSTMHash`, `catchRetryHash`, `retryHash` |
| MutVar# | `newMutVarHash`, `readMutVarHash`, `writeMutVarHash`, `sameMutVarHash`, `atomicModifyMutVar2Hash`, `atomicModifyMutVar_Hash` |
| Weak# | `mkWeakHash`, `mkWeakNoFinalizerHash`, `deRefWeakHash`, `finalizeWeakHash`, `addCFinalizerToWeakHash`, `touchHash`, `keepAliveHash` |
| StablePtr# | `makeStablePtrHash`, `deRefStablePtrHash`, `freeStablePtrHash`, `eqStablePtrHash` |
| Threads (stubs) | `forkHash`, `forkOnHash`, `killThreadHash`, `yieldHash`, `myThreadIdHash`, `threadStatusHash`, `labelThreadHash`, `threadLabelHash`, `isCurrentThreadBoundHash`, `noDuplicateHash`, `listThreadsHash`, `setThreadAllocationCounterHash` |
| Async masking (stubs) | `maskAsyncExceptionsHash`, `maskUninterruptibleHash`, `unmaskAsyncExceptionsHash`, `getMaskingStateHash` |
| Control | `tagToEnumHash`, `seqHash`, `dataToTagHash`, `parHash` |
| IO | `putStrLnHash_IO`, `putStrHash_IO`, `getLineHash_IO`, `hFlushHash_IO`, `raiseIOHash` |
| Strings | `unpackCStringHash`, `appendStringHash`, `ClosureListToString` |
| Exceptions | `raiseHash`, `catchHash`, `errorHash` |

### Inline Primop Optimization (IL & JS backends)

The IL and JS backends inline common arithmetic primops directly instead of emitting RTS method calls. For example, `+#` compiles to an inline `add` IL instruction or `a.ENTER.Val + b.ENTER.Val` in JS, avoiding the overhead of `PRIMOPS.PlusHash(a, b)`.

Inlined categories: Int#/Word#/Float#/Double# arithmetic and comparisons, bitwise operations, shifts, type conversions, narrowing, and Math.* functions. Complex primops (tagToEnum#, seq#, IO, strings, exceptions, MutVar#) still use RTS method calls.

The `inlinePrimopMap` (ILGen.hs) and `jsInlinePrimopMap` (JSGen.hs) tables define which primops are inlinable.

### MUTVAR — Mutable Reference Cell

`MUTVAR` extends `CLOSURE` and holds a mutable `Value` field. Used by IORef internally via the `newMutVar#`, `readMutVar#`, `writeMutVar#` primops. Defined in both `STG.cs` and `stg.mjs`.

### Constructor Tags

GHC uses 1-based constructor tags (`dataConTag`). In the RTS:
- `False` = tag 1, `True` = tag 2
- `[]` (Nil) = tag 1, `(:)` (Cons) = tag 2
- `()` = tag 1

`tagToEnumHash` converts 0-based GHC primop results to 1-based by adding 1.

### Void-Rep Stripping (Critical)

GHC's CodeGen pass strips void-representation types (like `State# RealWorld`) from unboxed tuples. This means `(# State# RealWorld, a #)` becomes a single-field tuple at runtime.

**All IO primops must return `UNBOXED_TUPLE([result])`, NOT `UNBOXED_TUPLE([STATE_TOKEN, result])`.**

```csharp
// Correct:
public static CLOSURE putStrLnHash_IO(CLOSURE s, CLOSURE state) {
    Console.WriteLine(...);
    return new UNBOXED_TUPLE(new CLOSURE[] { new CON(1, CLOSURE.EMPTY) });
}
```

This is the single most common source of bugs when adding new IO operations.

---

## .NET Interop

The compiler supports calling .NET APIs from Haskell via a reflection-based dispatch system. The V2 API provides a type-safe, idiomatic Haskell interface with typeclasses and operators.

This section documents prototype behavior. Production interop replaces class
and member strings with compiler-imported CLR metadata, resolves calls before
STG type erasure, emits direct CIL member references, and confines observable
CLR behavior to a typed `DotNet` effect. See
[Native .NET Interop](../DESIGN.md#13-native-net-interop).

### V2 API — Type-Safe Monadic Interface (`DotNet.hs`)

The V2 API introduces:
- **`DotNet` monad** — newtype over `IO`, erased at STG level (zero cost)
- **`DotNetClass` typeclass** — maps phantom types to .NET class names
- **Member access operators** — `.` for property/method access, `.=` for setting, `+=` for events
- **`Settable` typeclass** — polymorphic property setters (strings, ints, refs)
- **`Inherits` typeclass** — zero-cost type-safe upcasts between .NET types

#### DotNet Monad

```haskell
newtype DotNet a = DotNet { unDotNet :: IO a }  -- Erased at STG level

runDotNet :: DotNet a -> IO a
bindDN   :: DotNet a -> (a -> DotNet b) -> DotNet b  -- infixl 1
thenDN   :: DotNet a -> DotNet b -> DotNet b          -- infixl 1
returnDN :: a -> DotNet a
liftIO   :: IO a -> DotNet a
```

#### DotNetClass Typeclass

```haskell
class DotNetClass t where
    dotnetClassName' :: Ref t -> [Char]

new :: forall t. DotNetClass t => DotNet (Ref t)
-- GHC inlines the instance → at STG: dotnetNew "ClassName"
```

#### Member Access and Operators

```haskell
data Member = forall t. MkMember (Ref t) [Char]

infixl 9 .
(.) :: Ref t -> [Char] -> Member         -- Property/method access

infixl 8 .=
(.=) :: Settable a => Member -> a -> DotNet ()  -- Property setter

infixl 8 +=
(+=) :: Member -> (Ref evt -> DotNet ()) -> DotNet ()  -- Event subscription
```

#### Settable Typeclass

```haskell
class Settable a where setPropM :: Member -> a -> DotNet ()
instance Settable [Char]   -- → dotnetSetStr
instance Settable Int      -- → dotnetSetInt
instance Settable (Ref a)  -- → dotnetSet
```

#### Inheritance

```haskell
class Inherits sub super where
    upcast :: Ref sub -> Ref super  -- Zero-cost: same DOTNET_REF, different phantom
```

#### Typed Binding Modules

```haskell
-- Avalonia/Controls/Window.hs
data Window
instance DotNetClass Window where dotnetClassName' _ = "Avalonia.Controls.Window"

create :: DotNet (Ref Window)
create = new

title, width, height, content :: [Char]  -- Property name constants
```

Available modules: `Avalonia.Controls.Window`, `Avalonia.Controls.Button`, `Avalonia.Controls.TextBlock`, `Avalonia.Controls.StackPanel`, and umbrella `Avalonia.Controls`.

### Compilation Flow (V2)

```
Haskell:     Win.create `bindDN` \win -> win . Win.title .= "Hello"

GHC resolves: create = new = DotNet (dotnetNew (dotnetClassName' (Ref :: Ref Window)))
                           = DotNet (dotnetNew "Avalonia.Controls.Window")  [instance inlined]
              (.=) (MkMember win "Title") "Hello"
                  = setPropM (MkMember win "Title") "Hello"   [Settable [Char]]
                  = DotNet (dotnetSetStr win "Title" "Hello")  [dict inlined]

At STG:      dotnetNew "Avalonia.Controls.Window"
             dotnetSetStr win "Title" "Hello"

knownFunction: dotnetNew → DOTNET.New(...)
               dotnetSetStr → DOTNET.SetPropStr(...)
```

### V2 Avalonia GUI Example

```haskell
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module Example where
import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
import DotNet
import qualified Avalonia.Controls.Window as Win
import qualified Avalonia.Controls.Button as Btn
import qualified Avalonia.Controls.TextBlock as Txt
import qualified Avalonia.Controls.StackPanel as SP

main :: IO ()
main =
    putStrLn "Starting Avalonia app..." `thenIO`
    runDotNet (
        runAvalonia (\app ->
            Win.create `bindDN` \win ->
            win . Win.title .= "Haskell Avalonia App" `thenDN`
            win . Win.width .= (I# 500#) `thenDN`
            win . Win.height .= (I# 350#) `thenDN`

            SP.create `bindDN` \panel ->
            Txt.create `bindDN` \label ->
            label . Txt.text .= "Hello from Haskell!" `thenDN`

            Btn.create `bindDN` \btn ->
            btn . Btn.content .= "Click Me!" `thenDN`

            btn . Btn.click += (\_ ->
                btn . Btn.content .= "Clicked from Haskell!"
            ) `thenDN`

            addChild panel label `thenDN`
            addChild panel btn `thenDN`
            win . Win.content .= panel `thenDN`

            runApp app win
        )
    )
```

### Class Extension (V2)

Extend .NET classes with virtual method overrides:

```haskell
-- Avalonia/Controls/Window.hs provides:
data ExtWindow
instance DotNetClass ExtWindow where
    dotnetClassName' _ = "SuperstringSolutions.HSNet.STG.HaskellWindow"
instance Inherits ExtWindow Window

createExt :: DotNet (Ref ExtWindow)
onOpened  :: Ref ExtWindow -> (Ref ExtWindow -> Ref a -> DotNet ()) -> DotNet ()
onClosing :: Ref ExtWindow -> (Ref ExtWindow -> Ref a -> DotNet ()) -> DotNet ()
```

RTS methods `DOTNET.SetOverride` and `DOTNET.CallBase` handle setting CLOSURE fields on proxy objects and calling base implementations.

### Low-Level API (V1 — still available)

All original `dotnet*` NOINLINE stubs remain in `DotNet.hs` and work as before:

```haskell
dotnetNew, dotnetGet, dotnetSet, dotnetSetStr, dotnetSetInt,
dotnetCall, dotnetCallStr, dotnetToString, dotnetOn,
dotnetAddChild, dotnetRunAvalonia, dotnetRunApp,
dotnetSetOverride, dotnetCallBase  -- V2 additions
```

### RTS Support

- **DOTNET_REF** (`DotNetInterop.cs`) — wraps a .NET `object` as a CLOSURE
- **Marshal** (`Marshal.cs`) — bidirectional CLOSURE ↔ .NET conversion
- **DOTNET** (`DotNetOps.cs`) — static class with all interop operations (14 methods)
- **TypeCache** (`TypeCache.cs`) — thread-safe caching of Type, PropertyInfo, MethodInfo, EventInfo

### Marshalling Rules

| .NET → Haskell | Haskell → .NET |
|----------------|----------------|
| `null` → `CON(1, [])` (unit) | `DOTNET_REF` → unwrap `.Value` |
| `int` → `CONPRIM<int>` | `CONPRIM<int>` → unbox `.Val` |
| `string` → `[Char]` cons list | `CON` (cons cell) → walk to string |
| other → `DOTNET_REF` | other → return as CLOSURE |

### Debug Mode

Set `DOTNET.Debug = true` in the RTS to enable verbose logging to stderr for all interop operations.

---

## JS Interop

`JS.hs` provides a typed, monadic API for calling JavaScript from Haskell — mirrors the `DotNet.hs` API with JS-specific operations.

### JS Monad

```haskell
newtype JS a = JS { unJS :: IO a }

runJS :: JS () -> IO ()
bindJS :: JS a -> (a -> JS b) -> JS b    -- infixl 1
thenJS :: JS a -> JS b -> JS b           -- infixl 1
returnJS :: a -> JS a
```

### Typed References

```haskell
data Ref t = Ref              -- Phantom type for type safety
class JSClass t where
    jsClassName' :: Ref t -> [Char]
```

### Member Access & Operators

```haskell
data Member = forall a. Member [Char] (Ref a)

(.)  :: Ref a -> [Char] -> Member        -- infixl 9 — member access
(.=) :: Settable v => Member -> v -> JS ()  -- infixl 8 — property set
(+=) :: Member -> (Ref a -> JS ()) -> JS () -- infixl 8 — event subscribe
```

### JS-Specific Operations

```haskell
jsGlobal  :: [Char] -> JS (Ref a)        -- Access globalThis[name]
jsCallback :: (Ref a -> JS ()) -> JS (Ref b)  -- Wrap Haskell fn as JS callback
```

### NOINLINE Stubs (15 total)

| Stub | JSOPS Method | Arity | Description |
|------|-------------|-------|-------------|
| `jsNew` | `JSOPS.New` | 2 | Construct JS object |
| `jsGet` | `JSOPS.GetProp` | 3 | Get property (returns Ref) |
| `jsSet` | `JSOPS.SetProp` | 4 | Set property (Ref value) |
| `jsSetStr` | `JSOPS.SetPropStr` | 4 | Set property (string value) |
| `jsSetInt` | `JSOPS.SetPropInt` | 4 | Set property (int value) |
| `jsCall` | `JSOPS.Call` | 3 | Call method (no args) |
| `jsCallStr` | `JSOPS.CallStr` | 4 | Call method (string arg) |
| `jsCallInt` | `JSOPS.CallInt` | 4 | Call method (int arg) |
| `jsToString` | `JSOPS.ToString` | 2 | Convert to string |
| `jsOn` | `JSOPS.Subscribe` | 4 | Subscribe to events |
| `jsGlobal'` | `JSOPS.Global` | 2 | Access global variable |
| `jsCallback'` | `JSOPS.Callback` | 2 | Create JS callback |
| `jsGetStr` | `JSOPS.GetPropStr` | 3 | Get property as string |
| `jsGetInt` | `JSOPS.GetPropInt` | 3 | Get property as int |
| `jsGetBool` | `JSOPS.GetPropBool` | 3 | Get property as bool |

### JS_REF and JSOPS (`rts-js/jsops.mjs`)

`JS_REF extends CLOSURE` wraps native JS objects. `JSOPS` static methods provide the interop dispatch:

```javascript
// Much simpler than .NET — no reflection needed
JSOPS.SetProp(target, propName, value, state) {
    target.ENTER.Value[PRIMOPS.ClosureListToString(propName.ENTER)] =
        Marshal.fromHaskell(value.ENTER);
    return new UNBOXED_TUPLE([new CON(1, CLOSURE.EMPTY)]);
}
```

Event subscription handles three patterns: `addEventListener` (DOM), `.on()` (Node EventEmitter), `.onX =` (legacy).

### Marshalling (`rts-js/marshal.mjs`)

Bidirectional CLOSURE ↔ JS conversion:

| JS Value | → Haskell | Haskell | → JS Value |
|----------|-----------|---------|------------|
| `null`/`undefined` | `CON(1, [])` (Unit) | `JS_REF` | `.Value` |
| `number` | `CONPRIM(n)` | `CONPRIM` | `.Val` |
| `string` | `[Char]` cons list | `[Char]` list | string |
| `boolean` | `CON(2/1, [])` (True/False) | `CON` | extracted |
| object | `JS_REF(obj)` | — | — |

### TypeScript Binding Generator

Generate typed Haskell bindings from TypeScript `.d.ts` files:

```bash
# Scan a .d.ts file
node tools/ts-scanner/scan.js lib.dom.d.ts --filter "HTML*" > dom.json

# Generate Haskell bindings
stack exec gen-bindings -- --target js --input dom.json --output-dir bindings-js/
```

The generated bindings use `import JS` and `JSClass` instances instead of `DotNet`/`DotNetClass`.

---

## Base Library

The `baselib/` directory contains real GHC 9.6.7 base library sources compiled through the hsdotnet pipeline. **177 of 178 modules compile** (the 178th is the user's Main), enabling standard Haskell `Prelude` usage.

### Architecture

Three compiler layers enable base library compilation with zero GHC runtime dependencies:

| Layer | Mechanism | Purpose |
|-------|-----------|---------|
| **Layer 1** | `-I` CPP include paths | Headers: MachDeps.h, HsBaseConfig.h, CTypes.h, ieee-flpt.h |
| **Layer 2** | `dsForeignsHook` | Replaces `foreign import` with self-recursive NOINLINE stubs |
| **Layer 3** | `parsedResultAction` plugin | Converts `{-# SOURCE #-}` imports to regular imports |

### Current Bootstrap Shape

The current compiler does not build `base` as a reusable package. Instead, it invokes GHC with patched `baselib` sources and the user's program in one home-unit-style compilation run, then DCE trims the merged IR from the discovered `Main.main` roots. This is productive for exploration because it gives the backends real GHC STG for `Prelude`, but it has structural costs:

- every application compile recompiles the patched base closure
- backend-specific stubs and overrides are mixed into app generation instead of being linked as library artifacts
- circular dependencies are handled by patching boot/source imports enough for this one compilation strategy, not by modeling package interfaces
- generated output contains library code, app code, synthetic selectors/wrappers, external stubs, and runtime shims in one namespace

### Proper Architecture Plan

The accepted production architecture treats boot libraries and applications as
real separate packages. It defines a `dotnet-cil64` target ABI, builds
`HsNet.Runtime.dll`, provides a synthetic target `ghc-prim`, compiles
`ghc-bignum` against a .NET bignum backend, and then compiles upstream `base`
with a small versioned target overlay.

Applications consume `.hi` interfaces, package manifests, and package DLLs;
they never read or compile boot-library source. GHC owns `hs-boot` processing,
and foreign imports are lowered to target implementations, P/Invoke, or hard
link errors. They are never replaced with fake recursive bindings.

See [Boot Package Strategy](../DESIGN.md#10-boot-package-strategy) and
[Stages 5 through 7](../IMPLEMENTATION-PLAN.md#9-stage-5-separate-package-compilation)
for the complete artifact model and acceptance gates.

### Modules Compiled

All core modules compile: GHC.Base, GHC.Show, GHC.Num, GHC.Real, GHC.Enum, GHC.List, GHC.Float, GHC.IO, GHC.Ptr, GHC.ForeignPtr, Data.Maybe, Data.Either, Data.Char, Data.Typeable, Control.Monad, Control.Exception, System.IO, Foreign.*, Prelude, and 150+ more.

### Stub Modules

Some modules that rely on platform-specific FFI are replaced with NOINLINE stubs:

| Module | Replaces |
|--------|----------|
| `GHC.Fingerprint` | MD5-based fingerprint hashing |
| `GHC.Event.Thread` | I/O manager event loop |
| `GHC.IO.Encoding.Iconv` | iconv(3) character encoding |
| `GHC.IO.Handle.Lock.Flock` | flock(3) file locking |
| `GHC.Conc.Signal` | POSIX signal handling |
| `Foreign.Marshal.Pool` | malloc/free memory pools |

### Porting Guide

See `baselib/PORTING-GUIDE.md` for the detailed step-by-step process of getting the base library to compile. This guide documents every change needed and should be followed when upgrading to newer GHC versions.

---

## Writing Haskell Programs

### With Full Prelude (Recommended)

Programs can now use standard Haskell with the full Prelude:

```haskell
module Main where

main :: IO ()
main = do
    putStrLn "Hello, World!"
    putStrLn ("The answer is: " ++ show (3 + 4 :: Int))
```

Compile with:
```bash
stack exec hsdotnet-exe -- path/to/Main.hs
```

### With NoImplicitPrelude (Low-level)

For low-level access or when bypassing the base library:

```haskell
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
```

### .NET Interop

```haskell
import DotNet  -- provides DotNet monad, DotNetClass, Member, operators
```

### JS Interop

```haskell
import JS  -- provides JS monad, JSClass, Member, operators
```

### Supported Features

| Feature | Status | Notes |
|---------|--------|-------|
| Arithmetic (Int#, Double#) | Working | Via PRIMOPS |
| Algebraic data types | Working | Custom ADTs with constructors |
| Pattern matching | Working | Case expressions with multiple alts |
| Recursion | Working | Both direct and mutual |
| Typeclasses | Working | Dictionary passing (automatic via GHC) |
| Let/LetRec bindings | Working | Including mutual recursion |
| String literals | Working | Via `unpackCString#` |
| IO monad | Working | putStrLn, putStr, getLine, hFlush |
| .NET interop | Working | Reflection-based, 14 operations (V2 monadic API) |
| Avalonia GUI | Working | Windows, controls, event handlers |
| Multi-module | Working | Import resolution via GHC |

### What's NOT Supported

- Standard Prelude (`import Prelude` won't work)
- `show`, `read`, `Num`, `Eq` from base (must define manually)
- `String` type (use `[Char]` directly)
- Concurrency (`forkIO`, `MVar`, etc.)
- FFI beyond what `knownFunction` handles
- GADTs, type families, and advanced type features at the code generation level (GHC handles them at the Core level, but generated code may not handle all patterns)

---

## knownFunction Dispatch

This is the central mechanism for efficient compilation of known operations.

### How It Works

When the compiler encounters a `FUNCALL`, it checks if the function name matches a known function:

```haskell
knownFunction :: String -> Maybe (String, Int)
```

Returns `Just (csharpMethod, arity)` if recognized. The call site checks that the actual argument count matches the arity — if not, it falls back to `STG.APPLY` (handling partial application correctly).

### Matching Strategy

1. **Strip GHC suffix:** Remove `_sXXX`, `_rXXX` suffixes that GHC appends for disambiguation
2. **Exact map lookup:** Check against a `Map String (String, Int)`
3. **Prefix fallback:** If no exact match, try prefix matching (handles unusual suffixes)

### Adding a New Known Function

To add support for a new operation (e.g., `myNewOp`):

1. **Add the Haskell stub** in your module or `DotNet.hs`:
   ```haskell
   {-# NOINLINE myNewOp #-}
   myNewOp :: SomeType -> IO Result
   myNewOp _ = IO (\s -> (# s, undefined #))
   ```

2. **Add to knownFunction maps** in both `src/CSharpGen.hs` and `src/ILGen.hs`:
   ```haskell
   -- In knownFunctionMap:
   , ("myNewOp", ("PRIMOPS.myNewOp", 2))  -- (name, (C# method, arity))

   -- In knownFunctionPrefixes:
   , ("myNewOp", ("PRIMOPS.myNewOp", 2))
   ```

3. **Implement the C# method** in the RTS (`PRIMOPS.cs` or a new file):
   ```csharp
   public static CLOSURE myNewOp(CLOSURE arg1, CLOSURE state) {
       // ... implementation ...
       return new UNBOXED_TUPLE(new CLOSURE[] { result });
   }
   ```

4. For IL backend, also add to `ilKnownFunctionMap` and `ilKnownFunctionPrefixes` in `ILGen.hs`.
5. For JS backend, also add to `jsKnownFunctionMap` and `jsKnownFunctionPrefixes` in `JSGen.hs`, and implement the JS method in the appropriate `rts-js/*.mjs` file.

### The NOINLINE Requirement

The `{-# NOINLINE #-}` pragma is critical. Without it, GHC may inline the stub body, and the compiler will never see the function name at the STG level. With NOINLINE, GHC generates a `FUNCALL "myNewOp" [args]` that the compiler can intercept.

---

## Testing

### E2E Tests

```bash
# Run all tests (legacy C# backend harness)
./test/run-tests.sh

# Run all tests (JS backend)
./test/run-tests.sh --js

# Run a specific test
./test/run-tests.sh hello

# Run a specific test (JS backend)
./test/run-tests.sh --js hello
```

The test runner:
1. Backs up `Example.hs`
2. Copies each test case to `Example.hs`
3. Runs the compiler (`stack exec hsdotnet-exe`)
4. Runs the generated program (`dotnet run` for C#, `node generated.mjs` for JS)
5. Compares stdout with expected output
6. Restores `Example.hs`

**Test cases** are in `test/cases/*.hs`, expected outputs in `test/expected/*.txt`.

### RTS Unit Tests

```bash
cd rts/rts/rts.tests && dotnet test
```

40 NUnit tests covering:
- **PrimopsTests** — arithmetic, comparisons, string ops, tagToEnum, seq
- **MarshalTests** — ToHaskell/FromHaskell round-trips for all types
- **StgTests** — EVAL, APPLY (exact/under/over), THUNK memoization, blackhole detection, TypeCache

### Adding a Test Case

1. Create `test/cases/mytest.hs` following the same pattern as existing tests
2. Create `test/expected/mytest.txt` with the expected stdout output
3. Run `./test/run-tests.sh mytest`

---

## Debugging Guide

### Common Issues

#### "STG.APPLY: not a function!"

The runtime tried to apply arguments to something that isn't a FUN or PAP. Common causes:
- A THUNK that evaluates to a CON instead of a FUN
- A knownFunction arity mismatch (partial application fell through to APPLY, but the variable resolved to a non-function)

**Debug:** Add `Console.Error.WriteLine` before the APPLY call to see what type the closure actually is.

#### "Non-exhaustive case"

A case expression didn't match any branch. Check:
- Constructor tags: our tags are 1-based, not 0-based
- Missing default case in the Haskell source

#### "<<loop>> — infinite evaluation detected (blackhole)"

A THUNK tried to evaluate itself during evaluation. This is the Haskell equivalent of an infinite loop. Check for circular dependencies in let bindings.

#### Generated C# doesn't compile

Look at `output/Generated.cs` for the specific error. Common issues:
- Name collision with C# keywords (should be handled by `escapeCSharpKeyword`, but edge cases exist)
- Unhandled STG construct (will appear as `[NOT IMPLEMENTED]` in output)

#### knownFunction not being recognized

If a function isn't being dispatched via PRIMOPS:
1. Check that `{-# NOINLINE #-}` is on the stub
2. Run `stack exec hsdotnet-exe` and search the C# output for `STG.APPLY(lookupVar("yourFunction"` — if present, the name isn't matching
3. Check the GHC-generated name: it may have an unexpected suffix. The compiler prints STG output; look for the actual name GHC assigns

#### IO action returns wrong result

Recall the **void-rep stripping rule**: IO primops must return `UNBOXED_TUPLE([result])` with ONE field (no STATE_TOKEN). If you're getting "index out of range" errors on unboxed tuple field access, the tuple probably has the wrong number of fields.

### Inspecting Generated Code

```bash
# Generate code and inspect
stack exec hsdotnet-exe

# C# output (human-readable, great for debugging)
cat output/Generated.cs

# IL output (lower-level, good for checking tail calls and direct dispatch)
cat output/Generated.il
```

The C# backend is intentionally kept as a debug/reference backend. It's easier to read than IL and often reveals issues faster.

### Verbose .NET Interop Debugging

Add this to the beginning of your generated C# `Main()`:

```csharp
DOTNET.Debug = true;
```

Or modify the RTS `DotNetOps.cs` to set `Debug = true` by default. This logs all interop calls to stderr.

### STG Output

The compiler prints intermediate STG text to stdout during compilation. This shows what GHC generated before our conversion — useful for understanding how GHC represents your code.

---

## Extending the Compiler

### Adding a New Primop

1. **RTS implementation** (`rts/rts/rts/PRIMOPS.cs`):
   ```csharp
   public static CLOSURE myPrimop(CLOSURE a, CLOSURE b) {
       int x = ((CONPRIM<int>)a.ENTER).Val;
       int y = ((CONPRIM<int>)b.ENTER).Val;
       return new CONPRIM<int>(x + y);
   }
   ```

2. **Register in knownFunction** (see [knownFunction Dispatch](#knownfunction-dispatch))

3. **Add Haskell stub** with NOINLINE pragma

### Adding a New .NET Interop Operation

1. **Add to `DotNet.hs`**:
   ```haskell
   {-# NOINLINE myInterop #-}
   myInterop :: Ref t -> [Char] -> IO (Ref a)
   myInterop _ _ = IO (\s -> (# s, Ref #))
   ```

2. **Add to `DotNetOps.cs`**:
   ```csharp
   public static CLOSURE MyInterop(CLOSURE target, CLOSURE arg, CLOSURE state) {
       // ... implementation using TypeCache for reflection
       return new UNBOXED_TUPLE(new CLOSURE[] { result });
   }
   ```

3. **Register in both knownFunction maps** (CSharpGen.hs and ILGen.hs):
   ```haskell
   , ("myInterop", ("DOTNET.MyInterop", 3))  -- 3 = target + arg + state
   ```

   For IL backend, use `DOTNET_` prefix:
   ```haskell
   , ("myInterop", ("DOTNET_MyInterop", 3))
   ```

### Adding a New RTS Type

1. Create a new C# class extending `CLOSURE` in `rts/rts/rts/`
2. Override `ENTER` and/or `EVAL()` if needed
3. Make sure `ToString()` provides useful debug output
4. Add unit tests in `rts/rts/rts.tests/`

### Supporting a New Haskell Feature

Most Haskell features are handled by GHC before reaching STG. If you encounter an unhandled STG construct:

1. It will appear as `RAWSTG` in the IR and `[NOT IMPLEMENTED]` in generated code
2. Add a case in `stgExpr2DotNetExpr` (`Compiler.hs`) to convert it to the appropriate `DotNetExpr`
3. Add `CSharpable`/`ILable` instances for the new expression type

---

## Binding Generator

The binding generator automatically creates Haskell binding modules from any .NET DLL, replacing the need to hand-write phantom types, `DotNetClass` instances, property accessors, and method wrappers.

### Architecture

```
.NET DLL → C# Scanner (Reflection) → JSON metadata → Haskell Generator → .hs files → GHC → .hi/.o files
```

Four tools work together:

1. **`tools/dotnet-scanner/`** — C# console app that extracts metadata from .NET DLLs via `System.Reflection`
2. **`tools/ts-scanner/`** — Node.js tool that extracts metadata from TypeScript `.d.ts` files via the TypeScript Compiler API
3. **`tools/gen-bindings/`** (stack exec `gen-bindings`) — Haskell executable that reads scanner JSON and generates `.hs` binding modules (supports `--target dotnet` and `--target js`)
4. **`tools/precompile-bindings.sh`** — Shell script that compiles generated `.hs` to `.hi/.o` for fast import

### Usage

```bash
# .NET bindings:
# Step 1: Scan a .NET DLL
dotnet run --project tools/dotnet-scanner -- /path/to/Assembly.dll > metadata.json

# Step 2: Generate Haskell bindings
stack exec gen-bindings -- --input metadata.json --output-dir bindings/

# JS bindings:
# Step 1: Scan a TypeScript .d.ts file
node tools/ts-scanner/scan.js lib.dom.d.ts --filter "HTML*" > dom.json

# Step 2: Generate Haskell bindings for JS target
stack exec gen-bindings -- --target js --input dom.json --output-dir bindings-js/

# Step 3: Pre-compile bindings (optional, speeds up compilation)
./tools/precompile-bindings.sh bindings/
```

### Scanner Filters

- Only public, non-generic, non-nested types
- Only public properties, methods, and events
- Methods limited to 3 parameters with supported types
- Skips compiler-generated, internal, and obsolete members

### Generated Module Structure

For each .NET class, the generator produces:
- **Phantom type** (`data Button`)
- **`DotNetClass` instance** mapping to the .NET class name
- **`create` function** (if the class has a parameterless constructor)
- **Property name constants** (e.g., `content :: [Char]`)
- **Typed getters/setters** using appropriate `dotnetGet*`/`dotnetSet*` stubs
- **Method wrappers** dispatching to `dotnetCall*` stubs based on parameter types
- **Event name constants**
- **`Inherits` instance** for the direct parent class

### Type Mapping

| .NET Type | Haskell Type | Getter | Setter |
|-----------|-------------|--------|--------|
| `System.String` | `[Char]` | `dotnetGetStr` | `dotnetSetStr` |
| `System.Int32`/`Int64` | `Int` | `dotnetGetInt` | `dotnetSetInt` |
| `System.Boolean` | `Bool` | `dotnetGetBool` | — |
| `System.Object` | `Ref a` | `dotnetGet` | `dotnetSet` |
| `System.Void` | `()` | — | — |
| Any .NET class | `Ref T` | `dotnetGet` | `dotnetSet` |

### New Interop Stubs (Phase 7)

Nine new NOINLINE stubs added to `DotNet.hs` for the binding generator:

| Stub | RTS Method | Arity | Purpose |
|------|-----------|-------|---------|
| `dotnetCallRef` | `DOTNET.CallRef` | 4 | Method call with one Ref arg |
| `dotnetCallInt` | `DOTNET.CallInt` | 4 | Method call with one Int arg |
| `dotnetCallArgs` | `DOTNET.CallArgs` | 5 | Method call with two Ref args |
| `dotnetGetStr` | `DOTNET.GetPropStr` | 3 | Get property as `[Char]` |
| `dotnetGetInt` | `DOTNET.GetPropInt` | 3 | Get property as `Int` |
| `dotnetGetBool` | `DOTNET.GetPropBool` | 3 | Get property as `Bool` |
| `dotnetNewStr` | `DOTNET.NewStr` | 3 | Constructor with string arg |
| `dotnetCallStatic` | `DOTNET.CallStatic` | 3 | Static 0-arg method |
| `dotnetCallStaticStr` | `DOTNET.CallStaticStr` | 4 | Static method with string arg |

### Integration with Compiler

The compiler (`app/Main.hs`) includes `bindings/` in GHC's import search paths. When pre-compiled `.hi/.o` files exist alongside `.hs` files, GHC uses the pre-compiled interfaces automatically.

---

## Known Limitations

### Language Features

- **Full Prelude and base library:** 177 of 178 GHC base modules compile from real sources
- **No concurrency:** No real `forkIO` or `MVar` blocking (single-threaded stubs in both .NET and JS)
- **No FFI beyond knownFunction:** C FFI calls are stubbed as self-referencing closures; key IO functions (putStr, putStrLn) are overridden with direct RTS calls in both IL and JS backends
- **No GHC rewrite rules:** RULES pragmas are ignored at STG level

### Dead Code Elimination

- **DCE scope:** Only eliminates compiled IR bindings. External stubs (ghc-prim, ghc-bignum, ~500 entries) are always emitted regardless of reachability — they may be referenced by reachable compiled bindings.
- **IO overrides:** IL and JS backends emit hardcoded IO override functions (putStr, putStrLn, hPutStr, hPutStrLn) with their own field/variable declarations to ensure they work even if the original compiled bindings are DCE'd.

### Runtime Limitations

- **No GC tuning:** Relies entirely on .NET garbage collector / JS engine GC
- **Stack depth:** Deep recursion may overflow .NET stack (no tail call guarantee in C# backend; IL backend has `tail.` prefix but Mono/CoreCLR support varies). JS backend has no trampolining.
- **Static field init order:** Complex cross-module dependencies may cause initialization issues
- **Foreign import stubs:** Self-referencing stubs return default values — IO operations depending on real FFI (file handles, network, etc.) won't work. Key IO functions (putStr, putStrLn) are overridden with direct RTS calls in both IL and JS backends.

### Missing Symbol Bindings (Phase 11 — COMPLETE)

The compiler now resolves all symbol references from the full base library:

| Fix | Symbols Resolved | Approach |
|-----|-----------------|----------|
| Class method selectors | ~257 | `generateClassSelectors` from TyCon metadata (SELECTOR IRObj) |
| Constructor wrappers | ~440 | `generateConWrappers` from DataCon metadata (CONWRAPPER IRObj) |
| Type constructor reps | ~76 | Removed `$tc*` filter from `isInternalName` |
| ghc-prim symbols | ~82 | External stubs in JSGen.hs + knownFunction entries |
| ghc-bignum symbols | ~96 | External stubs in JSGen.hs + PRIMOPS implementations |
| LETREC backpatching | N/A | Fixed null forward references in letrec free variable arrays |
| IO overrides | N/A | putStr/putStrLn bypass Handle buffering via direct PRIMOPS |

### IL Backend Hello World (Phase 12 — COMPLETE, 2026-03-07)

The IL/.NET backend now runs Hello World end-to-end, producing `Hello, World!` and `The answer is: 7`. This required parallel fixes across the C# RTS, PRIMOPS library, and IL code generator.

**C# RTS fixes (`rts/rts/rts/STG.cs`):**
- Added `Vals` property to `CONPRIM<A>` (`new CLOSURE[] { this }`) so it can be destructured like a single-field CON
- Added `FreeVars` property to THUNK (exposes the private `freeVars` field)
- Fixed `FUN.Call` over-application: handles null return from body, uses `STG.APPLY` for extra args
- Fixed `STG.APPLY`: self-referencing THUNK detection (foreign import stubs return variadic FUN), handles CON/UNBOXED_TUPLE/CONPRIM targets
- Added 6 new RTS classes: `MVAR`, `TVAR`, `WEAK`, `STABLEPTR`, `BYTEARRAY`, `HSARRAY`

**PRIMOPS expansion (`rts/rts/rts/PRIMOPS.cs`):**
- Grew from ~240 to 522+ methods
- Added: sized Int8-64/Word8-64 arithmetic, Float#/Double# trig/math, bit ops (clz/ctz/popCnt/byteSwap/bitReverse), Addr# stubs, ByteArray#/Array# basic ops, MVar#/TVar# stubs, Weak#/StablePtr# stubs, thread stubs, Integer/Natural operations

**IL code generator fixes (`src/ILGen.hs`):**
- External stubs (`ilExternalStubs`): ~500 stubs for GHC.Types, GHC.Classes, GHC.Magic, ghc-bignum, tuple Ord instances (0-14 elements), `$tc` type constructor reps
- IO overrides (`ilIOOverrides`): putStr/putStrLn/hPutStr/hPutStrLn bypass Handle infrastructure
- LETREC backpatching (`ilLetrecBackpatch`): patches freeVar slots for forward references
- Direct call optimization disabled for IO-overridden functions
- Fixed `CONPRIM.Val` property access: `callvirt instance class ... get_Val()` not `ldfld`
- Fixed `CON.Vals` property access in selectors: `callvirt instance class ... get_Vals()` not `ldfld`
- Fixed CASE branches: disabled tail position (branches end with `br`, not `ret`)
- Fixed dedup logic: operate on fields independently (not zip3 with misaligned lists)

### Compiler Limitations

- **No incremental compilation:** Recompiles everything on each run
- **IL backend requires Mono:** `ilasm` is from Mono, not .NET SDK (but Hello World runs E2E as of Phase 12)
- **C# backend:** Generated output compiles with external stubs, literal escaping, and primitive case normalization, but full Hello World still fails at runtime in compiled `base` IO/encoding semantics. IL and JS remain the primary passing E2E targets.
- **Reflection overhead:** .NET interop uses runtime reflection (cached via TypeCache, but still slower than static dispatch)

### Type Representation Gaps (Deferred Optimizations)

| Type | Current | Ideal | Impact |
|------|---------|-------|--------|
| Integer/Natural | JS: `Number`, C#: `long` | JS: `BigInt`, C#: `BigInteger` | Precision loss >2^53 (JS) / 2^63 (C#) |
| Int#/Word# (64-bit) | JS: `Number` | JS: `BigInt` | 53-bit precision limit, bitwise ops truncate to 32 bits |
| Float# | JS/C#: `double` | JS: `Math.fround()`, C#: `float` | Loses single-precision semantics |
| Char# | JS: `charCodeAt`, C#: `char` | JS: `codePointAt`, C#: `int`/`Rune` | Breaks surrogate pairs / non-BMP Unicode |
| ByteArray#/MutableByteArray# | Not implemented | JS: `Uint8Array`, C#: `byte[]` | Blocks ByteString, Text, Vector |
| Array#/MutableArray# | Basic stubs | JS: `Array`, C#: `CLOSURE[]` | Blocks Data.Array, Data.Vector |
| Addr# | Stub (0) | N/A | Blocks FFI, ForeignPtr, Storable |
| MVar#/TVar# | Single-threaded stubs | Proper semantics | MVar blocking is no-op |

---

## File Reference

### Compiler Sources

| File | Lines | Description |
|------|-------|-------------|
| `app/Main.hs` | ~200 | GHC pipeline driver, multi-module compilation, 3-backend output generation |
| `src/Compiler.hs` | ~340 | STG → IR conversion (`IRObj`/`IRExpr`), compiler state monad, filtering |
| `src/CSharpGen.hs` | ~560 | IR → C# code generation via CSharpable typeclass |
| `src/ILGen.hs` | ~1800 | IR → CIL assembly generation via ILable typeclass, external stubs, IO overrides, LETREC backpatching |
| `src/JSGen.hs` | ~500 | IR → JavaScript ES module generation via JSable typeclass |
| `src/Plugin.hs` | ~100 | Alternative GHC plugin mode entry point |

### .NET Runtime System

| File | Description |
|------|-------------|
| `rts/rts/rts/STG.cs` | Core: CLOSURE, FUN, PAP, THUNK, CON, CONPRIM, UNBOXED_TUPLE, STATE_TOKEN, MVAR, TVAR, WEAK, STABLEPTR, BYTEARRAY, HSARRAY, MUTVAR, HaskellException, STG static helpers |
| `rts/rts/rts/PRIMOPS.cs` | 522+ primitive operations: arithmetic, comparisons, IO, strings, exceptions, sized Int/Word, trig, bit ops, ByteArray#, Array#, MVar#, TVar#, Integer/Natural |
| `rts/rts/rts/DotNetOps.cs` | .NET interop: DOTNET static class with all interop operations |
| `rts/rts/rts/DotNetInterop.cs` | DOTNET_REF wrapper class |
| `rts/rts/rts/Marshal.cs` | Bidirectional CLOSURE ↔ .NET marshalling |
| `rts/rts/rts/TypeCache.cs` | Thread-safe cached reflection lookups |

### JS Runtime System

| File | Description |
|------|-------------|
| `rts-js/stg.mjs` | Core: CLOSURE, FUN, PAP, THUNK, CON, CONPRIM, UNBOXED_TUPLE, STATE_TOKEN, STG |
| `rts-js/primops.mjs` | Primitive operations: arithmetic, comparisons, IO (Node.js + browser), strings |
| `rts-js/jsops.mjs` | JS interop: JS_REF wrapper, JSOPS static class with all interop operations |
| `rts-js/marshal.mjs` | Bidirectional CLOSURE ↔ JS marshalling |
| `rts-js/package.json` | ES module configuration (`"type": "module"`) |

### User-Facing

| File | Description |
|------|-------------|
| `Example.hs` | Main test program (edit this to compile different programs) |
| `DotNet.hs` | .NET interop API — V2 monadic API, typeclasses, operators, NOINLINE stubs, IO utilities |
| `JS.hs` | JS interop API — JS monad, JSClass, operators, NOINLINE stubs (mirrors DotNet.hs) |
| `Avalonia/Controls/*.hs` | Typed Avalonia bindings (Window, Button, TextBlock, StackPanel) |
| `Avalonia/Controls.hs` | Umbrella re-export of all Avalonia control modules |
| `baselib/src/GHC/*.hs` | Minimal GHC base library stubs |

### Build & Output

| File | Description |
|------|-------------|
| `stack.yaml` | Stack configuration (resolver lts-22.44, GHC 9.6.7) |
| `package.yaml` | Package metadata and dependencies |
| `output/Generated.cs` | Generated C# source (auto-written) |
| `output/Generated.il` | Generated CIL assembly (auto-written) |
| `output/generated.mjs` | Generated JavaScript ES module (auto-written) |
| `output/output.csproj` | .NET project for C# backend |
| `output/build-il.sh` | Build script for IL backend |
| `output/run-js.sh` | Run script for JS backend (copies RTS, runs Node.js) |
| `output/index.html` | Browser test harness for JS backend |
| `rts/rts/rts/rts.csproj` | RTS library project |

### Testing

| File | Description |
|------|-------------|
| `test/run-tests.sh` | E2E test runner script (supports `--js` flag for JS backend) |
| `test/cases/*.hs` | Test case Haskell programs |
| `test/expected/*.txt` | Expected test outputs |
| `rts/rts/rts.tests/` | NUnit test project for RTS |

### Documentation

| File | Description |
|------|-------------|
| `DOCUMENTATION.md` | This file |
| `CLAUDE.md` | Concise project reference for AI assistants |
| `DESIGN-DOTNET-INTEROP.md` | Historical prototype note and links to the production design |
| `REFERENCE-MATRIX.md` | Dated prototype baseline and test migration inventory |
| `../DESIGN.md` | Authoritative production compiler and interop design |
| `../IMPLEMENTATION-PLAN.md` | Gate-based production implementation plan |

### Binding Generator Tools

| File | Description |
|------|-------------|
| `tools/dotnet-scanner/Scanner.csproj` | .NET console app project for DLL scanning |
| `tools/dotnet-scanner/Program.cs` | Reflection-based metadata scanner |
| `tools/ts-scanner/scan.js` | TypeScript `.d.ts` → JSON metadata scanner |
| `tools/ts-scanner/package.json` | Node.js project (depends on `typescript`) |
| `tools/gen-bindings/Main.hs` | JSON → Haskell binding generator (supports `--target dotnet` and `--target js`) |
| `tools/precompile-bindings.sh` | Pre-compilation script for `.hi/.o` files |
