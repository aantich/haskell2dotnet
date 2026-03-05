# hsdotnet — Haskell-to-.NET Compiler Documentation

A compiler that transforms Haskell source code into .NET executables via GHC's STG intermediate representation. It uses GHC 9.6.7 as the frontend for parsing, typechecking, desugaring, and optimization, then generates both C# source code and .NET CIL (Common Intermediate Language) assembly.

---

## Table of Contents

1. [Quick Start](#quick-start)
2. [Architecture Overview](#architecture-overview)
3. [Compilation Pipeline](#compilation-pipeline)
4. [Intermediate Representation](#intermediate-representation)
5. [C# Backend](#c-backend)
6. [IL Backend](#il-backend)
7. [Runtime System (RTS)](#runtime-system-rts)
8. [.NET Interop](#net-interop)
9. [Base Library](#base-library)
10. [Writing Haskell Programs](#writing-haskell-programs)
11. [knownFunction Dispatch](#knownfunction-dispatch)
12. [Testing](#testing)
13. [Debugging Guide](#debugging-guide)
14. [Extending the Compiler](#extending-the-compiler)
15. [Binding Generator](#binding-generator)
16. [Known Limitations](#known-limitations)
17. [File Reference](#file-reference)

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

# Run via C# backend
cd output && dotnet run

# Run via IL backend
cd output && bash build-il.sh
```

### What Happens

1. The compiler reads `Example.hs` (and any modules it imports)
2. GHC compiles it through parsing, typechecking, desugaring, Core, and STG
3. Our compiler converts STG to an intermediate representation
4. Two files are generated:
   - `output/Generated.cs` — C# source (for debugging and the C# backend)
   - `output/Generated.il` — CIL assembly text (for the IL backend)
5. Either backend can produce a working .NET executable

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
                    │  Simplify STG → DotNetObj / DotNetExpr   │
                    └─────────────┬────────────┬───────────────┘
                                  │            │
                    ┌─────────────▼──┐   ┌─────▼──────────────┐
                    │  CSharpGen.hs  │   │     ILGen.hs       │
                    │  IR → C# text  │   │  IR → CIL assembly │
                    └─────────┬──────┘   └──────┬─────────────┘
                              │                 │
                    ┌─────────▼──────┐   ┌──────▼─────────────┐
                    │ Generated.cs   │   │  Generated.il      │
                    │ + dotnet run   │   │  + ilasm → dll     │
                    └─────────┬──────┘   └──────┬─────────────┘
                              │                 │
                              ▼                 ▼
                    ┌──────────────────────────────────────────┐
                    │            .NET Runtime + RTS             │
                    │  STG.cs, PRIMOPS.cs, DotNetOps.cs, etc.  │
                    └──────────────────────────────────────────┘
```

The system consists of four layers:

| Layer | File(s) | Purpose |
|-------|---------|---------|
| GHC Frontend | `app/Main.hs` | Parse, typecheck, desugar, optimize, compile to STG |
| STG → IR | `src/Compiler.hs` | Convert GHC's STG types to simplified `DotNetObj`/`DotNetExpr` |
| Code Generation | `src/CSharpGen.hs`, `src/ILGen.hs` | Convert IR to C# or IL text |
| Runtime System | `rts/rts/rts/*.cs` | STG machine semantics in C# |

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

The compiler simplifies GHC's STG types into our own `DotNetObj` and `DotNetExpr` types.

**Filtering:** GHC generates many internal bindings for type representations (`$trModule`, `$tcBool`, `$krep`). These are filtered out. Typeclass-related bindings (`$f`, `$c`, `$d`, `$w`) are kept since they implement dictionary passing.

```haskell
stg2DotNet :: [CgStgTopBinding] -> DotNetProgram
stg2DotNet stg = extractStringLits stg ++ (stgProgram2DotNetProgram . simplifyStgToBare) stg
```

### Step 3: Code Generation

Both backends are run in parallel from `Main.hs`:

```haskell
-- C# backend
let csLines = stgToText allStgBinds
writeFile "output/Generated.cs" (generateCSharpFile csLines)

-- IL backend
let ilProgram = stgToIL allStgBinds
writeFile "output/Generated.il" (generateILFile ilProgram)
```

### Step 4: Execution

**C# backend:** `cd output && dotnet run` — compiles Generated.cs + RTS library, runs executable.

**IL backend:** `cd output && bash build-il.sh` — assembles Generated.il with `ilasm`, links with rts.dll, runs with `dotnet exec`.

---

## Intermediate Representation

The IR is defined in `src/Compiler.hs` and serves as the bridge between GHC's STG and our code generators.

### DotNetObj — Heap Objects

```haskell
data DotNetObj =
    FUN       { name :: IdName, freeVars :: Args, args :: Args, code :: DotNetExpr }
  | THUNK     { name :: IdName, freeVars :: Args, args :: Args, code :: DotNetExpr }
  | ONCE      { name :: IdName, freeVars :: Args, args :: Args, code :: DotNetExpr }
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

### DotNetExpr — Expressions

```haskell
data DotNetExpr =
    RAWSTG CgStgExpr          -- Unhandled STG (fallback)
  | VAR IdName                 -- Variable reference
  | LITERAL Literal            -- GHC literal
  | FUNCALL IdName [StgArg]    -- Function application
  | CONCALL IdName Int [StgArg]-- Constructor application (name, tag, args)
  | PRIMOP IdName [StgArg]     -- Primitive operation
  | FOREIGNCALL IdName [StgArg]-- Foreign function call
  | UNBOXED_TUPLE [StgArg]    -- Unboxed tuple (# a, b #)
  | LET DotNetObj DotNetExpr   -- Let binding
  | LETREC [DotNetObj] DotNetExpr -- Recursive let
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

---

## IL Backend

`src/ILGen.hs` generates .NET CIL assembly text directly — a more direct compilation path than going through C#.

### Key IL Features

- **Tail call optimization:** `tail.` prefix on calls in tail position
- **Direct call optimization:** Known exact-arity top-level calls bypass `STG.APPLY`
- **TailApply helper:** Hot-path method for efficient function application
- **Single-quoted names:** All IL identifiers are quoted (`'add'`, `'main'`) to avoid CIL keyword conflicts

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
| Int# arithmetic | `PlusHash`, `MinusHash`, `StarHash`, `quotIntHash`, `remIntHash`, `negateIntHash` |
| Int# comparisons | `EqEqHash`, `GTHash`, `LTHash`, `GTEqHash`, `LTEqHash`, `SlashEqHash` |
| Double# arithmetic | `PlusHashHash`, `MinusHashHash`, `StarHashHash`, `SlashHashHash` |
| Conversions | `int2DoubleHash`, `double2IntHash` |
| Control | `tagToEnumHash`, `seqHash` |
| IO | `putStrLnHash_IO`, `putStrHash_IO`, `getLineHash_IO`, `hFlushHash_IO` |
| Strings | `unpackCStringHash`, `appendStringHash`, `ClosureListToString` |
| Exceptions | `raiseHash`, `catchHash`, `errorHash` |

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

## Base Library

The `baselib/` directory contains minimal GHC module stubs that the compiler needs to resolve imports:

| Module | Purpose |
|--------|---------|
| `GHC.Types` | Core types: `Bool`, `Char`, `Int`, `IO`, `RuntimeRep`, etc. |
| `GHC.Prim` | Primitive operation type signatures (documentation stubs) |
| `GHC.Base` | Base library infrastructure |
| `GHC.Magic` | Magic functions: `inline`, `noinline`, `lazy`, `oneShot`, `runRW#` |

These modules are **not compiled** into .NET code. Their functions are implemented in the RTS instead. The stubs exist only so GHC can resolve imports and perform typechecking.

---

## Writing Haskell Programs

### Required Pragmas

Every module must use:

```haskell
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
```

- `MagicHash` — enables `Int#`, `Char#`, `+#` primop syntax
- `NoImplicitPrelude` — prevents importing the standard Prelude (which we don't support)
- `UnboxedTuples` — enables `(# a, b #)` syntax for IO return types

### Required Imports

```haskell
import GHC.Prim
import GHC.Types (Int(..), Bool(..), IO(..), Char(..))
```

For .NET interop and IO utilities, add:

```haskell
import DotNet  -- provides putStrLn, putStr, bindIO, thenIO, returnIO, appendString
```

For typed Avalonia bindings:

```haskell
import qualified Avalonia.Controls.Window as Win
import qualified Avalonia.Controls.Button as Btn
import qualified Avalonia.Controls.TextBlock as Txt
import qualified Avalonia.Controls.StackPanel as SP
```

### IO Operations

IO is modeled as `State# RealWorld -> (# State# RealWorld, a #)`. The `DotNet` module provides `bindIO`, `thenIO`, `returnIO`, `putStrLn`, `putStr`, and `appendString`. If not importing `DotNet`, define your own:

```haskell
bindIO :: IO a -> (a -> IO b) -> IO b
bindIO (IO m) k = IO (\s -> case m s of (# s', a #) -> case k a of IO kb -> kb s')

thenIO :: IO a -> IO b -> IO b
thenIO (IO m) k = IO (\s -> case m s of (# s', _ #) -> case k of IO kb -> kb s')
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

### The NOINLINE Requirement

The `{-# NOINLINE #-}` pragma is critical. Without it, GHC may inline the stub body, and the compiler will never see the function name at the STG level. With NOINLINE, GHC generates a `FUNCALL "myNewOp" [args]` that the compiler can intercept.

---

## Testing

### E2E Tests

```bash
# Run all tests
./test/run-tests.sh

# Run a specific test
./test/run-tests.sh hello
```

The test runner:
1. Backs up `Example.hs`
2. Copies each test case to `Example.hs`
3. Runs the compiler (`stack exec hsdotnet-exe`)
4. Runs the generated program (`dotnet run` in output/)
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

Three tools work together:

1. **`tools/dotnet-scanner/`** — C# console app that extracts metadata from .NET DLLs via `System.Reflection`
2. **`tools/gen-bindings/`** (stack exec `gen-bindings`) — Haskell executable that reads scanner JSON and generates `.hs` binding modules
3. **`tools/precompile-bindings.sh`** — Shell script that compiles generated `.hs` to `.hi/.o` for fast import

### Usage

```bash
# Step 1: Scan a .NET DLL
dotnet run --project tools/dotnet-scanner -- /path/to/Assembly.dll > metadata.json

# Step 2: Generate Haskell bindings
stack exec gen-bindings -- --input metadata.json --output-dir bindings/

# Step 3: Pre-compile bindings (optional, speeds up compilation)
./tools/precompile-bindings.sh bindings/

# Or pipe directly:
dotnet run --project tools/dotnet-scanner -- /path/to/Assembly.dll \
  | stack exec gen-bindings -- --output-dir bindings/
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

- **No Prelude:** Must use `NoImplicitPrelude` and import GHC.Prim/GHC.Types directly
- **No standard library:** No `Data.List`, `Data.Map`, etc. — must define everything manually
- **No `show`/`read`:** String conversion must be hand-written
- **No concurrency:** No `forkIO`, `MVar`, `STM`, or async
- **No FFI beyond knownFunction:** C FFI calls are stubbed as no-ops
- **No GHC rewrite rules:** RULES pragmas are ignored at STG level

### Runtime Limitations

- **No GC tuning:** Relies entirely on .NET garbage collector
- **Stack depth:** Deep recursion may overflow .NET stack (no tail call guarantee in C# backend; IL backend has `tail.` prefix but Mono/CoreCLR support varies)
- **Static field init order:** Complex cross-module dependencies may cause initialization issues

### Compiler Limitations

- **Single entry point:** `main` must be in the `Example` module
- **Input file name:** Hardcoded to `Example.hs` (edit `Main.hs` to change)
- **No incremental compilation:** Recompiles everything on each run
- **IL backend requires Mono:** `ilasm` is from Mono, not .NET SDK
- **Reflection overhead:** .NET interop uses runtime reflection (cached via TypeCache, but still slower than static dispatch)

### Numeric Precision

- Haskell's `Integer` (arbitrary precision) is not supported — only fixed-width `Int#` (32-bit)
- `Word#` maps to `uint` (32-bit unsigned)
- Float/Double precision matches .NET `float`/`double`

---

## File Reference

### Compiler Sources

| File | Lines | Description |
|------|-------|-------------|
| `app/Main.hs` | ~180 | GHC pipeline driver, multi-module compilation, output generation |
| `src/Compiler.hs` | ~340 | STG → IR conversion, compiler state monad, filtering |
| `src/CSharpGen.hs` | ~560 | IR → C# code generation via CSharpable typeclass |
| `src/ILGen.hs` | ~1000 | IR → CIL assembly generation via ILable typeclass |
| `src/Plugin.hs` | ~100 | Alternative GHC plugin mode entry point |

### Runtime System

| File | Description |
|------|-------------|
| `rts/rts/rts/STG.cs` | Core: CLOSURE, FUN, PAP, THUNK, CON, CONPRIM, UNBOXED_TUPLE, STATE_TOKEN, HaskellException, STG static helpers |
| `rts/rts/rts/PRIMOPS.cs` | Primitive operations: arithmetic, comparisons, IO, strings, exceptions |
| `rts/rts/rts/DotNetOps.cs` | .NET interop: DOTNET static class with all interop operations |
| `rts/rts/rts/DotNetInterop.cs` | DOTNET_REF wrapper class |
| `rts/rts/rts/Marshal.cs` | Bidirectional CLOSURE ↔ .NET marshalling |
| `rts/rts/rts/TypeCache.cs` | Thread-safe cached reflection lookups |

### User-Facing

| File | Description |
|------|-------------|
| `Example.hs` | Main test program (edit this to compile different programs) |
| `DotNet.hs` | .NET interop API — V2 monadic API, typeclasses, operators, NOINLINE stubs, IO utilities |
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
| `output/output.csproj` | .NET project for C# backend |
| `output/build-il.sh` | Build script for IL backend |
| `rts/rts/rts/rts.csproj` | RTS library project |

### Testing

| File | Description |
|------|-------------|
| `test/run-tests.sh` | E2E test runner script |
| `test/cases/*.hs` | Test case Haskell programs |
| `test/expected/*.txt` | Expected test outputs |
| `rts/rts/rts.tests/` | NUnit test project for RTS |

### Documentation

| File | Description |
|------|-------------|
| `DOCUMENTATION.md` | This file |
| `CLAUDE.md` | Concise project reference for AI assistants |
| `DESIGN-DOTNET-INTEROP.md` | Detailed .NET interop design document |

### Binding Generator Tools

| File | Description |
|------|-------------|
| `tools/dotnet-scanner/Scanner.csproj` | .NET console app project for DLL scanning |
| `tools/dotnet-scanner/Program.cs` | Reflection-based metadata scanner |
| `tools/gen-bindings/Main.hs` | JSON → Haskell binding generator |
| `tools/precompile-bindings.sh` | Pre-compilation script for `.hi/.o` files |
