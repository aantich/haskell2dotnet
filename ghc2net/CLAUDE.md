# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

> **Prototype status:** This file describes `ghc2net` as it exists. New
> production work belongs in `../haskell2net` and follows `../DESIGN.md` and
> `../IMPLEMENTATION-PLAN.md`. See `REFERENCE-MATRIX.md` before treating a
> prototype feature as verified behavior.

## Project Overview

**hsdotnet** is a Haskell-to-.NET & JavaScript compiler that uses GHC as a frontend to compile Haskell source code down to STG (Spineless Tagless G-machine) intermediate representation, then converts STG into C#, .NET CIL assembly, or JavaScript ES modules. It leverages GHC's own pipeline (parsing, typechecking, desugaring, Core, STG) and then takes over at the STG level.

## Build and Run

This is a Stack-based Haskell project (resolver: lts-22.44, GHC 9.6.7).

```bash
stack build                    # Build the project
stack exec hsdotnet-exe        # Run (also: ./run)
stack test                     # Run the narrow literal-escaping test suite
stack ghc -- -fplugin Plugin Example.hs  # Run via GHC plugin mode (also: ./runPlugin)
```

## Architecture

### Compilation Pipeline

1. **GHC Frontend** (`app/Main.hs`): Uses GHC API to parse, typecheck, desugar, and compile Haskell source (`Example.hs`) through Core and STG passes. Applies optimization flags (StgCSE, EtaReduction, CallArity). Uses `GHC.Driver.Config.*` modules to construct pipeline configs (`CorePrepConfig`, `CoreToStgOpts`, `StgPipelineOpts`).

2. **STG → Intermediate Representation** (`src/Compiler.hs`): Converts GHC's STG types into simplified `IRObj` / `IRExpr` types (backend-agnostic). Key types:
   - `IRObj`: Heap objects — `FUN` (reentrant closures), `THUNK` (updatable), `ONCE` (single-entry), `CON` (saturated constructor application)
   - `IRExpr`: Expressions — `FUNCALL`, `CONCALL`, `PRIMOP`, `LET`, `LETREC`, `CASE`/`CASEDEFAULT`/`CASESIMPLE`
   - `CompilerState` / `SM`: State monad tracking indentation, free variable context, and scope
   - `BareIRProgram`: Simplified STG stripped of top-level literals and helper type constructors (KindRep, TrName, TyCon)
   - Uses `CgStgTopBinding` (CodeGen pass) types from `stg2stg` output. Free vars extracted from `DIdSet` extension field via `dVarSetElems`.

3. **Code Generation** (three backends consuming shared IR):
   - `src/CSharpGen.hs`: IR → C# text via `CSharpable` typeclass
   - `src/ILGen.hs`: IR → .NET CIL assembly via `ILable` typeclass
   - `src/JSGen.hs`: IR → JavaScript ES modules via `JSable` typeclass

4. **GHC Plugin Mode** (`src/Plugin.hs`): Alternative entry point that hooks into GHC's compilation as a Core-to-Core plugin pass, accessing the same STG pipeline.

### .NET Runtime System (`rts/`)

- `rts/rts/rts/STG.cs`: Core runtime — `CLOSURE` base class with `ENTER`/`EVAL` semantics, `FUN` (function closures with arity), `PAP` (partial application), `CON` (constructors with tag), `CONPRIM<A>` (primitive type constructors), `THUNK` (suspended computations with memoization). Follows Eval/Apply paper semantics.
- `rts/rts/rts/PRIMOPS.cs`: Primitive operations (arithmetic, IO, strings, exceptions).
- `rts/rts/rts/DotNetOps.cs`: .NET interop dispatch via reflection.

### JavaScript Runtime System (`rts-js/`)

- `rts-js/stg.mjs`: ES module port of STG.cs — CLOSURE, FUN, PAP, CON, CONPRIM (single untyped), THUNK, STATE_TOKEN, STG.
- `rts-js/primops.mjs`: JS PRIMOPS — environment-aware IO (Node.js + browser).
- `rts-js/jsops.mjs`: JS interop — JS_REF wrapper, JSOPS static methods (direct property access, no reflection).
- `rts-js/marshal.mjs`: Bidirectional CLOSURE ↔ JS marshalling.

### Base Library (`baselib/`)

Minimal GHC base library stubs (`GHC.Base`, `GHC.Types`, `GHC.Prim`, `GHC.Magic`) for bootstrapping compilation. Types, CString, Magic, and Prim are NOT compiled — their functions are defined in the RTS instead.

## Key Patterns

- The compiler uses GHC 9.6.x API imports with the `GHC.*` namespace (e.g., `GHC.Stg.Syntax`, `GHC.Core`, `GHC.Core.TyCon`, `GHC.Core.DataCon`, `GHC.Types.Var`). These are internal GHC modules, not the stable GHC API.
- `showGhc` (using `showPprUnsafe` from `GHC.Driver.Ppr`) is the primary way to render GHC types as strings throughout the codebase.
- STG types use the Trees That Grow pattern with pass-indexed types (`CgStgTopBinding` = `GenStgTopBinding 'CodeGen`). Case alts are records (`GenStgAlt{alt_con, alt_bndrs, alt_rhs}`) not tuples.
- For STG pretty-printing, use `pprStgTopBindings` from `GHC.Stg.Syntax` with `StgPprOpts` — direct `Outputable` instances are not available for STG pass-indexed types.
- Free variable tracking in code generation uses index-based lookup (`ifind` from `ilist` package) to map variable names to `__freeVars[i]` positions in generated closures.
- `Example.hs` is the test input file — it contains many commented-out test programs for different compilation scenarios (primitives, typeclasses, ADTs, lists, etc.).
- Each backend has its own `knownFunction` table mapping Haskell function names to runtime method calls. `stripModulePrefix` and `stripGhcSuffix` are shared utilities in `Compiler.hs`.
- `DotNet.hs` provides .NET interop API; `JS.hs` provides JS interop API — both use the same monadic pattern with NOINLINE stubs.
