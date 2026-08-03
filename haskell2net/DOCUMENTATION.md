# haskell2net Implementation Documentation

Status: Stage 1 complete on 2026-08-03

`haskell2net` is the production compiler. The authoritative architecture is
[`../DESIGN.md`](../DESIGN.md), and the acceptance gates are in
[`../IMPLEMENTATION-PLAN.md`](../IMPLEMENTATION-PLAN.md).

## Current Pipeline

The executable uses GHC 9.6.7 as the frontend:

```text
Haskell source and hs-boot
  -> GHC dependency analysis
  -> parse, rename, typecheck, desugar
  -> Core optimization and CorePrep
  -> STG optimization
  -> per-module HsNet capture hook
  -> temporary GHC native-code continuation
```

`HsNet.Frontend.GHC` installs `stgToCmmHook` and records each source module
before delegating to GHC's normal `codeGen`. This keeps GHC responsible for
module ordering, recompilation semantics, diagnostics, `hs-boot`, interface
generation, and the exact STG passed to code generation.

The native-code continuation exists only to complete GHC's pipeline during the
frontend milestone. The production .NET target is direct structured CIL and
binary PE/CLI emission. Generated C# is not a backend.

## Capture Contract

Each `ModuleCapture` preserves:

- GHC `UnitId` and module name as a composite identity
- source path and source kind
- textual and `{-# SOURCE #-}` dependency edges
- top-level and local binder names, defining modules, source spans, and types
- data `TyCon` and `DataCon` names and source spans
- explicit STG operation identities, including `PrimOp`s
- the complete optimized codegen STG dump for inspection

With `--dump-hsnet`, captures are written below the output directory as:

```text
OUTPUT/UNIT_ID/Module/Name.hsnet
```

GHC writes `.hi`, `.hi-boot`, and temporary native object files to the same
output root. The `.hsnet` text format is a Stage 1 inspection artifact, not the
stable HsNet IR or package format; those are defined in Stage 2.

## Command Line

```bash
stack exec haskell2net -- [OPTIONS] TARGET.hs [TARGET.hs ...]
```

Options:

- `--dump-hsnet` writes capture artifacts.
- `--output DIR` selects the artifact directory; the default is `.hsnet`.
- `--unit-id ID` sets the GHC home-unit identity.
- `-i DIR` adds a source import path and may be repeated.
- `--help` prints usage.

The driver currently forces recompilation because Stage 1 has no persisted
binary capture cache. Incremental package artifacts belong to Stage 5.

## Tests

`stack test` runs integration fixtures through the installed GHC API:

1. One module, with `.hi`, binder, `TyCon`, `DataCon`, and explicit `PrimOp`
   capture checks.
2. A two-module graph with a preserved home-module dependency.
3. Two separately compiled units containing the same `Shared` module name.
4. A real cyclic graph resolved by `Cycle.B.hs-boot`, without source rewriting.
5. Invalid syntax, verifying GHC rejects it with the original source location.

The legacy `Lexer`, `Parser`, and `Syntax` modules remain isolated experiments.
The executable and Stage 1 tests do not use them.

## Next Stage

Stage 2 converts captured GHC structures into a versioned HsNet IR with
structured symbols and validation. `PrimOp` identities must become algebraic
values there rather than rendered strings, and the textual STG field must not
become a backend parsing interface.
