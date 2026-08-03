# haskell2net Implementation Documentation

Status: Stage 3 complete on 2026-08-03

`haskell2net` is the production compiler. The authoritative architecture is
[`../DESIGN.md`](../DESIGN.md), and the acceptance gates are in
[`../IMPLEMENTATION-PLAN.md`](../IMPLEMENTATION-PLAN.md).

## Current Pipeline

```text
Haskell source and hs-boot
  -> GHC dependency analysis
  -> parse, rename, typecheck, desugar
  -> Core optimization and CorePrep
  -> STG optimization
  -> per-module capture hook
  -> structured HsNet IR lowering
  -> package IR validation
  -> HsNet package manifest
  -> package CLI metadata lowering
  -> typed CIL control-flow validation
  -> deterministic binary PE/CLI emission
  -> temporary GHC native-code continuation
```

`HsNet.Frontend.GHC` installs `stgToCmmHook`, captures the exact optimized STG
given to code generation, and delegates to GHC's normal `codeGen`. GHC remains
responsible for module ordering, diagnostics, `hs-boot`, and `.hi` interfaces.

`HsNet.IR.Lower` converts the in-memory GHC structures directly into HsNet IR.
No compiler phase parses the diagnostic `.hsnet` or `.hsnet-ir` text.

The native-code continuation still completes GHC's host pipeline while target
boot packages are absent. It does not produce the .NET artifact. The
production target is the independent structured CIL path, and generated C# is
not a backend.

## Structured CIL Backend

`HsNet.CIL` defines assembly, type, field, method, property, event, interface,
generic-signature, local, exception-region, and instruction data. Labels and
member references remain structured until binary encoding.

`HsNet.CIL.Validate` builds method control flow from labels, seeds catch and
finally handlers, propagates typed evaluation stacks, computes `maxstack`, and
rejects unknown labels, bad local or argument indexes, underflow, incompatible
operands, invalid returns, mismatched joins, and malformed exception ranges.

`HsNet.CIL.Emit` validates before writing anything executable. It sends the
validated model to `tools/HsNet.CilEmitter`, a small .NET 10 serializer built
only on `System.Reflection.Metadata`. The helper writes metadata tables,
method bodies, signatures, locals, branches, exception regions, and PE headers
directly. It does not generate C#, invoke `ilasm`, or discover calls through
runtime reflection. Metadata rows, the module identity, and the PE content ID
are deterministic.

`HsNet.CIL.Pretty` emits a diagnostic textual listing. A JSON source map records
instruction-to-source entries until portable PDB generation is justified.

## Target ABI

`HsNet.Target.dotNetCil64` defines ABI version 1.0 independently from the
compiler version:

- little-endian ECMA-335 CIL and metadata
- 64-bit `Int#`, `Word#`, and `Addr#`
- 32-bit `Float#` and 64-bit `Double#`
- 32-bit Unicode code-point representation for `Char#`
- CLR garbage-collected managed references
- explicit pinned or unmanaged handling for address operations
- CLS-compatible exported APIs by default

Representation lowering is target-driven. In particular, `Char#` is forced to
the declared 32-bit representation instead of inheriting GHC's host
`WordRep`.

## IR Contract

`HsNet.IR` defines packages, modules, data declarations, constructor layouts,
closure groups, expressions, cases, initializers, external references, and CLR
operations. Haskell symbols are structured as:

```text
(HsUnitId, HsModuleName, HsOccName, HsNamespace)
```

Local binders receive deterministic module-local indexes. There is no suffix
stripping, module-prefix guessing, or rendered-name lookup.

The expression algebra distinguishes exact `DirectCall` from generic `Apply`.
It includes literals, constructors, PrimOps, external calls, cases, recursive
and nonrecursive bindings, CLR operations, and explicit unsupported nodes.

A `PrimOpKey` uses GHC's numeric algebraic identity and carries target argument
and result representations. Its rendered name is diagnostic information only.
Primitive external calls preserve their GHC unit and raw label.

GHC interface metadata enriches codegen STG with actual exports and exported
`TyCon`/`DataCon` metadata, including newtypes and class dictionaries.

## Validation

`HsNet.IR.Validate` rejects:

- duplicate definitions
- unresolved Haskell symbols and exports
- duplicate, nonpositive, or unsupported constructor layouts
- target representation mismatches
- closure, direct-call, and PrimOp arity mismatches
- invalid initializer references
- unresolved CLR types or members
- explicit unsupported operations

Diagnostics include the phase, module, symbol, source span, error class, and
message. Stage 2 conservatively validates the full emitted package;
reachability-sensitive rejection belongs to the later package linker.

## Package Manifest

`package.hsnet-manifest.json` uses schema version 1 and records:

- compiler, ABI, target, and unit identity
- modules and GHC source fingerprints
- actual GHC exports
- dependency units and dependency-fingerprint schema slots
- constructor tags and field representations
- required PrimOps and runtime capabilities
- assembly references and CLR mapping schema slots
- initializers, unsupported features, and dynamic-feature declarations

Decoding rejects unknown schema versions and incompatible ABI major versions.
Dependency fingerprints, CLR mappings, and assembly references are populated
by their later package and interop stages; their fields are already versioned.

## Output Artifacts

The compiler writes:

```text
OUTPUT/UNIT_ID/Module/Name.hsnet
OUTPUT/package.hsnet-ir
OUTPUT/package.hsnet-manifest.json
OUTPUT/Module/Name.hi
OUTPUT/Module/Name.o
OUTPUT/UNIT_ID.dll
OUTPUT/UNIT_ID.dll.hsnet-cil.json
OUTPUT/UNIT_ID.dll.il.txt
OUTPUT/UNIT_ID.dll.hsnet-map.json
```

The per-module `.hsnet` file is the Stage 1 STG inspection artifact.
`package.hsnet-ir` is a deterministic pretty rendering for diagnostics and
golden tests, not a serialized backend interface. Those two artifacts and the
manifest are enabled by `--dump-hsnet`; the DLL and CIL diagnostics are emitted
for every successful command. The JSON CIL model is a private transport to the
binary serializer, not a package ABI. Native `.o` output remains temporary.

The Stage 3 package DLL contains a generated metadata owner for each Haskell
module. It intentionally contains no placeholder closure methods. Compiling
HsNet expressions into executable closure bodies requires the Phase 4 runtime.
The backend itself is independently exercised with runnable CIL assemblies.

## Command Line

```bash
stack exec haskell2net -- [OPTIONS] TARGET.hs [TARGET.hs ...]
```

- `--dump-hsnet` writes capture, IR, and manifest artifacts.
- `--output DIR` selects the artifact directory; the default is `.hsnet`.
- `--unit-id ID` sets the GHC home-unit identity.
- `-i DIR` adds a source import path and may be repeated.
- `--help` prints usage.

The driver requires the .NET 10 SDK for the serializer and currently forces
recompilation because there is no persisted binary IR cache. Incremental
package artifacts belong to Stage 5. Set `HSNET_CIL_EMITTER_PROJECT` when the
serializer project is not reachable from the repository or subproject root.

## Tests

`stack test` runs integration fixtures through GHC and HsNet:

1. One and two-module compilation with `.hi`, capture, IR, and manifest output.
2. Exact cross-unit identities for two units exporting the same symbol.
3. A real cyclic graph resolved by `hs-boot`, without source rewriting.
4. GHC source diagnostics for invalid syntax.
5. The full `dotnet-cil64` target and independent ABI version.
6. Golden IR for literals, closures, calls, partial application, constructors,
   cases, recursion, dictionaries, PrimOps, and 32-bit `Char#`.
7. Rejection coverage for every Stage 2 validator error class.
8. Manifest round trips plus schema-version and ABI-major rejection.
9. CIL stack-type rejection before serialization.
10. Direct PE/CLI emission covering arithmetic, branches, locals, arrays,
    exception regions, and `System.Console`; metadata inspection, CoreCLR
    execution, source-map output, and byte determinism.

The legacy `Lexer`, `Parser`, and `Syntax` modules remain isolated experiments.
The executable and production tests do not use them.

## Current Limitations

- HsNet closure bodies are not lowered to CIL until the Phase 4 runtime exists;
  normal compiler DLLs currently expose module metadata owners only.
- Foreign calls become explicit unsupported nodes and fail validation.
- CLR operation types exist, but typed Core interop resolution begins later.
- Dependency fingerprints are not populated until Stage 5 package artifacts.
- GHC native object generation remains a temporary continuation.

## Next Stage

Stage 4 creates `HsNet.Runtime.dll` and lowers representative HsNet closure
semantics into the direct CIL backend: exact/partial/over-application, thunks,
constructors and cases, recursion, initialization, initial PrimOps, and a
minimal `IO` console proof.
