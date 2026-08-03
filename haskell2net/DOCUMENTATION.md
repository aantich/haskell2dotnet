# haskell2net Implementation Documentation

Status: Stage 5 complete on 2026-08-03

`haskell2net` is the production compiler. The authoritative architecture is
[`../DESIGN.md`](../DESIGN.md), and the acceptance gates are in
[`../IMPLEMENTATION-PLAN.md`](../IMPLEMENTATION-PLAN.md).

## Current Pipeline

```text
Cabal project or Stack workspace
  -> Cabal package/component discovery
  -> local package dependency order
Haskell source and hs-boot
  -> GHC dependency analysis
  -> parse, rename, typecheck, desugar
  -> Core optimization and CorePrep
  -> STG optimization
  -> per-module capture hook
  -> structured HsNet IR lowering
  -> package IR validation
  -> HsNet package manifest
  -> dependency ABI and fingerprint validation
  -> package CLI metadata lowering
  -> HsNet closure and expression lowering
  -> typed CIL control-flow validation
  -> deterministic binary PE/CLI emission
  -> HsNet.Runtime.dll
  -> package DLL, registered interfaces, and package database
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

For project builds, `HsNet.Project` parses `.cabal` files with Cabal 3.10,
orders local `build-depends`, and invokes the frontend once per package. A
derived GHC package database registers each completed package's unit, exposed
modules, ABI fingerprint, and interface directories. Downstream GHC sessions
therefore load dependency `.hi` files as package interfaces, not as home
modules or source files. Ambient Stack package environments are disabled for
these sessions so the declared project database is reproducible.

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

## Minimal Managed Runtime

`runtime/HsNet.Runtime` builds the stable, UI-free `HsNet.Runtime.dll`. It does
not reference Avalonia or any optional framework integration. Its ABI includes:

- function closures with explicit free-variable and argument arrays
- partial-application closures and exact, partial, and over-application
- synchronized updating thunks with blackhole detection and memoized failures
- tagged constructor closures and primitive integer, word, character, float,
  double, and string boxes
- unboxed-tuple transport and the singleton state token
- backpatchable top-level indirections
- compiler-owned primitive operations and minimal console output

`HsNet.CIL.RuntimeLower` emits one static closure slot and one direct entry
method per applicable HsNet declaration. Package initialization has two
phases: allocate every top-level indirection, then construct and backpatch all
functions, thunks, and constructors. Recursive and mutually recursive values
therefore refer to allocated closure identities, not text names or dispatch
tables.

The vertical lowerer currently supports top-level functions, thunks and
constructors; literals; direct and generic application; constructor creation;
signed-integer and character cases; constructor field binding; selected
integer, word, character, float, double, and state PrimOps; and the
`hsnet.printLine` runtime intrinsic. Nested local `let` and `let-no-escape`
closure allocation is rejected explicitly until generated environment
allocation is added. CLR expressions remain reserved for the managed interop
stages.

## Separate Package Compilation

`HsNet.Package.Build` emits one assembly and schema-2 manifest per Haskell
package. `HsNet.Package.Database` indexes absolute artifact paths by unit and
`DebugBuild` or `ReleaseBuild`. An artifact contains its DLL, manifest, GHC
interface directories, target/ABI identity, and public fingerprint.

External Haskell values remain structured `(unit, module, occurrence,
namespace)` symbols until runtime lowering. Manifest CLR mappings resolve those
symbols to public static closure fields. The CIL emitter writes actual
`AssemblyRef` and `MemberRef` rows; no string dispatch table or reflection
lookup is involved.

Every package exports an idempotent `HsNet.Program.Initialize`. Its initializer
calls direct dependency initializers before allocating and backpatching its own
top-level closures. The emitter distinguishes same-named members in different
assemblies when choosing definition versus member-reference tokens.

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

`package.hsnet-manifest.json` uses schema version 2 and records:

- compiler, ABI, target, and unit identity
- modules and GHC source fingerprints
- actual GHC exports
- package and dependency fingerprints
- constructor tags and field representations
- required PrimOps and runtime capabilities
- assembly identity, initializer identity, assembly references, and exported
  CLR closure mappings
- initializers, unsupported features, and dynamic-feature declarations

Decoding rejects unknown schema versions and incompatible ABI major versions.
Package builds also reject missing or changed dependency fingerprints, target
mismatches, and dependency ABI-major mismatches before CIL emission.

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
OUTPUT/HsNet.Runtime.dll                 # with --runtime-entry

PROJECT/.hsnet/artifacts/debug/UNIT_ID/...
PROJECT/.hsnet/artifacts/release/UNIT_ID/...
PROJECT/.hsnet/package-db.json
PROJECT/.hsnet/ghc-package-db/
```

The per-module `.hsnet` file is the Stage 1 STG inspection artifact.
`package.hsnet-ir` is a deterministic pretty rendering for diagnostics and
golden tests, not a serialized backend interface. Those two artifacts and the
manifest are enabled by `--dump-hsnet`; the DLL and CIL diagnostics are emitted
for every successful command. The JSON CIL model is a private transport to the
binary serializer, not a package ABI. Native `.o` output remains temporary.

Project package DLLs contain generated module owners, public closure slots,
direct entry methods, and an initializer. A package with an entry also contains
`Main`; `HsNet.Runtime.dll` and transitive local dependency DLLs are staged
beside it.

## Command Line

```bash
stack exec haskell2net -- build
stack exec haskell2net -- build PATH --debug --dump-hsnet
stack exec haskell2net -- [OPTIONS] TARGET.hs [TARGET.hs ...]
```

`build` searches upward for `stack.yaml`, `cabal.project`, or a `.cabal` file.
It parses package source directories, exposed and other modules, an optional
executable, and local `build-depends`; the default mode is release. Normal
executables infer `Main.main`. Until target `base` supplies the ordinary `IO`
entry convention, primitive vertical proofs may use optional package fields
`x-hsnet-entry`, `x-hsnet-arg-int`, and `x-hsnet-print-result`.

- `--debug` selects `.hsnet/artifacts/debug`.
- `--release` selects `.hsnet/artifacts/release` and is the default.
- `--dump-hsnet` retains diagnostic STG and HsNet IR artifacts.

The source-target options below remain useful compiler-development diagnostics;
normal users should use the project command.

- `--dump-hsnet` writes capture, IR, and manifest artifacts.
- `--output DIR` selects the artifact directory; the default is `.hsnet`.
- `--unit-id ID` sets the GHC home-unit identity.
- `-i DIR` adds a source import path and may be repeated.
- `--runtime-entry NAME` emits a runnable Phase 4 assembly rooted at the named
  HsNet binder. `Module.name` disambiguates duplicate occurrences.
- `--runtime-arg-int N` supplies a primitive 64-bit integer entry argument and
  may be repeated.
- `--runtime-print-result` enters and prints the result returned by the entry.
- `--help` prints usage.

For example, the Phase 4 GHC-source fixture runs as follows:

```bash
stack exec haskell2net -- \
  --output .hsnet \
  --unit-id phase4-demo \
  --runtime-entry answer \
  --runtime-arg-int 40 \
  --runtime-arg-int 2 \
  --runtime-print-result \
  -i test/fixtures/phase4 \
  test/fixtures/phase4/Phase4/Source.hs
dotnet .hsnet/phase4_demo.dll
```

The driver requires the .NET 10 SDK for the serializer and currently forces
recompilation because there is no persisted binary IR cache. Set
`HSNET_CIL_EMITTER_PROJECT` when the
serializer project is not reachable from the repository or subproject root;
`HSNET_RUNTIME_PROJECT` provides the equivalent override for the runtime.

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
11. Runtime contracts for captured environments, exact/partial/over-
    application, one-shot thunk update, recursive backpatching, primitive
    boxes and operations, unboxed tuples, and state-token transport.
12. An HsNet semantic executable covering arithmetic and primitive cases,
    algebraic construction and matching, direct and mutual recursion,
    higher-order calls, partial and over-application, shared thunks, recursive
    data, top-level cycles, and console output.
13. A real GHC-produced `Int#` function executing through the complete
    source-to-CoreCLR pipeline.
14. Three separately emitted A, B, and application assemblies, including
    source deletion, direct metadata references, constructors, dictionaries,
    deterministic initialization, ABI/fingerprint rejection, and execution.
15. Cabal and Stack discovery plus a three-package project build in local
    dependency order using registered interfaces; the final assembly executes
    on CoreCLR.

The legacy `Lexer`, `Parser`, and `Syntax` modules remain isolated experiments.
The executable and production tests do not use them.

## Current Limitations

- Nested local closure allocation for `let` and `let-no-escape` is not yet in
  the vertical lowerer; such programs receive a precise runtime-lowering error.
- The current entry bridge exposes primitive integer arguments rather than a
  general marshaling or `base`-level `IO` entry convention.
- Foreign calls become explicit unsupported nodes and fail validation.
- CLR operation types exist, but typed Core interop resolution begins later.
- GHC native object generation remains a temporary continuation.
- Project discovery currently flattens Cabal's default conditional
  configuration, supports at most one executable per package, recursively
  discovers local `.cabal` files, and does not build tests or benchmarks.
- Project builds conservatively recompile all selected packages; incremental
  fingerprint scheduling and exact Cabal/Stack package-list semantics are Stage
  12 work.

## Next Stage

Stage 6 builds a synthetic target `ghc-prim` package so primitive types and
operations come from reusable target interfaces and runtime capabilities rather
than the host boot package universe.
