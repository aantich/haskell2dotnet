# Haskell to .NET Staged Implementation Plan

Status: proposed execution order for the accepted design

This plan implements [DESIGN.md](DESIGN.md). It is organized around acceptance
gates rather than dates. A stage is complete only when its gate passes without
prototype fallbacks.

## 1. Execution Rules

The following rules apply to every stage:

1. Production work lands in `haskell2net`.
2. `ghc2net` is a reference and test source, not the production foundation.
3. Direct CIL is the only required generated-code backend.
4. No stage may introduce a function-name dispatch table as permanent ABI.
5. No unsupported operation may return `null`, a default value, or a
   self-recursive placeholder.
6. Runtime reflection is allowed only in explicitly dynamic APIs.
7. Every package-level feature is tested across two separately compiled
   assemblies.
8. Every compiler change updates relevant documentation.
9. Correct full artifacts precede linker trimming and optimization.
10. New architecture is copied from `ghc2net` only after its assumptions are
    made explicit and covered by tests.

## 2. Workstreams

The work is divided into five related workstreams:

| Workstream | Responsibility |
|------------|----------------|
| Frontend | GHC integration, Core/STG capture, names, interfaces |
| Backend | HsNet IR, structured CIL, PE/CLI emission, validation |
| Runtime | Closures, primops, IO, scheduler, exceptions, initialization |
| Packages | Artifacts, manifests, boot libraries, linker, Cabal integration |
| Managed interop | CLR imports, `DotNet`, delegates, tasks, CLR exports, UI |

Stages 1 through 6 form the shared critical path. After separate compilation
and primitive packages work, pure `base` bootstrapping and managed interop can
advance partly in parallel.

## 3. Stage Overview

| Stage | Result | Depends on |
|-------|--------|------------|
| 0 | Repository and architecture alignment | none |
| 1 | GHC module compilation and STG capture | 0 |
| 2 | Target ABI and validated HsNet IR | 1 |
| 3 | Structured CIL and binary assembly emission | 2 |
| 4 | Minimal Haskell runtime vertical slice | 3 |
| 5 | Real separate package compilation | 4 |
| 6 | Synthetic `ghc-prim` package | 5 |
| 7 | `ghc-bignum` and reusable pure `base` core | 6 |
| 8 | Static CLR import and direct managed calls | 5, 6 |
| 9 | Delegates, events, tasks, exceptions, and resources | 8 |
| 10 | Haskell-backed CLR classes and UI proof | 7, 9 |
| 11 | Runtime-complete `base`, concurrency, and FFI | 7, 9 |
| 12 | Linker, ecosystem integration, and production hardening | 10, 11 |

## 4. Stage 0: Repository and Architecture Alignment

Status: complete on 2026-08-03. The build and test baseline, capability
distinctions, and migration inventory are recorded in
[`ghc2net/REFERENCE-MATRIX.md`](ghc2net/REFERENCE-MATRIX.md).

### Objective

Make the project structure reflect the accepted direction before adding more
compiler behavior.

### Work

- Treat `DESIGN.md` as the architecture authority.
- Treat this file as the execution authority.
- Update `haskell2net/README.md` to identify it as the production compiler.
- Mark the custom `Lexer`, `Parser`, and `Syntax` modules as experiments rather
  than the production frontend.
- Add a top-level explanation of the two project roles.
- Capture current `ghc2net` demonstrations and failures as a reference matrix.
- Identify prototype tests worth migrating:
  - literals and arithmetic
  - constructors and cases
  - recursion and partial application
  - typeclass dictionaries
  - strings and `IO`
  - direct IL Hello World
  - basic Avalonia calls and callbacks
- Establish naming conventions for production modules:

```text
HsNet.Driver
HsNet.Frontend.GHC
HsNet.IR
HsNet.IR.Validate
HsNet.CIL
HsNet.CIL.Emit
HsNet.Package
HsNet.Linker
HsNet.Interop.Metadata
HsNet.Interop.Lower
```

### Acceptance gate

- The repository documentation names one production path.
- No document presents the custom parser, generated C#, reflection interop, or
  merged `base` compilation as the intended production architecture.
- Both Stack projects still build before implementation changes begin.

## 5. Stage 1: GHC Frontend and Module Capture

Status: complete on 2026-08-03. `haskell2net` now drives GHC 9.6.7 through
its normal module pipeline and captures optimized codegen STG through
`stgToCmmHook`. The Stage 1 fixture suite covers one and two-module graphs,
unit-qualified name collisions, an unmodified `hs-boot` cycle, and GHC source
diagnostics. GHC's native code generator remains a temporary pass-through
behind the capture hook; Stage 3 replaces that continuation with the direct
binary CIL backend.

### Objective

Compile ordinary Haskell modules through GHC's real pipeline while retaining
package and module identity.

### Work

- Add the pinned GHC API dependency to `haskell2net`.
- Replace the parser-only executable path with a GHC-driven compiler driver.
- Configure a target-independent frontend session for the first capture proof.
- Load a module graph through GHC.
- Compile modules through parsing, typechecking, desugaring, Core optimization,
  CorePrep, STG, and STG optimization.
- Capture each module independently instead of concatenating all STG bindings.
- Preserve:
  - `UnitId`
  - module identity
  - binder `Name`
  - source spans
  - TyCon and DataCon metadata
  - PrimOp identity
  - dependency edges
- Allow GHC to write matching `.hi` files through its normal pipeline.
- Use `hs-boot` normally in a two-module cycle test.
- Do not rewrite `{-# SOURCE #-}` imports.

### Tests

- Compile a one-module pure program and inspect captured STG.
- Compile a two-module program with qualified imports.
- Compile two packages containing the same module and occurrence names; prove
  their identities remain distinct.
- Compile an official `hs-boot` cycle.
- Verify diagnostics preserve source locations.

### Acceptance gate

Given a small Cabal-style module graph, `haskell2net` produces one captured
module artifact per source module and valid GHC interfaces without using the
custom parser or source-import rewriting.

## 6. Stage 2: Target ABI and HsNet IR

Status: complete on 2026-08-03. `haskell2net` now lowers each captured GHC
module into structured HsNet IR for the versioned `dotnet-cil64` ABI, validates
the resulting package, and writes deterministic diagnostic IR plus a versioned
JSON package manifest. The acceptance suite covers the required expression
forms, exact cross-unit symbols, all validator error classes, target-specific
`Char#` representation, and manifest schema/ABI rejection.

### Objective

Define the stable compiler contract before writing the production backend.

### Work

- Add a `DotNetCil64` target description.
- Specify primitive widths, endianness, character code-point handling, and managed
  reference policy.
- Version the HsNet ABI independently from the compiler version.
- Define structured identities:

```haskell
data HsSymbol = HsSymbol
  { symbolUnit      :: UnitId
  , symbolModule    :: ModuleName
  , symbolOcc       :: OccName
  , symbolNamespace :: NameSpace
  }
```

- Define package, module, declaration, closure, expression, case, primitive,
  initializer, external-reference, and CLR operation IR.
- Preserve PrimOps as an algebraic identity plus representation, never as a
  rendered name.
- Distinguish direct calls from generic `apply`.
- Represent unsupported nodes explicitly during development, then make the
  validator reject reachable occurrences.
- Add an IR pretty printer intended only for diagnostics and snapshots.
- Add IR validation for:
  - duplicate definitions
  - unresolved symbols
  - invalid constructor layouts
  - representation mismatches
  - invalid arity
  - invalid initialization references
  - unresolved CLR members
- Write the package-manifest schema and versioning rules.

### Tests

- Golden IR for literals, functions, closures, constructors, cases, recursive
  groups, partial application, and a class dictionary.
- Symbol collision tests across units and modules.
- Validator rejection tests with actionable source diagnostics.
- Manifest encode/decode and version rejection tests.

### Acceptance gate

Captured STG for the core test corpus lowers into validated HsNet IR without
symbol suffix stripping, module-prefix guessing, or backend-specific text.

## 7. Stage 3: Structured CIL and Binary Emission

Status: complete on 2026-08-03. `haskell2net` owns a structured CLI metadata
and CIL algebra, validates typed evaluation stacks and control-flow joins, and
uses a small `System.Reflection.Metadata` helper to serialize deterministic
PE/CLI images. Tests execute arithmetic, branches, locals, arrays, exception
handling, and direct `System.Console` calls on CoreCLR, inspect emitted
metadata, compare byte-identical builds, and reject malformed stacks. The
normal compiler command emits a package DLL with one metadata owner per
Haskell module. Stage 4 runtime lowering can fill those owners with compiled
closure semantics and the minimal Haskell runtime.

### Objective

Emit verifiable .NET assemblies without C# or Mono `ilasm`.

### Work

- Define structured CLI metadata types:
  - assembly and module definitions
  - TypeDef, TypeRef, TypeSpec
  - MethodDef, MemberRef, MethodSpec
  - fields, properties, events, interfaces, and attributes
  - signatures and generic parameters
- Define a CIL instruction algebra with labels, exception regions, typed locals,
  and declared stack effects.
- Build a control-flow and evaluation-stack validator.
- Implement deterministic metadata ordering.
- Implement one binary-emission path:
  - preferred first step: a small .NET helper using
    `System.Reflection.Metadata`
  - alternative: direct Haskell PE/CLI writer if equally testable
- Keep a textual `.il` renderer for debugging.
- Emit portable PDB or a minimal source map after basic assembly emission is
  stable.

### Tests

- Emit an assembly containing a static `Main` that returns normally.
- Emit arithmetic, branches, locals, arrays, exception regions, and direct
  calls to `System.Console`.
- Inspect output with metadata tools.
- Run the assembly on CoreCLR.
- Verify deterministic byte output for identical inputs.
- Make malformed-stack programs fail in the compiler validator.

### Acceptance gate

`haskell2net` emits and runs a binary DLL or EXE through direct structured CIL,
with no generated C#, textual assembler dependency, or runtime reflection.

## 8. Stage 4: Minimal Haskell Runtime Vertical Slice

Status: complete on 2026-08-03. `HsNet.Runtime.dll` now provides UI-free
managed closures, exact/partial/over-application, explicit free-variable
arrays, memoizing blackhole-detecting thunks, constructors, primitive boxes,
unboxed tuples, state tokens, and backpatchable top-level indirections. The
compiler lowers top-level HsNet functions, thunks, constructors, applications,
constructor/primitive cases, initial PrimOps, and a console intrinsic into
direct CIL with two-phase package initialization. Tests cover direct and
mutual recursion, higher-order/partial/over-application, lazy sharing,
recursive data and indirection cycles, primitive groups, and Hello World. A
real GHC-produced `Int#` function runs through STG, HsNet IR, direct CIL, and
CoreCLR. Nested local closure allocation remains an explicit lowering error
and expands with the runtime surface in later semantic coverage.

### Objective

Run representative Haskell semantics through the new IR and CIL backend.

### Work

- Create `HsNet.Runtime.dll` without UI framework references.
- Implement managed closure types for:
  - functions
  - partial applications
  - thunks
  - constructors
  - primitive boxes
  - unboxed tuple transport where required
  - top-level indirections
- Implement exact, partial, and over-application.
- Implement thunk evaluation and update.
- Implement recursive closure allocation and backpatching.
- Implement constructor cases and primitive cases.
- Implement two-phase top-level initialization.
- Add the first compiler-owned PrimOps:
  - integer arithmetic and comparison
  - basic word operations
  - character operations
  - basic floating-point operations
  - state-token transport
- Add a minimal runtime console operation for a vertical `IO` proof.
- Keep runtime source in C# initially, but compile it as a separate stable
  assembly.

### Tests

- Pure arithmetic and booleans.
- Algebraic data construction and pattern matching.
- Direct recursion and mutual recursion.
- Higher-order functions.
- Partial and over-application.
- Lazy sharing: a thunk executes once.
- Recursive data.
- Top-level cycles through indirections.
- Minimal `IO` Hello World.

### Acceptance gate

The new production pipeline runs the semantic core test suite and Hello World
without copying `ILGen.hs`, external stub tables, or IO overrides from
`ghc2net`.

## 9. Stage 5: Separate Package Compilation

Status: complete on 2026-08-03. The compiler emits reusable package DLLs,
schema-2 manifests, GHC interface artifacts, and direct cross-assembly metadata
references. Dependency fingerprints and ABI versions are checked before
lowering, package initializers run dependency-first and idempotently, and
debug/release artifacts are indexed in an HsNet package database. A derived GHC
package database lets downstream packages consume registered `.hi` files with
the dependency source absent. `haskell2net build` discovers normal Cabal or
Stack workspaces and drives the same package pipeline in local dependency
order. Full Cabal flag solving, exact project package globs, all component
kinds, and incremental scheduling remain Stage 12 hardening rather than part
of this first project entry point.

### Objective

Prove the package architecture before attempting boot libraries.

### Work

- Emit one DLL per Haskell package.
- Emit one generated CLR metadata owner per Haskell module.
- Write package manifests beside DLL and `.hi` artifacts.
- Resolve external Haskell references by structured symbol identity.
- Generate real AssemblyRef and MemberRef entries for package calls.
- Implement dependency fingerprint and ABI checking.
- Implement package initialization ordering.
- Add a target package database prototype.
- Make application compilation consume package interfaces and manifests only.
- Add separate debug and release artifact directories.
- Add basic Cabal project discovery using `cabal.project` and `.cabal` package
  descriptions; rely on Cabal for component and dependency semantics rather
  than inventing another project format.
- Add basic Stack project discovery using `stack.yaml` plus its referenced
  Cabal package descriptions.
- Provide a project build command that selects package components and target
  roots without requiring users to spell out source files, include paths,
  units, runtime entries, or output directories manually.
- Keep the project driver and package database interfaces compatible with the
  eventual `hsnet-ghc` and `hsnet-ghc-pkg` tools.

### Tests

Create packages:

```text
package-a: data type, pure function, typeclass instance, top-level thunk
package-b: imports package-a and calls every exported category
application: imports package-b only
```

Verify:

- package B compiles after package A source is made unavailable
- the application never reads package A or B source
- cross-package calls are direct metadata references
- constructor identity survives package boundaries
- class dictionaries survive package boundaries
- initialization is deterministic
- ABI mismatch is rejected before execution
- a Cabal project and a Stack project can invoke the same package pipeline
  without compiler-internal command-line flags

### Acceptance gate

A three-assembly application compiles and runs from interfaces, manifests, and
DLLs alone. The same package pipeline is reachable from normal Cabal and Stack
project descriptions. This gate is the prerequisite for all boot package
claims.

## 10. Stage 6: Synthetic `ghc-prim`

### Objective

Create the first target boot package and remove primitive symbol stubbing.

### Work

- Inventory reachable GHC 9.6.7 primitive types and PrimOps by identity.
- Define exact target representations for each supported primitive type.
- Produce target `ghc-prim` interfaces and package manifest.
- Implement primitive operations in CIL or `HsNet.Runtime` according to clear
  ownership rules.
- Separate compiler intrinsics from runtime service calls.
- Add arrays, mutable arrays, byte arrays, mutable byte arrays, mutvars, stable
  pointers, weak references, and address operations incrementally.
- Define capability flags for primitive groups not yet supported.
- Reject unsupported reachable operations at compile or link time.

### Tests

- Per-PrimOp unit tests including boundaries and overflow behavior.
- Representation tests for `Int#`, `Word#`, `Float#`, `Double#`, and `Char#`.
- Array and byte-array mutation tests.
- Pinned versus movable storage tests once address operations are enabled.
- Package tests proving `ghc-prim` is referenced, not copied into applications.

### Acceptance gate

Applications compile against a reusable target `ghc-prim` package with zero
hardcoded external primitive stubs in generated application assemblies.

## 11. Stage 7: `ghc-bignum` and Pure `base` Core

### Objective

Turn bootstrapping into ordinary target package compilation.

### Work

#### `ghc-bignum`

- Implement a target backend over `System.Numerics.BigInteger`.
- Compile the common Haskell portions of `ghc-bignum` normally.
- Preserve small-integer fast paths where their semantics are proven.
- Implement exact division, shifts, bit operations, serialization, and sign
  behavior.

#### Pure `base`

- Import upstream package sources for the pinned GHC version.
- Generate target headers from `DotNetCil64`.
- Use real Cabal package boundaries and normal `hs-boot` processing.
- Start with modules whose semantics are pure or use already implemented
  primitives.
- Add a versioned `.NET` overlay only where target behavior differs.
- Keep a machine-readable list of deferred runtime capabilities.
- Do not replace foreign imports with Core recursion or default results.

### Tests

- Large positive and negative integers.
- `Natural` underflow behavior.
- `Eq`, `Ord`, `Num`, `Integral`, `Bits`, lists, folds, `Maybe`, `Either`,
  tuples, `Show`, and representative `Read` behavior.
- Unicode string behavior including non-BMP characters.
- A package using the pure `base` core without source recompilation.

### Acceptance gate

`ghc-bignum.dll` and a reusable pure `base` package compile independently and
support a representative Prelude program. No ordinary bignum or base function
is implemented through a function-name map.

## 12. Stage 8: Static CLR Imports and Direct Calls

### Objective

Make ordinary .NET classes directly usable from typed Haskell `DotNet` code.

### Work

- Build `hsnet-import-dotnet` using metadata-only assembly inspection.
- Model full assembly identity and target framework.
- Import:
  - classes and interfaces
  - structs and enums
  - nested and generic types
  - constructors and overload sets
  - fields, properties, indexers, and methods
  - inheritance and interface implementation
  - nullability and selected attributes
- Generate typed Haskell modules plus CLR metadata sidecars.
- Define `Object t` as an opaque managed reference.
- Define `DotNet a` with no pure runner.
- Add generated canonical member functions.
- Optionally generate `HasField` instances for property and method sugar.
- Resolve all overloads while typed Core is available.
- Lower resolved operations into `ClrNew`, `ClrCall`, `ClrGet`, `ClrSet`, and
  cast nodes.
- Emit direct CIL member references.
- Implement exact primitive, string, enum, struct, nullable, and object
  boundary conversions.
- Add `DotNet.Dynamic` only after the static path works.

### Tests

- Construct and call a BCL class with overloaded constructors.
- Call static, instance, virtual, and interface methods.
- Get and set properties.
- Use a generic collection with a concrete type argument.
- Pass and return enums, structs, nullable values, and strings.
- Make an invalid member and invalid overload fail at Haskell compile time.
- Publish a trimmed test app and require no static-interop reflection warning.

### Acceptance gate

A Haskell program creates an Avalonia `Window`, sets typed properties, and
calls methods. Generated IL contains direct `newobj` and `callvirt` references
and contains no `Type.GetType`, `InvokeMember`, member-name strings, or
reflection lookup on the static path.

## 13. Stage 9: Delegates, Events, Tasks, Exceptions, and Resources

### Objective

Support the behavioral parts of the managed ecosystem safely.

### Work

#### Delegates and events

- Import exact delegate signatures.
- Generate direct delegate adapter methods and `ldftn` construction.
- Root Haskell closures for delegate lifetime.
- Return `Subscription` tokens from event attachment.
- Implement deterministic unsubscribe.
- Support custom delegates, not only `EventHandler<T>`.

#### Tasks

- Import `Task`, `Task<T>`, `ValueTask`, and cancellation tokens.
- Implement nonblocking `await` by scheduler continuation.
- Preserve cancellation and task exception semantics.
- Define fire-and-forget diagnostics and ownership rules.

#### Exceptions

- Map CLR exceptions into `DotNetException` with original objects retained.
- Map escaping Haskell exceptions into `HsNetException`.
- Preserve nested calls and rethrows.

#### Resources

- Generate `IDisposable` and `IAsyncDisposable` evidence.
- Implement `withDisposable`, async disposal, and ownership-safe helpers.

#### Runtime entry

- Support reentrant .NET-to-Haskell callbacks.
- Add synchronization-context and dispatcher integration.
- Define callback rooting and release behavior.

### Tests

- Subscribe and unsubscribe custom event delegates.
- Trigger nested callbacks during a Haskell-to-.NET call.
- Await success, failure, and cancellation without blocking the UI thread.
- Catch a CLR exception in Haskell and a Haskell exception in a .NET consumer.
- Verify deterministic disposal under success and exception paths.
- Detect callback and subscription leaks through weak-reference tests.

### Acceptance gate

An event-driven asynchronous .NET API can be consumed entirely through typed
Haskell `DotNet` code with correct callback, cancellation, exception, and
resource behavior.

## 14. Stage 10: Haskell-Backed CLR Classes and UI Proof

### Objective

Expose selected Haskell state and behavior as ordinary CLR APIs.

### Work

- Finalize a compile-time CLR export declaration syntax.
- Collect declarations from the typed module before Core optimization.
- Validate CLR names, signatures, accessibility, inheritance, interfaces,
  attributes, and generic constraints.
- Generate CLR facade classes containing managed Haskell state closures.
- Generate:
  - constructors
  - static and instance methods
  - properties and indexers
  - events
  - interface implementations
  - virtual methods and overrides
  - direct base calls
  - synchronous and asynchronous adapters
- Add boundary forcing policies for exported results.
- Add a restricted transparent DTO mode for strict first-order records.
- Generate source and stack maps for exceptions crossing exported methods.

### UI vertical slice

- Import Avalonia controls through static CLR metadata.
- Export a Haskell-backed view model implementing
  `INotifyPropertyChanged`.
- Expose a real property, command, event, and asynchronous method.
- Build an Avalonia XAML assembly that references the Haskell-produced DLL.
- Enable compiled bindings against the generated view-model type.
- Add one generated subclass or override to prove virtual dispatch.

### Cross-language tests

- A C# project constructs the generated class and calls every member kind.
- Reflection inspection confirms exact expected CLR metadata.
- Avalonia XAML compilation resolves generated properties at build time.
- A property change raised by Haskell updates the UI.
- A UI event enters Haskell and performs asynchronous .NET work.
- Pure Haskell logic used by the view model remains ordinary closure code.

### Acceptance gate

A real .NET consumer uses a Haskell-produced class without knowing about
HsNet closures, and an Avalonia application uses compiled bindings to a
Haskell-backed view model. No generated C# or hand-written proxy class is
required.

## 15. Stage 11: Runtime-Complete `base`, Concurrency, and FFI

### Objective

Complete the target runtime behavior required by production Haskell packages.

### Work

#### `base` target overlay

- Implement .NET-backed filesystem, console, encoding, environment, time,
  process, and networking foundations needed by `base`.
- Replace POSIX-specific modules with documented target modules.
- Complete Handle, buffering, text encoding, and exception behavior.

#### Concurrency

- Implement `forkIO`, thread identity, scheduling, `MVar`, masking, delay, and
  required event-manager behavior.
- Decide how Haskell scheduling maps to CLR threads and the thread pool.
- Integrate UI dispatch without making the core runtime UI-dependent.

#### FFI

- Preserve and lower supported `foreign import ccall` declarations to P/Invoke.
- Define safe versus unsafe call behavior.
- Support callbacks only where lifetime and threading semantics are explicit.
- Reject unsupported calling conventions and representations at link time.

#### Memory

- Complete pinned byte arrays, `Addr#`, `ForeignPtr`, weak references,
  finalizers, stable pointers, and `Storable` behavior.
- Use `SafeHandle` patterns for owned unmanaged resources where appropriate.

### Tests

- File and directory operations across target operating systems.
- UTF encodings and invalid-input behavior.
- Buffered and unbuffered Handle operations.
- Exception masking and bracket correctness.
- Real blocking and waking `MVar` behavior.
- Thousands of lightweight waits without thread starvation.
- P/Invoke with primitive, struct, string, and callback signatures.
- Weak-reference and finalizer behavior under forced collections.

### Acceptance gate

The target `base` package passes its defined conformance suite with no fake
foreign imports or hardcoded IO overrides. Representative existing Haskell
packages compile and run without target-specific source changes.

## 16. Stage 12: Linker, Ecosystem, and Production Hardening

### Objective

Turn the compiler and runtime into a distributable toolchain.

### Work

#### Linker

- Traverse package manifests from application and CLR export roots.
- Add package-level and optional method-level reachability.
- Preserve dynamic reflection roots explicitly.
- Deduplicate adapters and metadata references.
- Keep a full-link diagnostic mode for correctness comparisons.

#### Toolchain

- Provide `hsnet-ghc`, `hsnet-ghc-pkg`, `hsnet-link`, and
  `hsnet-import-dotnet` commands.
- Complete and harden the Cabal and Stack integrations introduced in Stage 5.
- Define package database installation and discovery.
- Package the compiler, runtime, boot libraries, importer, and verifier.
- Add deterministic build and cache behavior.

#### Diagnostics and debugging

- Emit portable PDB data or equivalent source maps.
- Map CLR stack traces to Haskell modules and source spans.
- Add IR and CIL dumps behind explicit compiler flags.
- Report ABI, package, target, and unsupported-feature errors precisely.

#### Production qualification

- Run CIL verification on every test assembly.
- Run trim analysis and selected NativeAOT tests.
- Test Windows, Linux, and macOS where the target framework allows.
- Add performance suites for allocation, thunk entry, application, exceptions,
  cross-package calls, CLR calls, callbacks, and tasks.
- Add compatibility tests with representative Hackage and NuGet packages.
- Establish supported GHC and .NET version policy.

### Acceptance gate

A clean machine can install the toolchain, build a multi-package Haskell
application using NuGet libraries and a Haskell-backed CLR class, run its tests,
and publish a verified trimmed .NET application from reproducible artifacts.

## 17. Parallelization After Stage 6

Once Stage 6 passes, work can divide safely:

| Track | Work |
|-------|------|
| Boot libraries | Stage 7 and the pure portions of Stage 11 |
| Managed interop | Stages 8 and 9 |
| Backend quality | debug maps, verifier, emitter hardening |
| Runtime | arrays, exceptions, scheduler foundations |

Stage 10 requires both the pure `base` surface needed by user code and the
managed callback machinery. Stage 12 requires all tracks to converge.

## 18. What to Reuse from `ghc2net`

Reuse behavior and tests selectively:

- STG application cases and edge-case tests
- constructor/case examples
- PrimOp inventory
- direct IL snippets as expected-code references
- runtime marshalling test cases
- Avalonia event scenarios
- package reachability examples

Do not copy as production architecture:

- `knownFunction` maps
- string-suffix symbol matching
- `ilExternalStubs`
- source-import rewriting
- `dsForeignsHook` fake bindings
- one-assembly global static fields
- runtime reflection member dispatch
- dynamically compiled event expressions
- hardcoded Avalonia runtime dependencies
- generated C# as an intermediate target
- merged base and application DCE

## 19. First Three Concrete Milestones

The immediate implementation sequence is:

### Milestone A: GHC capture

`haskell2net Main.hs --dump-hsnet` compiles through GHC and prints validated
per-module HsNet IR with structured symbol identities.

### Milestone B: direct binary CIL

The compiler emits a binary assembly through the structured emitter and runs a
small pure Haskell program plus minimal console output.

### Milestone C: package boundary

Package B compiles against package A after A's source is unavailable, and the
application uses direct cross-assembly references.

No `base` or broad interop work should be called production progress until
Milestone C passes.

## 20. Definition of Production Ready

The compiler is production ready only when all of these are true:

- direct binary CIL is the normal backend
- boot packages are reusable package artifacts
- applications do not compile boot-library source
- unsupported PrimOps and FFI calls are hard errors
- static CLR calls use exact metadata references
- callbacks, tasks, exceptions, and disposal are correct
- exported Haskell-backed CLR classes work from an external .NET project
- `base` conformance has no fake foreign bindings
- package and ABI mismatches are detected before runtime
- generated assemblies pass verification
- source-level diagnostics and stack traces are usable
- the package toolchain works from a clean installation
- trimming requirements are explicit
- tests cover cross-package and cross-language behavior
