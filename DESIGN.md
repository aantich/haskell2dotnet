# Haskell to .NET Production Compiler Design

Status: accepted architecture direction

This document is the authoritative design for the production Haskell to .NET
compiler in this repository. It combines the lessons from the `ghc2net`
prototype with the clean implementation direction for `haskell2net`.

The accompanying execution plan is in [IMPLEMENTATION-PLAN.md](IMPLEMENTATION-PLAN.md).

## 1. Executive Decision

The production compiler will use this pipeline:

```text
Haskell source
    -> pinned GHC frontend, typechecker, Core, and STG
    -> typed HsNet intermediate representation
    -> structured CIL and CLI metadata
    -> one .NET assembly per Haskell package
```

Direct CIL is the primary and release backend. Generated C# may remain as a
diagnostic aid, but it is not an implementation layer or a release target.
The JavaScript backend remains historical prototype work and is outside the
production compiler scope.

The compiler is a target-specific GHC cross compiler and package toolchain,
not a source-to-source translator. It will ship target boot packages,
including `ghc-prim`, `ghc-bignum`, and `base`, compiled for a defined .NET
ABI.

.NET libraries will be available through compiler-imported CLR metadata and
direct CIL calls. User code will not write C-style FFI declarations, member
name strings, reflection glue, or manual wrappers for ordinary managed APIs.

Selected Haskell declarations can be projected as real CLR classes, methods,
properties, events, interfaces, and delegates. Normal Haskell implementation
details remain in the Haskell runtime representation.

## 2. Repository Ownership

The two subprojects have deliberately different roles.

### 2.1 `ghc2net`: executable prototype and reference

`ghc2net` proves that GHC STG can be lowered into a managed closure runtime.
It contains useful experiments for:

- STG closure representation and application
- direct textual IL generation
- primitive operation coverage
- compiled `base` exploration
- Avalonia calls and callbacks
- whole-program reachability

It also contains architectural shortcuts that must not define the production
compiler: merged application and `base` compilation, string-based symbol
matching, fake FFI bindings, reflection-based CLR calls, monolithic output,
and hundreds of generated stubs.

`ghc2net` should be preserved as a behavioral oracle and a source of focused
tests. New production architecture belongs in `haskell2net` unless a change is
specifically needed to understand or extract prototype behavior.

### 2.2 `haskell2net`: production implementation

`haskell2net` is the clean production line. It should use the GHC API rather
than completing the in-tree Megaparsec Haskell parser.

Building a production Haskell parser, renamer, typechecker, desugarer, Core
optimizer, package interface system, extension implementation, and error
reporter would reproduce a large part of GHC and permanently lag the Haskell
ecosystem. The existing parser can remain an experiment or later support small
configuration languages, but it is not the compiler frontend.

## 3. Goals

The production compiler must:

1. Compile normal Haskell using GHC language and package semantics.
2. Preserve Haskell laziness, closures, algebraic data types, higher-order
   functions, typeclasses, exceptions, and `IO` behavior.
3. Emit verifiable direct CIL without passing generated programs through C#.
4. Build and reuse package assemblies instead of recompiling the world.
5. Bootstrap a real, target-specific `base` distribution.
6. Call ordinary managed .NET APIs statically and without runtime reflection.
7. Expose selected Haskell APIs as idiomatic CLR types.
8. Support UI frameworks, delegates, events, tasks, resources, and callbacks.
9. Fail at compile or link time for unsupported reachable behavior.
10. Provide deterministic artifacts and diagnostics suitable for production
    builds.

## 4. Non-Goals

The first production release will not:

- implement a new Haskell frontend
- preserve every Haskell type as an equivalent CLR type
- make arbitrary .NET calls appear pure
- make reflection the default interop mechanism
- support every unsafe CLR feature in the initial managed API
- use linker dead-code elimination to hide missing semantics
- require the runtime implementation itself to be handwritten in IL
- maintain C#, CIL, and JavaScript backends at equal priority

## 5. System Architecture

```text
                              Build-time inputs
                 +-------------------------------------+
                 | Haskell source | CLR assemblies     |
                 +--------+-------+----------+----------+
                          |                  |
                          v                  v
                 +----------------+   +-----------------+
                 | GHC frontend   |   | CLR metadata    |
                 | and package DB |   | importer        |
                 +--------+-------+   +--------+--------+
                          |                    |
                          | typed Core         | CLR import interfaces
                          v                    v
                 +-------------------------------------+
                 | Interop resolution and Core lowering|
                 +------------------+------------------+
                                    |
                                    v
                 +-------------------------------------+
                 | STG plus typed HsNet operations     |
                 +------------------+------------------+
                                    |
                                    v
                 +-------------------------------------+
                 | Package compiler and structured CIL |
                 +------------------+------------------+
                                    |
                     +--------------+---------------+
                     |                              |
                     v                              v
             +---------------+              +----------------+
             | Package DLL   |              | Package manifest|
             | and metadata  |              | and optional IR |
             +-------+-------+              +--------+-------+
                     |                               |
                     +---------------+---------------+
                                     v
                             +---------------+
                             | HsNet linker  |
                             +-------+-------+
                                     |
                                     v
                              application DLL
```

## 6. Frontend Strategy

### 6.1 Near-term frontend

The first implementation will pin GHC 9.6.7, matching the current Stack
resolver. It will use GHC's normal module compilation pipeline so that GHC
continues to own:

- parsing and layout
- name resolution
- type and kind checking
- language extensions
- desugaring and dictionary construction
- Core optimization
- `hs-boot` and `{-# SOURCE #-}` semantics
- `.hi` interface production
- package and unit identity

The prototype path can capture per-module STG through GHC hooks while allowing
the normal pipeline to produce matching interfaces. Native object files may be
discarded during this bridge phase.

### 6.2 Long-term frontend

After package compilation and boot packages are proven, the project should
move to a small pinned GHC cross-compiler fork with an explicit CIL target.
This is the maintainable destination because GHC backends and target platforms
are version-coupled. The fork should be narrowly scoped to target description,
backend handoff, target boot packages, and tool naming.

A later baseline upgrade should target a mature supported GHC release. It must
not be combined with the initial package and ABI proof.

### 6.3 Interop must be resolved before type erasure

Ordinary Haskell can lower through STG after GHC has erased most source types.
CLR overload resolution cannot. Exact CLR assembly, declaring type, generic
arguments, parameter types, calling kind, and return representation must be
resolved while typed Core information is available.

Resolved CLR operations become explicit typed HsNet nodes before normal
closure lowering. The backend must never rediscover a CLR method from a text
name at STG or code-generation time.

## 7. Target ABI

The initial target is `dotnet-cil64`:

- little-endian
- 64-bit `Int#` and `Word#`
- 32-bit `Float#`
- 64-bit `Double#`
- 32-bit Haskell character code-point representation for `Char#`
- managed object references tracked by the CLR GC
- explicit policy for `Addr#`, pinned storage, and unmanaged pointers
- ECMA-335 CLI metadata and CIL
- CLS-compatible exported APIs by default

Target headers and platform constants must be generated from this target
description. They must not be copied from the host macOS or native GHC
installation.

The ABI document and manifest version jointly define:

- closure and info-table layout
- function entry and application conventions
- constructor tags and field storage
- thunk state transitions
- exception crossing behavior
- top-level initialization protocol
- primitive value boxing
- string representation at package and CLR boundaries
- runtime assembly names and versions

An ABI change invalidates package artifacts explicitly.

## 8. HsNet Intermediate Representation

HsNet IR is the contract between GHC-specific lowering and .NET-specific code
generation. It must not contain unresolved GHC pretty-printed names.

### 8.1 Stable identities

Every external Haskell symbol is identified by:

```text
(UnitId, ModuleName, OccName, Namespace)
```

The compiler must not strip GHC suffixes, module prefixes, or compare symbols
by display strings. Wired-in entities use GHC `Name`, `TyCon`, `DataCon`, and
`PrimOp` identities during lowering.

### 8.2 IR layers

The IR should distinguish:

- package and module declarations
- closure objects and entry functions
- direct known calls and generic apply
- constructors, selectors, and case analysis
- primitive operations with typed representations
- top-level indirections and initialization
- Haskell external references
- resolved CLR operations
- exported CLR type declarations

Representative CLR operations include:

```text
ClrNew       ConstructorRef arguments
ClrCall      CallKind MethodRef receiver arguments
ClrGet       PropertyRef receiver
ClrSet       PropertyRef receiver value
ClrAddEvent  EventRef receiver delegate
ClrRemoveEvent EventRef receiver delegate
ClrCast      TypeRef value
ClrAwait     TaskType value
```

Unsupported reachable operations are errors. There is no `RAWSTG -> null`
fallback and no self-recursive placeholder for missing foreign behavior.

## 9. Package and Separate Compilation Model

Each Haskell package produces:

1. A .NET DLL containing that package's generated code.
2. GHC `.hi` interfaces used by the frontend.
3. An HsNet package manifest.
4. Optional per-module HsNet IR for link-time optimization.
5. Debug maps from Haskell source spans to generated methods.

The package manifest records:

- package and unit identity
- compiler and ABI versions
- source and dependency fingerprints
- exported Haskell symbols
- CLR type and member mappings
- constructor and selector metadata
- required primitive operations
- required runtime capabilities
- package dependencies and assembly references
- initialization entries
- unsupported or dynamic features used by the package

One .NET assembly per Haskell package is the default. One generated CLR type
per Haskell module provides a stable metadata owner for package-internal entry
methods and fields.

The toolchain will eventually provide target-prefixed compiler, package, and
build tools analogous to other GHC cross compilers:

```text
hsnet-ghc
hsnet-ghc-pkg
hsnet-hsc2hs
hsnet-link
hsnet-import-dotnet
```

Cabal should be the package ecosystem integration point. Stack may continue to
build the compiler itself.

## 10. Boot Package Strategy

Bootstrapping proceeds in a fixed dependency order.

### 10.1 `HsNet.Runtime.dll`

The runtime supplies closure evaluation, application, primitive storage,
exceptions, arrays, byte arrays, IO services, scheduler integration, managed
interop helpers, and package initialization.

Its source may remain C# initially and be compiled once as part of the
toolchain. Direct CIL means generated Haskell and package code targets CIL
directly; it does not require rewriting stable runtime helpers in IL.

Framework integrations such as Avalonia must be separate optional assemblies.
The core runtime must not reference a UI framework.

### 10.2 `ghc-prim`

`GHC.Prim` cannot be bootstrapped as ordinary Haskell because primitive types
and operations are compiler-defined. The target distribution provides a
synthetic `ghc-prim` package whose GHC interfaces and HsNet implementation
agree exactly.

PrimOps are selected by GHC `PrimOp` identity and target representation. Every
reachable PrimOp is implemented or rejected with a precise diagnostic.

### 10.3 `ghc-bignum`

Compile common `ghc-bignum` Haskell code against a target backend. The first
backend should use `System.Numerics.BigInteger` behind the small bignum backend
surface. A native pure-Haskell backend may follow after byte-array primitives
are complete.

This replaces the prototype's large list of bignum function-name stubs.

### 10.4 `base`

Compile upstream `base` with:

- normal package boundaries
- genuine `hs-boot` processing
- generated .NET target headers
- a small versioned `dotnet` source overlay
- target implementations for OS, IO, encoding, time, and FFI-facing modules

Foreign imports are preserved in compiler IR. Known target replacements lower
to .NET APIs or runtime operations. General C calls lower to P/Invoke where
supported. Unsupported calls are link errors, never fake Core bindings.

The success criterion is a reusable `base.dll` plus interfaces, not the number
of source modules that happen to reach STG in a merged application build.

### 10.5 Applications and ordinary packages

Applications compile only their own modules and reference boot-package
artifacts. An application build must never read or compile `base` source.

## 11. Runtime and Haskell Semantics

The CLR GC manages all normal Haskell closures and CLR objects. This permits
cycles across Haskell state and .NET objects without a second tracing collector
or stable-pointer leak, provided the implementation keeps all references in
managed fields.

The runtime must implement:

- updatable and non-updatable thunks
- black-hole or equivalent duplicate-entry protection
- exact and partial application
- over-application
- constructor and primitive values
- tail-call-safe execution strategy
- synchronous and asynchronous exceptions
- masking and cleanup semantics
- mutable arrays, byte arrays, references, and pinned storage
- weak references and finalization
- threads, `MVar`, and required scheduler behavior

### 11.1 Top-level initialization

A single global static constructor is not sufficient for cyclic Haskell module
graphs. Package initialization is two-phase:

1. Declaration allocates indirection cells for all top-level bindings.
2. Definition installs closures and their free-variable references.

Package initializers are dependency ordered and idempotent. Lazy module
initialization may be added later, but it must preserve the same cycle-safe
indirection semantics.

## 12. Direct CIL Backend

The compiler owns a structured CIL model containing:

- assemblies, modules, types, fields, and methods
- exact type and member references
- typed locals and parameters
- instructions and exception regions
- labels and control-flow blocks
- evaluation-stack effects
- custom attributes and debug metadata

Textual `.il` remains a readable dump format. It is not the long-term release
emitter.

The first binary emitter may be a small, versioned .NET helper built on
`System.Reflection.Metadata`, including `MetadataBuilder`,
`InstructionEncoder`, `MethodBodyStreamEncoder`, and `ManagedPEBuilder`. The
compiler communicates with it through a stable structured protocol. A native
Haskell PE/CLI writer can replace it later if doing so has clear value.

Every emitted assembly must pass structural inspection, CIL verification, and
execution tests. Stack-height checking should also happen inside the compiler
so errors retain Haskell and HsNet context.

## 13. Native .NET Interop

### 13.1 Purity boundary

The model has three rules:

1. Pure Haskell may manipulate opaque CLR references as values.
2. Pure Haskell cannot construct, inspect, mutate, invoke, cast, await, or
   subscribe through the CLR.
3. All observable CLR operations occur in the `DotNet` effect.

Conceptually:

```haskell
newtype DotNet a = DotNet (State# RealWorld -> (# State# RealWorld, a #))

runDotNet :: DotNet a -> IO a
```

The concrete implementation may reuse `IO` representation, but `DotNet` is a
distinct user-facing type and a stable compiler signal. There is no general
`runDotNetPure` operation. Even apparently harmless property getters and CLR
methods may mutate state, perform IO, initialize types, or throw exceptions.

Pure Haskell functions are freely callable from `DotNet` code. A transformer
stack can use `DotNet` as its base monad, and a `MonadDotNet` lifting class may
be provided for libraries.

### 13.2 Why not arrows as the primitive

Object construction and method sequencing frequently depend on earlier
results. A monad expresses that directly with ordinary `do` notation.

`Kleisli DotNet` already provides arrow composition for dataflow-oriented code.
An FRP layer with `Event`, `Behavior`, or `Signal` can be built above the
primitive API for UI composition. A free monad can describe a restricted,
inspectable UI DSL. Neither should constrain access to the general .NET API.

Algebraic-effect or tagless-final libraries can expose domain capabilities for
testing, but ultimately interpret into concrete `DotNet` actions.

### 13.3 CLR object references

```haskell
data Object (t :: ClrType)
```

`Object t` is opaque and lifted. Its type argument identifies imported CLR
metadata at compile time. At runtime it contains a CLR GC-tracked managed
reference, not an `Addr#` or unmanaged pointer.

The compiler may keep an unwrapped typed managed reference in a local variable
within a CLR operation sequence, but any value escaping into normal Haskell
storage uses the managed wrapper representation.

`Object t` is non-null by default. A nullable reference maps to
`Maybe (Object t)`. Upcasts proven by imported inheritance metadata are
representation-free. Downcasts and runtime type tests remain `DotNet`
operations under the strict purity rule.

### 13.4 CLR metadata importer

`hsnet-import-dotnet` reads assembly metadata without executing assembly code.
It produces a typed Haskell-facing interface and a compiler sidecar containing
exact CLR identities.

The importer records:

- assembly identity, version, culture, public key, and target framework
- classes, interfaces, structs, enums, delegates, and nested types
- generic parameters, constraints, and variance
- inheritance and implemented interfaces
- constructors and overloaded methods
- static, virtual, abstract, final, and interface dispatch
- properties, indexers, fields, and events
- delegate `Invoke` signatures
- parameter direction, optional values, and default values
- nullability and relevant custom attributes
- value-type layout and byref-like restrictions

Imported Haskell binders are linked to metadata handles by package identity,
not by runtime type or member strings.

### 13.5 User-facing API

The canonical API is generated typed functions:

```haskell
window <- Window.new
Window.setTitle window "Hello"
Button.onClick button $ \sender args -> handleClick sender args
Window.show window
```

Optional `OverloadedRecordDot` and `HasField` instances can provide property
and method sugar:

```haskell
window.title .= "Hello"
window.show
```

Generated functions remain available because .NET overload sets, generic
methods, and inherited members cannot always be expressed ergonomically by
record-dot inference.

The backend emits exact `newobj`, `call`, `callvirt`, `constrained.`, `box`,
`unbox.any`, `isinst`, and `castclass` instructions as required. Reflection is
not used on this static path.

### 13.6 Representation and marshalling

Common mappings are compiler-defined and statically checked:

| CLR type | Haskell-facing type |
|----------|---------------------|
| `System.Boolean` | `Bool` |
| `System.Int32` | `Int32` |
| `System.Int64` | `Int64` |
| `System.Single` | `Float` |
| `System.Double` | `Double` |
| `System.Char` | `Char` with checked UTF-16 conversion |
| `System.String` | explicit string mapping |
| nullable reference `T?` | `Maybe (Object T)` or mapped nullable value |
| class/interface `T` | `Object T` |
| enum `T` | generated Haskell enum wrapper |
| struct `T` | generated copied value wrapper or boxed `Object T` |

Haskell `Int` must not stand for both `Int32` and `Int64`. Haskell lazy lists
must not silently become mutable `List<T>`. Collection wrappers preserve CLR
identity and behavior; copying conversions are explicit.

Custom boundary mappings are expressed through checked adapters associated
with an import or export declaration. There is no heuristic marshalling based
on constructor tags.

### 13.7 Delegates and events

The compiler generates a delegate adapter matching the exact imported delegate
type. The adapter stores a managed reference to the Haskell closure and enters
the Haskell runtime when invoked.

Event subscription returns a `Subscription` value that retains the exact
delegate instance and can remove it deterministically:

```haskell
subscribe :: Event source handler -> handler -> DotNet Subscription
unsubscribe :: Subscription -> DotNet ()
```

This prevents accidental delegate collection and makes long-lived UI event
ownership visible. Weak-event integrations can be separate APIs.

### 13.8 Tasks and asynchronous code

`Task<T>` is a first-class imported CLR type. Awaiting must not block a .NET UI
thread or an HsNet worker:

```haskell
await :: Object (Task t) -> DotNet (FromClr t)
```

The runtime registers a continuation, suspends the Haskell computation, and
resumes it through the scheduler. Cancellation tokens and task exceptions are
preserved.

Exported asynchronous Haskell methods return `Task` or `Task<T>` through a
generated adapter and `TaskCompletionSource`, following the .NET Task-based
Asynchronous Pattern.

### 13.9 Exceptions

A .NET exception thrown by an imported operation becomes a Haskell-visible
`DotNetException` retaining the original managed exception. Catching and
rethrowing it must preserve the .NET stack and inner exception where possible.

A Haskell exception escaping an exported CLR method becomes an
`HsNetException`, unless it originated as a retained .NET exception that can be
re-thrown directly. No exception may unwind through an unmanaged or scheduler
boundary without an explicit adapter.

### 13.10 Threading and reentrancy

UI frameworks impose thread affinity. The runtime must record the relevant
dispatcher or synchronization context and provide explicit dispatch
operations. A future indexed `UI framework a` layer can enforce affinity more
strongly, but the base `DotNet` API must have correct runtime checks.

.NET may call a Haskell delegate while Haskell is already inside a .NET call.
The runtime therefore must support nested entry, scheduler handoff, exception
boundaries, and callback rooting. A global non-reentrant runtime lock is not
acceptable.

### 13.11 Resources

CLR GC reachability does not replace `IDisposable` ownership. The API provides
bracketed operations such as:

```haskell
withDisposable
  :: Implements t IDisposable
  => DotNet (Object t)
  -> (Object t -> DotNet a)
  -> DotNet a
```

`IAsyncDisposable` receives an asynchronous equivalent. Generated exported
classes implement the standard dispose pattern when their Haskell state owns
disposable resources.

### 13.12 Advanced and dynamic tiers

The managed static API covers ordinary classes, interfaces, structs, enums,
generics, properties, methods, events, delegates, tasks, and resources.

Advanced CLR features require explicit APIs:

- `ref`, `out`, and `in` parameters
- by-reference returns
- `Span<T>` and other ref structs
- unmanaged pointers and function pointers
- explicit-layout and volatile fields
- varargs and custom modifiers

Region-scoped, unlifted, or linear types should enforce the lifetimes of values
that cannot be boxed, stored in closures, or cross `await`.

A separate `DotNet.Dynamic` module may expose reflection and dynamic loading.
Its operations are effectful, slower, potentially incompatible with trimming
or NativeAOT, and visible in package manifests.

## 14. Exporting Haskell to the CLR

### 14.1 Explicit CLR surface declarations

Normal Haskell declarations do not automatically become CLR classes. A
compile-time declaration selects and describes the CLR surface:

```haskell
todoViewModelClass :: ClrClass TodoViewModel
todoViewModelClass =
  clrClass @"Demo.TodoViewModel" newTodoViewModel
    & property @"Title" getTitle setTitle
    & method @"AddTodo" addTodo
    & asyncMethod @"SaveAsync" save
    & event @"PropertyChanged" propertyChanged
    & implements @INotifyPropertyChanged
```

The exact surface syntax is not fixed by this document. The important semantic
decision is that it is a statically checked declaration collected from the
typed module before Core optimization and removed before STG generation. It is
not a runtime free monad and is not discovered by evaluating user code during
compilation.

The compiler validates that every constructor, method, property, event,
interface, base class, attribute, and visibility choice forms valid CLR
metadata.

### 14.2 Generated facade representation

The default generated CLR class is a facade over genuine Haskell state:

```text
.class public sealed Demo.TodoViewModel extends System.Object
       implements INotifyPropertyChanged
{
    .field private HsNet.Runtime.HClosure __state
    .method public specialname rtspecialname instance void .ctor()
    .property instance string Title()
    .method public instance void AddTodo(string title)
    .method public instance Task SaveAsync(CancellationToken token)
    .event PropertyChangedEventHandler PropertyChanged
}
```

Each member is a direct CIL adapter that:

1. ensures the HsNet runtime and package are initialized
2. converts CLR arguments into the declared Haskell representation
3. invokes a stable Haskell entry point
4. forces the result to the boundary's required evaluation depth
5. converts the result to the declared CLR representation
6. translates exceptions

Pure Haskell functions may back exported pure methods or static methods.
Effectful implementations return `DotNet` or `IO` as declared. The impurity is
at the CLR caller boundary, not smuggled into pure Haskell.

### 14.3 Why internals are not automatically 1:1

Haskell sums, lazy fields, infinite structures, higher-kinded types,
typeclasses, currying, closures, and erased polymorphism do not have direct CLS
equivalents. Automatically mapping every Haskell datatype to visible CLR fields
would either break Haskell semantics or produce unusable .NET APIs.

The production rule is:

- internal Haskell representation remains authentic Haskell
- selected external shape is exactly represented in CLR metadata
- boundary adapters are generated and type checked

A restricted transparent DTO mode may map strict first-order Haskell records
to ordinary CLR fields or auto-properties. This mode must reject lazy,
higher-order, existential, or unsupported fields rather than quietly wrapping
them.

### 14.4 Inheritance, interfaces, and overrides

An exported CLR class may:

- extend one imported CLR base class
- implement multiple imported interfaces
- define virtual, final, abstract, or override members where legal
- call base implementations directly
- declare CLR attributes and generic constraints

Generated override bodies enter named Haskell functions through direct
adapters. There is no reflection field containing an override callback and no
manually pre-created proxy class per framework type.

### 14.5 UI model

This design supports UI frameworks in two complementary ways:

1. Controls, windows, dispatchers, collections, and framework services are
   imported as statically typed CLR APIs.
2. Haskell-backed view models, commands, converters, controls, and application
   classes are emitted as real CLR types.

Real public properties, events, and interfaces allow XAML tooling and compiled
bindings to inspect the generated assembly. For Avalonia, generated view models
can implement `INotifyPropertyChanged`, expose `Task<T>` properties, and
participate in compiled bindings without reflection-only wrapper objects.

The initial UI build can use a small generated or user-authored .NET host
project that references the Haskell-produced assembly and runs the framework's
XAML build tasks. No generated C# source is required.

## 15. Linker and Reachability

Correct package DLLs come before aggressive tree shaking. A package must first
work when linked in full.

The HsNet linker later performs reachability from:

- application entry points
- exported CLR public members
- package initializers
- reflection roots declared by dynamic features
- callbacks and delegate adapters

It traverses package manifests and optional IR, then emits or retains only
reachable Haskell closure code where supported. CLR metadata references remain
ordinary assembly references.

Reflection-based dynamic access must declare preservation requirements. Static
interop needs no such broad rooting because every member is represented by a
direct metadata reference.

## 16. Diagnostics and Correctness

Compiler diagnostics must identify:

- the Haskell source span
- the resolved Haskell symbol or CLR member
- the package and ABI involved
- the unsupported runtime capability or representation
- the phase that rejected the operation

Required verification layers are:

1. HsNet IR validation.
2. CIL stack and control-flow validation.
3. PE and metadata inspection.
4. CLR IL verification where available.
5. runtime unit tests.
6. package conformance tests.
7. cross-language consumer tests.
8. end-to-end application tests.

No acceptance test may pass by relying on a fake foreign import, null fallback,
hardcoded application override, or unreachable broken path.

## 17. Production and AOT Considerations

Direct member references are the default because they are faster, statically
checkable, and compatible with trimming analysis. The compiler should publish
trim and AOT compatibility information in package manifests.

Runtime-generated code, `Expression.Compile`, arbitrary assembly loading, and
unbounded reflection are not permitted on the static interop path. Dynamic
packages must advertise those requirements so applications can reject them for
NativeAOT or restricted deployments.

The compiler should emit deterministic metadata ordering, stable symbol maps,
and reproducible package fingerprints.

## 18. Rejected Directions

### 18.1 Continue the merged `base` and application build

Rejected because it recompiles boot sources, hides package ABI problems, and
requires global string-based DCE and stubs.

### 18.2 Hand-write a small replacement `base`

Rejected as the production strategy because ecosystem compatibility would be
lost and the project would permanently maintain Haskell semantics already
owned by GHC libraries.

### 18.3 Complete the custom Haskell frontend first

Rejected because it multiplies the project's scope before the .NET runtime,
package model, and boot libraries have been proven.

### 18.4 Generate C# as the main backend

Rejected because C# cannot express all desired runtime and metadata control
without another compilation layer, and it obscures direct package and interop
semantics.

### 18.5 Reflection-first .NET access

Rejected because it loses compile-time checking, mishandles overloads and
generics, adds runtime failures, inhibits trimming and AOT, and produces poor
tooling integration.

### 18.6 Make the full .NET API pure through annotations

Rejected because CLR methods, constructors, and getters may throw, mutate,
allocate, initialize types, block, or perform IO. Purity claims for arbitrary
third-party metadata are not enforceable.

### 18.7 Use arrows or a free monad as the universal interop substrate

Rejected because arbitrary object-oriented APIs require value-dependent
sequencing and callbacks. These abstractions remain useful layers above the
concrete effect.

## 19. Open Decisions

These decisions are intentionally deferred until the relevant acceptance gate:

- final post-prototype GHC baseline
- binary emitter implemented in Haskell or through the .NET helper
- exact syntax of CLR export declarations
- exact `System.String` mapping for the initial `base`
- scheduler implementation and degree of green-thread support
- representation of byref-like CLR values
- packaging details for XAML resources and framework build tasks

They do not change the architecture described above.

## 20. External References

- [ECMA-335 Common Language Infrastructure](https://ecma-international.org/publications-and-standards/standards/ecma-335/)
- [GHC package model](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/packages.html)
- [GHC separate compilation](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/separate_compilation.html)
- [GHC primitive operations](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/primitives.html)
- [GHC WebAssembly cross compiler](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/wasm.html)
- [GHC JavaScript backend and target-specific libraries](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/javascript.html)
- [System.Reflection.Metadata compiler APIs](https://learn.microsoft.com/en-us/dotnet/api/system.reflection.metadata.ecma335.metadatabuilder)
- [.NET trimming guidance](https://learn.microsoft.com/en-us/dotnet/core/deploying/trimming/fixing-warnings)
- [.NET Task-based Asynchronous Pattern](https://learn.microsoft.com/en-us/dotnet/standard/asynchronous-programming-patterns/task-based-asynchronous-pattern-tap)
- [Avalonia compiled bindings](https://docs.avaloniaui.net/docs/data-binding/compiled-bindings)
