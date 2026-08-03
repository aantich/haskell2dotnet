# ghc2net Prototype Reference Matrix

Baseline date: 2026-08-03

This matrix records what the `ghc2net` prototype demonstrates, what was
verified at the start of the production compiler work, and which evidence is
worth carrying into `haskell2net`.

It is not a production feature list. A source module reaching STG, a generated
assembly compiling, and a program executing with correct semantics are three
different levels of evidence.

## Baseline Verification

| Check | Result | Meaning |
|-------|--------|---------|
| `cd ghc2net && stack build` | Pass | The prototype compiler builds with GHC 9.6.7. |
| `cd haskell2net && stack build` | Pass | The production scaffold builds with GHC 9.6.7. |
| `cd ghc2net && stack test` | Pass | The Haskell suite currently checks 12 literal-escaping cases only. |
| `cd haskell2net && stack test` | Pass, placeholder | The test executable prints `Test suite not yet implemented`. |
| `cd ghc2net/rts/rts/rts.tests && dotnet test --no-restore` | 40 pass | Managed RTS unit tests pass on .NET 10.0. |

The RTS test build reports unresolved Avalonia assembly-version conflicts:
the tests reference 11.3.12 while the runtime output references 11.3.17. The
test runner selects 11.3.12 and still passes. Production runtime work must not
inherit this dependency coupling.

The shell end-to-end harness was inspected but not run for this baseline. It
mutates `Example.hs` and generated output, defaults to the C# backend, supports
JavaScript with `--js`, and does not exercise the direct IL build script.

## Capability Evidence

| Area | Current evidence | Confidence | Production implication |
|------|------------------|------------|------------------------|
| GHC frontend | `app/Main.hs` loads a module graph and lowers GHC 9.6.7 Core/STG. | Prototype implementation | Reuse the GHC API lessons, but capture modules and identities separately. |
| Literal lowering | `stack test` verifies C# and JS escaping cases. | Verified, narrow | Migrate source cases; replace expected generated C# with HsNet/CIL expectations. |
| Closure runtime | 13 NUnit tests cover evaluation, exact/partial/over-application, thunk memoization, black holes, free variables, constructors, and tuples. | Verified unit behavior | Port these semantics to the new runtime test suite. |
| Primitive operations | 15 NUnit tests cover a small arithmetic, comparison, enum-tag, sequencing, and string subset. | Verified unit behavior | Use as seed cases, not as proof of the 500-plus prototype methods. |
| Boundary conversion | 12 NUnit tests cover primitive, string, null, and object conversions. | Verified prototype behavior | Preserve round-trip scenarios while replacing heuristic marshalling. |
| Direct IL | Documentation records an end-to-end Hello World and arithmetic run through textual IL and Mono `ilasm`. | Documented demonstration | Keep the program and output as a vertical test; replace the emitter and assembler. |
| JavaScript | Documentation records Hello World execution. | Documented demonstration | Historical only; not a production workstream. |
| Generated C# | Generated base-heavy C# compiles, but the documented Hello World fails in IO/encoding semantics. | Known runtime failure | Do not use C# as an implementation layer. |
| Algebraic data | `test/cases/list.hs` and the multi-project corpus exercise constructors and pattern matching. | Source corpus, limited E2E gate | Migrate small deterministic cases before broad applications. |
| Recursion and higher-order code | RTS tests and MiniML sources cover recursion, closures, PAPs, and captured environments. | Mixed unit/source evidence | Split into focused Stage 4 semantic tests. |
| Typeclasses | `test-programs/04-collections` exercises class hierarchies, defaults, and constraints. | GHC typecheck corpus | Add focused dictionary tests before using the larger project. |
| Multi-module code | Ten projects contain 55 Haskell files with qualified imports and larger dependency graphs. | GHC typecheck corpus | Use selected graphs for Stage 1; they do not prove package separation. |
| `base` | Documentation records 177 of 178 modules reaching the merged compilation pipeline. | Compile-to-STG evidence | This is not a reusable or semantically conformant `base` package. |
| Package compilation | Application and patched `base` are merged, globally trimmed, and emitted together. | Missing | Stage 5 must establish the first real package boundary. |
| .NET calls | `DotNet.hs`, the StringBuilder shell case, and runtime tests use reflection and member strings. | Prototype path | Retain scenarios, replace the mechanism with imported metadata and direct CIL. |
| Avalonia | Documentation and example modules show controls, properties, events, and callbacks through the reflection runtime. | Demonstration, no automated E2E gate | Recreate as static import, delegate, and exported-view-model gates. |
| Concurrency | `MVar` and thread operations are stubs. | Missing | Requires real runtime and scheduler work in Stage 11. |
| Foreign calls | General foreign imports become self-recursive bindings; selected IO is overridden. | Semantically missing | Preserve calls in IR and implement or reject them. |
| Binary CIL emission | Text IL is assembled by Mono `ilasm`. | Missing | Stage 3 owns structured CIL and binary PE/CLI emission. |
| Incremental builds | Every application recompiles the merged source closure. | Missing | Package artifacts and fingerprints are required before optimization. |

## Migration Inventory

| Priority | Behavior | Prototype source | Destination gate |
|----------|----------|------------------|------------------|
| P0 | Integer literals and arithmetic | `test/cases/arithmetic.hs`, `PrimopsTests.cs` | Stage 2 IR and Stage 4 runtime |
| P0 | Constructors and case analysis | `test/cases/list.hs`, `StgTests.cs` | Stage 4 runtime |
| P0 | Exact, partial, and over-application | `StgTests.cs` | Stage 4 runtime |
| P0 | Thunk sharing and black-hole detection | `StgTests.cs` | Stage 4 runtime |
| P0 | Strings and state-token IO | `test/cases/hello.hs`, `io_chain.hs` | Stage 4 vertical slice |
| P0 | Multi-module identity | `test-programs/02-calculator` | Stage 1 frontend capture |
| P0 | Cross-unit name collisions | No adequate prototype test | Stage 1 new test |
| P0 | Separate package calls | No adequate prototype test | Stage 5 new test |
| P1 | Typeclass dictionaries | `test-programs/04-collections` | Stage 4 and Stage 5 |
| P1 | Recursive closures in data | `test-programs/08-miniml` | Stage 4 runtime |
| P1 | Primitive boundary behavior | `PrimopsTests.cs` | Stage 6 `ghc-prim` conformance |
| P1 | Direct IL Hello World | `Example.hs`, `output/build-il.sh` | Stage 3 and Stage 4 |
| P1 | Managed object round trips | `MarshalTests.cs`, `test/cases/interop.hs` | Stage 8 static CLR import |
| P1 | Avalonia properties and events | `Example.hs`, `Avalonia/Controls` | Stages 8 through 10 |
| P2 | Larger pure applications | `test-programs/05` through `10` | Stages 7, 11, and 12 |

## Explicit Non-Migration List

The following implementation mechanisms are evidence only and must not be
copied into the production compiler:

- `knownFunction` maps and rendered-name dispatch
- suffix stripping and fallback name guessing
- `ilExternalStubs`
- fake `dsForeignsHook` bindings
- rewriting `{-# SOURCE #-}` imports
- IO overrides that bypass `base`
- one generated assembly containing application and boot libraries
- global whole-program DCE as a correctness mechanism
- runtime reflection for known CLR members
- `Expression.Compile` delegate construction
- hardcoded Avalonia references in the core runtime
- C# source generation as the release pipeline
- textual IL plus Mono `ilasm` as the release emitter

## Baseline Commands

```bash
cd ghc2net && stack build
cd ghc2net && stack test
cd ghc2net/rts/rts/rts.tests && dotnet test --no-restore

cd haskell2net && stack build
cd haskell2net && stack test
```

The production suite should copy small source fixtures into `haskell2net`
rather than depending on paths inside `ghc2net`.
