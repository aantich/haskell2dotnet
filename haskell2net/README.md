# haskell2net

`haskell2net` is the production implementation of the Haskell to .NET
compiler.

The target architecture uses GHC for parsing, typechecking, Core, STG, package
interfaces, and Haskell language semantics. It lowers typed HsNet IR into
direct CIL, builds reusable target boot packages, provides statically typed CLR
interop, and can expose selected Haskell declarations as real CLR classes.

Stages 1 through 5 are implemented. The `haskell2net` executable uses the pinned
GHC 9.6.7 API to compile normal module graphs, then lowers each module into
validated, target-specific HsNet IR. Normal `hs-boot` cycles, GHC diagnostics,
exact unit-qualified symbols, interface exports, constructor layouts, and
PrimOp identities are preserved.

The compiler validates structured CIL and writes deterministic PE/CLI
assemblies directly through `System.Reflection.Metadata`. There is no generated
C#, `ilasm`, or reflection dispatch layer. `HsNet.Runtime.dll` now provides the
minimal managed closure ABI, including functions, partial applications,
updating thunks, constructors, primitive boxes, unboxed tuples, state tokens,
and two-phase recursive top-level initialization.

Separate packages now compile to reusable DLL, manifest, and `.hi` artifacts.
Cross-package calls use direct CLR metadata references, dependency ABI and
fingerprints are validated, and package initializers run in dependency order.
The project command discovers ordinary Cabal and Stack workspaces and compiles
local `build-depends` in topological order.

The current `Lexer`, `Parser`, and `Syntax` modules remain early experiments.
They are not used by the compiler executable and should not be expanded as a
replacement for GHC.

```bash
stack build
stack exec haskell2net -- build
stack exec haskell2net -- --dump-hsnet --output .hsnet Main.hs
stack exec haskell2net -- --output .hsnet --runtime-entry answer \
  --runtime-arg-int 40 --runtime-arg-int 2 --runtime-print-result \
  -i test/fixtures/phase4 test/fixtures/phase4/Phase4/Source.hs
stack test
```

The output directory includes `package.hsnet-ir`, the versioned package
manifest, the package DLL, a diagnostic CIL listing, the validated serializer
model, and a minimal source map. The temporary continuation still runs GHC's
native code generator after capture, but the .NET artifact comes from the
independent direct CIL backend.

See:

- [Production compiler design](../DESIGN.md)
- [Staged implementation plan](../IMPLEMENTATION-PLAN.md)
- [Current implementation documentation](DOCUMENTATION.md)
- [`ghc2net` prototype documentation](../ghc2net/DOCUMENTATION.md)
- [`ghc2net` reference and migration matrix](../ghc2net/REFERENCE-MATRIX.md)

The next milestone is the synthetic target `ghc-prim` package.
