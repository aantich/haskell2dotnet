# haskell2net

`haskell2net` is the production implementation of the Haskell to .NET
compiler.

The target architecture uses GHC for parsing, typechecking, Core, STG, package
interfaces, and Haskell language semantics. It lowers typed HsNet IR into
direct CIL, builds reusable target boot packages, provides statically typed CLR
interop, and can expose selected Haskell declarations as real CLR classes.

Stage 1 is implemented. The `haskell2net` executable now uses the pinned GHC
9.6.7 API to discover and compile normal module graphs, captures each source
module's optimized codegen STG and identity metadata, and lets GHC produce the
matching `.hi` files. Normal `hs-boot` cycles and GHC diagnostics are preserved.

The current `Lexer`, `Parser`, and `Syntax` modules remain early experiments.
They are not used by the compiler executable and should not be expanded as a
replacement for GHC.

```bash
stack build
stack exec haskell2net -- --dump-hsnet --output .hsnet Main.hs
stack test
```

This frontend milestone does not emit .NET yet. Its temporary continuation
runs GHC's native code generator after capture. The production backend defined
by the design is structured, binary CIL emission, not C# generation.

See:

- [Production compiler design](../DESIGN.md)
- [Staged implementation plan](../IMPLEMENTATION-PLAN.md)
- [Current implementation documentation](DOCUMENTATION.md)
- [`ghc2net` prototype documentation](../ghc2net/DOCUMENTATION.md)
- [`ghc2net` reference and migration matrix](../ghc2net/REFERENCE-MATRIX.md)

The next milestone is the target ABI and validated HsNet IR. The next major
architectural gate is compiling one package against another without access to
dependency source.
