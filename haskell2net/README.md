# haskell2net

`haskell2net` is the production implementation of the Haskell to .NET
compiler.

The target architecture uses GHC for parsing, typechecking, Core, STG, package
interfaces, and Haskell language semantics. It lowers typed HsNet IR into
direct CIL, builds reusable target boot packages, provides statically typed CLR
interop, and can expose selected Haskell declarations as real CLR classes.

The current `Lexer`, `Parser`, and `Syntax` modules are early experiments. They
are not the production frontend and should not be expanded as a replacement
for GHC.

See:

- [Production compiler design](../DESIGN.md)
- [Staged implementation plan](../IMPLEMENTATION-PLAN.md)
- [`ghc2net` prototype documentation](../ghc2net/DOCUMENTATION.md)
- [`ghc2net` reference and migration matrix](../ghc2net/REFERENCE-MATRIX.md)

The first implementation milestone is per-module GHC compilation and
validated HsNet IR capture. The first architectural gate is compiling one
package against another without access to dependency source.
