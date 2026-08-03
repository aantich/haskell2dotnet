# Historical .NET Interop Prototype

This file previously described the reflection-based `ghc2net` interop
prototype. That design used generated Haskell stubs, string member names,
runtime reflection, and generated C# as an optimization path.

Those mechanisms remain useful evidence, but they are not the production
architecture.

The authoritative design is now:

- [Production compiler design](../DESIGN.md)
- [Staged implementation plan](../IMPLEMENTATION-PLAN.md)

The production direction uses:

- the GHC frontend and package model
- direct CIL as the primary backend
- reusable target boot packages
- compiler-imported CLR metadata
- typed `DotNet` effects
- direct CLR member references
- generated CLR facades for selected Haskell declarations

See `DOCUMENTATION.md` for the current behavior and limitations of the
`ghc2net` prototype itself.
