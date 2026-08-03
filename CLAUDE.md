# CLAUDE.md

This is a monorepo with two Haskell projects:

## Subprojects

### `ghc2net/` — GHC-based Haskell-to-.NET & JS Prototype
The original compiler uses GHC as a frontend to compile Haskell through STG
into C#, textual IL, and JavaScript. It is retained as a behavioral reference,
not the production architecture. See `ghc2net/CLAUDE.md` for implementation
details and `ghc2net/REFERENCE-MATRIX.md` for the dated baseline.

### `haskell2net/` — Production Haskell-to-.NET Compiler
The production scaffold currently contains an experimental handwritten parser,
which Stage 1 replaces with the GHC frontend. The production backend targets
direct CIL. See `DESIGN.md` and `IMPLEMENTATION-PLAN.md`.

## Build

Each subproject is an independent Stack project. Build from its own directory:

```bash
cd ghc2net && stack build      # Build the GHC-based compiler
cd haskell2net && stack build  # Build the new compiler
```

## User Preferences
- **ALWAYS update `DOCUMENTATION.md`** after making code changes — keep it in sync with the codebase
