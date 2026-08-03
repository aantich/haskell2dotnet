# AGENTS.md

This is a monorepo with two Haskell projects:

## Subprojects

### `ghc2net/` — GHC-based Haskell-to-.NET & JS Prototype
The original compiler uses GHC as a frontend to compile Haskell through STG
into C#, textual IL, and JavaScript. It is a behavioral reference rather than
the production architecture. See `ghc2net/DOCUMENTATION.md` and
`ghc2net/REFERENCE-MATRIX.md` for current details.

### `haskell2net/` — Production Haskell-to-.NET Compiler
Production compiler scaffold, using resolver lts-22.44 and GHC 9.6.7. The
current handwritten parser is experimental; Stage 1 replaces it with the GHC
frontend. Follow `DESIGN.md` and `IMPLEMENTATION-PLAN.md`.

## Build

Each subproject is an independent Stack project. Build from its own directory:

```bash
cd ghc2net && stack build      # Build the GHC-based compiler
cd haskell2net && stack build  # Build the new compiler
```

## User Preferences
- **ALWAYS update `DOCUMENTATION.md`** after making code changes — keep it in sync with the codebase
