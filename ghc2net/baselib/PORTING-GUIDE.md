# Porting GHC Base Library to hsdotnet: Step-by-Step Guide

This document describes the EXACT process used to compile GHC 9.6.7's `base` library
(177 of 178 modules) through the hsdotnet compiler (GHC frontend -> STG -> C#/IL/JS).
Use this as a blueprint when upgrading to newer GHC versions.

## Overview

**Problem:** hsdotnet uses GHC as a frontend but generates C#/IL/JS instead of native code.
To compile real Haskell programs (that import Prelude), we need the entire `base` library
compiled through our pipeline. GHC's base library contains ~170 modules with CPP macros,
foreign imports, circular `{-# SOURCE #-}` imports, and polykind types.

**Solution:** Three compiler infrastructure layers + minimal source edits + stub modules.

**Result:** 177/178 modules compile (178th is the user's Main), 0 panics, Prelude works.

---

## Phase 1: Copy GHC Base Sources

### Where to find them

GHC does NOT install base library source files. You must get them from:
- GHC source tarball: `https://downloads.haskell.org/ghc/<version>/`
- Path inside tarball: `libraries/base/`
- OR from the GHC git repo: `https://gitlab.haskell.org/ghc/ghc/-/tree/ghc-<version>/libraries/base`

### What to copy

Copy `.hs` files to `baselib/src/` preserving the module hierarchy:
```
baselib/src/
  GHC/Base.hs, GHC/Show.hs, GHC/Num.hs, GHC/Real.hs, GHC/Enum.hs, ...
  Data/Maybe.hs, Data/Either.hs, Data/Char.hs, ...
  Control/Monad.hs, Control/Exception.hs, ...
  Foreign/Ptr.hs, Foreign/Storable.hs, ...
  System/IO.hs, System/IO/Error.hs, ...
  Prelude.hs
```

### What NOT to copy (defined in ghc-prim, not base)
- `GHC.Types` - defined in ghc-prim package
- `GHC.Prim` - defined in ghc-prim package
- `GHC.Magic` - defined in ghc-prim package

### .hsc files
Some modules are `.hsc` files (C-preprocessed Haskell). These CANNOT be compiled
directly. You must create `.hs` stubs for them instead (see Phase 5).

Known `.hsc` files in base:
- `GHC/Fingerprint.hsc` -> needs stub
- `System/Posix/Types.hs` (generated from .hsc, but .hs version exists)
- Various platform-specific modules

### Boot files
Copy all `.hs-boot` files too — they define module interfaces for circular dependencies.

---

## Phase 2: Compiler Infrastructure (3 Layers)

These are changes to `app/Main.hs` and new files in `src/`.

### Layer 1: CPP Include Paths

**File:** `app/Main.hs`

Base library modules use `#include "MachDeps.h"`, `#include "HsBaseConfig.h"`, etc.
You must tell GHC where to find these headers:

```haskell
let rtsInclude  = libdir ++ "/aarch64-osx-ghc-9.6.7/rts-1.0.2/include"
    baseInclude = libdir ++ "/aarch64-osx-ghc-9.6.7/base-4.18.3.0/include"
let ghcFlags =
      [ noLoc "-optP", noLoc ("-I" ++ rtsInclude)
      , noLoc "-optP", noLoc ("-I" ++ baseInclude)
      , noLoc "-optP", noLoc "-Ibaselib/include"
      , noLoc "-optP", noLoc "-Wno-macro-redefined"
      -- Essential defines for modules that use CPP without #include
      , noLoc "-optP", noLoc "-DWORD_SIZE_IN_BITS=64"
      , noLoc "-optP", noLoc "-DSIZEOF_HSWORD=8"
      , noLoc "-optP", noLoc "-DSIZEOF_HSINT=8"
      , noLoc "-optP", noLoc "-DSIZEOF_HSPTR=8"
      , noLoc "-optP", noLoc "-DMIN_VERSION_base(a,b,c)=1"
      -- Package setup: our home package IS base
      , noLoc "-hide-all-packages"
      , noLoc "-package", noLoc "ghc-prim"
      , noLoc "-package", noLoc "ghc-bignum"
      , noLoc "-this-unit-id", noLoc "base"
      , noLoc "-O0", noLoc "-v1"
      ]
```

**Key:** The include paths change with each GHC version. Update the version numbers.

Also add import paths:
```haskell
let dflags' = dflags3 { importPaths = importPaths dflags3 ++ ["baselib/src"] ++ extraImportDirs }
```

### Layer 2: Foreign Import Hook (dsForeignsHook)

**File:** `app/Main.hs`

Replace ALL `foreign import` declarations with self-recursive NOINLINE stubs:

```haskell
stubForeignImports :: [LForeignDecl GhcTc] -> DsM (ForeignStubs, OrdList (Var, Expr Var))
stubForeignImports decls = return (NoStubs, toOL binds)
  where
    binds = [ (id, Var id) | L _ (ForeignImport { fd_name = L _ id }) <- decls ]
```

Register the hook:
```haskell
let hooks1 = hooks0 { dsForeignsHook = Just stubForeignImports }
```

**Why:** Base modules contain `foreign import ccall` for system functions (memcpy, iconv,
flock, etc.). These can't compile to our backends. The self-recursive pattern `f = f`
creates a NOINLINE stub that the backend's `knownFunction` table can dispatch.

### Layer 3: Source Plugin (BasePlugin)

**File:** `src/BasePlugin.hs` (NEW)

Converts `{-# SOURCE #-}` imports to regular imports at parse time:

```haskell
baseSourcePlugin :: Plugin
baseSourcePlugin = defaultPlugin { parsedResultAction = sanitizeImports }

sanitizeImports _ _modSum result = do
    let HsParsedModule (L loc hsmod) srcFiles = parsedResultModule result
    let hsmod' = hsmod { hsmodImports = map deSourceImport (hsmodImports hsmod) }
    return result { parsedResultModule = HsParsedModule (L loc hsmod') srcFiles }

deSourceImport (L loc idecl) = L loc (idecl { ideclSource = NotBoot })
```

Register as static plugin:
```haskell
let ourStaticPlugin = StaticPlugin (PluginWithArgs baseSourcePlugin [])
    plugins1 = plugins0 { staticPlugins = ourStaticPlugin : staticPlugins plugins0 }
```

**Why:** SOURCE imports trigger a "re-hydration panic" in the GHC API when used with
our compilation pipeline. The panic occurs during the CodeGen pass when GHC tries to
re-check boot file interfaces. Converting SOURCE to regular imports at parse time
avoids this entirely. GHC resolves module order correctly because it still reads the
.hs-boot files for the module graph.

---

## Phase 3: CPP Header Stubs

Create `baselib/include/` with headers that base modules need:

### CTypes.h
Provides macros used by `Foreign.C.Types`:
- `ARITHMETIC_TYPE(T, THE_CTYPE, B)` — defines newtype + instances for numeric C types
- `INTEGRAL_TYPE(...)`, `FLOATING_TYPE(...)`, `OPAQUE_TYPE(...)` — variants

Get the real content from GHC's `libraries/base/include/CTypes.h`.

### ieee-flpt.h
Provides IEEE floating-point constants for `GHC.Float`:
```c
#define IEEE_FLOATING_POINT 1
#define FLT_RADIX 2
#define FLT_MANT_DIG 24
/* ... etc ... */
```

---

## Phase 4: Source Edits to Base Modules

### Critical Edit 1: GHC.Base.hs — Break the Semigroup Cycle

**Problem:** `GHC.Base` SOURCE-imports `Data.Semigroup.Internal` for `stimesDefault`,
`stimesIdempotentMonoid`, etc. But `Data.Semigroup.Internal` imports `GHC.Base`.
Even with our SOURCE→regular plugin, this creates issues because the stimes functions
are defined in Data.Semigroup.Internal but used in GHC.Base's Semigroup instances.

**Fix:** Remove the SOURCE import and add NOINLINE stub implementations directly in GHC.Base:

```haskell
-- In GHC.Base.hs, REMOVE this line:
-- import {-# SOURCE #-} Data.Semigroup.Internal (stimesDefault, ...)

-- ADD these stubs instead:
{-# NOINLINE stimesDefault #-}
stimesDefault :: (Integral b, Semigroup a) => b -> a -> a
stimesDefault _ x = x

{-# NOINLINE stimesIdempotentMonoid #-}
stimesIdempotentMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesIdempotentMonoid _ x = x

{-# NOINLINE stimesMaybe #-}
stimesMaybe :: (Integral b, Semigroup a) => b -> Maybe a -> Maybe a
stimesMaybe _ x = x

{-# NOINLINE stimesList #-}
stimesList :: Integral b => b -> [a] -> [a]
stimesList _ x = x
```

### Critical Edit 2: Data.Semigroup.Internal.hs — Hide GHC.Base stubs

**Problem:** After Edit 1, both GHC.Base and Data.Semigroup.Internal define
`stimesIdempotentMonoid` and `stimesDefault`. This causes "Ambiguous occurrence" errors.

**Fix:** Hide the stubs from the GHC.Base import:

```haskell
-- CHANGE:
import GHC.Base hiding (Any)
-- TO:
import GHC.Base hiding (Any, stimesIdempotentMonoid, stimesDefault)
```

### Critical Edit 3: Data.Monoid.hs — Same hiding

```haskell
-- CHANGE:
import GHC.Base hiding (Any)
-- TO:
import GHC.Base hiding (Any, stimesIdempotentMonoid, stimesDefault)
```

### Critical Edit 4: Data.Semigroup.Internal.hs-boot — Fix exports

**Problem:** The boot file declares `class Semigroup` and `class Monoid` but the
.hs module only imports them from GHC.Base (doesn't define them). Boot file exports
must match what the module actually exports.

**Fix:** Import classes from GHC.Base instead of declaring them:

```haskell
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE KindSignatures #-}

module Data.Semigroup.Internal where

import GHC.Maybe (Maybe)
import {-# SOURCE #-} GHC.Real (Integral)
import {-# SOURCE #-} GHC.Base (Semigroup, Monoid)

stimesIdempotentMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesDefault :: (Integral b, Semigroup a) => b -> a -> a
stimesMaybe :: (Integral b, Semigroup a) => b -> Maybe a -> Maybe a
stimesList :: Integral b => b -> [a] -> [a]
```

### Critical Edit 5: GHC.Ptr.hs — Fix castPtr levity polymorphism

**Problem:** `castPtr = coerce` fails because in ghc-prim 0.10+, `Ptr` is
levity-polymorphic (`Ptr :: forall {l :: Levity}. TYPE (BoxedRep l) -> Type`).
The `coerce` function can't unify different levity kinds.

**Fix:** Replace `coerce` with direct pattern matching:

```haskell
-- CHANGE:
castPtr :: Ptr a -> Ptr b
castPtr = coerce

-- TO:
castPtr :: Ptr a -> Ptr b
castPtr (Ptr addr) = Ptr addr
```

Same for `castFunPtr`:
```haskell
castFunPtr :: FunPtr a -> FunPtr b
castFunPtr (FunPtr addr) = FunPtr addr
```

### Critical Edit 6: GHC.ForeignPtr.hs — Fix castForeignPtr

**Problem:** Same levity polymorphism issue as GHC.Ptr.

**Fix:** Use `unsafeCoerce` instead of `coerce` (ForeignPtr has an extra field):

```haskell
-- CHANGE:
castForeignPtr = coerce
-- TO:
castForeignPtr = unsafeCoerce
```

(Note: `unsafeCoerce` is already imported by this module.)

### Critical Edit 7: Prelude.hs — Force GHC.TopHandler into module graph

**Problem:** GHC implicitly wraps `main` with `GHC.TopHandler.runMainIO`, but
GHC.TopHandler is never imported by any module in the dependency chain. So it
never gets compiled, and Main fails with "module not loaded".

**Fix:** Add a dummy import to Prelude:

```haskell
import GHC.TopHandler ()  -- Force into module graph (GHC needs it for Main)
```

---

## Phase 5: Stub Modules

When the compiler reports "Could not load module 'X'", you need to create a stub.

### Pattern: Self-Recursive NOINLINE Stubs

```haskell
{-# NOINLINE functionName #-}
functionName :: SomeType -> IO SomeResult
functionName = functionName
```

This creates a self-recursive function that GHC won't inline, forcing a FUNCALL
at each call site. The backend's `knownFunction` table can dispatch these.

### Pattern: Re-Export Stubs

When a module just re-exports from another:
```haskell
module Type.Reflection (...) where
import Data.Typeable.Internal
```

### Pattern: Trustworthy for Safe Haskell

If you get "Can't be safely imported!", add:
```haskell
{-# LANGUAGE Trustworthy #-}
```

### Stubs Created for GHC 9.6.7

| Module | Why Needed | Key Exports |
|--------|-----------|-------------|
| `GHC.RTS.Flags` | GHC.IO.SubSystem imports IoSubSystem | `IoSubSystem(..)` |
| `GHC.Stack.CCS` | Cost-centre profiling stubs | `currentCallStack`, `getCCSOf`, etc. |
| `GHC.Fingerprint` | Data.Typeable needs fingerprint hashing | `fingerprintFingerprints`, `fingerprintString` |
| `GHC.Event.Thread` | GHC.Conc.IO needs I/O manager | `ensureIOManagerIsRunning`, `threadWaitRead`, etc. |
| `GHC.IO.Encoding.Iconv` | GHC.IO.Encoding needs iconv | `mkIconvEncoding`, `localeEncodingName` |
| `GHC.IO.Handle.Lock.Flock` | GHC.IO.Handle.Lock (macOS) | `lockImpl`, `unlockImpl` |
| `GHC.Conc.Signal` | GHC.Conc needs signal handling | `Signal`, `setHandler`, `runHandlers` |
| `Foreign.Marshal.Pool` | Foreign.Marshal re-exports it | `Pool`, `newPool`, `freePool`, etc. |
| `Type.Reflection` | Data.Dynamic needs it | Re-exports from Data.Typeable.Internal |
| `Type.Reflection.Unsafe` | Rare unsafe operations | Re-exports from Data.Typeable.Internal |

### How to identify which stubs are needed

1. Build. Look for "Could not load module 'X'" errors.
2. Check what the importing module needs from X (grep for `X.` in the importer).
3. Check if X is conditional on CPP (`#if !defined(mingw32_HOST_OS)` etc.).
4. Create minimal stub with just the needed exports.
5. Rebuild and repeat.

---

## Phase 6: Iterative Build-Fix Cycle

The compilation cascade follows dependency order. Fixing one blocker typically
unblocks 5-20 downstream modules. The process is:

```
1. Run: stack exec hsdotnet-exe -- test-programs/01-hello/
2. Grep output for "error:" (ignore "not loaded" cascade errors)
3. Fix the FIRST real error (others are cascaded from it)
4. Rebuild and count modules
5. Repeat until all modules compile
```

### Error categories encountered (in order):

1. **"Could not load module"** -> Create stub module (Phase 5)
2. **"Couldn't match kind 'k' with '*'"** -> Fix levity polymorphism (Phase 4, Edit 5-6)
3. **"Ambiguous occurrence"** -> Hide duplicate from import (Phase 4, Edit 2-3)
4. **"exported by hs-boot but not by module"** -> Fix boot file (Phase 4, Edit 4)
5. **"Can't be safely imported"** -> Add `{-# LANGUAGE Trustworthy #-}`
6. **"Variable not in scope"** -> Add missing import (e.g., `fromIntegral` from `GHC.Real`)
7. **"module not loaded"** -> Force import in Prelude (Phase 4, Edit 7)

### Progress milestones (GHC 9.6.7):

| Modules | Blocker Fixed |
|---------|--------------|
| 79 | Starting point (before GHC.Ptr fix) |
| 92 | GHC.Ptr castPtr fix |
| 95 | Data.Semigroup.Internal stimes hiding |
| 104 | GHC.IO unblocked |
| 109 | GHC.ForeignPtr castForeignPtr fix |
| 140 | Foreign.Marshal.Pool + Lock.Flock stubs |
| 150 | GHC.Event.Thread + IO.Encoding.Iconv stubs |
| 158 | GHC.IO.Handle.Text (fixed by root-cause castPtr fix) |
| 170 | Type.Reflection + GHC.Conc.Signal stubs |
| 177 | GHC.TopHandler forced into module graph |

---

## Phase 7: Verification

```bash
# Full compilation test:
stack exec hsdotnet-exe -- test-programs/01-hello/

# Expected output:
# [1 of 178] Compiling GHC.Integer ...
# ... (177 modules) ...
# [177 of 178] Compiling Main ...
# Found 161 home module(s)
#   Compiling module: Main
# === Written to output/Generated.cs ===
# === Written to output/Generated.il ===
# === Written to output/generated.mjs ===
```

---

## Upgrading to a New GHC Version

When upgrading from GHC 9.6 to a newer version:

1. **Copy new base sources** from the new GHC's `libraries/base/`
2. **Update include paths** in `app/Main.hs` (version numbers in paths)
3. **Re-apply the 7 critical edits** (Phase 4) — check if they're still needed
4. **Check for new .hsc files** that need stubs
5. **Run iterative build-fix cycle** (Phase 6)
6. **Check for new modules** added in the new base version
7. **Check for removed/renamed modules** and update stubs accordingly

Key things that change between GHC versions:
- Module names may change (e.g., `GHC.Internal.*` namespace in GHC 9.10+)
- New primops may be added (need new `knownFunction` entries)
- Boot file interfaces may change
- New `foreign import` calls may appear (handled automatically by Layer 2)
- CPP macros/headers may change paths

### GHC 9.10+ Warning
Starting with GHC 9.10, the base library is being reorganized with a `GHC.Internal.*`
namespace. This will require significant changes to module paths and possibly the
stub approach. Monitor the GHC migration guide for details.
