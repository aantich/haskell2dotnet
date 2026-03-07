# Base Library: RTS vs Compiled Boundary

## Principle
- **RTS (JS/C#):** Everything that touches OS, FFI, C runtime, wired-in primitives
- **Compiled from Haskell:** Pure logic — typeclasses, instances, data types, list ops, show, etc.

## Layer 1: Wired-in (GHC-provided, NOT in baselib)
These come from installed ghc-prim package. GHC handles them internally.
- GHC.Prim — primop declarations (auto-generated)
- GHC.Types — Bool, Int, Word, Char, Float, Double, IO, [], (:), (->)
- GHC.Tuple, GHC.Tuple.Prim — tuple types
- GHC.Classes — Eq, Ord classes + primitive instances
- GHC.CString — unpackCString# etc
- GHC.Magic, GHC.Magic.Dict — inline, noinline, lazy
- GHC.Prim.Ext, GHC.Prim.PtrEq, GHC.Prim.Panic, GHC.Prim.Exception

## Layer 2: RTS Stubs (in baselib, type-check only — runtime in JS/C#)
These modules have FFI or deep OS dependencies. We provide compatible .hs files
that export the same types/functions but use NOINLINE stubs. Runtime behavior
comes from knownFunction dispatch to our RTS.

### Must stub (imported by Prelude chain):
- System.Posix.Internals — 30+ POSIX FFI calls
- System.IO — putStrLn, hFlush, stdin/stdout/stderr (core IO API)
- GHC.IO.FD — file descriptor operations, stdin/stdout/stderr FDs
- GHC.IO.Buffer — memmove, buffer management
- GHC.IO.Handle.Text — hPutStr, hGetLine, memcpy
- GHC.IO.Handle.FD — mkHandleFromFD, openFile
- GHC.Conc.Sync — threading, STM, error reporting
- GHC.Conc.IO — IO manager, threadDelay
- GHC.Float — Floating/RealFloat classes + isNaN etc C calls
- GHC.Float.RealFracMethods — rintDouble, rintFloat
- GHC.Stable — StablePtr (primop-based)
- Foreign.C.Error — errno operations
- Foreign.Marshal.Alloc — malloc/free/calloc/realloc
- Foreign.Ptr — freeHaskellFunPtr

### Can skip entirely (not imported by anything in baselib):
- GHC.TopHandler — runMainIO (our compiler makes its own entry point)
- GHC.Stack.CloneStack — diagnostic only

## Layer 3: CPP-only (real GHC source, needs header files)
These use `#include` for constants (SIZEOF_HSWORD, IEEE_FLOATING_POINT, etc.)
but are otherwise pure Haskell. Compile them with `-I` flags for headers.

- GHC.Base, GHC.Num, GHC.Show, GHC.Enum, GHC.Real
- GHC.Bits, GHC.Int, GHC.Word, GHC.Ptr, GHC.Read
- GHC.Float.ConversionUtils
- GHC.IO.Handle.Lock
- Foreign.C.Types, Foreign.Storable, System.Posix.Types
- Data.Typeable.Internal

## Layer 4: Pure Haskell (real GHC source, compiles as-is)
~120 modules with no FFI and no CPP. Examples:
- GHC.List, GHC.Err, GHC.Maybe, GHC.Char, GHC.Ix, GHC.Arr
- GHC.ST, GHC.STRef, GHC.MVar, GHC.IORef
- GHC.IO, GHC.IO.Unsafe, GHC.Exception, GHC.Exception.Type
- Data.* (Maybe, Either, Bool, Eq, Ord, Tuple, Foldable, Traversable, etc.)
- Control.* (Monad, Applicative, Category, Arrow, Exception, etc.)
- Text.* (Read, ReadP, ReadPrec, Read.Lex, Show)
- Foreign.* (C, C.ConstPtr, C.String, ForeignPtr, Marshal, Marshal.Array, etc.)
- Numeric, Unsafe.Coerce, Prelude

## Layer 5: ghc-bignum stubs (NOINLINE, RTS dispatch)
- GHC.Num.Integer — integerAdd, integerMul, integerToInt#, etc.
- GHC.Num.Natural — naturalAdd, naturalMul, etc.
- GHC.Num.BigNat — bigNatIndex#, gcdInt, gcdWord

## Implementation Plan
1. Remove Layer 1 files from baselib/src (use installed ghc-prim)
2. Replace Layer 2 files with compatible stubs (same exports, NOINLINE bodies)
3. Provide header files for Layer 3 (baselib/include/)
4. Layer 4 compiles unchanged
5. Layer 5 already done (GHC.Num.Integer, etc.)
6. Add knownFunction entries for all NOINLINE stubs
7. Add RTS methods for each stub
