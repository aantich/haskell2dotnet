{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE Trustworthy #-}

-- | Stub Foreign.Marshal.Pool for hsdotnet base library.
-- The real implementation uses malloc/free for memory pooling.
module Foreign.Marshal.Pool (
        Pool,
        newPool,
        freePool,
        withPool,
        pooledMalloc,
        pooledMallocBytes,
        pooledRealloc,
        pooledReallocBytes,
        pooledMallocArray,
        pooledMallocArray0,
        pooledReallocArray,
        pooledReallocArray0,
        pooledNew,
        pooledNewArray,
        pooledNewArray0
  ) where

import GHC.Base
import GHC.Ptr (Ptr)
import GHC.IORef
import Foreign.Storable (Storable)

-- | A memory pool
newtype Pool = Pool (IORef [Ptr ()])

-- All functions are stubs — foreign imports would be replaced by our dsForeignsHook anyway
{-# NOINLINE newPool #-}
newPool :: IO Pool
newPool = newPool

{-# NOINLINE freePool #-}
freePool :: Pool -> IO ()
freePool = freePool

{-# NOINLINE withPool #-}
withPool :: (Pool -> IO b) -> IO b
withPool = withPool

{-# NOINLINE pooledMalloc #-}
pooledMalloc :: Storable a => Pool -> IO (Ptr a)
pooledMalloc = pooledMalloc

{-# NOINLINE pooledMallocBytes #-}
pooledMallocBytes :: Pool -> Int -> IO (Ptr a)
pooledMallocBytes = pooledMallocBytes

{-# NOINLINE pooledRealloc #-}
pooledRealloc :: Storable a => Pool -> Ptr a -> IO (Ptr a)
pooledRealloc = pooledRealloc

{-# NOINLINE pooledReallocBytes #-}
pooledReallocBytes :: Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocBytes = pooledReallocBytes

{-# NOINLINE pooledMallocArray #-}
pooledMallocArray :: Storable a => Pool -> Int -> IO (Ptr a)
pooledMallocArray = pooledMallocArray

{-# NOINLINE pooledMallocArray0 #-}
pooledMallocArray0 :: Storable a => Pool -> Int -> IO (Ptr a)
pooledMallocArray0 = pooledMallocArray0

{-# NOINLINE pooledReallocArray #-}
pooledReallocArray :: Storable a => Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocArray = pooledReallocArray

{-# NOINLINE pooledReallocArray0 #-}
pooledReallocArray0 :: Storable a => Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocArray0 = pooledReallocArray0

{-# NOINLINE pooledNew #-}
pooledNew :: Storable a => Pool -> a -> IO (Ptr a)
pooledNew = pooledNew

{-# NOINLINE pooledNewArray #-}
pooledNewArray :: Storable a => Pool -> [a] -> IO (Ptr a)
pooledNewArray = pooledNewArray

{-# NOINLINE pooledNewArray0 #-}
pooledNewArray0 :: Storable a => Pool -> [a] -> IO (Ptr a)
pooledNewArray0 = pooledNewArray0
