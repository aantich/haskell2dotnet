{-# LANGUAGE NoImplicitPrelude #-}

-- | Stub GHC.Fingerprint for hsdotnet base library.
-- The real implementation uses FFI MD5 calls; we provide
-- dummy implementations since fingerprints aren't needed at runtime.
module GHC.Fingerprint (
        fingerprint0,
        fingerprintFingerprints,
        fingerprintString,
        fingerprintData,
        -- re-export type
        Fingerprint(..)
  ) where

import GHC.Base
import GHC.Num
import GHC.Real (fromIntegral)
import GHC.Fingerprint.Type
import GHC.Word (Word64)
import GHC.List (foldl')
import GHC.Ptr (Ptr)

-- | The all-zeros fingerprint
fingerprint0 :: Fingerprint
fingerprint0 = Fingerprint 0 0

-- | Combine a list of fingerprints into one
fingerprintFingerprints :: [Fingerprint] -> Fingerprint
fingerprintFingerprints = foldl' combine fingerprint0
  where
    combine (Fingerprint a1 a2) (Fingerprint b1 b2) =
      Fingerprint (a1 * 6364136223846793005 + b1)
                  (a2 * 1442695040888963407 + b2)

-- | Hash a string to a fingerprint
fingerprintString :: String -> Fingerprint
fingerprintString str = foldl' addChar fingerprint0 str
  where
    addChar (Fingerprint a1 a2) c =
      let w = fromIntegral (ord c) :: Word64
      in Fingerprint (a1 * 31 + w) (a2 * 37 + w)

-- | Stub for fingerprintData (normally FFI)
fingerprintData :: Ptr a -> Int -> IO Fingerprint
fingerprintData _ _ = return fingerprint0
