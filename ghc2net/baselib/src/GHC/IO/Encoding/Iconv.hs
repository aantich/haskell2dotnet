{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE Trustworthy #-}

-- | Stub GHC.IO.Encoding.Iconv for hsdotnet base library.
-- Real implementation wraps iconv(3) for character encoding conversion.
module GHC.IO.Encoding.Iconv (
    iconvEncoding,
    mkIconvEncoding,
    localeEncodingName
  ) where

import GHC.Base
import GHC.IO.Encoding.Types (TextEncoding)
import GHC.IO.Encoding.Failure (CodingFailureMode)

{-# NOINLINE iconvEncoding #-}
iconvEncoding :: IO TextEncoding
iconvEncoding = iconvEncoding

{-# NOINLINE mkIconvEncoding #-}
mkIconvEncoding :: CodingFailureMode -> String -> IO (Maybe TextEncoding)
mkIconvEncoding = mkIconvEncoding

{-# NOINLINE localeEncodingName #-}
localeEncodingName :: String
localeEncodingName = "UTF-8"
