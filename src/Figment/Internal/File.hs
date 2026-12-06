{-# LANGUAGE CPP #-}

-- | Bounded, hang-free file reading shared by the file-backed providers.
module Figment.Internal.File (
    ReadOutcome (..),
    isFifo,
    readBounded,
) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
#if !defined(mingw32_HOST_OS)
import System.Posix.Files (getFileStatus, isNamedPipe)
#endif

{- | Is the path a named pipe? Opening one for reading blocks until some
process writes to it, which would hang start-up indefinitely.
-}
isFifo :: FilePath -> IO Bool
#if defined(mingw32_HOST_OS)
isFifo _ = pure False
#else
isFifo p = do
  r <- try (getFileStatus p)
  pure $ case r of
    Right st -> isNamedPipe st
    Left (_ :: IOException) -> False
#endif

data ReadOutcome = Contents !ByteString | TooBig

{- | Read a file, giving up as soon as it is known to exceed @limit@ bytes.
A regular file larger than the limit is never opened for reading; any
other file (a pipe, a device) is read in chunks and abandoned at the
limit, so memory use is bounded by the limit whatever the file claims.
-}
readBounded :: Int -> FilePath -> IO ReadOutcome
readBounded limit path = withBinaryFile path ReadMode $ \h -> do
    size <- try (hFileSize h)
    case size of
        Right (n :: Integer) | n > toInteger limit -> pure TooBig
        Right _ -> loop h 0 []
        Left (_ :: IOException) -> loop h 0 []
  where
    loop h !total acc = do
        chunk <- BS.hGetSome h 65536
        if BS.null chunk
            then pure (Contents (BS.concat (reverse acc)))
            else
                let total' = total + BS.length chunk
                 in if total' > limit then pure TooBig else loop h total' (chunk : acc)
