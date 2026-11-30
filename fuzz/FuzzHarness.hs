{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Coverage-guided libFuzzer entry point for 'Data.Binary'.
--
-- Shares 'allFuzzTargets' with @tests/Fuzz.hs@ via "FuzzTargets".
-- Compiled with @-fhpc@ and linked with @fuzz/driver.c@ + @tests/guard_page.c@
-- so every input is placed flush against a trailing @PROT_NONE@ guard page
-- and GHC's HPC branch counters feed directly into libFuzzer's
-- @__libfuzzer_extra_counters@.
module FuzzHarness (hs_fuzz_binary) where

import           Control.DeepSeq          (rnf)
import           Control.Exception        (SomeException, evaluate, try)
import           Control.Monad            (when)
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Lazy     as L
import           Data.Int                 (Int64)
import           Data.Word                (Word8)
import           Foreign                  (Ptr)
import           Foreign.ForeignPtr       (newForeignPtr_)

import           Data.Binary.Get
import           FuzzTargets

foreign import ccall unsafe "stdlib.h abort"
  c_abort :: IO ()

foreign export ccall hs_fuzz_binary :: Word8 -> Word8 -> Ptr Word8 -> Int -> Int -> IO ()

hs_fuzz_binary :: Word8 -> Word8 -> Ptr Word8 -> Int -> Int -> IO ()
hs_fuzz_binary selByte chunkByte rwPage off len = do
  fptr <- newForeignPtr_ rwPage
  let payload  = BI.fromForeignPtr fptr off len
      totalLen = fromIntegral len :: Int64
      chunkSz  = fromIntegral (chunkByte `mod` 16) + 1
      idx      = fromIntegral selByte `mod` length allFuzzTargets
  case allFuzzTargets !! idx of
    FuzzTarget _ (dec :: Get a) _ -> do
      let evalLBS lbs = do
            eres <- try (evaluate (let res = runGetOrFail dec lbs in rnf res `seq` res))
                      :: IO (Either SomeException (Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)))
            case eres of
              Left _    -> c_abort >> return (Left (L.empty, 0, "aborted"))
              Right res -> do
                when (not (checkAccounting totalLen res)) c_abort
                return res
      r1 <- evalLBS (L.fromStrict payload)
      r2 <- evalLBS (L.fromChunks (splitChunks chunkSz payload))
      when (not (sameOutcome r1 r2)) c_abort
