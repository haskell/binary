{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Unified hardening test suite for 'Data.Binary':
--
--   1. Deterministic @PROT_NONE@ guard-page boundary & GC-liveness (@touch#@)
--      checks (via "GuardPage").
--   2. Adversarial randomized fuzzing across all targets in "FuzzTargets",
--      testing every input right-guarded, left-guarded, sliced, 1-byte chunked,
--      random-chunked, and incrementally via 'runGetIncremental'.
--
-- Tunable via environment variables:
--   * @BINARY_FUZZ_CASES@ (default: 500 cases per target)
--   * @BINARY_FUZZ_SEED@  (default: 0x5eed123456789abc)
module Main (main) where

import           Control.DeepSeq               (rnf)
import           Control.Exception             (SomeException, evaluate, try)
import           Control.Monad                 (foldM_, forM_, when)
import           Data.Bits                     (shiftL, shiftR, xor)
import qualified Data.ByteString               as B
import qualified Data.ByteString.Lazy          as L
import           Data.Int                      (Int64)
#if !MIN_VERSION_base(4,11,0)
import           Data.Monoid                   ((<>))
#endif
import           Data.Word                     (Word8, Word64)
import           System.Environment            (lookupEnv)
import           System.Exit                   (exitFailure)
import           Text.Read                     (readMaybe)

import           Data.Binary
import           Data.Binary.Get
import           Data.Binary.Put
import           FuzzTargets
import           GuardPage

------------------------------------------------------------------------
-- Minimal deterministic PRNG (SplitMix64) — zero external dependencies

newtype RNG = RNG Word64

nextWord64 :: RNG -> (Word64, RNG)
nextWord64 (RNG s) =
  let s' = s + 0x9e3779b97f4a7c15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
  in (z2 `xor` (z2 `shiftR` 31), RNG s')

nextRange :: Int -> RNG -> (Int, RNG)
nextRange hi r
  | hi <= 0   = (0, r)
  | otherwise =
      let (w, r') = nextWord64 r
      in (fromIntegral (w `mod` fromIntegral hi), r')

nextBytes :: Int -> RNG -> (B.ByteString, RNG)
nextBytes n r0 = go n r0 []
  where
    go 0 r acc = (B.pack (reverse acc), r)
    go k r acc =
      let (w, r') = nextWord64 r
      in go (k - 1) r' (fromIntegral w : acc)

------------------------------------------------------------------------
-- Adversarial input generation

interestingWords :: [Word8]
interestingWords = [0x00, 0x01, 0x02, 0x7f, 0x80, 0xc0, 0xe0, 0xf0, 0xf4, 0xf5, 0xfe, 0xff]

interestingLengths :: [Int64]
interestingLengths =
  [ minBound, -1000, -1, 0, 1, 2, 3, 7, 8, 9, 15, 16, 32, 64, 255, 256, 65535
  , 1000000, maxBound - 1, maxBound
  ]

genCrafted :: RNG -> (B.ByteString, RNG)
genCrafted r0 =
  let (kind, r1) = nextRange 4 r0
  in case kind of
       0 -> let (len, r2) = nextRange 97 r1
            in nextBytes len r2
       1 -> let (li, r2)     = nextRange (length interestingLengths) r1
                (tlen, r3)   = nextRange 33 r2
                (tailBS, r4) = nextBytes tlen r3
                hdr = L.toStrict (runPut (putInt64be (interestingLengths !! li)))
            in (hdr <> tailBS, r4)
       2 -> let (ti, r2)     = nextRange (length interestingWords) r1
                (si, r3)     = nextRange (length interestingWords) r2
                (li, r4)     = nextRange (length interestingLengths) r3
                (tlen, r5)   = nextRange 33 r4
                (tailBS, r6) = nextBytes tlen r5
                hdr = L.toStrict (runPut (putWord8 (interestingWords !! ti)
                                       <> putWord8 (interestingWords !! si)
                                       <> putInt64be (interestingLengths !! li)))
            in (hdr <> tailBS, r6)
       _ -> let (li1, r2)    = nextRange (length interestingLengths) r1
                (li2, r3)    = nextRange (length interestingLengths) r2
                (tlen, r4)   = nextRange 25 r3
                (tailBS, r5) = nextBytes tlen r4
                hdr = L.toStrict (runPut (putInt64be (interestingLengths !! li1)
                                       <> putInt64be (interestingLengths !! li2)))
            in (hdr <> tailBS, r5)

mutateBS :: B.ByteString -> RNG -> (B.ByteString, RNG)
mutateBS bs r0
  | B.null bs = genCrafted r0
  | otherwise =
      let (op, r1)  = nextRange 5 r0
          (pos, r2) = nextRange (B.length bs) r1
      in case op of
           0 -> let (bitIdx, r3) = nextRange 8 r2
                    b = B.index bs pos `xor` (1 `shiftL` bitIdx)
                in (B.take pos bs <> B.singleton b <> B.drop (pos + 1) bs, r3)
           1 -> let (wi, r3) = nextRange (length interestingWords) r2
                    b = interestingWords !! wi
                in (B.take pos bs <> B.singleton b <> B.drop (pos + 1) bs, r3)
           2 -> (B.take pos bs, r2)
           3 -> (B.take pos bs <> B.drop (pos + 1) bs, r2)
           _ -> let (w, r3) = nextWord64 r2
                in (B.take pos bs <> B.singleton (fromIntegral w) <> B.drop pos bs, r3)

genInput :: [B.ByteString] -> RNG -> (B.ByteString, RNG)
genInput seeds r0 =
  let (mode, r1) = nextRange 3 r0
  in if mode == 0 || null seeds
       then genCrafted r1
       else
         let (si, r2)   = nextRange (length seeds) r1
             (nmut, r3) = nextRange 4 r2
             go 0 b r   = (b, r)
             go k b r   = let (b', r') = mutateBS b r in go (k - 1) b' r'
         in go nmut (seeds !! si) r3

randomChunks :: B.ByteString -> RNG -> ([B.ByteString], RNG)
randomChunks bs0 r0 = go bs0 r0 []
  where
    go bs r acc
      | B.null bs = (reverse acc, r)
      | otherwise =
          let (k0, r') = nextRange (min 12 (B.length bs)) r
              (h, t)   = B.splitAt (k0 + 1) bs
          in go t r' (h : acc)

------------------------------------------------------------------------
-- Core fuzz runner

runIncrementalByBytes :: Get a -> B.ByteString
                      -> Either (L.ByteString, ByteOffset, String)
                                (L.ByteString, ByteOffset, a)
runIncrementalByBytes g bs = go (runGetIncremental g) (B.unpack bs)
  where
    go (Done rest off v) remBytes =
      Right (L.fromChunks (rest : [B.pack remBytes | not (null remBytes)]), off, v)
    go (Fail rest off msg) remBytes =
      Left (L.fromChunks (rest : [B.pack remBytes | not (null remBytes)]), off, msg)
    go (Partial k) []      = go (k Nothing) []
    go (Partial k) (b:bs') = go (k (Just (B.singleton b))) bs'

runTarget :: GuardRegion -> Int -> RNG -> FuzzTarget -> IO RNG
runTarget gr@(GuardRegion _ pageSize) nCases rStart (FuzzTarget name (dec :: Get a) seeds) =
  go nCases rStart
  where
    go 0 r = return r
    go k r = do
      let (bs, r1)     = genInput seeds r
          (chunks, r2) = randomChunks bs r1
          totalLen     = fromIntegral (B.length bs) :: Int64
          slicedBS     = B.take (B.length bs) (B.drop 7 (B.replicate 7 0xaa <> bs <> B.replicate 5 0xbb))

          evalRes tag lbs = do
            eres <- try (evaluate (let res = runGetOrFail dec lbs in rnf res `seq` res))
                      :: IO (Either SomeException (Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)))
            case eres of
              Left ex -> do
                putStrLn ("FUZZ EXCEPTION [" ++ name ++ "/" ++ tag ++ "]: " ++ show ex)
                putStrLn ("  input (" ++ show (B.length bs) ++ " bytes): " ++ show (B.unpack bs))
                exitFailure
              Right res -> do
                when (not (checkAccounting totalLen res)) $ do
                  putStrLn ("FUZZ ACCOUNTING FAIL [" ++ name ++ "/" ++ tag ++ "]")
                  putStrLn ("  input (" ++ show (B.length bs) ++ " bytes): " ++ show (B.unpack bs))
                  putStrLn ("  result: " ++ show res)
                  exitFailure
                return res

          checkSame vlbl vres rSingle =
            when (not (sameOutcome rSingle vres)) $ do
              putStrLn ("FUZZ CHUNKING MISMATCH [" ++ name ++ "] single vs " ++ vlbl)
              putStrLn ("  input (" ++ show (B.length bs) ++ " bytes): " ++ show (B.unpack bs))
              putStrLn ("  single: " ++ show rSingle)
              putStrLn ("  " ++ vlbl ++ ": " ++ show vres)
              exitFailure

      rSingle <- evalRes "single" (L.fromStrict bs)

      when (B.length bs <= pageSize) $ do
        gRight <- placeGuarded gr GuardRight bs
        rGR    <- evalRes "guard-right" (L.fromStrict gRight)
        checkSame "guard-right" rGR rSingle

        gLeft  <- placeGuarded gr GuardLeft bs
        rGL    <- evalRes "guard-left" (L.fromStrict gLeft)
        checkSame "guard-left" rGL rSingle

      rSliced <- evalRes "sliced"        (L.fromStrict slicedBS)
      r1Byte  <- evalRes "1-byte"        (L.fromChunks (map B.singleton (B.unpack bs)))
      rRand   <- evalRes "random-chunks" (L.fromChunks chunks)

      eInc <- try (evaluate (let res = runIncrementalByBytes dec bs in rnf res `seq` res))
                :: IO (Either SomeException (Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)))
      rInc <- case eInc of
        Left ex -> do
          putStrLn ("FUZZ EXCEPTION [" ++ name ++ "/incremental]: " ++ show ex)
          putStrLn ("  input (" ++ show (B.length bs) ++ " bytes): " ++ show (B.unpack bs))
          exitFailure
        Right res -> return res

      forM_ [("sliced", rSliced), ("1-byte", r1Byte), ("random-chunks", rRand), ("incremental", rInc)] $
        \(vlbl, vres) -> checkSame vlbl vres rSingle

      go (k - 1) r2

main :: IO ()
main = do
  mCases <- lookupEnv "BINARY_FUZZ_CASES"
  mSeed  <- lookupEnv "BINARY_FUZZ_SEED"
  let nCases = maybe 500 id (mCases >>= readMaybe)
      seed   = maybe 0x5eed123456789abc id (mSeed >>= readMaybe)

  withGuardRegion $ \gr -> do
    runDeterministicGuardTests gr
    foldM_ (runTarget gr nCases) (RNG seed) allFuzzTargets

  -- Sanity check Data.Binary.decodeOrFail wrapper
  when (case (decodeOrFail (encode (42 :: Int)) :: Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, Int)) of
          Right (_, 8, 42) -> False
          _                -> True) exitFailure

  putStrLn ("fuzz + guard-page tests passed (" ++ show nCases ++ " cases x "
            ++ show (length allFuzzTargets) ++ " targets, seed=" ++ show seed ++ ").")
