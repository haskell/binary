{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Guard-page (PROT_NONE) helpers and deterministic boundary / GC-liveness
-- tests for 'Data.Binary'.
--
-- Places strict 'B.ByteString' buffers flush against inaccessible guard pages
-- (@[ PROT_NONE | RW | PROT_NONE ]@ via @tests/guard_page.c@). Any 1-byte
-- out-of-bounds read triggers an immediate hardware SIGSEGV.
module GuardPage
  ( GuardRegion(..)
  , GuardSide(..)
  , withGuardRegion
  , placeGuarded
  , runDeterministicGuardTests
  ) where

import           Control.Exception             (bracket)
import           Control.Monad                 (forM_, unless, when)
import qualified Data.ByteString               as B
import qualified Data.ByteString.Internal      as BI
import qualified Data.ByteString.Lazy          as L
import qualified Data.IntSet                   as IntSet
#if !MIN_VERSION_base(4,11,0)
import           Data.Monoid                   ((<>))
#endif
import           Data.Word
import           Foreign                       (FunPtr, Ptr, castPtr, copyBytes,
                                                nullPtr, peekByteOff, plusPtr)
import           Foreign.C.Types               (CSize(..))
import           Foreign.ForeignPtr            (newForeignPtr, newForeignPtr_)
import           Numeric.Natural               (Natural)
import           System.Exit                   (exitFailure)
import           System.Mem                    (performGC)

import           Data.Binary
import           Data.Binary.Get
import qualified Data.Binary.Get.Internal      as GetI
import           Data.Binary.Put
import           FuzzTargets                   (splitChunks)

------------------------------------------------------------------------
-- FFI bindings to tests/guard_page.c

foreign import ccall unsafe "guard_page_size"
  c_guard_page_size :: IO CSize

foreign import ccall unsafe "guard_alloc_region"
  c_guard_alloc_region :: IO (Ptr Word8)

foreign import ccall unsafe "guard_free_region"
  c_guard_free_region :: Ptr Word8 -> IO ()

foreign import ccall "&guard_free_region"
  p_guard_free_region :: FunPtr (Ptr Word8 -> IO ())

------------------------------------------------------------------------
-- Guard-page ByteString helpers

data GuardRegion = GuardRegion !(Ptr Word8) !Int

data GuardSide = GuardRight | GuardLeft
  deriving (Eq, Show)

withGuardRegion :: (GuardRegion -> IO a) -> IO a
withGuardRegion action = do
  ps <- fromIntegral <$> c_guard_page_size
  bracket c_guard_alloc_region c_guard_free_region $ \rwPage -> do
    when (rwPage == nullPtr) $ do
      putStrLn "guard_alloc_region returned NULL"
      exitFailure
    action (GuardRegion rwPage ps)

-- | Copy a strict ByteString into the reusable RW page either flush against
-- the trailing PROT_NONE page (GuardRight) or leading PROT_NONE page (GuardLeft).
placeGuarded :: GuardRegion -> GuardSide -> B.ByteString -> IO B.ByteString
placeGuarded (GuardRegion rwPage pageSize) side bs = do
  let len = B.length bs
  when (len > pageSize) $
    error ("placeGuarded: ByteString length " ++ show len
           ++ " exceeds page size " ++ show pageSize)
  let off = case side of
              GuardRight -> pageSize - len
              GuardLeft  -> 0
  when (len > 0) $
    B.useAsCStringLen bs $ \(src, n) ->
      copyBytes (rwPage `plusPtr` off) (castPtr src) n
  fptr <- newForeignPtr_ rwPage
  return (BI.fromForeignPtr fptr off len)

-- | Allocate a dedicated guard-paged ByteString backed by a ForeignPtr that
-- munmaps the 3-page region on GC (used for GC-liveness / touch# tests).
allocOwnedGuardBS :: Int -> GuardSide -> B.ByteString -> IO B.ByteString
allocOwnedGuardBS pageSize side bs = do
  let len = B.length bs
  rwPage <- c_guard_alloc_region
  when (rwPage == nullPtr) $
    error "allocOwnedGuardBS: guard_alloc_region failed"
  let off = case side of
              GuardRight -> pageSize - len
              GuardLeft  -> 0
  when (len > 0) $
    B.useAsCStringLen bs $ \(src, n) ->
      copyBytes (rwPage `plusPtr` off) (castPtr src) n
  fptr <- newForeignPtr p_guard_free_region rwPage
  return (BI.fromForeignPtr fptr off len)

-- | Allocate a list of dedicated guard-paged chunks, run an action on the
-- lazy ByteString formed by them, and unmap all regions on exit.
withGuardedChunks :: Int -> GuardSide -> [B.ByteString] -> (L.ByteString -> IO a) -> IO a
withGuardedChunks pageSize side chunks action = go chunks []
  where
    go [] acc = action (L.fromChunks (reverse acc))
    go (c:cs) acc =
      bracket c_guard_alloc_region c_guard_free_region $ \rwPage -> do
        when (rwPage == nullPtr) $
          error "withGuardedChunks: guard_alloc_region failed"
        gbs <- placeGuarded (GuardRegion rwPage pageSize) side c
        go cs (gbs : acc)

sameResult :: Eq a
           => Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)
           -> Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)
           -> Bool
sameResult (Right (r1, o1, v1)) (Right (r2, o2, v2)) = r1 == r2 && o1 == o2 && v1 == v2
sameResult (Left  (r1, o1, _))  (Left  (r2, o2, _))  = r1 == r2 && o1 == o2
sameResult _                    _                    = False

assertSame :: (Eq a, Show a) => String -> Get a -> L.ByteString -> L.ByteString -> IO ()
assertSame tag g plainLBS guardLBS = do
  let expected = runGetOrFail g plainLBS
      actual   = runGetOrFail g guardLBS
  unless (sameResult expected actual) $ do
    putStrLn ("GUARD FAIL [" ++ tag ++ "]:")
    putStrLn ("  expected: " ++ show expected)
    putStrLn ("  actual:   " ++ show actual)
    exitFailure

------------------------------------------------------------------------
-- Deterministic boundary & GC-liveness tests not guaranteed by random fuzzing

-- | Exhaustively test every length 0..33 for bigNatFromAddr# tail reads,
-- every length 0..16 for fixed-width primitives + tryReadN, multi-chunk
-- individually guard-paged streaming, and ForeignPtr munmap GC liveness.
runDeterministicGuardTests :: GuardRegion -> IO ()
runDeterministicGuardTests gr@(GuardRegion _ pageSize) = do
  -- 1. Exhaustive big Integer & Natural magnitude lengths 0..33
  --    (catches word-sized over-reads on non-multiple-of-8 tails in bigNatFromAddr#).
  forM_ [GuardRight, GuardLeft] $ \side ->
    forM_ [0 .. 33 :: Int] $ \magLen -> do
      let magBytes = [ fromIntegral ((i * 29 + 7) `mod` 255 + 1) | i <- [0 .. magLen - 1] ]
          bigIntBS = L.toStrict $ runPut (putWord8 1 <> putWord8 1 <> put magLen <> mapM_ putWord8 magBytes)
          bigNatBS = L.toStrict $ runPut (putWord8 1 <> put magLen <> mapM_ putWord8 magBytes)
      forM_ [B.length bigIntBS, max 0 (B.length bigIntBS - 1)] $ \cut -> do
        let p = B.take cut bigIntBS
        g <- placeGuarded gr side p
        assertSame (show side ++ "/bigInt/mag=" ++ show magLen) (get :: Get Integer) (L.fromStrict p) (L.fromStrict g)
      forM_ [B.length bigNatBS, max 0 (B.length bigNatBS - 1)] $ \cut -> do
        let p = B.take cut bigNatBS
        g <- placeGuarded gr side p
        assertSame (show side ++ "/bigNat/mag=" ++ show magLen) (get :: Get Natural) (L.fromStrict p) (L.fromStrict g)

  -- 2. Exhaustive tryReadN boundary (negative, zero, exact, over-length) + B.drop slices
  forM_ [GuardRight, GuardLeft] $ \side ->
    forM_ [0 .. 16 :: Int] $ \len -> do
      let plain = B.pack [ fromIntegral ((i * 37 + 13) `mod` 256) | i <- [0 .. len - 1] ]
      gbs <- placeGuarded gr side plain
      forM_ [-3, -1, 0, 1, 7, 8, 16, 24] $ \n ->
        assertSame (show side ++ "/tryReadN/" ++ show n)
          (GetI.tryReadN n
            (\p -> if n > 0
                     then do w <- peekByteOff p (n - 1) :: IO Word8
                             return (Just (n, w))
                     else return (Just (0, 0xee :: Word8)))
            (return (0xff :: Word8)))
          (L.fromStrict plain) (L.fromStrict gbs)
      when (len >= 3) $
        assertSame (show side ++ "/slice/getWord64be")
          getWord64be (L.fromStrict (B.drop 3 plain)) (L.fromStrict (B.drop 3 gbs))

  -- 3. Multi-chunk streaming where EVERY chunk is individually guard-paged
  let bigInt  = (2 ^ (160 :: Int) + 0x010203040506070809 :: Integer)
      bigNat  = (2 ^ (160 :: Int) + 0x010203040506070809 :: Natural)
      payload = L.toStrict $ runPut $ do
        putWord64be 0x0102030405060708
        putWord32be 0x11223344
        putWord16be 0x5566
        put bigInt
        put bigNat
        put (1.5 :: Double)
        put (-2.25 :: Float)
        put (IntSet.fromList [1, 2, 3, 4, 5])
        put ("hello \x2603 \x1f600" :: String)
      decoder = (,,,,,,,,) <$> getWord64be <*> getWord32be <*> getWord16be
                           <*> (get :: Get Integer) <*> (get :: Get Natural)
                           <*> (get :: Get Double) <*> (get :: Get Float)
                           <*> (get :: Get IntSet.IntSet) <*> (get :: Get String)
  forM_ [GuardRight, GuardLeft] $ \side ->
    forM_ [1, 2, 3, 5, 7, 13] $ \chunkSz -> do
      let chunks = splitChunks chunkSz payload
      withGuardedChunks pageSize side chunks $ \guardLBS ->
        assertSame ("multiChunk/" ++ show side ++ "/sz=" ++ show chunkSz)
                   decoder (L.fromChunks chunks) guardLBS

  -- 4. GC-liveness (touch#) stress: ForeignPtr-finalized munmap chunks + performGC
  let expected = runGet decoder (L.fromStrict payload)
      feed (Done _ _ v) _      = return v
      feed (Fail _ pos err) _  = error ("guard GC-liveness failed at " ++ show pos ++ ": " ++ err)
      feed (Partial k) []      = performGC >> feed (k Nothing) []
      feed (Partial k) (c:cs)  = do
        gbs <- allocOwnedGuardBS pageSize GuardRight c
        let next = k (Just gbs)
        performGC
        feed next cs
  forM_ [1, 3, 7, 16] $ \chunkSz -> do
    actual <- feed (runGetIncremental decoder) (splitChunks chunkSz payload)
    performGC
    unless (actual == expected) $ do
      putStrLn ("GUARD FAIL [GC-liveness/sz=" ++ show chunkSz ++ "]")
      exitFailure
