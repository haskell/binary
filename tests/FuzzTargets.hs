{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Shared adversarial fuzz targets, Generic ADTs, and outcome checkers used
-- by both @tests/Fuzz.hs@ (PR CI) and @fuzz/FuzzHarness.hs@ (libFuzzer).
module FuzzTargets
  ( FuzzTarget(..)
  , EqFuzz(..)
  , EqVal(..)
  , allFuzzTargets
  , sameOutcome
  , checkAccounting
  , splitChunks
  ) where

import           Control.Applicative           (Alternative(..), many)
import           Control.DeepSeq               (NFData(..))
import           Data.Array.Unboxed            (Array, UArray, bounds, elems, listArray)
import qualified Data.ByteString               as B
import qualified Data.ByteString.Lazy          as L
import qualified Data.ByteString.Short         as BS
import           Data.Complex                  (Complex(..))
import qualified Data.Fixed                    as Fixed
import           Data.Int
import qualified Data.IntMap                   as IntMap
import qualified Data.IntSet                   as IntSet
import           Data.List.NonEmpty            (NonEmpty(..))
import qualified Data.Monoid                   as Monoid
#if !MIN_VERSION_base(4,11,0)
import           Data.Monoid                   ((<>))
#endif
import           Data.Ratio                    (Ratio, (%))
import qualified Data.Semigroup                as Semigroup
import qualified Data.Sequence                 as Seq
import qualified Data.Tree                     as Tree
#if MIN_VERSION_base(4,10,0)
import           Data.Typeable                 (TypeRep, typeOf)
#endif
import           Data.Version                  (Version(..))
import           Data.Word
import           GHC.Fingerprint               (Fingerprint(..))
import           GHC.Generics                  (Generic)
import           Numeric.Natural               (Natural)

import           Data.Binary
import           Data.Binary.Get
import           Data.Binary.Put

------------------------------------------------------------------------
-- Generic ADTs for fuzzing GHC.Generics derivation
-- (V1 uninhabited, single-constructor product, 3-ctor Word8 sum, recursive ADT)

data FuzzVoid
  deriving (Generic)

instance Eq FuzzVoid where
  _ == _ = True

instance Show FuzzVoid where
  show _ = "FuzzVoid"

instance Binary FuzzVoid
instance NFData FuzzVoid where
  rnf v = v `seq` ()

data FuzzLeaf
  = FLeafEmpty
  | FLeafByte Word8
  | FLeafPair Word8 Word16
  deriving (Eq, Show, Generic)

instance Binary FuzzLeaf
instance NFData FuzzLeaf where
  rnf FLeafEmpty      = ()
  rnf (FLeafByte w)   = rnf w
  rnf (FLeafPair a b) = rnf a `seq` rnf b

data FuzzSingle = FuzzSingle Word8 FuzzLeaf
  deriving (Eq, Show, Generic)

instance Binary FuzzSingle
instance NFData FuzzSingle where
  rnf (FuzzSingle w l) = rnf w `seq` rnf l

data FuzzExpr
  = FLit FuzzLeaf
  | FNeg FuzzExpr
  | FAdd FuzzExpr FuzzExpr
  deriving (Eq, Show, Generic)

instance Binary FuzzExpr
instance NFData FuzzExpr where
  rnf (FLit l)   = rnf l
  rnf (FNeg e)   = rnf e
  rnf (FAdd a b) = rnf a `seq` rnf b

------------------------------------------------------------------------
-- NaN-safe equality & compatibility NFData wrappers (for deepseq < 1.4.3)

class EqFuzz a where
  eqFuzz :: a -> a -> Bool

instance EqFuzz Float where
  eqFuzz x y = (isNaN x && isNaN y) || x == y

instance EqFuzz Double where
  eqFuzz x y = (isNaN x && isNaN y) || x == y

instance EqFuzz a => EqFuzz (Complex a) where
  eqFuzz (a :+ b) (c :+ d) = eqFuzz a c && eqFuzz b d

instance (EqFuzz a, EqFuzz b, EqFuzz c) => EqFuzz (a, b, c) where
  eqFuzz (a1, b1, c1) (a2, b2, c2) = eqFuzz a1 a2 && eqFuzz b1 b2 && eqFuzz c1 c2

newtype EqVal a = EqVal a
  deriving (Show)

instance NFData a => NFData (EqVal a) where
  rnf (EqVal x) = rnf x

instance Eq a => EqFuzz (EqVal a) where
  eqFuzz (EqVal x) (EqVal y) = x == y

newtype NFingerprint = NFingerprint Fingerprint
  deriving (Eq, Show)

instance NFData NFingerprint where
  rnf (NFingerprint (Fingerprint a b)) = a `seq` b `seq` ()

newtype NOrdering = NOrdering Ordering
  deriving (Eq, Show)

instance NFData NOrdering where
  rnf (NOrdering o) = o `seq` ()

newtype NUArray = NUArray (UArray Int Word8)
  deriving (Eq, Show)

instance NFData NUArray where
  rnf (NUArray a) = rnf (bounds a) `seq` rnf (elems a)

#if MIN_VERSION_base(4,10,0)
newtype NTypeRep = NTypeRep TypeRep
  deriving (Eq, Show)

instance NFData NTypeRep where
  rnf (NTypeRep tr) = rnf (show tr)
#endif

newtype NVersion = NVersion Version
  deriving (Eq, Show)

instance NFData NVersion where
  rnf (NVersion (Version b t)) = rnf b `seq` rnf t

-- Compatibility NFData wrapper for Data.Semigroup newtypes (missing in deepseq < 1.4.3 / GHC 8.0).
newtype NWrappers = NWrappers (Monoid.Sum Int, Semigroup.Min Word8, Monoid.All, Semigroup.Arg Word16 Word8, (Int8, Int16))
  deriving (Eq, Show)

instance NFData NWrappers where
  rnf (NWrappers (Monoid.Sum a, Semigroup.Min b, Monoid.All c, Semigroup.Arg d e, fg)) =
    rnf a `seq` rnf b `seq` rnf c `seq` rnf d `seq` rnf e `seq` rnf fg

------------------------------------------------------------------------
-- Existential fuzz target & outcome helpers

data FuzzTarget = forall a. (NFData a, Show a, EqFuzz a) =>
  FuzzTarget String (Get a) [B.ByteString]

binTarget :: forall a. (Binary a, Eq a, Show a, NFData a)
          => String -> [a] -> FuzzTarget
binTarget name vals =
  FuzzTarget name (EqVal <$> (get :: Get a)) (map (L.toStrict . encode) vals)

splitChunks :: Int -> B.ByteString -> [B.ByteString]
splitChunks k bs
  | B.null bs = []
  | otherwise = let (h, t) = B.splitAt k bs in h : splitChunks k t

sameOutcome :: EqFuzz a
            => Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)
            -> Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)
            -> Bool
sameOutcome (Right (r1, o1, v1)) (Right (r2, o2, v2)) =
  r1 == r2 && o1 == o2 && eqFuzz v1 v2
sameOutcome (Left (r1, o1, _)) (Left (r2, o2, _)) =
  r1 == r2 && o1 == o2
sameOutcome _ _ = False

checkAccounting :: Int64
                -> Either (L.ByteString, ByteOffset, String) (L.ByteString, ByteOffset, a)
                -> Bool
checkAccounting totalLen res =
  case res of
    Right (r, off, _) -> off >= 0 && off + L.length r == totalLen
    Left  (r, off, _) -> off >= 0 && off + L.length r == totalLen

------------------------------------------------------------------------
-- Unified list of 47 fuzz targets

allFuzzTargets :: [FuzzTarget]
allFuzzTargets =
  [ binTarget "Bool"          [False, True]
  , FuzzTarget "Ordering"     (EqVal . NOrdering <$> (get :: Get Ordering))
      (map (L.toStrict . encode) [LT, EQ, GT])
  , binTarget "Word8"         [0, 1, 255 :: Word8]
  , binTarget "Word16"        [0, 0x0102, maxBound :: Word16]
  , binTarget "Word32"        [0, 0x01020304, maxBound :: Word32]
  , binTarget "Word64"        [0, 0x0102030405060708, maxBound :: Word64]
  , binTarget "Int"           [0, -1, minBound, maxBound :: Int]
  , binTarget "Integer"
      [0, 1, -1, 2147483647, -2147483648, 2147483648, -(2 ^ (100 :: Int)) :: Integer]
  , binTarget "Natural"
      [0, 1, 18446744073709551615, 18446744073709551616, 2 ^ (100 :: Int) :: Natural]
  , FuzzTarget "Float"        (get :: Get Float)
      (map (L.toStrict . encode) ([0.0, 1.0, -1.5, 1/0, -1/0] :: [Float]))
  , FuzzTarget "Double"       (get :: Get Double)
      (map (L.toStrict . encode) ([0.0, 1.0, -1.5, 1e-308, 1.7976931348623157e308] :: [Double]))
  , FuzzTarget "Complex Double" (get :: Get (Complex Double))
      (map (L.toStrict . encode) [1.0 :+ (-2.5 :: Double)])
  , binTarget "Ratio Int"     [0 % 1, 3 % 4, (-7) % 5 :: Ratio Int]
  , binTarget "Ratio Integer" [0 % 1, 3 % 4, (-(2 ^ (80 :: Int))) % 3 :: Ratio Integer]
  , binTarget "Fixed E3"      [0, 1.234, -99.999 :: Fixed.Fixed Fixed.E3]
  , binTarget "Char"          ['a', '\x00e9', '\x2603', '\x1f600']
  , binTarget "String"        ["", "hello", "\x2603\x1f600"]
  , binTarget "B.ByteString"  [B.empty, B.pack [1..16]]
  , binTarget "L.ByteString"  [L.empty, L.pack [1..16]]
  , binTarget "ShortByteString" [BS.empty, BS.pack [1..16]]
  , FuzzTarget "Fingerprint"  (EqVal . NFingerprint <$> (get :: Get Fingerprint))
      [L.toStrict (encode (Fingerprint 0x0102030405060708 0x1112131415161718))]
  , binTarget "Maybe Word8"   [Nothing, Just (7 :: Word8)]
  , binTarget "Either Word8 Word16" [Left 1, Right 0x0102 :: Either Word8 Word16]
  , binTarget "NonEmpty Word8" [1 :| [2, 3 :: Word8]]
  , binTarget "[Word8]"       [[], [1, 2, 3 :: Word8]]
  , binTarget "IntSet"        [IntSet.empty, IntSet.fromList [1, 2, 100]]
  , binTarget "IntMap Word8"  [IntMap.empty, IntMap.fromList [(1, 10), (2, 20 :: Word8)]]
  , binTarget "Seq Word8"     [Seq.empty, Seq.fromList [1, 2, 3 :: Word8]]
  , binTarget "Tree Word8"    [Tree.Node (1 :: Word8) [Tree.Node 2 []]]
  , binTarget "Array Int Word8" [listArray (0, 2) [1, 2, 3] :: Array Int Word8]
  , FuzzTarget "UArray Int Word8"
      (EqVal . NUArray <$> (get :: Get (UArray Int Word8)))
      [L.toStrict (encode (listArray (0, 2) [1, 2, 3] :: UArray Int Word8))]
#if MIN_VERSION_base(4,10,0)
  , FuzzTarget "TypeRep"
      (EqVal . NTypeRep <$> (get :: Get TypeRep))
      [L.toStrict (encode (typeOf (Just (1 :: Int)))), L.toStrict (encode (typeOf [()]))]
#endif
  , FuzzTarget "Version"
      (EqVal . NVersion <$> (get :: Get Version))
      [L.toStrict (encode (Version [0, 8, 9, 2] ["beta"]))]
  , FuzzTarget "Tuple5 & Wrappers"
      (EqVal . NWrappers <$> get)
      [L.toStrict (encode (Monoid.Sum (1 :: Int), Semigroup.Min (2 :: Word8), Monoid.All True,
                           Semigroup.Arg (3 :: Word16) (4 :: Word8), (5 :: Int8, 6 :: Int16)))]

  -- GHC.Generics ADTs (V1 uninhabited, single-ctor, sum + recursive)
  , binTarget "Generic FuzzVoid (V1)" ([] :: [FuzzVoid])
  , binTarget "Generic FuzzSingle" [FuzzSingle 1 FLeafEmpty, FuzzSingle 2 (FLeafPair 3 4)]
  , binTarget "Generic FuzzExpr"
      [FLit FLeafEmpty, FAdd (FNeg (FLit (FLeafByte 7))) (FLit (FLeafPair 1 0x0203))]

  -- IEEE-754 Float/Double primitives (exercises Data.Binary.FloatCast)
  , FuzzTarget "IEEE-754 Float (be/le/host)"
      ((,,) <$> getFloatbe <*> getFloatle <*> getFloathost)
      [L.toStrict (runPut (putFloatbe 1.5 <> putFloatle (-2.25) <> putFloathost 0.0))]
  , FuzzTarget "IEEE-754 Double (be/le/host)"
      ((,,) <$> getDoublebe <*> getDoublele <*> getDoublehost)
      [L.toStrict (runPut (putDoublebe 1.5 <> putDoublele (-2.25) <> putDoublehost 0.0))]

  -- Little-endian & host-endian integer/word primitives
  , FuzzTarget "LE/host Word & Int primitives"
      (EqVal <$> do
        a <- getWord16le; b <- getWord32le; c <- getWord64le
        d <- getWord16host; e <- getWord32host; f <- getWord64host
        g <- getInt8; h <- getInt16le; i <- getInt32le; j <- getInt64le
        k <- getInt16host; l <- getInt32host; m <- getInt64host
        return ((a, b, c, d, e, f), (g, h, i, j, k, l, m)))
      [L.toStrict (runPut (putWord16le 1 <> putWord32le 2 <> putWord64le 3
                        <> putWord16host 4 <> putWord32host 5 <> putWord64host 6
                        <> putInt8 (-1) <> putInt16le (-2) <> putInt32le (-3) <> putInt64le (-4)
                        <> putInt16host 5 <> putInt32host 6 <> putInt64host 7))]

  -- Get combinators (chunk-replay, rollback, isolate, skip, NUL scan)
  , FuzzTarget "isolate"
      (EqVal <$> do { n <- get :: Get Int; isolate n (many getWord8) })
      [L.toStrict (runPut (put (3 :: Int) <> putWord8 1 <> putWord8 2 <> putWord8 3))]
  , FuzzTarget "many getWord32be"
      (EqVal <$> many getWord32be)
      [B.pack [1..12]]
  , FuzzTarget "skip + bytesRead + isEmpty"
      (EqVal <$> do
        n <- get :: Get Int
        skip n
        pos <- bytesRead
        emp <- isEmpty
        rest <- getRemainingLazyByteString
        return (pos, emp, rest))
      [L.toStrict (runPut (put (4 :: Int) <> putWord32be 0x12345678))]
  , FuzzTarget "lookAhead / lookAheadM / lookAheadE"
      (EqVal <$> do
        a <- lookAhead getWord16be
        b <- lookAheadM (do w <- getWord8; if w < 128 then return (Just w) else return Nothing)
        c <- lookAheadE (do w <- getWord8; if even w then return (Right w) else return (Left w))
        rest <- getRemainingLazyByteString
        return (a, b, c, rest))
      [B.pack [1..8], B.pack [200, 1, 2, 3]]
  , FuzzTarget "Alternative (<|>) + label"
      (EqVal <$> label "alt-test"
        (    (do w <- getWord8; if w == 0 then fail "zero" else Left <$> getWord32be)
         <|> (Right <$> getWord16be)
         <|> empty))
      [B.pack [0, 1, 2, 3, 4], B.pack [1, 2, 3, 4, 5]]
  , FuzzTarget "getLazyByteString (length-prefixed)"
      (EqVal <$> (getInt64be >>= getLazyByteString))
      [L.toStrict (runPut (putInt64be 4 <> putWord32be 0xdeadbeef))]
  , FuzzTarget "getLazyByteStringNul"
      (EqVal <$> getLazyByteStringNul)
      [B.pack [1, 2, 3, 0, 4, 5]]
  ]
