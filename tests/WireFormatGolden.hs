{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
-- | Golden wire-format test vectors for 'Data.Binary' instances.
--
-- These tests lock down the exact byte-level encoding of core 'Binary'
-- instances so that optimizations or refactorings cannot accidentally
-- change the wire format.
module WireFormatGolden
  ( wireFormatGoldenFailures
  ) where

import           Data.Array.Unboxed    (UArray, listArray)
import qualified Data.ByteString       as B
import qualified Data.ByteString.Lazy  as L
import qualified Data.ByteString.Short as BS
import qualified Data.Fixed            as Fixed
import           Data.Int
import qualified Data.IntMap           as IntMap
import qualified Data.IntSet           as IntSet
import qualified Data.Map              as Map
import           Data.Ratio            ((%))
import qualified Data.Sequence         as Seq
import qualified Data.Set              as Set
#if MIN_VERSION_base(4,16,0)
import           Data.Tuple            (Solo(..))
#endif
import           Data.Word
import           GHC.Fingerprint       (Fingerprint(..))
import           GHC.Generics          (Generic)
import           Numeric.Natural       (Natural)

import           Data.Binary

-- | Generic-derived ADTs for testing GHC.Generics wire-format encoding:
-- a sum type with nullary/unary/product constructors, a recursive ADT
-- nesting it, and a single-constructor product (which emits no tag byte).
data Leaf
  = LeafEmpty
  | LeafByte Word8
  | LeafPair Word8 Word16
  deriving (Eq, Show, Generic)

instance Binary Leaf

data Expr
  = Lit Leaf
  | Neg Expr
  | Add Expr Expr
  deriving (Eq, Show, Generic)

instance Binary Expr

data SingleRec = SingleRec Word8 Leaf
  deriving (Eq, Show, Generic)

instance Binary SingleRec

-- | Helper to check a single golden vector for both 'encode' and 'decodeOrFail'.
-- Returns @Nothing@ on pass, or @Just diagnostic@ on mismatch.
check :: (Eq a, Show a, Binary a) => String -> a -> [Word8] -> Maybe String
check label val expected =
  let expectedBS = L.pack expected
      actualBS   = encode val
  in if actualBS /= expectedBS
       then Just (label ++ ": encode mismatch: expected " ++ show expected
                        ++ ", got " ++ show (L.unpack actualBS))
       else case decodeOrFail expectedBS of
              Left (_, pos, err) ->
                Just (label ++ ": decodeOrFail failed at " ++ show pos ++ ": " ++ err)
              Right (rest, consumed, decoded)
                | not (L.null rest) ->
                    Just (label ++ ": decodeOrFail left trailing bytes: " ++ show (L.unpack rest))
                | consumed /= fromIntegral (length expected) ->
                    Just (label ++ ": decodeOrFail consumed " ++ show consumed
                                ++ ", expected " ++ show (length expected))
                | decoded /= val ->
                    Just (label ++ ": decode mismatch: expected " ++ show val
                                ++ ", got " ++ show decoded)
                | otherwise -> Nothing

-- | 8-byte big-endian representation of a small non-negative Int (e.g. length prefix).
i64 :: Word8 -> [Word8]
i64 b = [0, 0, 0, 0, 0, 0, 0, b]

-- | Returns a list of failure descriptions; empty when all golden vectors pass.
wireFormatGoldenFailures :: [String]
wireFormatGoldenFailures =
  [ msg | Just msg <- vectors ]
  where
    vectors :: [Maybe String]
    vectors =
      [ check "()" () []

      , check "Bool False" False [0x00]
      , check "Bool True"  True  [0x01]

      , check "Ordering LT" LT [0x00]
      , check "Ordering EQ" EQ [0x01]
      , check "Ordering GT" GT [0x02]

      , check "Word8 0x00" (0x00 :: Word8) [0x00]
      , check "Word8 0xff" (0xff :: Word8) [0xff]
      , check "Word16" (0x0102 :: Word16) [0x01, 0x02]
      , check "Word32" (0x01020304 :: Word32) [0x01, 0x02, 0x03, 0x04]
      , check "Word64" (0x0102030405060708 :: Word64)
          [0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]

      , check "Int8 -1"   (-1 :: Int8)   [0xff]
      , check "Int8 -128" (minBound :: Int8) [0x80]
      , check "Int16 -1"  (-1 :: Int16)  [0xff, 0xff]
      , check "Int16 0x1234" (0x1234 :: Int16) [0x12, 0x34]
      , check "Int32 -1"  (-1 :: Int32)  [0xff, 0xff, 0xff, 0xff]
      , check "Int32 minBound" (minBound :: Int32) [0x80, 0x00, 0x00, 0x00]
      , check "Int64 -1"  (-1 :: Int64)
          [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      , check "Int64 0x0102030405060708" (0x0102030405060708 :: Int64)
          [0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]

      , check "Int 0"  (0 :: Int)  (i64 0)
      , check "Int -1" (-1 :: Int) [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      , check "Int 0x12345678" (0x12345678 :: Int)
          [0x00, 0x00, 0x00, 0x00, 0x12, 0x34, 0x56, 0x78]
      , check "Word 0" (0 :: Word) (i64 0)
      , check "Word 0x12345678" (0x12345678 :: Word)
          [0x00, 0x00, 0x00, 0x00, 0x12, 0x34, 0x56, 0x78]

      -- Integer: small (tag 0 + Int32) and big (tag 1 + sign + [Word8] LE)
      , check "Integer 0" (0 :: Integer) [0x00, 0x00, 0x00, 0x00, 0x00]
      , check "Integer 42" (42 :: Integer) [0x00, 0x00, 0x00, 0x00, 0x2a]
      , check "Integer -1" (-1 :: Integer) [0x00, 0xff, 0xff, 0xff, 0xff]
      , check "Integer maxBound Int32" (2147483647 :: Integer)
          [0x00, 0x7f, 0xff, 0xff, 0xff]
      , check "Integer minBound Int32" (-2147483648 :: Integer)
          [0x00, 0x80, 0x00, 0x00, 0x00]
      , check "Integer 2^31 (big)" (2147483648 :: Integer)
          ([0x01, 0x01] ++ i64 4 ++ [0x00, 0x00, 0x00, 0x80])
      , check "Integer -(2^31+1) (big)" (-2147483649 :: Integer)
          ([0x01, 0xff] ++ i64 4 ++ [0x01, 0x00, 0x00, 0x80])
      , check "Integer 9-byte big" (0x010203040506070809 :: Integer)
          ([0x01, 0x01] ++ i64 9 ++ [0x09, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01])

      -- Natural: small (tag 0 + Word64) and big (tag 1 + [Word8] LE)
      , check "Natural 0" (0 :: Natural) (0x00 : i64 0)
      , check "Natural 42" (42 :: Natural) (0x00 : i64 42)
      , check "Natural maxBound Word64" (18446744073709551615 :: Natural)
          [0x00, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      , check "Natural 2^64 (big)" (18446744073709551616 :: Natural)
          ([0x01] ++ i64 9 ++ [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01])
      , check "Natural 9-byte big" (0x010203040506070809 :: Natural)
          ([0x01] ++ i64 9 ++ [0x09, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01])

      -- Float / Double: decodeFloat (Integer, Int) format
      , check "Float 0.0" (0.0 :: Float)
          ([0x00, 0x00, 0x00, 0x00, 0x00] ++ i64 0)
      , check "Float 1.0" (1.0 :: Float)
          [0x00, 0x00, 0x80, 0x00, 0x00, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xe9]
      , check "Double 0.0" (0.0 :: Double)
          ([0x00, 0x00, 0x00, 0x00, 0x00] ++ i64 0)
      , check "Double 1.0" (1.0 :: Double)
          ([0x01, 0x01] ++ i64 7 ++ [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x10]
           ++ [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xcc])
      , check "Double -1.5" (-1.5 :: Double)
          ([0x01, 0xff] ++ i64 7 ++ [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x18]
           ++ [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xcc])

      -- Char (UTF-8) & String
      , check "Char ASCII"  'a'       [0x61]
      , check "Char 2-byte" '\x00e9'  [0xc3, 0xa9]
      , check "Char 3-byte" '\x2603'  [0xe2, 0x98, 0x83]
      , check "Char 4-byte" '\x1f600' [0xf0, 0x9f, 0x98, 0x80]
      , check "String empty" ""       (i64 0)
      , check "String hi"    "hi"     (i64 2 ++ [0x68, 0x69])

      -- Sum / compound types
      , check "Maybe Nothing" (Nothing :: Maybe Word8) [0x00]
      , check "Maybe Just 7"  (Just 7  :: Maybe Word8) [0x01, 0x07]
      , check "Either Left"   (Left 7       :: Either Word8 Word16) [0x00, 0x07]
      , check "Either Right"  (Right 0x0102 :: Either Word8 Word16) [0x01, 0x01, 0x02]
#if MIN_VERSION_base(4,18,0)
      , check "Solo Word16"   (MkSolo 0x0102 :: Solo Word16) [0x01, 0x02]
#elif MIN_VERSION_base(4,16,0)
      , check "Solo Word16"   (Solo 0x0102 :: Solo Word16) [0x01, 0x02]
#endif
      , check "Ratio Int"     (3 % 4 :: Rational)
          ([0x00, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x00, 0x04])
      , check "Fixed E2"      (1.23 :: Fixed.Fixed Fixed.E2)
          [0x00, 0x00, 0x00, 0x00, 0x7b]
      , check "Fingerprint"
          (Fingerprint 0x0102030405060708 0x1112131415161718)
          [ 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08
          , 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18
          ]

      -- Lists & ByteStrings
      , check "[Word8] empty" ([] :: [Word8]) (i64 0)
      , check "[Word8] 1..3"  ([1, 2, 3] :: [Word8]) (i64 3 ++ [1, 2, 3])
      , check "B.ByteString"  (B.pack [1, 2, 3]) (i64 3 ++ [1, 2, 3])
      , check "L.ByteString"  (L.pack [1, 2, 3]) (i64 3 ++ [1, 2, 3])
      , check "ShortByteString" (BS.pack [1, 2, 3]) (i64 3 ++ [1, 2, 3])

      -- Containers & Arrays
      , check "Set Word8" (Set.fromList [1, 3, 5 :: Word8]) (i64 3 ++ [1, 3, 5])
      , check "Map Word8 Word8" (Map.fromList [(1 :: Word8, 10 :: Word8), (2, 20)])
          (i64 2 ++ [1, 10, 2, 20])
      , check "IntSet" (IntSet.fromList [1, 2])
          (i64 2 ++ i64 1 ++ i64 2)
      , check "IntMap Word8" (IntMap.fromList [(1, 10), (2, 20 :: Word8)])
          (i64 2 ++ i64 1 ++ [10] ++ i64 2 ++ [20])
      , check "Seq Word8" (Seq.fromList [1, 2, 3 :: Word8]) (i64 3 ++ [1, 2, 3])
      , check "UArray Int Word8" (listArray (0, 2) [10, 20, 30] :: UArray Int Word8)
          (i64 0 ++ i64 2 ++ [10, 20, 30])

      -- GHC.Generics-derived ADTs (sum, product, single-constructor, nested & recursive)
      , check "Generic LeafEmpty" LeafEmpty [0x00]
      , check "Generic LeafByte"  (LeafByte 0x2a) [0x01, 0x2a]
      , check "Generic LeafPair"  (LeafPair 0x05 0x0102) [0x02, 0x05, 0x01, 0x02]
      , check "Generic SingleRec (no tag)" (SingleRec 0x09 (LeafByte 0x0a))
          [0x09, 0x01, 0x0a]
      , check "Generic Expr Lit" (Lit LeafEmpty) [0x00, 0x00]
      , check "Generic Expr recursive nested"
          (Add (Neg (Lit (LeafByte 7))) (Lit (LeafPair 1 0x0203)))
          [0x02, 0x01, 0x00, 0x01, 0x07, 0x00, 0x02, 0x01, 0x02, 0x03]
      ]
