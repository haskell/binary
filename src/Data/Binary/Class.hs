{-# LANGUAGE CPP, FlexibleContexts #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE Trustworthy #-}

#if defined(__GLASGOW_HASKELL__) && !defined(BINARY_PORTABLE)
#define HAS_GHC_OPTS
#endif

#if defined(HAS_GHC_OPTS) && MIN_VERSION_base(4,15,0)
{-# LANGUAGE MagicHash, UnboxedTuples #-}
#define HAS_GHC_BIGNUM
#endif

#if defined(__GLASGOW_HASKELL__) && !defined(__HADDOCK__)
#include "MachDeps.h"
#endif

#if defined(MIN_VERSION_GLASGOW_HASKELL) && MIN_VERSION_GLASGOW_HASKELL(9,10,0,0) && !defined(BINARY_PORTABLE)
#define HS_UNALIGNED_ADDR_PRIMOPS_AVAILABLE
#endif

#if MIN_VERSION_base(4,16,0)
#define HAS_TYPELITS_CHAR
#endif

#if MIN_VERSION_base(4,17,0)
#define HAS_GENERICALLY
#endif

-----------------------------------------------------------------------------
-- |
-- Module      : Data.Binary.Class
-- Copyright   : Lennart Kolmodin
-- License     : BSD3-style (see LICENSE)
--
-- Maintainer  : Lennart Kolmodin <kolmodin@gmail.com>
-- Stability   : unstable
-- Portability : portable to Hugs and GHC. Requires the FFI and some flexible instances
--
-- Typeclass and instances for binary serialization.
--
-----------------------------------------------------------------------------

module Data.Binary.Class (

    -- * The Binary class
      Binary(..)

    -- * Support for generics
    , GBinaryGet(..)
    , GBinaryPut(..)

    ) where

#ifdef HAS_GHC_OPTS
import GHC.Base (unsafeChr)
#else
import Data.Char (chr)
#endif
import Data.Word
import Data.Bits
import Data.Int
import Data.Complex (Complex(..))
import Data.Proxy (Proxy(..))
import Data.Void

import Data.Binary.Put
import Data.Binary.Get

import qualified Data.Monoid as Monoid
#if !MIN_VERSION_base(4,11,0)
import Data.Monoid ((<>))
#endif
import Data.Functor.Identity (Identity (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Semigroup     as Semigroup
import Control.Monad

import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as L
#ifdef HAS_GHC_OPTS
import qualified Data.ByteString.Builder.Prim as Prim
#endif

import Data.Binary.Get.Internal (readNWith, tryReadN)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
#ifdef HAS_GHC_BIGNUM
import qualified Data.ByteString.Builder.Internal as BBI
import Foreign.Ptr (plusPtr)
import GHC.Exts (Addr#, Int(..), Ptr(..), Word(..))
#if __GLASGOW_HASKELL__ >= 902
import GHC.Exts (Double(..), decodeDouble_Int64#)
import GHC.Int (Int64(..))
#endif
#ifdef HS_UNALIGNED_ADDR_PRIMOPS_AVAILABLE
import GHC.Exts (readWord8OffAddrAsWord32#, readWord8OffAddrAsWord64#)
import GHC.IO (IO(..))
import GHC.Word (Word32(..), Word64(..))
#endif
import GHC.Num.Integer (Integer(IS), integerFromAddr, integerSizeInBase#, integerToAddr)
import GHC.Num.Natural (naturalFromAddr, naturalFromWord, naturalSizeInBase#, naturalToAddr)
#endif
import qualified Data.List as List

-- And needed for the instances:
#if defined(__GLASGOW_HASKELL__) && MIN_VERSION_base(4,10,0)
import Type.Reflection
import Type.Reflection.Unsafe
import Data.Kind (Type)
import GHC.Exts (TYPE, RuntimeRep(..), VecCount, VecElem)
#endif
import qualified Data.ByteString as B
import qualified Data.ByteString.Short as BS
import qualified Data.Map        as Map
import qualified Data.Set        as Set
import qualified Data.IntMap     as IntMap
import qualified Data.IntSet     as IntSet
import qualified Data.Ratio      as R

import qualified Data.Tree as T

import Data.Array.Unboxed

import GHC.Generics

import Numeric.Natural

import qualified Data.Fixed as Fixed

#if __GLASGOW_HASKELL__ >= 901
import GHC.Exts (Levity(Lifted,Unlifted))
#endif

--
-- This isn't available in older Hugs or older GHC
--
import qualified Data.Sequence as Seq
import qualified Data.Foldable as Fold

import GHC.Fingerprint

import Data.Version (Version(..))

------------------------------------------------------------------------

-- Factored into two classes because this makes GHC optimize the
-- instances faster.  This doesn't matter for builds of binary,
-- but it matters a lot for end-users who write 'instance Binary T'.
-- See also: https://ghc.haskell.org/trac/ghc/ticket/9630
class GBinaryPut f where
    gput :: f t -> Put

class GBinaryGet f where
    gget :: Get (f t)

-- | The 'Binary' class provides 'put' and 'get', methods to encode and
-- decode a Haskell value to a lazy 'ByteString'. It mirrors the 'Read' and
-- 'Show' classes for textual representation of Haskell types, and is
-- suitable for serialising Haskell values to disk, over the network.
--
-- For decoding and generating simple external binary formats (e.g. C
-- structures), Binary may be used, but in general is not suitable
-- for complex protocols. Instead use the 'Put' and 'Get' primitives
-- directly.
--
-- Instances of Binary should satisfy the following property:
--
-- > decode . encode == id
--
-- That is, the 'get' and 'put' methods should be the inverse of each
-- other. A range of instances are provided for basic Haskell types.
--
class Binary t where
    -- | Encode a value in the Put monad.
    put :: t -> Put
    -- | Decode a value in the Get monad
    get :: Get t

    -- | Encode a list of values in the Put monad.
    -- The default implementation may be overridden to be more efficient
    -- but must still have the same encoding format.
    putList :: [t] -> Put
    putList = defaultPutList

    default put :: (Generic t, GBinaryPut (Rep t)) => t -> Put
    put = gput . from

    default get :: (Generic t, GBinaryGet (Rep t)) => Get t
    get = to `fmap` gget

{-# INLINE defaultPutList #-}
defaultPutList :: Binary a => [a] -> Put
defaultPutList xs = put (List.length xs) <> putBuilder (List.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty xs)

#ifdef HAS_GENERICALLY
instance (Generic a, GBinaryPut (Rep a), GBinaryGet (Rep a)) => Binary (Generically a) where
  put :: Generically a -> Put
  put (Generically a) = gput (from a)

  get :: Get (Generically a)
  get = Generically . to <$> gget
#endif

------------------------------------------------------------------------
-- Simple instances

-- Void never gets written nor reconstructed since it's impossible to have a
-- value of that type

-- | @since 0.8.0.0
instance Binary Void where
    put     = absurd
    get     = mzero

-- The () type need never be written to disk: values of singleton type
-- can be reconstructed from the type alone
instance Binary () where
    {-# INLINE put #-}
    put ()  = mempty
    {-# INLINE get #-}
    get     = return ()

instance Binary (Proxy a) where
    {-# INLINE put #-}
    put Proxy = pure ()
    {-# INLINE get #-}
    get       = pure Proxy

-- Bools are encoded as a byte in the range 0 .. 1
instance Binary Bool where
    {-# INLINE put #-}
    put     = putWord8 . fromIntegral . fromEnum
#ifdef HAS_GHC_OPTS
    putList xs = put (List.length xs)
        <> putBuilder (Prim.primMapListFixed ((fromIntegral . fromEnum) Prim.>$< Prim.word8) xs)
#endif
    {-# INLINE get #-}
    get     = getWord8 >>= toBool
      where
        toBool 0 = return False
        toBool 1 = return True
        toBool c = fail ("Could not map value " ++ show c ++ " to Bool")

-- Values of type 'Ordering' are encoded as a byte in the range 0 .. 2
instance Binary Ordering where
    {-# INLINE put #-}
    put     = putWord8 . fromIntegral . fromEnum
#ifdef HAS_GHC_OPTS
    putList xs = put (List.length xs)
        <> putBuilder (Prim.primMapListFixed ((fromIntegral . fromEnum) Prim.>$< Prim.word8) xs)
#endif
    {-# INLINE get #-}
    get     = getWord8 >>= toOrd
      where
        toOrd 0 = return LT
        toOrd 1 = return EQ
        toOrd 2 = return GT
        toOrd c = fail ("Could not map value " ++ show c ++ " to Ordering")

------------------------------------------------------------------------
-- Words and Ints

-- Words8s are written as bytes
instance Binary Word8 where
    {-# INLINE put #-}
    put     = putWord8
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.word8 xs)
#endif
    {-# INLINE get #-}
    get     = getWord8

-- Words16s are written as 2 bytes in big-endian (network) order
instance Binary Word16 where
    {-# INLINE put #-}
    put     = putWord16be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.word16BE xs)
#endif
    {-# INLINE get #-}
    get     = getWord16be

-- Words32s are written as 4 bytes in big-endian (network) order
instance Binary Word32 where
    {-# INLINE put #-}
    put     = putWord32be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.word32BE xs)
#endif
    {-# INLINE get #-}
    get     = getWord32be

-- Words64s are written as 8 bytes in big-endian (network) order
instance Binary Word64 where
    {-# INLINE put #-}
    put     = putWord64be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.word64BE xs)
#endif
    {-# INLINE get #-}
    get     = getWord64be

-- Int8s are written as a single byte.
instance Binary Int8 where
    {-# INLINE put #-}
    put     = putInt8
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.int8 xs)
#endif
    {-# INLINE get #-}
    get     = getInt8

-- Int16s are written as a 2 bytes in big endian format
instance Binary Int16 where
    {-# INLINE put #-}
    put     = putInt16be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.int16BE xs)
#endif
    {-# INLINE get #-}
    get     = getInt16be

-- Int32s are written as a 4 bytes in big endian format
instance Binary Int32 where
    {-# INLINE put #-}
    put     = putInt32be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.int32BE xs)
#endif
    {-# INLINE get #-}
    get     = getInt32be

-- Int64s are written as a 8 bytes in big endian format
instance Binary Int64 where
    {-# INLINE put #-}
    put     = putInt64be
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed Prim.int64BE xs)
#endif
    {-# INLINE get #-}
    get     = getInt64be

------------------------------------------------------------------------

-- Words are are written as Word64s, that is, 8 bytes in big endian format
instance Binary Word where
    {-# INLINE put #-}
    put     = putWord64be . fromIntegral
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed (fromIntegral Prim.>$< Prim.word64BE) xs)
#endif
    {-# INLINE get #-}
    get     = liftM fromIntegral getWord64be

-- Ints are are written as Int64s, that is, 8 bytes in big endian format
instance Binary Int where
    {-# INLINE put #-}
    put     = putInt64be . fromIntegral
#ifdef HAS_GHC_OPTS
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed (fromIntegral Prim.>$< Prim.int64BE) xs)
#endif
    {-# INLINE get #-}
    get     = liftM fromIntegral getInt64be

------------------------------------------------------------------------
--
-- Portable, and pretty efficient, serialisation of Integer
--

-- Fixed-size type for a subset of Integer
type SmallInt = Int32

-- Integers are encoded in two ways: if they fit inside a SmallInt,
-- they're written as a byte tag, and that value.  If the Integer value
-- is too large to fit in a SmallInt, it is written as a byte array,
-- along with a sign and length field.

instance Binary Integer where

    {-# INLINE put #-}
#ifdef HAS_GHC_BIGNUM
    put n = case n of
        IS x# ->
          let i = I# x#
          in if i >= fromIntegral (minBound :: SmallInt) && i <= fromIntegral (maxBound :: SmallInt)
               then putBuilder (Prim.primFixed (Prim.word8 Prim.>*< Prim.int32BE) (0, fromIntegral i))
               else putBigInteger n
        _ -> putBigInteger n
#else
    put n | n >= lo && n <= hi =
#ifdef HAS_GHC_OPTS
        putBuilder (Prim.primFixed (Prim.word8 Prim.>*< Prim.int32BE) (0, fromIntegral n))
#else
        putWord8 0 <> putInt32be (fromIntegral n)
#endif
     where
        lo = fromIntegral (minBound :: SmallInt) :: Integer
        hi = fromIntegral (maxBound :: SmallInt) :: Integer

    put n = putBigInteger n
#endif

    -- Safety of tryReadN: checks bufHasN 5 s; peekSmallInteger reads at most
    -- 5 bytes (tag 0 + Int32 BE).
    {-# INLINE get #-}
    get = tryReadN 5 peekSmallInteger getIntegerSlow

peekSmallInteger :: Ptr (Maybe (Int, Integer)) -> IO (Maybe (Int, Integer))
peekSmallInteger ptr = do
    tag <- peekByteOff ptr 0 :: IO Word8
    if tag == 0
      then do
        i <- peekInt32BE ptr 1
        let n = fromIntegral i :: Integer
        n `seq` return (Just (5, n))
      else return Nothing
{-# INLINE peekSmallInteger #-}

getIntegerSlow :: Get Integer
getIntegerSlow = do
    tag <- get :: Get Word8
    case tag of
        0 -> do i <- get :: Get SmallInt
                return $! fromIntegral i
        1 -> getBigInteger
        _ -> fail ("Data.Binary.get @Integer: invalid tag " ++ show tag)
{-# NOINLINE getIntegerSlow #-}

#ifdef HAS_GHC_BIGNUM
-- Write exactly @len@ bytes directly into the Builder's output buffer.
-- Safety: BBI.ensureFree len guarantees that the BufferRange has at least
-- @len@ writable bytes starting at @op@, and callers pass the exact byte count
-- produced by integerSizeInBase# / naturalSizeInBase#.
putBuilderAddr :: Int -> (Addr# -> IO Word) -> Put
putBuilderAddr len write =
    putBuilder (BBI.ensureFree len <> BBI.builder (\k (BBI.BufferRange op ope) -> do
      _ <- case op of Ptr addr# -> write addr#
      k (BBI.BufferRange (op `plusPtr` len) ope)))
{-# INLINE putBuilderAddr #-}
#endif

putBigInteger :: Integer -> Put
#ifdef HAS_GHC_BIGNUM
putBigInteger n =
    putWord8 1
    <> putWord8 sign
    <> put len
    <> putBuilderAddr len (\addr# -> integerToAddr an addr# 0#)
  where
    an = abs n
    sign = if n < 0 then 255 else 1 :: Word8
    len = fromIntegral (W# (integerSizeInBase# 256## an)) :: Int
#else
putBigInteger n =
    putWord8 1
    <> put sign
    <> put (unroll (abs n))         -- unroll the bytes
  where
    sign = fromIntegral (signum n) :: Word8
#endif
{-# NOINLINE putBigInteger #-}

getBigInteger :: Get Integer
#ifdef HAS_GHC_BIGNUM
getBigInteger = do
    sign <- getWord8
    if sign /= 1 && sign /= 255
      then fail ("Data.Binary.get @Integer: invalid sign " ++ show sign)
      else do
        n <- get :: Get Int
        if n < 0
          then fail "Data.Binary.get @Integer: negative length"
          else do
            v <- if n == 0
                   then return 0
                   -- Safety of readNWith: ensures n > 0 bytes are available in the
                   -- buffer and keeps the underlying ForeignPtr alive across
                   -- integerFromAddr, which performs a pure read of those n bytes.
                   else readNWith n $ \(Ptr addr#) ->
                          case fromIntegral n of
                            W# w# -> integerFromAddr w# addr# 0#
            return $! if sign == 1 then v else - v
#else
getBigInteger = do
    sign <- get :: Get Word8
    if sign /= 1 && sign /= 255
      then fail ("Data.Binary.get @Integer: invalid sign " ++ show sign)
      else do
        bytes <- get
        let v = roll bytes
        return $! if sign == 1 then v else - v
#endif
{-# NOINLINE getBigInteger #-}

-- | @since 0.8.0.0
deriving instance Binary (Fixed.Fixed a)

#ifndef HAS_GHC_BIGNUM
--
-- Fold and unfold an Integer/Natural to and from a list of its little-endian
-- bytes without O(n^2) byte-by-byte shifts.
--
unroll :: (Integral a, Bits a) => a -> [Word8]
unroll 0 = []
unroll i =
    let w = fromIntegral i :: Word64
        rest = i `shiftR` 64
    in if rest == 0
         then emitLast w
         else fromIntegral w
            : fromIntegral (w `shiftR` 8)
            : fromIntegral (w `shiftR` 16)
            : fromIntegral (w `shiftR` 24)
            : fromIntegral (w `shiftR` 32)
            : fromIntegral (w `shiftR` 40)
            : fromIntegral (w `shiftR` 48)
            : fromIntegral (w `shiftR` 56)
            : unroll rest
  where
    emitLast 0 = []
    emitLast w = fromIntegral w : emitLast (w `shiftR` 8)

roll :: (Integral a, Bits a) => [Word8] -> a
roll [] = 0
roll bs = combine 64 (chunk8 bs)
  where
    chunk8 [] = []
    chunk8 (b0:b1:b2:b3:b4:b5:b6:b7:rest) =
      let w :: Word64
          w = fromIntegral b0
            .|. (fromIntegral b1 `shiftL` 8)
            .|. (fromIntegral b2 `shiftL` 16)
            .|. (fromIntegral b3 `shiftL` 24)
            .|. (fromIntegral b4 `shiftL` 32)
            .|. (fromIntegral b5 `shiftL` 40)
            .|. (fromIntegral b6 `shiftL` 48)
            .|. (fromIntegral b7 `shiftL` 56)
      in w `seq` fromIntegral w : chunk8 rest
    chunk8 xs = [packSmall 0 0 xs]

    packSmall acc _ [] = acc
    packSmall acc sh (b:rest) =
      let acc' = acc .|. (fromIntegral b `shiftL` sh)
      in acc' `seq` packSmall acc' (sh + 8) rest

    combine _ []  = 0
    combine _ [x] = x
    combine sh xs = sh `seq` combine (sh * 2) (pair sh xs)

    pair _ []          = []
    pair _ [x]         = [x]
    pair sh (a:b:rest) =
      let ab = a .|. (b `shiftL` sh)
      in ab `seq` ab : pair sh rest
#endif

-- Fixed-size type for a subset of Natural
type NaturalWord = Word64

-- | @since 0.7.3.0
instance Binary Natural where
    {-# INLINE put #-}
    put n | n <= hi =
#ifdef HAS_GHC_OPTS
        putBuilder (Prim.primFixed (Prim.word8 Prim.>*< Prim.word64BE) (0, fromIntegral n))
#else
        putWord8 0
        <> put (fromIntegral n :: NaturalWord)  -- fast path
#endif
     where
        hi = fromIntegral (maxBound :: NaturalWord) :: Natural

    put n = putBigNatural n

    -- Safety of tryReadN: checks bufHasN 9 s; peekSmallNatural reads at most
    -- 9 bytes (tag 0 + Word64 BE).
    {-# INLINE get #-}
    get = tryReadN 9 peekSmallNatural getNaturalSlow

word64ToNatural :: Word64 -> Natural
#ifdef HAS_GHC_BIGNUM
word64ToNatural w
  | finiteBitSize (0 :: Word) >= 64 = naturalFromWord (fromIntegral w)
  | otherwise                       = fromIntegral w
#else
word64ToNatural = fromIntegral
#endif
{-# INLINE word64ToNatural #-}

peekSmallNatural :: Ptr (Maybe (Int, Natural)) -> IO (Maybe (Int, Natural))
peekSmallNatural ptr = do
    tag <- peekByteOff ptr 0 :: IO Word8
    if tag == 0
      then do
        w <- peekInt64BE ptr 1
        let n = word64ToNatural (fromIntegral w :: Word64)
        n `seq` return (Just (9, n))
      else return Nothing
{-# INLINE peekSmallNatural #-}

getNaturalSlow :: Get Natural
getNaturalSlow = do
    tag <- get :: Get Word8
    case tag of
        0 -> do w <- get :: Get NaturalWord
                return $! word64ToNatural w
        1 -> getBigNatural
        _ -> fail ("Data.Binary.get @Natural: invalid tag " ++ show tag)
{-# NOINLINE getNaturalSlow #-}

putBigNatural :: Natural -> Put
#ifdef HAS_GHC_BIGNUM
putBigNatural n =
    putWord8 1
    <> put len
    <> putBuilderAddr len (\addr# -> naturalToAddr n addr# 0#)
  where
    len = fromIntegral (W# (naturalSizeInBase# 256## n)) :: Int
#else
putBigNatural n =
    putWord8 1
    <> put (unroll n)               -- unroll the bytes
#endif
{-# NOINLINE putBigNatural #-}

getBigNatural :: Get Natural
#ifdef HAS_GHC_BIGNUM
getBigNatural = do
    n <- get :: Get Int
    if n < 0
      then fail "Data.Binary.get @Natural: negative length"
      else if n == 0
        then return 0
        -- Safety of readNWith: ensures n > 0 bytes are available in the buffer
        -- and keeps the underlying ForeignPtr alive across naturalFromAddr,
        -- which performs a pure read of those n bytes.
        else readNWith n $ \(Ptr addr#) ->
               case fromIntegral n of
                 W# w# -> naturalFromAddr w# addr# 0#
#else
getBigNatural = do
    bytes <- get
    return $! roll bytes
#endif
{-# NOINLINE getBigNatural #-}

instance (Binary a,Integral a) => Binary (R.Ratio a) where
    {-# INLINABLE put #-}
    put r = put (R.numerator r) <> put (R.denominator r)
    {-# INLINABLE get #-}
    get = do
        n <- get
        d <- get
        if d == 0
          then fail "zero denominator"
          else if d < 0 && negate d <= 0
            then fail "Data.Binary.get @Ratio: denominator overflow"
            else if n < 0 && negate n <= 0
              then if d < 0
                     then fail "Data.Binary.get @Ratio: arithmetic overflow"
                     else if d == 1
                       then pure $! (n R.% d)
                       else if even d
                         then pure $! ((n `quot` 2) R.% (d `quot` 2))
                         else fail "Data.Binary.get @Ratio: arithmetic overflow"
              else pure $! (n R.% d)

instance Binary a => Binary (Complex a) where
    {-# INLINE put #-}
    put (r :+ i) = put (r, i)
    {-# INLINE get #-}
    get = (\(r,i) -> r :+ i) <$> get

------------------------------------------------------------------------

-- | Uses WTF-8 (like UTF-8, but surrogates are allowed).
instance Binary Char where
    put = putCharUtf8
    putList str = put (List.length str) <> putStringUtf8 str
    get = do
        w <- fmap fromIntegral getWord8
        if w < 0x80
            then getChr w
            else getCharMultiByte w

getCharMultiByte :: Int -> Get Char
getCharMultiByte w =
    if
        | w < 0xc2 -> invalid -- continuation byte or overlong encoding
        | w < 0xe0 -> do
            x <- getWord8 >>= continuationByte
            getChr ((x .&. 0x3f) .|. ((w .&. 0x1f) `shiftL` 6))
        | w < 0xf0  -> do
            x <- getWord8 >>= continuationByte
            when (w == 0xe0 && x < 0xa0) invalid -- overlong encoding
            y <- getWord8 >>= continuationByte
            getChr ((y .&. 0x3f) .|. ((x .&. 0x3f) `shiftL` 6) .|. ((w .&. 0x0f) `shiftL` 12))
        | w < 0xf5 -> do
            x <- getWord8 >>= continuationByte
            when (w == 0xf0 && x < 0x90) invalid -- overlong encoding
            when (w == 0xf4 && x > 0x8f) invalid -- outside of Unicode range
            y <- getWord8 >>= continuationByte
            z <- getWord8 >>= continuationByte
            getChr ((z .&. 0x3f) .|. ((y .&. 0x3f) `shiftL` 6) .|. ((x .&. 0x3f) `shiftL` 12) .|. ((w .&. 0x07) `shiftL` 18))
        | otherwise -> invalid
  where
    invalid :: Get a
    invalid = fail "invalid Char encoding"

    continuationByte :: Word8 -> Get Int
    continuationByte x =
        let x' = x .&. 0xc0
        in if x' == 0x80
            then pure (fromIntegral x)
            else invalid -- no continuation byte
{-# NOINLINE getCharMultiByte #-}

-- Safety of unsafeChr: getChr is private to this module and only called from
-- the four WTF-8 branches of Binary Char's get, which statically guarantee
-- 0 <= i <= 0x10ffff:
--   1-byte (w < 0x80):                       0x00000 .. 0x00007f
--   2-byte (0xc2 <= w <= 0xdf):              0x00080 .. 0x0007ff
--   3-byte (0xe0 <= w <= 0xef, not < 0x800): 0x00800 .. 0x00ffff
--   4-byte (0xf0 <= w <= 0xf4, w==0xf4 => x<=0x8f): 0x10000 .. 0x10ffff
getChr :: Int -> Get Char
#ifdef HAS_GHC_OPTS
getChr i = pure $! unsafeChr i
#else
getChr i = pure $! chr i
#endif
{-# INLINE getChr #-}

------------------------------------------------------------------------
-- Instances for the first few tuples

instance (Binary a, Binary b) => Binary (a,b) where
    {-# INLINE put #-}
    put (a,b)           = put a <> put b
    {-# INLINE get #-}
    get                 = liftM2 (,) get get

instance (Binary a, Binary b, Binary c) => Binary (a,b,c) where
    {-# INLINE put #-}
    put (a,b,c)         = put a <> put b <> put c
    {-# INLINE get #-}
    get                 = liftM3 (,,) get get get

instance (Binary a, Binary b, Binary c, Binary d) => Binary (a,b,c,d) where
    {-# INLINE put #-}
    put (a,b,c,d)       = put a <> put b <> put c <> put d
    {-# INLINE get #-}
    get                 = liftM4 (,,,) get get get get

instance (Binary a, Binary b, Binary c, Binary d, Binary e) => Binary (a,b,c,d,e) where
    {-# INLINE put #-}
    put (a,b,c,d,e)     = put a <> put b <> put c <> put d <> put e
    {-# INLINE get #-}
    get                 = liftM5 (,,,,) get get get get get

--
-- and now just recurse:
--

instance (Binary a, Binary b, Binary c, Binary d, Binary e, Binary f)
        => Binary (a,b,c,d,e,f) where
    {-# INLINE put #-}
    put (a,b,c,d,e,f)   = put (a,(b,c,d,e,f))
    {-# INLINE get #-}
    get                 = do (a,(b,c,d,e,f)) <- get ; return (a,b,c,d,e,f)

instance (Binary a, Binary b, Binary c, Binary d, Binary e, Binary f, Binary g)
        => Binary (a,b,c,d,e,f,g) where
    {-# INLINE put #-}
    put (a,b,c,d,e,f,g) = put (a,(b,c,d,e,f,g))
    {-# INLINE get #-}
    get                 = do (a,(b,c,d,e,f,g)) <- get ; return (a,b,c,d,e,f,g)

instance (Binary a, Binary b, Binary c, Binary d, Binary e,
          Binary f, Binary g, Binary h)
        => Binary (a,b,c,d,e,f,g,h) where
    {-# INLINE put #-}
    put (a,b,c,d,e,f,g,h) = put (a,(b,c,d,e,f,g,h))
    {-# INLINE get #-}
    get                   = do (a,(b,c,d,e,f,g,h)) <- get ; return (a,b,c,d,e,f,g,h)

instance (Binary a, Binary b, Binary c, Binary d, Binary e,
          Binary f, Binary g, Binary h, Binary i)
        => Binary (a,b,c,d,e,f,g,h,i) where
    {-# INLINE put #-}
    put (a,b,c,d,e,f,g,h,i) = put (a,(b,c,d,e,f,g,h,i))
    {-# INLINE get #-}
    get                     = do (a,(b,c,d,e,f,g,h,i)) <- get ; return (a,b,c,d,e,f,g,h,i)

instance (Binary a, Binary b, Binary c, Binary d, Binary e,
          Binary f, Binary g, Binary h, Binary i, Binary j)
        => Binary (a,b,c,d,e,f,g,h,i,j) where
    {-# INLINE put #-}
    put (a,b,c,d,e,f,g,h,i,j) = put (a,(b,c,d,e,f,g,h,i,j))
    {-# INLINE get #-}
    get                       = do (a,(b,c,d,e,f,g,h,i,j)) <- get ; return (a,b,c,d,e,f,g,h,i,j)

------------------------------------------------------------------------
-- Container types

deriving instance Binary a => Binary (Identity a)

instance Binary a => Binary [a] where
    put = putList
    {-# INLINABLE get #-}
    get = do n <- get :: Get Int
             getMany n

-- | @'getMany' n@ get @n@ elements in order, without blowing the stack.
getMany :: Binary a => Int -> Get [a]
getMany n
    | n < 0     = fail "getMany: negative length"
    | otherwise = go [] n
 where
    go xs 0 = return $! reverse xs
    go xs i = do x <- get
                 -- we must seq x to avoid stack overflows due to laziness in
                 -- (>>=)
                 x `seq` go (x:xs) (i-1)
{-# INLINE getMany #-}

instance (Binary a) => Binary (Maybe a) where
    {-# INLINE put #-}
    put Nothing  = putWord8 0
    put (Just x) = putWord8 1 <> put x
    {-# INLINE get #-}
    get = do
        w <- getWord8
        case w of
            0 -> return Nothing
            1 -> liftM Just get
            _ -> fail ("Data.Binary.get @Maybe: invalid tag " ++ show w)

instance (Binary a, Binary b) => Binary (Either a b) where
    {-# INLINE put #-}
    put (Left  a) = putWord8 0 <> put a
    put (Right b) = putWord8 1 <> put b
    {-# INLINE get #-}
    get = do
        w <- getWord8
        case w of
            0 -> liftM Left  get
            1 -> liftM Right get
            _ -> fail ("Data.Binary.get @Either: invalid tag " ++ show w)

------------------------------------------------------------------------
-- ByteStrings (have specially efficient instances)

instance Binary B.ByteString where
    put bs = put (B.length bs)
             <> putByteString bs
    get    = get >>= getByteString

--
-- Using old versions of fps, this is a type synonym, and non portable
--
-- Requires 'flexible instances'
--
instance Binary ByteString where
    put bs = put (fromIntegral (L.length bs) :: Int)
             <> putLazyByteString bs
    get    = get >>= getLazyByteString


instance Binary BS.ShortByteString where
   put bs = put (BS.length bs)
            <> putShortByteString bs
   get = get >>= getShortByteString

------------------------------------------------------------------------
-- Maps and Sets

-- | __Note:__ 'get' reconstructs the set with 'Set.fromDistinctAscList'
-- without an 'Ord' constraint, so it assumes decoded elements are strictly
-- ascending. Do not decode @Set@ directly from untrusted input without
-- validating element order (e.g. decoding a list and using 'Set.fromList').
instance (Binary a) => Binary (Set.Set a) where
    {-# INLINABLE put #-}
    put s = put (Set.size s) <> putBuilder (Set.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty s)
    {-# INLINABLE get #-}
    get   = get >>= \xs -> return $! Set.fromDistinctAscList xs

-- | __Note:__ 'get' reconstructs the map with 'Map.fromDistinctAscList'
-- without an 'Ord' constraint, so it assumes decoded keys are strictly
-- ascending. Do not decode @Map@ directly from untrusted input without
-- validating key order (e.g. decoding a list and using 'Map.fromList').
instance (Binary k, Binary e) => Binary (Map.Map k e) where
    {-# INLINABLE put #-}
    put m = put (Map.size m) <> putBuilder (Map.foldrWithKey (\k v acc -> let bk = execPut (put k); bv = execPut (put v) in bk `seq` bv `seq` (bk <> (bv <> acc))) mempty m)
    {-# INLINABLE get #-}
    get   = get >>= \xs -> return $! Map.fromDistinctAscList xs

instance Binary IntSet.IntSet where
#ifdef HAS_GHC_OPTS
    put s = put (IntSet.size s) <> putBuilder (Prim.primMapListFixed (fromIntegral Prim.>$< Prim.int64BE) (IntSet.toAscList s))
#else
    put s = put (IntSet.size s) <> putBuilder (List.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty (IntSet.toAscList s))
#endif
    get = do
      n <- getInt
      if n < 0
        then fail "Data.Binary.get @IntSet: negative length"
        else if n == 0
          then return IntSet.empty
          else do
            x0 <- getInt
            x0 `seq` go (n - 1) x0 [x0]
      where
        getInt :: Get Int
        getInt = fromIntegral <$> getInt64be
        {-# INLINE getInt #-}
        go 0 _ acc = return $! IntSet.fromDistinctAscList (reverse acc)
        go i prev acc = i `seq` prev `seq` do
          x <- getInt
          if prev < x
            then go (i - 1) x (x : acc)
            else fail "Data.Binary.get @IntSet: keys not strictly ascending"

instance (Binary e) => Binary (IntMap.IntMap e) where
    {-# INLINABLE put #-}
    put m = put (IntMap.size m) <> putBuilder (IntMap.foldrWithKey (\k v acc -> let bk = execPut (put k); bv = execPut (put v) in bk `seq` bv `seq` (bk <> (bv <> acc))) mempty m)
    {-# INLINABLE get #-}
    get = do
      n <- getInt
      if n < 0
        then fail "Data.Binary.get @IntMap: negative length"
        else if n == 0
          then return IntMap.empty
          else do
            k0 <- getInt
            v0 <- get
            k0 `seq` go (n - 1) k0 [(k0, v0)]
      where
        getInt :: Get Int
        getInt = fromIntegral <$> getInt64be
        {-# INLINE getInt #-}
        go 0 _ acc = return $! IntMap.fromDistinctAscList (reverse acc)
        go i prev acc = i `seq` prev `seq` do
          k <- getInt
          if prev < k
            then do
              v <- get
              go (i - 1) k ((k, v) : acc)
            else fail "Data.Binary.get @IntMap: keys not strictly ascending"

------------------------------------------------------------------------
-- Queues and Sequences

--
-- This is valid Hugs, but you need the most recent Hugs
--

instance (Binary e) => Binary (Seq.Seq e) where
    {-# INLINABLE put #-}
    put s = put (Seq.length s) <> putBuilder (Fold.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty s)
    {-# INLINABLE get #-}
    get = do n <- get :: Get Int
             if n < 0
               then fail "Data.Binary.get @(Seq e): negative length"
               else rep Seq.empty n get
      where rep xs 0 _ = return $! xs
            rep xs n g = xs `seq` n `seq` do
                           x <- g
                           rep (xs Seq.|> x) (n-1) g

------------------------------------------------------------------------
-- Floating point

-- | Uses non-IEEE754 encoding. Does not round-trip NaN.
instance Binary Double where
#ifdef HAS_GHC_OPTS
    put d = putBuilder (Prim.primBounded doubleBoundedPrim d)
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListBounded doubleBoundedPrim xs)
#else
    put d = let (m, e) = decodeFloat d
                m64    = fromIntegral m :: Int64
                e64    = fromIntegral e :: Int64
            in if m64 >= fromIntegral (minBound :: Int32) && m64 <= fromIntegral (maxBound :: Int32)
                 then putWord8 0 <> putInt32be (fromIntegral m64) <> putInt64be e64
                 else
                   let sign = if m64 < 0 then 255 else 1 :: Word8
                       u    = fromIntegral (abs m64) :: Word64
                   in putWord8 1 <> putWord8 sign <> putMantissa u <> putInt64be e64
      where
        putMantissa u
          | u < 0x100000000     = putInt64be 4 <> putWord32le (fromIntegral u)
          | u < 0x10000000000   = putInt64be 5 <> putWord32le (fromIntegral u) <> putWord8 (fromIntegral (u `shiftR` 32))
          | u < 0x1000000000000 = putInt64be 6 <> putWord32le (fromIntegral u) <> putWord16le (fromIntegral (u `shiftR` 32))
          | otherwise           = putInt64be 7 <> putWord32le (fromIntegral u) <> putWord16le (fromIntegral (u `shiftR` 32)) <> putWord8 (fromIntegral (u `shiftR` 48))
#endif
    -- Safety of tryReadN: checks bufHasN 25 s; peekDoubleFast reads at most
    -- 18 + 7 = 25 bytes and performs only pure memory loads.
    get = tryReadN 25 peekDoubleFast getDoubleSlow

-- | Uses non-IEEE754 encoding. Does not round-trip NaN.
instance Binary Float where
#ifdef HAS_GHC_OPTS
    put f = putBuilder (Prim.primFixed floatFixedPrim f)
    {-# INLINE putList #-}
    putList xs =
        put (List.length xs)
        <> putBuilder (Prim.primMapListFixed floatFixedPrim xs)
#else
    put f = let (m, e) = decodeFloat f
            in putWord8 0 <> putInt32be (fromIntegral m) <> putInt64be (fromIntegral e)
#endif
    -- Safety of tryReadN: checks bufHasN 13 s; peekFloatFast reads at most
    -- 13 bytes and performs only pure memory loads.
    get = tryReadN 13 peekFloatFast getFloatSlow

peekDoubleFast :: Ptr (Maybe (Int, Double)) -> IO (Maybe (Int, Double))
peekDoubleFast ptr = do
    tag <- peekByteOff ptr 0 :: IO Word8
    case tag of
      0 -> do
        m <- peekInt32BE ptr 1
        e <- peekInt64BE ptr 5
        let d = encodeFloat (fromIntegral m :: Integer) (fromIntegral e)
        d `seq` return (Just (13, d))
      1 -> do
        sign <- peekByteOff ptr 1 :: IO Word8
        len  <- peekInt64BE ptr 2
        if (sign == 1 || sign == 255) && len >= 1 && len <= 7
          then do
            let lenInt = fromIntegral len
            u <- peekLEWord64Off lenInt ptr 10
            e <- peekInt64BE ptr (10 + lenInt)
            let m64 = if sign == 1
                        then fromIntegral u :: Int64
                        else negate (fromIntegral u :: Int64)
                d = encodeFloat (fromIntegral m64 :: Integer) (fromIntegral e)
            d `seq` return (Just (18 + lenInt, d))
          else return Nothing
      _ -> return Nothing
{-# INLINE peekDoubleFast #-}

peekFloatFast :: Ptr (Maybe (Int, Float)) -> IO (Maybe (Int, Float))
peekFloatFast ptr = do
    tag <- peekByteOff ptr 0 :: IO Word8
    if tag == 0
      then do
        m <- peekInt32BE ptr 1
        e <- peekInt64BE ptr 5
        let f = encodeFloat (fromIntegral m :: Integer) (fromIntegral e)
        f `seq` return (Just (13, f))
      else return Nothing
{-# INLINE peekFloatFast #-}

-- Read @len@ (1 <= len <= 7) little-endian bytes starting at @off@ into a Word64.
-- Safety: caller ensures @ptr@ points to at least @off + len@ readable bytes.
peekLEWord64Off :: Int -> Ptr a -> Int -> IO Word64
peekLEWord64Off len ptr off = go 0 0 0
  where
    go i sh acc
      | i >= len  = return acc
      | otherwise = do
          b <- peekByteOff ptr (off + i) :: IO Word8
          let acc' = acc .|. (fromIntegral b `unsafeShiftL` sh)
          acc' `seq` go (i + 1) (sh + 8) acc'
{-# INLINE peekLEWord64Off #-}

-- Read a big-endian Int32 at byte offset @off@.
-- Safety: caller ensures @ptr@ has at least @off + 4@ readable bytes.
peekInt32BE :: Ptr a -> Int -> IO Int32
#ifdef HS_UNALIGNED_ADDR_PRIMOPS_AVAILABLE
peekInt32BE (Ptr p#) (I# off#) =
    IO $ \s -> case readWord8OffAddrAsWord32# p# off# s of
      (# s', w32# #) ->
#ifdef WORDS_BIGENDIAN
        (# s', fromIntegral (W32# w32#) #)
#else
        (# s', fromIntegral (byteSwap32 (W32# w32#)) #)
#endif
#else
peekInt32BE ptr off = do
    b0 <- peekByteOff ptr off       :: IO Word8
    b1 <- peekByteOff ptr (off + 1) :: IO Word8
    b2 <- peekByteOff ptr (off + 2) :: IO Word8
    b3 <- peekByteOff ptr (off + 3) :: IO Word8
    let w :: Word32
        w = (fromIntegral b0 `unsafeShiftL` 24)
            .|. (fromIntegral b1 `unsafeShiftL` 16)
            .|. (fromIntegral b2 `unsafeShiftL`  8)
            .|.  fromIntegral b3
    return $! fromIntegral w
#endif
{-# INLINE peekInt32BE #-}

-- Read a big-endian Int64 at byte offset @off@.
-- Safety: caller ensures @ptr@ has at least @off + 8@ readable bytes.
peekInt64BE :: Ptr a -> Int -> IO Int64
#ifdef HS_UNALIGNED_ADDR_PRIMOPS_AVAILABLE
peekInt64BE (Ptr p#) (I# off#) =
    IO $ \s -> case readWord8OffAddrAsWord64# p# off# s of
      (# s', w64# #) ->
#ifdef WORDS_BIGENDIAN
        (# s', fromIntegral (W64# w64#) #)
#else
        (# s', fromIntegral (byteSwap64 (W64# w64#)) #)
#endif
#else
peekInt64BE ptr off = do
    b0 <- peekByteOff ptr off       :: IO Word8
    b1 <- peekByteOff ptr (off + 1) :: IO Word8
    b2 <- peekByteOff ptr (off + 2) :: IO Word8
    b3 <- peekByteOff ptr (off + 3) :: IO Word8
    b4 <- peekByteOff ptr (off + 4) :: IO Word8
    b5 <- peekByteOff ptr (off + 5) :: IO Word8
    b6 <- peekByteOff ptr (off + 6) :: IO Word8
    b7 <- peekByteOff ptr (off + 7) :: IO Word8
    let w :: Word64
        w = (fromIntegral b0 `unsafeShiftL` 56)
            .|. (fromIntegral b1 `unsafeShiftL` 48)
            .|. (fromIntegral b2 `unsafeShiftL` 40)
            .|. (fromIntegral b3 `unsafeShiftL` 32)
            .|. (fromIntegral b4 `unsafeShiftL` 24)
            .|. (fromIntegral b5 `unsafeShiftL` 16)
            .|. (fromIntegral b6 `unsafeShiftL`  8)
            .|.  fromIntegral b7
    return $! fromIntegral w
#endif
{-# INLINE peekInt64BE #-}

getDoubleSlow :: Get Double
getDoubleSlow = do
    x <- get
    y <- get
    return $! encodeFloat x y
{-# NOINLINE getDoubleSlow #-}

getFloatSlow :: Get Float
getFloatSlow = do
    x <- get
    y <- get
    return $! encodeFloat x y
{-# NOINLINE getFloatSlow #-}

#ifdef HAS_GHC_OPTS
floatFixedPrim :: Prim.FixedPrim Float
floatFixedPrim =
    (\f -> let (m, e) = decodeFloat f
           in (0 :: Word8, (fromIntegral m :: Int32, fromIntegral e :: Int64)))
    Prim.>$< (Prim.word8 Prim.>*< Prim.int32BE Prim.>*< Prim.int64BE)
{-# INLINE floatFixedPrim #-}

doubleBoundedPrim :: Prim.BoundedPrim Double
doubleBoundedPrim =
#if defined(HAS_GHC_BIGNUM) && __GLASGOW_HASKELL__ >= 902
    (\(D# d#) -> case decodeDouble_Int64# d# of
                   (# m#, e# #) -> (I64# m#, fromIntegral (I# e#) :: Int64))
#else
    (\d -> let (m, e) = decodeFloat d
           in (fromIntegral m :: Int64, fromIntegral e :: Int64))
#endif
    Prim.>$<
    Prim.condB
      (\(m, _) -> m >= fromIntegral (minBound :: Int32) && m <= fromIntegral (maxBound :: Int32))
      (Prim.liftFixedToBounded
        ((\(m, e) -> (0 :: Word8, (fromIntegral m :: Int32, e)))
         Prim.>$< (Prim.word8 Prim.>*< Prim.int32BE Prim.>*< Prim.int64BE)))
      ((\(m, e) ->
          let sign = if m < 0 then 255 else 1 :: Word8
              u    = fromIntegral (abs m) :: Word64
          in ((sign, u), e))
       Prim.>$<
       (Prim.condB (\(_, u) -> u < 0x100000000)
          (Prim.liftFixedToBounded
            ((\(sign, u) -> (1 :: Word8, (sign, (4 :: Int64, fromIntegral u :: Word32))))
             Prim.>$< (Prim.word8 Prim.>*< Prim.word8 Prim.>*< Prim.int64BE Prim.>*< Prim.word32LE)))
       (Prim.condB (\(_, u) -> u < 0x10000000000)
          (Prim.liftFixedToBounded
            ((\(sign, u) -> (1 :: Word8, (sign, (5 :: Int64, (fromIntegral u :: Word32, fromIntegral (u `shiftR` 32) :: Word8)))))
             Prim.>$< (Prim.word8 Prim.>*< Prim.word8 Prim.>*< Prim.int64BE Prim.>*< Prim.word32LE Prim.>*< Prim.word8)))
       (Prim.condB (\(_, u) -> u < 0x1000000000000)
          (Prim.liftFixedToBounded
            ((\(sign, u) -> (1 :: Word8, (sign, (6 :: Int64, (fromIntegral u :: Word32, fromIntegral (u `shiftR` 32) :: Word16)))))
             Prim.>$< (Prim.word8 Prim.>*< Prim.word8 Prim.>*< Prim.int64BE Prim.>*< Prim.word32LE Prim.>*< Prim.word16LE)))
       (Prim.condB (\(_, u) -> u < 0x100000000000000)
          (Prim.liftFixedToBounded
            ((\(sign, u) -> (1 :: Word8, (sign, (7 :: Int64, (fromIntegral u :: Word32, (fromIntegral (u `shiftR` 32) :: Word16, fromIntegral (u `shiftR` 48) :: Word8))))))
             Prim.>$< (Prim.word8 Prim.>*< Prim.word8 Prim.>*< Prim.int64BE Prim.>*< Prim.word32LE Prim.>*< Prim.word16LE Prim.>*< Prim.word8)))
          (Prim.liftFixedToBounded
            ((\(sign, u) -> (1 :: Word8, (sign, (8 :: Int64, u))))
             Prim.>$< (Prim.word8 Prim.>*< Prim.word8 Prim.>*< Prim.int64BE Prim.>*< Prim.word64LE))))))
       Prim.>*< Prim.liftFixedToBounded Prim.int64BE))
{-# INLINE doubleBoundedPrim #-}
#endif

------------------------------------------------------------------------
-- Trees

instance (Binary e) => Binary (T.Tree e) where
    {-# INLINABLE put #-}
    put (T.Node r s) = put r <> put s
    {-# INLINABLE get #-}
    get = liftM2 T.Node get get

------------------------------------------------------------------------
-- Arrays

instance (Binary i, Ix i, Binary e) => Binary (Array i e) where
    {-# INLINABLE put #-}
    put a =
        put (bounds a)
        <> putBuilder (List.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty (elems a))
    {-# INLINABLE get #-}
    get = do
        bs <- get
        let n = rangeSize bs
        xs <- getMany n
        return (listArray bs xs)

--
-- The IArray UArray e constraint is non portable. Requires flexible instances
--
instance (Binary i, Ix i, Binary e, IArray UArray e) => Binary (UArray i e) where
    {-# INLINABLE put #-}
    put a =
        put (bounds a)
        <> putBuilder (List.foldr (\x acc -> let b = execPut (put x) in b `seq` (b <> acc)) mempty (elems a))
    {-# INLINABLE get #-}
    get = do
        bs <- get
        let n = rangeSize bs
        xs <- getMany n
        return (listArray bs xs)

------------------------------------------------------------------------
-- Fingerprints

-- | @since 0.7.6.0
instance Binary Fingerprint where
#ifdef HAS_GHC_OPTS
    {-# INLINE put #-}
    put = putBuilder . Prim.primFixed fingerprintPrim
    putList xs = put (List.length xs)
        <> putBuilder (Prim.primMapListFixed fingerprintPrim xs)
#else
    put (Fingerprint x1 x2) = put x1 <> put x2
#endif
    -- Safety of readNWith: ensures 16 readable bytes and keeps the
    -- ForeignPtr alive across the two 8-byte pure memory loads.
    {-# INLINE get #-}
    get = readNWith 16 $ \ptr -> do
        x1 <- peekInt64BE ptr 0
        x2 <- peekInt64BE ptr 8
        return $! Fingerprint (fromIntegral x1) (fromIntegral x2)

#ifdef HAS_GHC_OPTS
fingerprintPrim :: Prim.FixedPrim Fingerprint
fingerprintPrim = (\(Fingerprint x1 x2) -> (x1, x2)) Prim.>$< (Prim.word64BE Prim.>*< Prim.word64BE)
{-# INLINE fingerprintPrim #-}
#endif

------------------------------------------------------------------------
-- Version

-- | @since 0.8.0.0
instance Binary Version where
    put (Version br tags) = put br <> put tags
    get = Version <$> get <*> get

------------------------------------------------------------------------
-- Data.Monoid datatypes

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Monoid.Dual a)

-- | @since 0.8.4.0
deriving instance Binary Monoid.All

-- | @since 0.8.4.0
deriving instance Binary Monoid.Any

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Monoid.Sum a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Monoid.Product a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Monoid.First a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Monoid.Last a)

-- | @since 0.8.4.0
deriving instance Binary (f a) => Binary (Monoid.Alt f a)

------------------------------------------------------------------------
-- Data.Semigroup datatypes

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Semigroup.Min a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Semigroup.Max a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Semigroup.First a)

-- | @since 0.8.4.0
deriving instance Binary a => Binary (Semigroup.Last a)

#if !MIN_VERSION_base(4,15,0)
-- | @since 0.8.4.0
deriving instance Binary a => Binary (Semigroup.Option a)
#endif

-- | @since 0.8.4.0
deriving instance Binary m => Binary (Semigroup.WrappedMonoid m)

-- | @since 0.8.4.0
instance (Binary a, Binary b) => Binary (Semigroup.Arg a b) where
  {-# INLINE get #-}
  get                     = liftM2 Semigroup.Arg get get
  {-# INLINE put #-}
  put (Semigroup.Arg a b) = put a <> put b

------------------------------------------------------------------------
-- Non-empty lists

-- | @since 0.8.4.0
instance Binary a => Binary (NE.NonEmpty a) where
  {-# INLINABLE get #-}
  get = do
      list <- get
      case list of
        [] -> fail "NonEmpty is empty!"
        x:xs -> pure (x NE.:| xs)
  {-# INLINE put #-}
  put (x NE.:| xs) = putList (x : xs)

------------------------------------------------------------------------
-- Typeable/Reflection

#if defined(__GLASGOW_HASKELL__) && MIN_VERSION_base(4,10,0)

-- $typeable-instances
--
-- 'Binary' instances for GHC's "Type.Reflection", "Data.Typeable", and
-- kind-system primitives are only provided with @base-4.10.0@ (shipped with GHC
-- 8.2.1). In prior GHC releases some of these instances were provided by
-- 'GHCi.TH.Binary' in the @ghci@ package.
--
-- These include instances for,
--
-- * 'VecCount'
-- * 'VecElem'
-- * 'RuntimeRep'
-- * 'KindRep'
-- * 'TypeLitSort'
-- * 'TyCon'
-- * 'TypeRep'
-- * 'SomeTypeRep' (also known as 'Data.Typeable.TypeRep')
--

-- | @since 0.8.5.0
instance Binary VecCount where
    put = putWord8 . fromIntegral . fromEnum
    get = do
        tag <- getWord8
        if fromIntegral tag <= fromEnum (maxBound :: VecCount)
          then pure (toEnum (fromIntegral tag))
          else fail "Data.Binary.get @VecCount: invalid tag"

-- | @since 0.8.5.0
instance Binary VecElem where
    put = putWord8 . fromIntegral . fromEnum
    get = do
        tag <- getWord8
        if fromIntegral tag <= fromEnum (maxBound :: VecElem)
          then pure (toEnum (fromIntegral tag))
          else fail "Data.Binary.get @VecElem: invalid tag"

-- | @since 0.8.5.0
instance Binary RuntimeRep where
    put (VecRep a b)    = putWord8 0 >> put a >> put b
    put (TupleRep reps) = putWord8 1 >> put reps
    put (SumRep reps)   = putWord8 2 >> put reps
#if __GLASGOW_HASKELL__ >= 901
    put (BoxedRep Lifted)   = putWord8 3
    put (BoxedRep Unlifted) = putWord8 4
#else
    put LiftedRep       = putWord8 3
    put UnliftedRep     = putWord8 4
#endif
    put IntRep          = putWord8 5
    put WordRep         = putWord8 6
    put Int64Rep        = putWord8 7
    put Word64Rep       = putWord8 8
    put AddrRep         = putWord8 9
    put FloatRep        = putWord8 10
    put DoubleRep       = putWord8 11
#if __GLASGOW_HASKELL__ >= 807
    put Int8Rep         = putWord8 12
    put Word8Rep        = putWord8 13
    put Int16Rep        = putWord8 14
    put Word16Rep       = putWord8 15
#if __GLASGOW_HASKELL__ >= 809
    put Int32Rep        = putWord8 16
    put Word32Rep       = putWord8 17
#endif
#endif

    get = do
        tag <- getWord8
        case tag of
          0  -> VecRep <$> get <*> get
          1  -> TupleRep <$> get
          2  -> SumRep <$> get
#if __GLASGOW_HASKELL__ >= 901
          3  -> pure (BoxedRep Lifted)
          4  -> pure (BoxedRep Unlifted)
#else
          3  -> pure LiftedRep
          4  -> pure UnliftedRep
#endif
          5  -> pure IntRep
          6  -> pure WordRep
          7  -> pure Int64Rep
          8  -> pure Word64Rep
          9  -> pure AddrRep
          10 -> pure FloatRep
          11 -> pure DoubleRep
#if __GLASGOW_HASKELL__ >= 807
          12 -> pure Int8Rep
          13 -> pure Word8Rep
          14 -> pure Int16Rep
          15 -> pure Word16Rep
#if __GLASGOW_HASKELL__ >= 809
          16 -> pure Int32Rep
          17 -> pure Word32Rep
#endif
#endif
          _  -> fail "Data.Binary.get @RuntimeRep: invalid tag"

-- | @since 0.8.5.0
instance Binary TyCon where
    put tc = do
        put (tyConPackage tc)
        put (tyConModule tc)
        put (tyConName tc)
        put (tyConKindArgs tc)
        put (tyConKindRep tc)
    get = do
        pkg <- get
        modName <- get
        name <- get
        nKindVars <- get
        when (nKindVars < 0) $
            fail "Data.Binary.get @TyCon: negative kind argument count"
        krep <- get
        validateKindRepBounds nKindVars krep
        pure $ mkTyCon pkg modName name nKindVars krep

-- | Verify that every 'KindRepVar' in a 'KindRep' is within @[0, nKindVars)@
-- and that every nested 'KindRepTyConApp' supplies at least the number of kind
-- arguments expected by its 'TyCon' (remaining arguments are type arguments).
validateKindRepBounds :: Int -> KindRep -> Get ()
validateKindRepBounds nKindVars = go
  where
    go (KindRepTyConApp tc args) = do
        when (length args < tyConKindArgs tc) $
            fail "Data.Binary.get @TyCon: KindRepTyConApp has too few kind arguments"
        mapM_ go args
    go (KindRepVar bndr) =
        when (bndr < 0 || bndr >= nKindVars) $
            fail "Data.Binary.get @TyCon: KindRepVar index out of bounds"
    go (KindRepApp a b) = go a >> go b
    go (KindRepFun a b) = go a >> go b
    go (KindRepTYPE _) = pure ()
    go (KindRepTypeLit _ _) = pure ()

-- | @since 0.8.5.0
instance Binary KindRep where
    put (KindRepTyConApp tc k) = putWord8 0 >> put tc >> put k
    put (KindRepVar bndr) = putWord8 1 >> put bndr
    put (KindRepApp a b) = putWord8 2 >> put a >> put b
    put (KindRepFun a b) = putWord8 3 >> put a >> put b
    put (KindRepTYPE r) = putWord8 4 >> put r
    put (KindRepTypeLit sort r) = putWord8 5 >> put sort >> put r

    get = do
        tag <- getWord8
        case tag of
          0 -> KindRepTyConApp <$> get <*> get
          1 -> KindRepVar <$> get
          2 -> KindRepApp <$> get <*> get
          3 -> KindRepFun <$> get <*> get
          4 -> KindRepTYPE <$> get
          5 -> KindRepTypeLit <$> get <*> get
          _ -> fail "Data.Binary.get @KindRep: invalid tag"

-- | @since 0.8.5.0
instance Binary TypeLitSort where
    put TypeLitSymbol = putWord8 0
    put TypeLitNat = putWord8 1
#ifdef HAS_TYPELITS_CHAR
    put TypeLitChar = putWord8 2
#endif
    get = do
        tag <- getWord8
        case tag of
          0 -> pure TypeLitSymbol
          1 -> pure TypeLitNat
#ifdef HAS_TYPELITS_CHAR
          2 -> pure TypeLitChar
#endif
          _ -> fail "Data.Binary.get @TypeLitSort: invalid tag"

putTypeRep :: TypeRep a -> Put
putTypeRep rep  -- Handle Type specially since it's so common
  | Just HRefl <- rep `eqTypeRep` (typeRep :: TypeRep Type)
  = put (0 :: Word8)
putTypeRep (Con' con ks) = do
    put (1 :: Word8)
    put con
    put ks
putTypeRep (App f x) = do
    put (2 :: Word8)
    putTypeRep f
    putTypeRep x
#if __GLASGOW_HASKELL__ < 903
-- N.B. On newer versions of GHC, this pattern never matches:
-- a `Fun` typerep will match with the `App` pattern.
putTypeRep (Fun arg res) = do
    put (3 :: Word8)
    putTypeRep arg
    putTypeRep res
#endif

-- | Validate that instantiating a 'KindRep' against @vars@ will not fail
-- inside GHC's @Data.Typeable.Internal.instantiateKindRep@ (e.g. via
-- @mkTrAppChecked@ raising @Ill-kinded type application@).
validateKindRep :: [SomeTypeRep] -> KindRep -> Get SomeTypeRep
validateKindRep vars (KindRepTyConApp tc args) = do
    args' <- mapM (validateKindRep vars) args
    let (kargs, targs) = splitAt (tyConKindArgs tc) args'
    when (length kargs /= tyConKindArgs tc) $
        fail "Data.Binary.getSomeTypeRep: KindRepTyConApp has too few kind arguments"
    _ <- validateKindRep kargs (tyConKindRep tc)
    foldM applyChecked (SomeTypeRep (mkTrCon tc kargs)) targs
validateKindRep vars (KindRepVar bndr) =
    case drop bndr vars of
      (v:_) | bndr >= 0 -> pure v
      _                 -> fail "Data.Binary.getSomeTypeRep: KindRepVar index out of bounds"
validateKindRep vars (KindRepApp f a) = do
    f' <- validateKindRep vars f
    a' <- validateKindRep vars a
    applyChecked f' a'
validateKindRep vars (KindRepFun a b) = do
    a' <- validateKindRep vars a
    b' <- validateKindRep vars b
    pure $ SomeTypeRep $ typeRepKind $
        mkTrCon (mkTyCon "" "" "" 2 (KindRepFun (KindRepVar 0) (KindRepVar 1))) [a', b']
validateKindRep _ kr@(KindRepTYPE _) =
    pure $ SomeTypeRep $ typeRepKind $ mkTrCon (mkTyCon "" "" "" 0 kr) []
validateKindRep _ kr@(KindRepTypeLit _ _) =
    pure $ SomeTypeRep $ typeRepKind $ mkTrCon (mkTyCon "" "" "" 0 kr) []

applyChecked :: SomeTypeRep -> SomeTypeRep -> Get SomeTypeRep
applyChecked (SomeTypeRep f) (SomeTypeRep x) =
    case typeRepKind f of
      Fun arg res ->
        case arg `eqTypeRep` typeRepKind x of
          Just HRefl ->
            case typeRepKind res `eqTypeRep` (typeRep :: TypeRep Type) of
              Just HRefl -> pure $ SomeTypeRep $ mkTrApp f x
              Nothing    -> fail "Data.Binary.getSomeTypeRep: Ill-kinded KindRep application"
          Nothing    -> fail "Data.Binary.getSomeTypeRep: Ill-kinded KindRep application"
      _ -> fail "Data.Binary.getSomeTypeRep: Applied non-arrow kind in KindRep"

getSomeTypeRep :: Get SomeTypeRep
getSomeTypeRep = do
    tag <- get :: Get Word8
    case tag of
        0 -> return $ SomeTypeRep (typeRep :: TypeRep Type)
        1 -> do con <- get :: Get TyCon
                ks <- get :: Get [SomeTypeRep]
                when (length ks /= tyConKindArgs con) $
                    failure "Kind argument count mismatch"
                        [ "Expected: " ++ show (tyConKindArgs con)
                        , "Found:    " ++ show (length ks)
                        ]
                _ <- validateKindRep ks (tyConKindRep con)
                return $ SomeTypeRep $ mkTrCon con ks
        2 -> do SomeTypeRep f <- getSomeTypeRep
                SomeTypeRep x <- getSomeTypeRep
                case typeRepKind f of
                  Fun arg res ->
                      case arg `eqTypeRep` typeRepKind x of
                        Just HRefl -> do
                            case typeRepKind res `eqTypeRep` (typeRep :: TypeRep Type) of
                                Just HRefl -> return $ SomeTypeRep $ mkTrApp f x
                                _ -> failure "Kind mismatch" []
                        _ -> failure "Kind mismatch"
                             [ "Found argument of kind:      " ++ show (typeRepKind x)
                             , "Where the constructor:       " ++ show f
                             , "Expects an argument of kind: " ++ show arg
                             ]
                  _ -> failure "Applied non-arrow type"
                       [ "Applied type: " ++ show f
                       , "To argument:  " ++ show x
                       ]
        3 -> do SomeTypeRep arg <- getSomeTypeRep
                SomeTypeRep res <- getSomeTypeRep
                if
                  | App argkcon _ <- typeRepKind arg
                  , App reskcon _ <- typeRepKind res
                  , Just HRefl <- argkcon `eqTypeRep` (typeRep :: TypeRep TYPE)
                  , Just HRefl <- reskcon `eqTypeRep` (typeRep :: TypeRep TYPE)
                  -> return $ SomeTypeRep $ Fun arg res
                  | otherwise -> failure "Kind mismatch" []
        _ -> failure "Invalid SomeTypeRep" []
  where
    failure description info =
        fail $ unlines $ ["Data.Binary.getSomeTypeRep: " ++ description]
                      ++ map ("    " ++) info

instance Typeable a => Binary (TypeRep (a :: k)) where
    put = putTypeRep
    get = do
        SomeTypeRep rep <- getSomeTypeRep
        case rep `eqTypeRep` expected of
          Just HRefl -> pure rep
          Nothing    -> fail $ unlines
                        [ "Data.Binary.get @(TypeRep a): Type mismatch"
                        , "    Deserialized type: " ++ show rep
                        , "    Expected type:     " ++ show expected
                        ]
     where expected = typeRep :: TypeRep a

instance Binary SomeTypeRep where
    put (SomeTypeRep rep) = putTypeRep rep
    get = getSomeTypeRep
#endif
