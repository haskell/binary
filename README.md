# binary package

[![Hackage version](https://img.shields.io/hackage/v/binary.svg?label=Hackage)](https://hackage.haskell.org/package/binary) [![Stackage version](https://www.stackage.org/package/binary/badge/lts?label=Stackage)](https://www.stackage.org/package/binary) [![Haskell CI](https://github.com/haskell/binary/actions/workflows/haskell-ci.yaml/badge.svg)](https://github.com/haskell/binary/actions/workflows/haskell-ci.yaml)

*Pure binary serialisation using lazy ByteStrings.*

The ``binary`` package provides Data.Binary, containing the Binary class,
and associated methods, for serialising values to and from lazy
ByteStrings.
A key feature of ``binary`` is that the interface is both pure, and
moderately efficient.
The ``binary`` package is portable to GHC and MicroHs.

## Installing binary from Hackage ##

``binary`` is part of The Glasgow Haskell Compiler (GHC) and therefore if you
have GHC installed, you already have ``binary``.

More recent versions of ``binary`` than you might have installed may be
available from [Hackage](https://hackage.haskell.org/package/binary).

## Building and testing binary ##

``binary`` comes with test suites and benchmarks in the ``binary-tests``
package (configured in ``cabal.project`` so test and benchmark dependencies
do not collide with GHC's boot ``binary`` package). Note that ``binary.cabal``
is library-only and its ``library`` stanza is mirrored in
``binary-tests/binary-tests.cabal``; changes to modules, dependencies, C
sources, or ``ghc-options`` must be kept in sync between both files (verified
by CI).

    $ git clone https://github.com/haskell/binary.git
    $ cd binary
    $ cabal update
    $ cabal build all

Run all test suites (QuickCheck + wire-format golden vectors, file I/O,
``PROT_NONE`` guard-page out-of-bounds tests, and adversarial fuzzing):

    $ cabal test all --enable-tests

Test the portable Haskell code paths (used by non-GHC compilers such as
MicroHs) on GHC with ``-DBINARY_PORTABLE``:

    $ cabal test all --enable-tests --ghc-options=-DBINARY_PORTABLE

Run extended adversarial fuzzing (configurable cases and seed):

    $ BINARY_FUZZ_CASES=50000 cabal test binary-tests:test:fuzz --enable-tests

Build and run the coverage-guided ``libFuzzer`` harness (using GHC ``-fhpc``
branch counters + UBSan + Debug RTS + ``PROT_NONE`` guard pages; see
[``fuzz/README.md``](fuzz/README.md) for Linux, macOS, and crash-reproduction
details):

    $ ./fuzz/build.sh                        # Linux (or macOS with CC=/path/to/llvm-clang)
    $ mkdir -p fuzz-corpus
    $ ./fuzz-binary fuzz-corpus -max_total_time=60 -max_len=256

Run a benchmark suite (``get``, ``put``, ``wasm``, ``pcap``, ``bencode``,
``generics-bench``, ``throughput``, ``cache``) or filter by pattern:

    $ cabal bench binary-tests:bench:put
    $ cabal bench binary-tests:bench:get --benchmark-options='-p "Integer"'

Compare benchmark results before and after a change using ``tasty-bench``
CSV baselines:

    $ cabal bench binary-tests:bench:get --benchmark-options='--csv baseline.csv'
    $ cabal bench binary-tests:bench:get --benchmark-options='--baseline baseline.csv'

Build the Haddock documentation:

    $ cabal haddock all

The serialized wire format for ``Binary`` instances is stable and portable
across endianness, word size, and compiler versions; exact byte vectors for
core instances are locked down in ``tests/WireFormatGolden.hs``.

## Using binary ##

First:

    import Data.Binary

and then write an instance of Binary for the type you wish to serialise.
An example doing exactly this can be found in the Data.Binary module.
You can also use ``Data.ByteString.Builder`` to efficiently build
lazy bytestrings using the ``Builder`` monoid. Or, alternatively,
``Data.Binary.Get`` and ``Data.Binary.Put`` to serialize/deserialize using
the ``Get`` and ``Put`` monads.

More information in the haddock documentation.

## Deriving binary instances, ``Generically`` ##

Beginning with GHC 9.4 it is possible to derive binary serialization
using the ``Generically`` newtype.

This is achieved by deriving an instance of ``Generic`` and then
deriving the appropriate ``Binary T`` instance via ``Generically T``.

```haskell
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia        #-}

import Data.Binary
import GHC.Generics (Generic, Generically(..))

data Foo = Foo
  deriving stock Generic
  deriving Binary via Generically Foo
```

Beginning with GHC 7.2, a generic definition has been a part of the
``Binary`` typeclass. This could also be derived using the
``anyclass`` strategy:

```haskell
data Foo = Foo
  deriving stock    Generic
  deriving anyclass Binary
```

Which means the same as an empty class declaration: ``instance
Binary Foo``.

## Security and untrusted input ##

When decoding untrusted input:

* Bound the number of bytes a decoder may consume (for example with
  ``Data.Binary.Get.isolate``) and validate length prefixes before allocating
  large structures.
* Note that ``Binary (Set a)`` and ``Binary (Map k v)`` decode using
  ``fromDistinctAscList`` without an ``Ord`` constraint, so malformed input
  can violate their internal BST invariants. For untrusted input, decode a
  list and construct the ``Set`` or ``Map`` with ``fromList`` instead (or use
  ``IntSet`` / ``IntMap``, which validate strictly ascending keys).

## Contributors ##

* Lennart Kolmodin
* Duncan Coutts
* Don Stewart
* Spencer Janssen
* David Himmelstrup
* Björn Bringert
* Ross Paterson
* Einar Karttunen
* John Meacham
* Ulf Norell
* Tomasz Zielonka
* Stefan Karrmann
* Bryan O'Sullivan
* Bas van Dijk
* Florian Weimer

For a full list of contributors, see
[here](https://github.com/haskell/binary/graphs/contributors).
