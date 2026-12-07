#!/usr/bin/env bash
# Build the coverage-guided libFuzzer binary for haskell/binary.
#
# Compiles src/ with GHC -fhpc (Haskell Program Coverage), compiles
# cbits/unaligned_read.c and fuzz/driver.c with clang + UBSan, and links
# against libFuzzer (-fsanitize=fuzzer,undefined).
#
# Usage:
#   ./fuzz/build.sh              # builds ./fuzz-binary (requires clang + libFuzzer)
#   STANDALONE=1 ./fuzz/build.sh # builds ./fuzz-binary-smoke without libFuzzer
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
BUILD_DIR="${BUILD_DIR:-$ROOT/dist-fuzz}"
GHC="${GHC:-ghc}"
CC="${CC:-clang}"
OUT="${OUT:-$ROOT/fuzz-binary}"

rm -rf "$BUILD_DIR"
mkdir -p "$BUILD_DIR/obj" "$BUILD_DIR/hpc"

# 1. Compile Data.Binary.* with -fhpc and fuzz/FuzzHarness.hs (generating FuzzHarness_stub.h).
#    Pass -no-hs-main so fuzz/driver.c supplies the entry point (libFuzzer main).
"$GHC" -O1 -Wall -XHaskell2010 -hide-package binary \
  -fhpc -hpcdir "$BUILD_DIR/hpc" \
  -isrc -itests -ifuzz -Icbits \
  -outputdir "$BUILD_DIR/obj" \
  -stubdir "$BUILD_DIR/obj" \
  -c \
  src/Data/Binary/Builder.hs \
  src/Data/Binary/FloatCast.hs \
  src/Data/Binary/Internal.hs \
  src/Data/Binary/Get/Internal/Buf.hs \
  src/Data/Binary/Get/Internal.hs \
  src/Data/Binary/Get.hs \
  src/Data/Binary/Put.hs \
  src/Data/Binary/Class.hs \
  src/Data/Binary/Generic.hs \
  src/Data/Binary.hs \
  tests/FuzzTargets.hs \
  fuzz/FuzzHarness.hs

# 2. Compile cbits/unaligned_read.c and fuzz/driver.c with UBSan.
RTS_INC="$(find "$("$GHC" --print-libdir)" -name 'Rts.h' -exec dirname {} \; | head -n 1)"

CFLAGS="-O1 -Wall -fsanitize=undefined -fno-sanitize-recover=all -I$ROOT/cbits -I$RTS_INC -I$BUILD_DIR/obj"
if [ "${STANDALONE:-0}" = "1" ]; then
  CFLAGS="$CFLAGS -DFUZZ_STANDALONE_MAIN"
  LINK_SAN="-optl-fsanitize=undefined"
else
  LINK_SAN="-optl-fsanitize=fuzzer,undefined"
fi
if [ "$(uname -s)" = "Linux" ]; then
  # Ubuntu's clang defaults to PIE linking, while GHC's static .o/.a objects
  # use non-PIE R_X86_64_32S relocations.
  LINK_SAN="$LINK_SAN -optl-no-pie"
elif [ "$(uname -s)" = "Darwin" ] && [ "${STANDALONE:-0}" != "1" ]; then
  # GHC passes -dead_strip on macOS, which drops the weak-referenced
  # LLVMFuzzerInitialize callback unless explicitly kept.
  LINK_SAN="$LINK_SAN -optl-Wl,-u,_LLVMFuzzerInitialize"
fi

"$CC" $CFLAGS -c "$ROOT/cbits/unaligned_read.c" -o "$BUILD_DIR/obj/unaligned_read.o"
"$CC" $CFLAGS -c "$ROOT/tests/guard_page.c"     -o "$BUILD_DIR/obj/guard_page.o"
"$CC" $CFLAGS -c "$ROOT/fuzz/driver.c"          -o "$BUILD_DIR/obj/driver.o"

# 3. Link everything via GHC (pulling in GHC RTS + base/bytestring/containers/array/deepseq/hpc)
#    using clang as the C linker so libFuzzer + UBSan runtimes are linked cleanly.
"$GHC" -no-hs-main -debug -pgml "$CC" $LINK_SAN \
  -package base -package bytestring -package containers -package array -package deepseq -package hpc \
  "$BUILD_DIR/obj/Data/Binary/Builder.o" \
  "$BUILD_DIR/obj/Data/Binary/FloatCast.o" \
  "$BUILD_DIR/obj/Data/Binary/Internal.o" \
  "$BUILD_DIR/obj/Data/Binary/Get/Internal/Buf.o" \
  "$BUILD_DIR/obj/Data/Binary/Get/Internal.o" \
  "$BUILD_DIR/obj/Data/Binary/Get.o" \
  "$BUILD_DIR/obj/Data/Binary/Put.o" \
  "$BUILD_DIR/obj/Data/Binary/Class.o" \
  "$BUILD_DIR/obj/Data/Binary/Generic.o" \
  "$BUILD_DIR/obj/Data/Binary.o" \
  "$BUILD_DIR/obj/FuzzTargets.o" \
  "$BUILD_DIR/obj/FuzzHarness.o" \
  "$BUILD_DIR/obj/unaligned_read.o" \
  "$BUILD_DIR/obj/guard_page.o" \
  "$BUILD_DIR/obj/driver.o" \
  -o "$OUT"

echo "Built $OUT"
