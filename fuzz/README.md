# Coverage-guided fuzzing (`libFuzzer` + GHC `-fhpc`)

This directory contains a coverage-guided `libFuzzer` harness for `binary`:

- **`FuzzHarness.hs`**: Shares `allFuzzTargets` with `tests/Fuzz.hs` via
  `tests/FuzzTargets.hs`. On every input it runs both single-chunk and
  multi-chunk `runGetOrFail` with full `rnf` evaluation, checking for uncaught
  exceptions, byte-accounting mismatches, and chunk-boundary divergence.
- **`driver.c`**: Places every payload right-aligned flush against a trailing
  `PROT_NONE` guard page (`tests/guard_page.c`) so any 1-byte over-read faults
  immediately, and exports GHC's `-fhpc` branch tick arrays for all
  `Data.Binary.*` modules into `libFuzzer`:
  - **Linux**: ELF `__libfuzzer_extra_counters` section.
  - **macOS**: `__sanitizer_cov_8bit_counters_init` + `__sanitizer_cov_pcs_init`.
- **`build.sh`**: Compiles `src/Data/Binary/**` with `ghc -fhpc`, compiles
  `cbits/unaligned_read.c`, `tests/guard_page.c`, and `fuzz/driver.c` with
  `clang -fsanitize=undefined -fno-sanitize-recover=all`, and links against
  GHC's `-debug` RTS and `libFuzzer`.

## Running on Linux

Requires GHC and `clang` (with `libFuzzer` / `compiler-rt`, included in the
standard Debian/Ubuntu `clang` package):

```sh
./fuzz/build.sh
mkdir -p fuzz-corpus fuzz-artifacts
./fuzz-binary fuzz-corpus \
  -artifact_prefix=fuzz-artifacts/ \
  -max_total_time=300 \
  -max_len=256 \
  -print_final_stats=1
```

## Running on macOS

Apple's Xcode Command Line Tools `/usr/bin/clang` does **not** ship
`libclang_rt.fuzzer_osx.a`. Point `CC` at an upstream LLVM `clang` from
Homebrew or Nix instead:

```sh
# Homebrew LLVM (brew install llvm):
CC="$(brew --prefix llvm)/bin/clang" ./fuzz/build.sh

# Or Nix (e.g. nixpkgs#clang):
nix shell nixpkgs#clang --command ./fuzz/build.sh
```

Then run the fuzzer identically to Linux:

```sh
mkdir -p fuzz-corpus fuzz-artifacts
./fuzz-binary fuzz-corpus \
  -artifact_prefix=fuzz-artifacts/ \
  -max_total_time=300 \
  -max_len=256 \
  -print_final_stats=1
```

You can also override `GHC`, `OUT`, and `BUILD_DIR` via environment variables:

```sh
GHC=ghc-9.10 CC=/path/to/clang OUT=./fuzz-binary ./fuzz/build.sh
```

## Reproducing a crash

Pass a saved crash artifact file directly to `./fuzz-binary`:

```sh
./fuzz-binary fuzz-artifacts/crash-<hash>
```

To continue fuzzing past a known crash (e.g. to discover other bugs in the
same run), pass `-ignore_crashes=1` or `-fork=<N>`.

## Standalone smoke test (without `libFuzzer`)

Works with any C compiler (including Xcode `/usr/bin/clang`) to verify that
the `-fhpc` + UBSan + guard-page harness builds and records coverage:

```sh
STANDALONE=1 OUT=./fuzz-binary-smoke ./fuzz/build.sh
./fuzz-binary-smoke
```
