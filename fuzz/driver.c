/*
 * libFuzzer C driver with GHC -fhpc (Haskell Program Coverage) feedback.
 *
 * Bridges GHC's runtime HPC tick arrays (hs_hpc_rootModule()) into libFuzzer
 * so libFuzzer receives true branch-level coverage feedback over all
 * Data.Binary.* modules without requiring an LLVM GHC backend:
 *   - Linux:  ELF section "__libfuzzer_extra_counters"
 *   - macOS:  __sanitizer_cov_8bit_counters_init + __sanitizer_cov_pcs_init
 *
 * Build with fuzz/build.sh (Linux or macOS with LLVM/Nix clang).
 * Compile with -DFUZZ_STANDALONE_MAIN to run a quick smoke test without
 * libFuzzer.
 */

#include <stdint.h>
#include <stddef.h>
#include <stdio.h>
#include <string.h>

#include "Rts.h"
#include "FuzzHarness_stub.h"

/* Reusable 3-page guard region from tests/guard_page.c:
 * [ PROT_NONE | RW | PROT_NONE ]
 * Every fuzzed payload is copied flush against the trailing PROT_NONE page
 * so any 1-byte over-read in UnboxedBuf, unaligned_read.c, tryReadN, or
 * ghc-bignum bigNatFromAddr# triggers an immediate hardware SIGSEGV. */
extern size_t guard_page_size(void);
extern void  *guard_alloc_region(void);
extern void   guard_free_region(void *rw_page);

static uint8_t *g_rw_page   = NULL;
static size_t   g_page_size = 0;

/*
 * libFuzzer automatically discovers all bytes in the ELF section
 * "__libfuzzer_extra_counters" as 8-bit coverage counters, clearing them
 * before each LLVMFuzzerTestOneInput call and inspecting them afterwards.
 */
#define EXTRA_COUNTERS_SIZE 65536

#if defined(__linux__)
__attribute__((section("__libfuzzer_extra_counters"), used))
#endif
uint8_t extra_counters[EXTRA_COUNTERS_SIZE];

#if defined(__APPLE__) && !defined(FUZZ_STANDALONE_MAIN)
/* libFuzzer on macOS stubs out ExtraCounters, so register extra_counters[]
 * via the cross-platform SanitizerCoverage 8-bit inline counters API instead. */
static uintptr_t extra_counters_pcs[EXTRA_COUNTERS_SIZE * 2];
extern void __sanitizer_cov_8bit_counters_init(uint8_t *start, uint8_t *stop);
extern void __sanitizer_cov_pcs_init(const uintptr_t *pcs_beg, const uintptr_t *pcs_end);
#endif

static int is_binary_module(const char *name) {
    return name != NULL && strncmp(name, "Data.Binary", 11) == 0;
}

/* Clear HPC tick counts for all Data.Binary* modules before each input. */
static void hpc_reset(void) {
    HpcModuleInfo *mod = hs_hpc_rootModule();
    while (mod != NULL) {
        if (is_binary_module(mod->modName) && mod->tixArr != NULL) {
            memset(mod->tixArr, 0, (size_t)mod->tickCount * sizeof(StgWord64));
        }
        mod = mod->next;
    }
}

/* Copy non-zero HPC tick counts into libFuzzer's extra_counters[] bitmap. */
static size_t hpc_export_to_extra_counters(void) {
    size_t slot = 0;
    size_t hits = 0;
    HpcModuleInfo *mod = hs_hpc_rootModule();
    while (mod != NULL) {
        if (is_binary_module(mod->modName) && mod->tixArr != NULL) {
            for (StgWord32 i = 0; i < mod->tickCount; i++) {
                StgWord64 t = mod->tixArr[i];
                if (t != 0) {
                    uint8_t clamped = (t > 255) ? 255 : (uint8_t)t;
                    extra_counters[slot % EXTRA_COUNTERS_SIZE] |= clamped;
                    hits++;
                }
                slot++;
            }
        }
        mod = mod->next;
    }
    return hits;
}

int LLVMFuzzerInitialize(int *argc, char ***argv) {
    RtsConfig conf = defaultRtsConfig;
    conf.rts_opts_enabled = RtsOptsAll;
    hs_init_ghc(argc, argv, conf);
    g_page_size = guard_page_size();
    g_rw_page   = (uint8_t *)guard_alloc_region();
    if (g_rw_page == NULL) {
        fprintf(stderr, "fuzz/driver.c: guard_alloc_region failed\n");
        return 1;
    }
    size_t n_mods = 0, total_ticks = 0;
    for (HpcModuleInfo *mod = hs_hpc_rootModule(); mod != NULL; mod = mod->next) {
        if (is_binary_module(mod->modName)) {
            n_mods++;
            total_ticks += (size_t)mod->tickCount;
        }
    }
    fprintf(stderr, "fuzz/driver.c: HPC tracking %zu ticks across %zu Data.Binary.* modules (slots: %d)\n",
            total_ticks, n_mods, EXTRA_COUNTERS_SIZE);
    if (total_ticks > EXTRA_COUNTERS_SIZE) {
        fprintf(stderr, "fuzz/driver.c: WARNING: total_ticks (%zu) > EXTRA_COUNTERS_SIZE (%d)\n",
                total_ticks, EXTRA_COUNTERS_SIZE);
    }
#if defined(__APPLE__) && !defined(FUZZ_STANDALONE_MAIN)
    size_t n_counters = total_ticks < EXTRA_COUNTERS_SIZE ? total_ticks : EXTRA_COUNTERS_SIZE;
    if (n_counters > 0) {
        for (size_t i = 0; i < n_counters; i++) {
            extra_counters_pcs[2 * i]     = (uintptr_t)&extra_counters[i];
            extra_counters_pcs[2 * i + 1] = 0;
        }
        __sanitizer_cov_8bit_counters_init(extra_counters, extra_counters + n_counters);
        __sanitizer_cov_pcs_init(extra_counters_pcs, extra_counters_pcs + n_counters * 2);
    }
#endif
    return 0;
}

int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size) {
    if (size < 2) {
        return 0;
    }
    uint8_t sel        = data[0];
    uint8_t chunk_byte = data[1];
    size_t  plen       = size - 2;
    if (plen > g_page_size) {
        plen = g_page_size;
    }
    /* Copy payload right-aligned flush against the trailing PROT_NONE page. */
    size_t off = g_page_size - plen;
    if (plen > 0) {
        memcpy(g_rw_page + off, data + 2, plen);
    }
    hpc_reset();
    hs_fuzz_binary(sel, chunk_byte, (HsPtr)g_rw_page, (HsInt)off, (HsInt)plen);
    (void)hpc_export_to_extra_counters();
    return 0;
}

#ifdef FUZZ_STANDALONE_MAIN
int main(int argc, char **argv) {
    if (LLVMFuzzerInitialize(&argc, &argv) != 0) {
        return 1;
    }
    uint8_t sample1[] = { 0, 3, 1, 1, 0,0,0,0,0,0,0,4, 0x01,0x02,0x03,0x04 };
    uint8_t sample2[] = { 2, 1, 0, 0,0,0,42, 0,0,0,0,0,0,0,0 };
    uint8_t sample3[] = { 22, 2, 2, 1, 0, 1, 7, 0, 2, 1, 2, 3 };
    size_t off1 = g_page_size - (sizeof(sample1) - 2);
    memcpy(g_rw_page + off1, sample1 + 2, sizeof(sample1) - 2);
    hpc_reset();
    hs_fuzz_binary(sample1[0], sample1[1], g_rw_page, (HsInt)off1, (HsInt)(sizeof(sample1) - 2));
    size_t h1 = hpc_export_to_extra_counters();

    size_t off2 = g_page_size - (sizeof(sample2) - 2);
    memcpy(g_rw_page + off2, sample2 + 2, sizeof(sample2) - 2);
    hpc_reset();
    hs_fuzz_binary(sample2[0], sample2[1], g_rw_page, (HsInt)off2, (HsInt)(sizeof(sample2) - 2));
    size_t h2 = hpc_export_to_extra_counters();

    size_t off3 = g_page_size - (sizeof(sample3) - 2);
    memcpy(g_rw_page + off3, sample3 + 2, sizeof(sample3) - 2);
    hpc_reset();
    hs_fuzz_binary(sample3[0], sample3[1], g_rw_page, (HsInt)off3, (HsInt)(sizeof(sample3) - 2));
    size_t h3 = hpc_export_to_extra_counters();

    printf("standalone guarded fuzz smoke OK (HPC branch hits: %zu, %zu, %zu)\n", h1, h2, h3);
    guard_free_region(g_rw_page);
    hs_exit();
    return (h1 > 0 && h2 > 0 && h3 > 0) ? 0 : 1;
}
#endif
