/*
 * Guard-page allocator for out-of-bounds read testing.
 *
 * Allocates a 3-page virtual memory region:
 *   [ page 0: PROT_NONE | page 1: READ/WRITE | page 2: PROT_NONE ]
 *
 * Placing a ByteString's final byte at the exact end of page 1 makes any
 * 1-byte over-read trigger an immediate hardware fault (SIGSEGV / access
 * violation). Placing byte 0 at the start of page 1 catches any under-read.
 */

#include <stddef.h>
#include <stdint.h>

#ifdef _WIN32
#include <windows.h>

size_t guard_page_size(void) {
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    return (size_t)si.dwPageSize;
}

void *guard_alloc_region(void) {
    size_t ps = guard_page_size();
    char *base = (char *)VirtualAlloc(NULL, 3 * ps,
                                      MEM_COMMIT | MEM_RESERVE,
                                      PAGE_READWRITE);
    if (!base) {
        return NULL;
    }
    DWORD old_prot = 0;
    if (!VirtualProtect(base, ps, PAGE_NOACCESS, &old_prot) ||
        !VirtualProtect(base + 2 * ps, ps, PAGE_NOACCESS, &old_prot)) {
        VirtualFree(base, 0, MEM_RELEASE);
        return NULL;
    }
    return base + ps;
}

void guard_free_region(void *rw_page) {
    if (!rw_page) {
        return;
    }
    size_t ps = guard_page_size();
    char *base = (char *)rw_page - ps;
    VirtualFree(base, 0, MEM_RELEASE);
}

#else

#include <sys/mman.h>
#include <unistd.h>

#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

size_t guard_page_size(void) {
    long ps = sysconf(_SC_PAGESIZE);
    return (ps > 0) ? (size_t)ps : 4096;
}

void *guard_alloc_region(void) {
    size_t ps = guard_page_size();
    char *base = (char *)mmap(NULL, 3 * ps,
                              PROT_READ | PROT_WRITE,
                              MAP_PRIVATE | MAP_ANONYMOUS,
                              -1, 0);
    if (base == MAP_FAILED) {
        return NULL;
    }
    if (mprotect(base, ps, PROT_NONE) != 0 ||
        mprotect(base + 2 * ps, ps, PROT_NONE) != 0) {
        munmap(base, 3 * ps);
        return NULL;
    }
    return base + ps;
}

void guard_free_region(void *rw_page) {
    if (!rw_page) {
        return;
    }
    size_t ps = guard_page_size();
    char *base = (char *)rw_page - ps;
    munmap(base, 3 * ps);
}

#endif
