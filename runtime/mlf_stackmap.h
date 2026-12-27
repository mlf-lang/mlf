/* Precise .rodata stack-map parser, SysV64, Arm64 and Win64 interleaved
 * C<->MLF stack unwinder, and dual-track MLF_GC_VERIFY=2 verification gate
 * (#495 Phase 2).
 *
 * Included directly by runtime/mlf_runtime_core.c after mlf_oldgen.h and
 * nursery/oldgen helpers. When no MSM1 stack-map section is linked (e.g.
 * --backend=llvm or standalone C tests) or MLF_STACKMAP=0 is set, mlf_sm_active
 * stays 0 and Minor/Major GC take the existing conservative path with zero
 * runtime overhead and zero ABI v10 symbol changes. */
#ifndef MLF_STACKMAP_H
#define MLF_STACKMAP_H

#if defined(__APPLE__)
#include <mach-o/getsect.h>
#include <mach-o/ldsyms.h>
#endif
#if defined(__has_feature)
#if __has_feature(ptrauth_returns)
#include <ptrauth.h>
#endif
#endif

/* ============================================================================
 * MSM1 Binary Format (Per-Function Header + Compact 8B Call-Site, 8B-Aligned)
 * ============================================================================ */

#define MLF_STACKMAP_MAGIC        UINT32_C(0x4D534D31) /* "MSM1" */
#define MLF_STACKMAP_VERSION      1u

#define MLF_SM_ABI_SYSV64         1u
#define MLF_SM_ABI_WIN64          2u
#define MLF_SM_ABI_DARWIN_ARM64   3u
#define MLF_SM_ABI_LINUX_AAPCS64  4u

#define MLF_SM_FUNC_HAS_FP        0x01u
#define MLF_SM_FUNC_IS_ARM64      0x02u
#define MLF_SM_FUNC_KNOWN_FLAGS   (MLF_SM_FUNC_HAS_FP | MLF_SM_FUNC_IS_ARM64)

#define MLF_SM_SITE_OVERFLOW      0x01u
#define MLF_SM_SITE_TRANSIENT     0x02u
#define MLF_SM_SITE_HAS_PTR       0x04u
#define MLF_SM_SITE_KNOWN_FLAGS   (MLF_SM_SITE_OVERFLOW | MLF_SM_SITE_TRANSIENT | MLF_SM_SITE_HAS_PTR)

#define MLF_SM_MAX_REGS           16u /* x86_64: R0..R15; Arm64: bits 0..9 = X19..X28 */

typedef struct MlfStackMapUnitHeader {
    uint32_t magic;
    uint16_t version;
    uint16_t target_abi;
    uint32_t func_count;
    uint32_t site_count;
    uint32_t pool_bytes;
    uint32_t unit_bytes;
    uint64_t reserved;
} MlfStackMapUnitHeader;

typedef struct MlfStackMapFunc {
    uint64_t fn_addr;
    uint32_t fn_size;
    uint32_t frame_bytes_and_flags;
    uint16_t saved_reg_mask;
    uint16_t site_count;
    uint32_t first_site;
} MlfStackMapFunc;

typedef struct MlfStackMapSite {
    uint32_t ret_off_and_flags;
    uint32_t payload;
} MlfStackMapSite;

typedef struct MlfStackMapOverflowHead {
    uint16_t gc_reg_mask;
    uint16_t ptr_reg_mask;
    uint16_t gc_slot_words;
    uint16_t ptr_slot_words;
    uint32_t base_slot_word;
} MlfStackMapOverflowHead;

typedef struct MlfStackMapTransientExt {
    uint32_t transient_frame_bytes;
    uint16_t transient_saved_mask;
    uint16_t transient_flags;
} MlfStackMapTransientExt;

_Static_assert(sizeof(MlfStackMapUnitHeader) == 32u, "MSM1 unit header must be 32 B");
_Static_assert(sizeof(MlfStackMapFunc) == 24u, "MSM1 func header must be 24 B");
_Static_assert(sizeof(MlfStackMapSite) == 8u, "MSM1 site entry must be 8 B");
_Static_assert(sizeof(MlfStackMapOverflowHead) == 12u, "MSM1 overflow head must be 12 B");
_Static_assert(sizeof(MlfStackMapTransientExt) == 8u, "MSM1 transient ext must be 8 B");

typedef struct MlfStackMapStats {
    uint64_t minor_walks;
    uint64_t major_walks;
    uint64_t mlf_frames_walked;
    uint64_t c_slices_scanned;
    uint64_t c_bytes_scanned;
    uint64_t mlf_bytes_skipped;
    uint64_t gc_slots_visited;
    uint64_t gc_regs_visited;
    uint64_t gc_regs_null_skipped;
    uint64_t ptr_slots_visited;
    uint64_t ptr_regs_visited;
    uint64_t transient_frames;
    uint64_t reg_loc_flushes;
    uint64_t fallback_tails;
} MlfStackMapStats;

/* Runtime sorted function index entry (immune to Mach-O64 atom reordering). */
typedef struct MlfSmFuncIndex {
    uintptr_t fn_addr;
    uintptr_t fn_end;
    uint32_t frame_bytes;
    uint8_t func_flags;
    uint8_t target_abi;
    uint16_t saved_reg_mask;
    uint16_t site_count;
    const uint8_t *sites_ptr;
    const uint8_t *pool_ptr;
    uint32_t pool_bytes;
} MlfSmFuncIndex;

typedef struct MlfSmSiteLookup {
    const MlfSmFuncIndex *fn;
    uint32_t ret_off;
    uint8_t site_flags;
    uint32_t payload;
} MlfSmSiteLookup;

typedef struct MlfSmSlotVec {
    MlfValue ***data;
    size_t count;
    size_t cap;
} MlfSmSlotVec;

/* ============================================================================
 * Section Discovery Sentinels (ELF64 / Mach-O64 / COFF64)
 * ============================================================================ */

#if defined(__ELF__)
extern const uint8_t __start_mlf_stackmap[] __attribute__((weak));
extern const uint8_t __stop_mlf_stackmap[] __attribute__((weak));
#elif defined(_WIN32)
#if defined(_MSC_VER) && !defined(__clang__)
#pragma section(".mlfsm$a", read)
#pragma section(".mlfsm$z", read)
__declspec(allocate(".mlfsm$a")) static const uint64_t mlf_sm_coff_start = 0u;
__declspec(allocate(".mlfsm$z")) static const uint64_t mlf_sm_coff_stop = 0u;
#else
static const uint64_t mlf_sm_coff_start __attribute__((section(".mlfsm$a"), used)) = 0u;
static const uint64_t mlf_sm_coff_stop __attribute__((section(".mlfsm$z"), used)) = 0u;
#endif
#endif

/* ============================================================================
 * Runtime State
 * ============================================================================ */

static int mlf_sm_initialized;
/* Discovery is final even when the image has no usable stack maps. */
static int mlf_sm_loaded;
#ifdef MLF_STACKMAP_TEST_HOOKS
static unsigned mlf_sm_section_loads;
#endif
static int mlf_sm_active;
static int mlf_sm_stats_enabled;
static MlfSmFuncIndex *mlf_sm_funcs;
static size_t mlf_sm_func_count;
static size_t mlf_sm_func_cap;
static MlfSmSlotVec mlf_sm_gc_slots;
static MlfStackMapStats mlf_sm_stats;

static inline uintptr_t mlf_sm_strip_pc(uintptr_t pc) {
#if defined(__has_feature)
#if __has_feature(ptrauth_returns)
    return (uintptr_t)ptrauth_strip((void *)pc, ptrauth_key_return_address);
#endif
#endif
#if defined(__linux__) && defined(__aarch64__) && (defined(__GNUC__) || defined(__clang__))
    /* A C caller may sign LR even when this TU does not. HINT #7 (XPACLRI)
     * strips only the lookup copy and is a NOP without pointer authentication. */
    register uintptr_t lookup_lr __asm__("x30") = pc;
    __asm__("hint #7" : "+r"(lookup_lr));
    return lookup_lr;
#else
    return pc;
#endif
}

static inline uint16_t mlf_sm_host_abi(void) {
#if defined(__x86_64__) || defined(_M_X64)
#if defined(_WIN32)
    return MLF_SM_ABI_WIN64;
#else
    return MLF_SM_ABI_SYSV64;
#endif
#elif defined(__aarch64__) || defined(_M_ARM64)
#if defined(__APPLE__)
    return MLF_SM_ABI_DARWIN_ARM64;
#else
    return MLF_SM_ABI_LINUX_AAPCS64;
#endif
#else
    return 0u;
#endif
}

/* Win64 C frames need SEH unwind metadata even when Clang keeps RBP.
 * Build with MLF_WIN64_STACKMAP_SEH=0 to omit the walker entirely. */
#if defined(_WIN32) && (defined(__x86_64__) || defined(_M_X64)) && \
    (!defined(MLF_WIN64_STACKMAP_SEH) || (MLF_WIN64_STACKMAP_SEH != 0))
#define MLF_SM_WIN64_SEH 1
#else
#define MLF_SM_WIN64_SEH 0
#endif

/* Other production targets never admit Win64 units. Keep the additional
 * decoding rules in the SEH walker and cross-platform parser tests. */
#if MLF_SM_WIN64_SEH || defined(MLF_STACKMAP_TEST_HOOKS)
#define MLF_SM_WIN64_SITES 1
#else
#define MLF_SM_WIN64_SITES 0
#endif

static inline int mlf_sm_host_supported(uint16_t target_abi) {
#if MLF_SM_WIN64_SEH
    return target_abi == MLF_SM_ABI_WIN64;
#elif (defined(__x86_64__) && !defined(_WIN32))
    return target_abi == MLF_SM_ABI_SYSV64;
#elif defined(__aarch64__) && defined(__APPLE__)
    return target_abi == MLF_SM_ABI_DARWIN_ARM64;
#elif defined(__aarch64__) && defined(__linux__)
    return target_abi == MLF_SM_ABI_LINUX_AAPCS64;
#else
    (void)target_abi;
    return 0;
#endif
}

static inline void mlf_sm_gc_slots_reset(void) {
    mlf_sm_gc_slots.count = 0u;
}

static void mlf_sm_gc_slots_push(MlfValue **slot) {
    if (MLF_UNLIKELY(mlf_sm_gc_slots.count == mlf_sm_gc_slots.cap)) {
        size_t next = mlf_sm_gc_slots.cap ? (mlf_sm_gc_slots.cap * 2u) : 256u;
        MlfValue ***p = (MlfValue ***)raw_realloc(mlf_sm_gc_slots.data, next * sizeof(MlfValue **));
        if (!p) abort();
        mlf_sm_gc_slots.data = p;
        mlf_sm_gc_slots.cap = next;
    }
    mlf_sm_gc_slots.data[mlf_sm_gc_slots.count++] = slot;
}

static void mlf_sm_print_stats_atexit(void) {
    fprintf(stderr,
            "MLF_STACKMAP_STATS: active=%d funcs=%zu minor_walks=%" PRIu64
            " major_walks=%" PRIu64 " mlf_frames=%" PRIu64 " transient_frames=%" PRIu64
            " c_slices=%" PRIu64 " c_bytes=%" PRIu64 " mlf_bytes_skipped=%" PRIu64
            " gc_slots=%" PRIu64 " gc_regs=%" PRIu64 " gc_regs_null=%" PRIu64
            " ptr_slots=%" PRIu64 " ptr_regs=%" PRIu64 " reg_loc_flushes=%" PRIu64
            " fallback_tails=%" PRIu64 "\n",
            mlf_sm_active, mlf_sm_func_count,
            mlf_sm_stats.minor_walks, mlf_sm_stats.major_walks,
            mlf_sm_stats.mlf_frames_walked, mlf_sm_stats.transient_frames,
            mlf_sm_stats.c_slices_scanned, mlf_sm_stats.c_bytes_scanned,
            mlf_sm_stats.mlf_bytes_skipped, mlf_sm_stats.gc_slots_visited,
            mlf_sm_stats.gc_regs_visited, mlf_sm_stats.gc_regs_null_skipped,
            mlf_sm_stats.ptr_slots_visited, mlf_sm_stats.ptr_regs_visited,
            mlf_sm_stats.reg_loc_flushes, mlf_sm_stats.fallback_tails);
}

/* ============================================================================
 * MSM1 Section Parser & Function Index Builder
 * ============================================================================ */

static int mlf_sm_func_cmp(const void *a, const void *b) {
    const MlfSmFuncIndex *fa = (const MlfSmFuncIndex *)a;
    const MlfSmFuncIndex *fb = (const MlfSmFuncIndex *)b;
    if (fa->fn_addr < fb->fn_addr) return -1;
    if (fa->fn_addr > fb->fn_addr) return 1;
    if (fa->fn_end < fb->fn_end) return -1;
    if (fa->fn_end > fb->fn_end) return 1;
    return 0;
}

static void mlf_sm_reset_index(void) {
    mlf_sm_func_count = 0u;
    mlf_sm_active = 0;
}

typedef struct MlfSmDecodedSite {
    uint32_t frame_bytes;
    uint16_t saved_reg_mask;
    uint8_t func_flags;
    uint8_t target_abi;
    uint16_t gc_reg_mask;
    uint16_t ptr_reg_mask;
    uint32_t base_slot_word;
    uint16_t gc_slot_words;
    uint16_t ptr_slot_words;
    uint32_t inline_gc_mask;
    const uint8_t *gc_bitmap_ptr;
    const uint8_t *ptr_bitmap_ptr;
    int is_transient;
} MlfSmDecodedSite;

static inline int mlf_sm_site_flags_valid(uint8_t flags) {
    if ((flags & ~(uint8_t)MLF_SM_SITE_KNOWN_FLAGS) != 0u) return 0;
    if ((flags & MLF_SM_SITE_OVERFLOW) == 0u &&
        (flags & (MLF_SM_SITE_TRANSIENT | MLF_SM_SITE_HAS_PTR)) != 0u) {
        return 0;
    }
    return 1;
}

static inline uint16_t mlf_sm_abi_valid_reg_mask(uint8_t abi) {
    switch (abi) {
    case MLF_SM_ABI_SYSV64:
        return (uint16_t)0xF028u; /* rbx(3), rbp(5), r12..r15(12..15) */
    case MLF_SM_ABI_WIN64:
        /* Fixed RBP is unavailable in SEH frames. */
        return MLF_SM_WIN64_SITES ? (uint16_t)0xF0C8u : (uint16_t)0xF0E8u;
    case MLF_SM_ABI_DARWIN_ARM64:
    case MLF_SM_ABI_LINUX_AAPCS64:
        return (uint16_t)0x03FFu; /* bits 0..9 = X19..X28 */
    default:
        return 0u;
    }
}

static inline uint8_t mlf_sm_abi_valid_compact_mask(uint8_t abi) {
    switch (abi) {
    case MLF_SM_ABI_SYSV64:
        return (uint8_t)0x3Fu; /* bits 0..5 only (rbx, rbp, r12..r15) */
    case MLF_SM_ABI_WIN64:
#if MLF_SM_WIN64_SITES
        return (uint8_t)0xFDu; /* RBP is fixed, leave bit 1 unused. */
#endif
    case MLF_SM_ABI_DARWIN_ARM64:
    case MLF_SM_ABI_LINUX_AAPCS64:
        return (uint8_t)0xFFu;
    default:
        return 0u;
    }
}

static inline int mlf_sm_func_flags_valid_for_abi(uint8_t abi, uint8_t flags, int is_final) {
    if ((flags & ~(uint8_t)MLF_SM_FUNC_KNOWN_FLAGS) != 0u) return 0;
    switch (abi) {
    case MLF_SM_ABI_SYSV64:
        return flags == 0u;
    case MLF_SM_ABI_WIN64:
        return is_final ? (flags == MLF_SM_FUNC_HAS_FP)
                        : ((flags & MLF_SM_FUNC_IS_ARM64) == 0u);
    case MLF_SM_ABI_DARWIN_ARM64:
    case MLF_SM_ABI_LINUX_AAPCS64:
        return is_final ? (flags == (MLF_SM_FUNC_IS_ARM64 | MLF_SM_FUNC_HAS_FP))
                        : ((flags & MLF_SM_FUNC_IS_ARM64) != 0u);
    default:
        return 0;
    }
}

/* Expand 8-bit inline compact callee-saved GP mask into full 16-bit reg mask. */
static inline uint16_t mlf_sm_expand_compact_regs(uint8_t abi, uint8_t compact) {
    if (compact == 0u) return 0u;
    if (abi == MLF_SM_ABI_SYSV64) {
        /* bit 0=rbx(3), 1=rbp(5), 2=r12(12), 3=r13(13), 4=r14(14), 5=r15(15) */
        uint16_t m = 0u;
        if (compact & 0x01u) m |= (uint16_t)(1u << 3);
        if (compact & 0x02u) m |= (uint16_t)(1u << 5);
        if (compact & 0x04u) m |= (uint16_t)(1u << 12);
        if (compact & 0x08u) m |= (uint16_t)(1u << 13);
        if (compact & 0x10u) m |= (uint16_t)(1u << 14);
        if (compact & 0x20u) m |= (uint16_t)(1u << 15);
        return m;
    }
    if (abi == MLF_SM_ABI_WIN64) {
        /* bit 0=rbx(3), 1=reserved for SEH, 2=rsi(6), 3=rdi(7), 4..7=r12..r15 */
        uint16_t m = 0u;
        if (compact & 0x01u) m |= (uint16_t)(1u << 3);
#if !MLF_SM_WIN64_SITES
        if (compact & 0x02u) m |= (uint16_t)(1u << 5);
#endif
        if (compact & 0x04u) m |= (uint16_t)(1u << 6);
        if (compact & 0x08u) m |= (uint16_t)(1u << 7);
        if (compact & 0x10u) m |= (uint16_t)(1u << 12);
        if (compact & 0x20u) m |= (uint16_t)(1u << 13);
        if (compact & 0x40u) m |= (uint16_t)(1u << 14);
        if (compact & 0x80u) m |= (uint16_t)(1u << 15);
        return m;
    }
    /* Arm64: bits 0..7 = X19..X26 directly match saved_reg_mask bit numbering! */
    return (uint16_t)compact;
}

static inline unsigned mlf_sm_popcnt16(uint16_t x) {
    unsigned n = 0u;
    while (x) {
        x &= (uint16_t)(x - 1u);
        ++n;
    }
    return n;
}

static inline unsigned mlf_sm_highest_bit32(uint32_t x) {
#if defined(__GNUC__) || defined(__clang__)
    return 31u - (unsigned)__builtin_clz(x);
#else
    unsigned b = 0u;
    while (x >>= 1) ++b;
    return b;
#endif
}

static inline int mlf_sm_usable_frame_bytes(
    uint8_t target_abi, uint32_t frame_bytes, uint16_t saved_reg_mask, uint8_t func_flags,
    uint32_t *out_usable) {
    if (frame_bytes == 0u || (frame_bytes & 15u) != 0u) return 0;
    if (!mlf_sm_func_flags_valid_for_abi(target_abi, func_flags, 1)) return 0;
    uint16_t valid_regs = mlf_sm_abi_valid_reg_mask(target_abi);
    if (valid_regs == 0u || (saved_reg_mask & ~valid_regs) != 0u) return 0;
    unsigned cnt = mlf_sm_popcnt16(saved_reg_mask);
    size_t reserved = 0u;
    if ((func_flags & MLF_SM_FUNC_IS_ARM64) != 0u) {
        reserved = 16u * (1u + ((cnt + 1u) >> 1));
    } else {
        reserved = 8u * (1u + (((func_flags & MLF_SM_FUNC_HAS_FP) != 0u) ? 1u : 0u) + cnt);
    }
    if (reserved > (size_t)frame_bytes) return 0;
#if MLF_SM_WIN64_SITES
    /* Home space is in addition to the saved GPs, RBP and return PC. */
    if (target_abi == MLF_SM_ABI_WIN64 && frame_bytes - reserved < 32u) return 0;
#endif
    *out_usable = (uint32_t)((size_t)frame_bytes - reserved);
    return 1;
}

static inline int mlf_sm_validate_site_slots(const MlfSmDecodedSite *site, uint32_t usable_bytes) {
    uint16_t valid_regs = mlf_sm_abi_valid_reg_mask(site->target_abi);
    if (valid_regs == 0u ||
        (site->saved_reg_mask & ~valid_regs) != 0u ||
        (site->gc_reg_mask & ~valid_regs) != 0u ||
        (site->ptr_reg_mask & ~valid_regs) != 0u) {
        return 0;
    }
    /* Same call-site must never classify a register as both LGc and LPtr. */
    if ((site->gc_reg_mask & site->ptr_reg_mask) != 0u) return 0;

#if MLF_SM_WIN64_SITES
    /* A Win64 root cannot occupy any of the first four words. Only
     * bitmap word zero can intersect the home area. */
    if (site->target_abi == MLF_SM_ABI_WIN64 && site->base_slot_word < 4u) {
        uint32_t home = (1u << (4u - site->base_slot_word)) - 1u;
        uint32_t g = site->gc_bitmap_ptr ? 0u : site->inline_gc_mask;
        uint32_t p = 0u;
        if (site->gc_bitmap_ptr && site->gc_slot_words)
            memcpy(&g, site->gc_bitmap_ptr, sizeof g);
        if (site->ptr_bitmap_ptr && site->ptr_slot_words)
            memcpy(&p, site->ptr_bitmap_ptr, sizeof p);
        if ((g | p) & home) return 0;
    }
#endif
    uint64_t max_slot_words = (uint64_t)usable_bytes / 8u;
    if (site->gc_bitmap_ptr == NULL) {
        if (site->inline_gc_mask != 0u) {
            uint64_t highest = (uint64_t)site->base_slot_word +
                               (uint64_t)mlf_sm_highest_bit32(site->inline_gc_mask);
            if (highest >= max_slot_words) return 0;
        }
    } else {
        for (uint16_t wi = 0u; wi < site->gc_slot_words; ++wi) {
            uint32_t word = 0u;
            memcpy(&word, site->gc_bitmap_ptr + (size_t)wi * 4u, sizeof word);
            if (word != 0u) {
                uint64_t highest = (uint64_t)site->base_slot_word +
                                   (uint64_t)wi * 32u +
                                   (uint64_t)mlf_sm_highest_bit32(word);
                if (highest >= max_slot_words) return 0;
            }
        }
    }
    if (site->ptr_bitmap_ptr != NULL && site->ptr_slot_words > 0u) {
        for (uint16_t wi = 0u; wi < site->ptr_slot_words; ++wi) {
            uint32_t pword = 0u;
            memcpy(&pword, site->ptr_bitmap_ptr + (size_t)wi * 4u, sizeof pword);
            if (pword != 0u) {
                uint64_t highest = (uint64_t)site->base_slot_word +
                                   (uint64_t)wi * 32u +
                                   (uint64_t)mlf_sm_highest_bit32(pword);
                if (highest >= max_slot_words) return 0;
                /* Same call-site must never classify a spill slot as both LGc and LPtr. */
                if (site->gc_bitmap_ptr == NULL) {
                    if (wi == 0u && (site->inline_gc_mask & pword) != 0u) return 0;
                } else if (wi < site->gc_slot_words) {
                    uint32_t gword = 0u;
                    memcpy(&gword, site->gc_bitmap_ptr + (size_t)wi * 4u, sizeof gword);
                    if ((gword & pword) != 0u) return 0;
                }
            }
        }
    }
    return 1;
}

static int mlf_sm_decode_site(const MlfSmSiteLookup *hit, MlfSmDecodedSite *out) {
    const MlfSmFuncIndex *fn = hit->fn;
    memset(out, 0, sizeof *out);
    if (!fn || !mlf_sm_site_flags_valid(hit->site_flags)) return 0;
    if (!mlf_sm_func_flags_valid_for_abi(fn->target_abi, fn->func_flags, 0)) return 0;

    out->frame_bytes = fn->frame_bytes;
    out->saved_reg_mask = fn->saved_reg_mask;
    out->func_flags = fn->func_flags;
    out->target_abi = fn->target_abi;

    if ((hit->site_flags & MLF_SM_SITE_OVERFLOW) == 0u) {
        uint8_t compact = (uint8_t)(hit->payload >> 24);
        if ((compact & ~mlf_sm_abi_valid_compact_mask(fn->target_abi)) != 0u) return 0;
        out->inline_gc_mask = hit->payload & 0xFFFFu;
        out->base_slot_word = (hit->payload >> 16) & 0xFFu;
        out->gc_reg_mask = mlf_sm_expand_compact_regs(fn->target_abi, compact);
    } else {
        uint32_t poff = hit->payload;
        if ((poff & 3u) != 0u ||
            (size_t)poff > (size_t)fn->pool_bytes ||
            (size_t)fn->pool_bytes - (size_t)poff < sizeof(MlfStackMapOverflowHead)) {
            return 0;
        }
        MlfStackMapOverflowHead ov;
        memcpy(&ov, fn->pool_ptr + poff, sizeof ov);
        size_t cur = (size_t)poff + sizeof(MlfStackMapOverflowHead);

        if ((hit->site_flags & MLF_SM_SITE_TRANSIENT) != 0u) {
            if ((size_t)fn->pool_bytes - cur < sizeof(MlfStackMapTransientExt)) return 0;
            MlfStackMapTransientExt tr;
            memcpy(&tr, fn->pool_ptr + cur, sizeof tr);
            cur += sizeof(MlfStackMapTransientExt);
            if ((tr.transient_flags & ~(uint16_t)MLF_SM_FUNC_KNOWN_FLAGS) != 0u) return 0;
            if (!mlf_sm_func_flags_valid_for_abi(fn->target_abi, (uint8_t)tr.transient_flags, 1)) return 0;
            out->frame_bytes = tr.transient_frame_bytes;
            out->saved_reg_mask = tr.transient_saved_mask;
            out->func_flags = (uint8_t)(out->func_flags | (uint8_t)tr.transient_flags);
            out->is_transient = 1;
        }

        size_t rem_pool = (size_t)fn->pool_bytes - cur;
        size_t gc_bytes = (size_t)ov.gc_slot_words * sizeof(uint32_t);
        size_t ptr_bytes = (size_t)ov.ptr_slot_words * sizeof(uint32_t);
        if (gc_bytes > rem_pool || ptr_bytes > rem_pool - gc_bytes) return 0;

        out->gc_reg_mask = ov.gc_reg_mask;
        out->ptr_reg_mask = ov.ptr_reg_mask;
        out->base_slot_word = ov.base_slot_word;
        out->gc_slot_words = ov.gc_slot_words;
        out->ptr_slot_words = ov.ptr_slot_words;
        out->gc_bitmap_ptr = fn->pool_ptr + cur;
        out->ptr_bitmap_ptr = fn->pool_ptr + cur + gc_bytes;
    }

    uint32_t usable_bytes = 0u;
    if (!mlf_sm_usable_frame_bytes(out->target_abi, out->frame_bytes, out->saved_reg_mask,
                                   out->func_flags, &usable_bytes)) {
        return 0;
    }
    if (!mlf_sm_validate_site_slots(out, usable_bytes)) {
        return 0;
    }
    return 1;
}

/* Parse concatenated 8-byte aligned MSM1 units in [buf, buf + len).
 * Skips linker-inserted zero 8-byte alignment padding between units.
 * Validates strict ascending ret_off, legal site/func flag combinations,
 * pool bounds, and in-frame spill slot bounds fail-closed.
 * Returns 1 if at least one valid host-compatible function entry was indexed. */
static int mlf_sm_parse_buffer_impl(const uint8_t *buf, size_t len, int abort_on_verify) {
    mlf_sm_reset_index();
    if (!buf || len < sizeof(MlfStackMapUnitHeader)) return 0;

    size_t off = 0u;
    while (len - off >= 8u) {
        /* Skip 8-byte linker alignment padding words (magic == 0). */
        uint64_t pad = 0u;
        memcpy(&pad, buf + off, sizeof pad);
        if (pad == 0u) {
            off += 8u;
            continue;
        }
        if (len - off < sizeof(MlfStackMapUnitHeader)) {
            if (abort_on_verify && old_verify >= 1) {
                fprintf(stderr, "MLF_GC_VERIFY FAIL: truncated MSM1 unit header at +%zu\n", off);
                abort();
            }
            mlf_sm_reset_index();
            return 0;
        }
        MlfStackMapUnitHeader hdr;
        memcpy(&hdr, buf + off, sizeof hdr);
        if (hdr.magic != MLF_STACKMAP_MAGIC ||
            hdr.version != MLF_STACKMAP_VERSION ||
            hdr.unit_bytes < sizeof(MlfStackMapUnitHeader) ||
            (hdr.unit_bytes & 7u) != 0u ||
            (size_t)hdr.unit_bytes > len - off) {
            if (abort_on_verify && old_verify >= 1) {
                fprintf(stderr, "MLF_GC_VERIFY FAIL: invalid MSM1 unit at +%zu (magic=0x%08x ver=%u bytes=%u)\n",
                        off, hdr.magic, (unsigned)hdr.version, hdr.unit_bytes);
                abort();
            }
            mlf_sm_reset_index();
            return 0;
        }

        size_t rem = (size_t)hdr.unit_bytes - sizeof(MlfStackMapUnitHeader);
        size_t funcs_bytes = (size_t)hdr.func_count * sizeof(MlfStackMapFunc);
        size_t sites_bytes = (size_t)hdr.site_count * sizeof(MlfStackMapSite);
        if (funcs_bytes / sizeof(MlfStackMapFunc) != hdr.func_count ||
            funcs_bytes > rem ||
            sites_bytes / sizeof(MlfStackMapSite) != hdr.site_count ||
            sites_bytes > rem - funcs_bytes ||
            (size_t)hdr.pool_bytes > rem - funcs_bytes - sites_bytes) {
            if (abort_on_verify && old_verify >= 1) {
                fprintf(stderr, "MLF_GC_VERIFY FAIL: MSM1 unit size overflow at +%zu\n", off);
                abort();
            }
            mlf_sm_reset_index();
            return 0;
        }

        if (mlf_sm_host_supported(hdr.target_abi) && hdr.func_count > 0u) {
            const uint8_t *funcs_base = buf + off + sizeof(MlfStackMapUnitHeader);
            const uint8_t *sites_base = funcs_base + funcs_bytes;
            const uint8_t *pool_base = sites_base + sites_bytes;
            if ((size_t)hdr.func_count > SIZE_MAX - mlf_sm_func_count) {
                if (abort_on_verify && old_verify >= 1) {
                    fprintf(stderr, "MLF_GC_VERIFY FAIL: MSM1 func_count overflow at +%zu\n", off);
                    abort();
                }
                mlf_sm_reset_index();
                return 0;
            }
            size_t need = mlf_sm_func_count + (size_t)hdr.func_count;
            if (need > mlf_sm_func_cap) {
                size_t next_cap = mlf_sm_func_cap ? mlf_sm_func_cap : 128u;
                while (next_cap < need) next_cap *= 2u;
                MlfSmFuncIndex *p = (MlfSmFuncIndex *)raw_realloc(
                    mlf_sm_funcs, next_cap * sizeof(MlfSmFuncIndex));
                if (!p) abort();
                mlf_sm_funcs = p;
                mlf_sm_func_cap = next_cap;
            }
            for (uint32_t i = 0u; i < hdr.func_count; ++i) {
                MlfStackMapFunc fn;
                memcpy(&fn, funcs_base + (size_t)i * sizeof(MlfStackMapFunc), sizeof fn);
                /* Dead-stripped Mach-O/ELF functions have fn_addr == 0; skip cleanly. */
                if (fn.fn_addr == 0u || fn.fn_size == 0u || fn.site_count == 0u) continue;
                if ((uint64_t)fn.first_site + (uint64_t)fn.site_count > (uint64_t)hdr.site_count) {
                    if (abort_on_verify && old_verify >= 1) {
                        fprintf(stderr, "MLF_GC_VERIFY FAIL: MSM1 func[%u] site range out of bounds\n", i);
                        abort();
                    }
                    mlf_sm_reset_index();
                    return 0;
                }
                uintptr_t fstart = (uintptr_t)fn.fn_addr;
                if ((uintptr_t)fn.fn_size > UINTPTR_MAX - fstart) {
                    if (abort_on_verify && old_verify >= 1) {
                        fprintf(stderr, "MLF_GC_VERIFY FAIL: MSM1 func[%u] address range wrap\n", i);
                        abort();
                    }
                    mlf_sm_reset_index();
                    return 0;
                }
                uintptr_t fend = fstart + (uintptr_t)fn.fn_size;
                uint8_t fflags = (uint8_t)(fn.frame_bytes_and_flags >> 24);
                if (!mlf_sm_func_flags_valid_for_abi((uint8_t)hdr.target_abi, fflags, 0) ||
                    (fn.saved_reg_mask & ~mlf_sm_abi_valid_reg_mask((uint8_t)hdr.target_abi)) != 0u) {
                    if (abort_on_verify && old_verify >= 1) {
                        fprintf(stderr, "MLF_GC_VERIFY FAIL: MSM1 func[%u] invalid func_flags=0x%02x or saved_reg_mask=0x%04x for abi=%u\n",
                                i, (unsigned)fflags, (unsigned)fn.saved_reg_mask, (unsigned)hdr.target_abi);
                        abort();
                    }
                    mlf_sm_reset_index();
                    return 0;
                }
                MlfSmFuncIndex *dst = &mlf_sm_funcs[mlf_sm_func_count++];
                dst->fn_addr = fstart;
                dst->fn_end = fend;
                dst->frame_bytes = fn.frame_bytes_and_flags & 0x00FFFFFFu;
                dst->func_flags = fflags;
                dst->target_abi = (uint8_t)hdr.target_abi;
                dst->saved_reg_mask = fn.saved_reg_mask;
                dst->site_count = fn.site_count;
                dst->sites_ptr = sites_base + (size_t)fn.first_site * sizeof(MlfStackMapSite);
                dst->pool_ptr = pool_base;
                dst->pool_bytes = hdr.pool_bytes;

                /* Validate all call-sites up front: strict ascending ret_off in
                 * (0, fn_size], legal site flags, ABI reg masks, LGc/LPtr disjointness,
                 * and valid pool/frame/slot bounds. */
                uint32_t prev_ret_off = 0u;
                for (uint16_t s = 0u; s < fn.site_count; ++s) {
                    MlfStackMapSite raw_site;
                    memcpy(&raw_site, dst->sites_ptr + (size_t)s * sizeof(MlfStackMapSite), sizeof raw_site);
                    uint32_t cur_ret_off = raw_site.ret_off_and_flags & 0x00FFFFFFu;
                    uint8_t sflags = (uint8_t)(raw_site.ret_off_and_flags >> 24);
                    if (cur_ret_off == 0u ||
                        cur_ret_off > fn.fn_size ||
                        (s > 0u && prev_ret_off >= cur_ret_off) ||
                        !mlf_sm_site_flags_valid(sflags)) {
                        if (abort_on_verify && old_verify >= 1) {
                            fprintf(stderr,
                                    "MLF_GC_VERIFY FAIL: MSM1 func[%u] site[%u] invalid ret_off/flags (off=%u flags=0x%02x)\n",
                                    i, (unsigned)s, cur_ret_off, (unsigned)sflags);
                            abort();
                        }
                        mlf_sm_reset_index();
                        return 0;
                    }
                    prev_ret_off = cur_ret_off;
                    MlfSmSiteLookup chk;
                    chk.fn = dst;
                    chk.ret_off = cur_ret_off;
                    chk.site_flags = sflags;
                    chk.payload = raw_site.payload;
                    MlfSmDecodedSite dec_chk;
                    if (!mlf_sm_decode_site(&chk, &dec_chk)) {
                        if (abort_on_verify && old_verify >= 1) {
                            fprintf(stderr,
                                    "MLF_GC_VERIFY FAIL: MSM1 func[%u] site[%u] failed decode/bounds check\n",
                                    i, (unsigned)s);
                            abort();
                        }
                        mlf_sm_reset_index();
                        return 0;
                    }
                }
            }
        }
        off += (size_t)hdr.unit_bytes;
    }

    if (mlf_sm_func_count == 0u) return 0;

    /* Check if already sorted; sort only when needed (Mach-O64 atom reorder or multi-unit). */
    int sorted = 1;
    for (size_t i = 1u; i < mlf_sm_func_count; ++i) {
        if (mlf_sm_funcs[i].fn_addr < mlf_sm_funcs[i - 1u].fn_addr) {
            sorted = 0;
            break;
        }
    }
    if (!sorted) {
        qsort(mlf_sm_funcs, mlf_sm_func_count, sizeof(MlfSmFuncIndex), mlf_sm_func_cmp);
    }

    mlf_sm_active = 1;
    return 1;
}

static int mlf_sm_parse_buffer(const uint8_t *buf, size_t len) {
    return mlf_sm_parse_buffer_impl(buf, len, 1);
}

static void mlf_sm_init(void) {
    if (mlf_sm_initialized) return;
    mlf_sm_initialized = 1;

    const char *stats_env = getenv("MLF_STACKMAP_STATS");
    if (stats_env && stats_env[0] == '1') {
        mlf_sm_stats_enabled = 1;
        atexit(mlf_sm_print_stats_atexit);
    }

    const char *env = getenv("MLF_STACKMAP");
    if (env && env[0] == '0') {
        mlf_sm_loaded = 1;
        mlf_sm_active = 0;
    }
}

/* Keep section discovery and index allocation out of the stack scan. */
static MLF_NOINLINE void mlf_sm_load_section(void) {
    mlf_sm_loaded = 1;
#ifdef MLF_STACKMAP_TEST_HOOKS
    ++mlf_sm_section_loads;
#endif
    const uint8_t *sec_start = NULL;
    size_t sec_len = 0u;

#if defined(__ELF__)
    uintptr_t s = (uintptr_t)__start_mlf_stackmap;
    uintptr_t e = (uintptr_t)__stop_mlf_stackmap;
    if (s && e > s) {
        sec_start = (const uint8_t *)s;
        sec_len = (size_t)(e - s);
    }
#elif defined(__APPLE__)
    unsigned long sz = 0u;
    const uint8_t *p = getsectiondata(&_mh_execute_header, "__DATA_CONST", "__mlf_stackmap", &sz);
    if (!p || sz == 0u) {
        p = getsectiondata(&_mh_execute_header, "__DATA", "__mlf_stackmap", &sz);
    }
    if (p && sz > 0u) {
        sec_start = p;
        sec_len = (size_t)sz;
    }
#elif defined(_WIN32)
    uintptr_t s = (uintptr_t)&mlf_sm_coff_start + sizeof(uint64_t);
    uintptr_t e = (uintptr_t)&mlf_sm_coff_stop;
    if (e > s) {
        sec_start = (const uint8_t *)s;
        sec_len = (size_t)(e - s);
    }
#endif

    if (sec_start && sec_len >= sizeof(MlfStackMapUnitHeader)) {
        (void)mlf_sm_parse_buffer(sec_start, sec_len);
    }
}

static inline void mlf_sm_ensure_loaded(void) {
    if (MLF_UNLIKELY(!mlf_sm_loaded)) mlf_sm_load_section();
}

/* ============================================================================
 * O(log F + log S) Return-PC Lookup
 * ============================================================================ */

static int mlf_sm_lookup(uintptr_t raw_pc, MlfSmSiteLookup *out) {
    if (MLF_UNLIKELY(mlf_sm_func_count == 0u)) return 0;
    uintptr_t pc = mlf_sm_strip_pc(raw_pc);

    /* Binary search largest fn with fn_addr < pc so return PCs lie in
     * half-open (fn_addr, fn_end] and adjacent functions never collide at
     * prev_fn.fn_end == next_fn.fn_addr. */
    size_t lo = 0u;
    size_t hi = mlf_sm_func_count;
    while (lo < hi) {
        size_t mid = lo + ((hi - lo) >> 1);
        if (mlf_sm_funcs[mid].fn_addr < pc) lo = mid + 1u;
        else hi = mid;
    }
    if (lo == 0u) return 0;
    const MlfSmFuncIndex *fn = &mlf_sm_funcs[lo - 1u];
    /* Allow pc == fn_end when a call is the final instruction before epilogue/trap. */
    if (pc <= fn->fn_addr || pc > fn->fn_end) return 0;

    uint32_t target_off = (uint32_t)(pc - fn->fn_addr);
    size_t slo = 0u;
    size_t shi = (size_t)fn->site_count;
    while (slo < shi) {
        size_t smid = slo + ((shi - slo) >> 1);
        MlfStackMapSite site;
        memcpy(&site, fn->sites_ptr + smid * sizeof(MlfStackMapSite), sizeof site);
        uint32_t roff = site.ret_off_and_flags & 0x00FFFFFFu;
        if (roff < target_off) {
            slo = smid + 1u;
        } else if (roff > target_off) {
            shi = smid;
        } else {
            out->fn = fn;
            out->ret_off = roff;
            out->site_flags = (uint8_t)(site.ret_off_and_flags >> 24);
            out->payload = site.payload;
            return 1;
        }
    }
    return 0;
}

/* ============================================================================
 * Dual-Track MLF_GC_VERIFY>=1 Forward-Subset & Slot-Validity Checks
 * ============================================================================ */

static MLF_NOINLINE MLF_COLD _Noreturn void mlf_sm_verify_fail(
    const char *msg, uintptr_t slot_addr, uintptr_t val_bits, uintptr_t sp, uintptr_t caller_sp) {
    fprintf(stderr,
            "MLF_GC_VERIFY FAIL (stackmap): %s slot=0x%" PRIxPTR " val=0x%" PRIxPTR
            " frame=[0x%" PRIxPTR ", 0x%" PRIxPTR ")\n",
            msg, slot_addr, val_bits, sp, caller_sp);
    abort();
}

static MLF_NO_ASAN void mlf_sm_verify_lgc_slot(
    uintptr_t slot_addr, uintptr_t bound_lo, uintptr_t bound_hi, int is_major) {
    if ((slot_addr & 7u) != 0u || slot_addr < bound_lo || slot_addr >= bound_hi || (bound_hi - slot_addr) < 8u) {
        mlf_sm_verify_fail("LGc slot out of frame/callee bounds", slot_addr, 0u, bound_lo, bound_hi);
    }
    MlfValue *v = NULL;
    memcpy(&v, (const void *)slot_addr, sizeof v);
    if (!v || is_immediate(v)) return;
    uintptr_t bits = (uintptr_t)v;
    if ((bits & 7u) != 0u) {
        mlf_sm_verify_fail("LGc slot has invalid low tag bits", slot_addr, bits, bound_lo, bound_hi);
    }
    if (is_nursery_ptr(v)) {
        size_t idx = nursery_block_index(v);
        uint8_t st = nursery_block_state[idx];
        if (st == BLOCK_FREE) {
            mlf_sm_verify_fail("LGc slot points to BLOCK_FREE nursery", slot_addr, bits, bound_lo, bound_hi);
        }
        const MlfObj *raw = mlf_untag_const(v);
        uint64_t w0 = nursery_read_u64(raw);
        if ((int64_t)w0 >= 0) {
            int has_bit3 = ((bits & 8u) != 0u);
            int is_whnf = ((Tag)(uint8_t)w0 >= CLOSURE);
            if (has_bit3 != is_whnf) {
                mlf_sm_verify_fail("LGc nursery Bit-3 WHNF tag mismatch", slot_addr, bits, bound_lo, bound_hi);
            }
        }
        return;
    }
    uintptr_t raw_addr = bits & ~(uintptr_t)8u;
    if (raw_addr - old_min_addr < old_addr_span) {
        if (!old_is_live_obj_ptr((const void *)raw_addr)) {
            mlf_sm_verify_fail("LGc slot points to dead/unallocated Old-Gen", slot_addr, bits, bound_lo, bound_hi);
        }
        const MlfObj *raw = (const MlfObj *)raw_addr;
        int has_bit3 = ((bits & 8u) != 0u);
        int is_whnf = (raw->tag >= CLOSURE);
        if (has_bit3 != is_whnf) {
            mlf_sm_verify_fail("LGc Old-Gen Bit-3 WHNF tag mismatch", slot_addr, bits, bound_lo, bound_hi);
        }
    }
    (void)is_major;
}

static MLF_NO_ASAN void mlf_sm_verify_lptr_slot(
    uintptr_t slot_addr, uintptr_t bound_lo, uintptr_t bound_hi) {
    if ((slot_addr & 7u) != 0u || slot_addr < bound_lo || slot_addr >= bound_hi || (bound_hi - slot_addr) < 8u) {
        mlf_sm_verify_fail("LPtr slot out of frame/callee bounds", slot_addr, 0u, bound_lo, bound_hi);
    }
}

/* ============================================================================
 * Interleaved C <-> MLF Stack Walker (Shared by Minor GC & Major GC)
 * ============================================================================ */

typedef struct MlfSmVisitor {
    int is_major;
    void (*scan_c_range)(uintptr_t lo, uintptr_t hi);
    void (*visit_lgc_slot)(MlfValue **slot);
    void (*visit_lptr_word)(uintptr_t word);
} MlfSmVisitor;

static MLF_NO_ASAN int mlf_sm_visit_frame_roots(
    const MlfSmDecodedSite *site,
    uintptr_t mlf_sp,
    uintptr_t mlf_caller_sp,
    uintptr_t gc_lo,
    uintptr_t const reg_loc[MLF_SM_MAX_REGS],
    const MlfSmVisitor *vis) {
    int do_verify = vis->is_major ? (old_verify >= 1) : (nursery_verify >= 1);

    /* Defense-in-depth in BOTH production (VERIFY=0) and VERIFY>=1: prove all
     * ABI masks, LGc/LPtr disjointness, and spill slots lie strictly inside the
     * usable local area of [mlf_sp, mlf_caller_sp) BEFORE invoking any writable
     * GC-root callback (fail-closed if invalid). */
    uint32_t usable_bytes = 0u;
    if (mlf_caller_sp <= mlf_sp ||
        (mlf_caller_sp - mlf_sp) != (uintptr_t)site->frame_bytes ||
        !mlf_sm_usable_frame_bytes(site->target_abi, site->frame_bytes, site->saved_reg_mask,
                                   site->func_flags, &usable_bytes) ||
        !mlf_sm_validate_site_slots(site, usable_bytes)) {
        if (MLF_UNLIKELY(do_verify)) {
            mlf_sm_verify_fail("MLF spill slot out of usable frame bounds", mlf_sp, site->base_slot_word, mlf_sp, mlf_caller_sp);
        }
        return 0;
    }

    /* 1. Exact LGc callee-saved registers (ONLY when saved in a younger MLF frame;
     *    reg_loc[r] == NULL means covered conservatively by C frame + setjmp). */
    uint16_t grm = site->gc_reg_mask;
    while (grm) {
        unsigned r = (unsigned)mlf_ctz64((uint64_t)grm);
        grm &= (uint16_t)(grm - 1u);
        if (r < MLF_SM_MAX_REGS && reg_loc[r] != 0u) {
            uintptr_t loc = reg_loc[r];
            if (MLF_UNLIKELY(do_verify)) {
                mlf_sm_verify_lgc_slot(loc, gc_lo, mlf_sp, vis->is_major);
            }
            vis->visit_lgc_slot((MlfValue **)loc);
            ++mlf_sm_stats.gc_regs_visited;
        } else {
            ++mlf_sm_stats.gc_regs_null_skipped;
        }
    }

    /* 2. Conservative LPtr callee-saved registers (strictly read-only). */
    uint16_t prm = site->ptr_reg_mask;
    while (prm) {
        unsigned r = (unsigned)mlf_ctz64((uint64_t)prm);
        prm &= (uint16_t)(prm - 1u);
        if (r < MLF_SM_MAX_REGS && reg_loc[r] != 0u) {
            uintptr_t loc = reg_loc[r];
            if (MLF_UNLIKELY(do_verify)) {
                mlf_sm_verify_lptr_slot(loc, gc_lo, mlf_sp);
            }
            uintptr_t w = 0u;
            memcpy(&w, (const void *)loc, sizeof w);
            vis->visit_lptr_word(w);
            ++mlf_sm_stats.ptr_regs_visited;
        }
    }

    /* 3. Exact LGc spill slots (inline 16-bit mask or overflow bitmap). */
    if (site->gc_bitmap_ptr == NULL) {
        uint32_t mask = site->inline_gc_mask;
        uintptr_t base = mlf_sp + (uintptr_t)site->base_slot_word * 8u;
        while (mask) {
            unsigned bit = (unsigned)mlf_ctz64((uint64_t)mask);
            mask &= mask - 1u;
            uintptr_t addr = base + (uintptr_t)bit * 8u;
            if (MLF_UNLIKELY(do_verify)) {
                mlf_sm_verify_lgc_slot(addr, mlf_sp, mlf_caller_sp, vis->is_major);
            }
            vis->visit_lgc_slot((MlfValue **)addr);
            ++mlf_sm_stats.gc_slots_visited;
        }
    } else {
        uintptr_t base = mlf_sp + (uintptr_t)site->base_slot_word * 8u;
        for (uint16_t wi = 0u; wi < site->gc_slot_words; ++wi) {
            uint32_t word = 0u;
            memcpy(&word, site->gc_bitmap_ptr + (size_t)wi * 4u, sizeof word);
            while (word) {
                unsigned bit = (unsigned)mlf_ctz64((uint64_t)word);
                word &= word - 1u;
                uintptr_t addr = base + ((uintptr_t)wi * 32u + (uintptr_t)bit) * 8u;
                if (MLF_UNLIKELY(do_verify)) {
                    mlf_sm_verify_lgc_slot(addr, mlf_sp, mlf_caller_sp, vis->is_major);
                }
                vis->visit_lgc_slot((MlfValue **)addr);
                ++mlf_sm_stats.gc_slots_visited;
            }
        }
    }

    /* 4. Conservative LPtr spill slots (strictly read-only; never rewrite MlfObj+16!). */
    if (site->ptr_bitmap_ptr != NULL && site->ptr_slot_words > 0u) {
        uintptr_t base = mlf_sp + (uintptr_t)site->base_slot_word * 8u;
        for (uint16_t wi = 0u; wi < site->ptr_slot_words; ++wi) {
            uint32_t word = 0u;
            memcpy(&word, site->ptr_bitmap_ptr + (size_t)wi * 4u, sizeof word);
            while (word) {
                unsigned bit = (unsigned)mlf_ctz64((uint64_t)word);
                word &= word - 1u;
                uintptr_t addr = base + ((uintptr_t)wi * 32u + (uintptr_t)bit) * 8u;
                if (MLF_UNLIKELY(do_verify)) {
                    mlf_sm_verify_lptr_slot(addr, mlf_sp, mlf_caller_sp);
                }
                uintptr_t w = 0u;
                memcpy(&w, (const void *)addr, sizeof w);
                vis->visit_lptr_word(w);
                ++mlf_sm_stats.ptr_slots_visited;
            }
        }
    }
    return 1;
}

/* Update reg_loc[] for callee-saved GPs saved in this MLF frame's prologue,
 * and propagate cur_fp on SysV64 when RBP (bit 5) was saved as a GP. */
static MLF_NO_ASAN void mlf_sm_update_saved_regs(
    const MlfSmDecodedSite *site,
    uintptr_t mlf_sp,
    uintptr_t mlf_caller_sp,
    uintptr_t reg_loc[MLF_SM_MAX_REGS],
    uintptr_t *cur_fp) {
    uint16_t smask = site->saved_reg_mask;
    if (smask == 0u || mlf_caller_sp <= mlf_sp ||
        (mlf_caller_sp - mlf_sp) != (uintptr_t)site->frame_bytes ||
        (smask & ~mlf_sm_abi_valid_reg_mask(site->target_abi)) != 0u) return;

    if ((site->func_flags & MLF_SM_FUNC_IS_ARM64) != 0u) {
        /* Arm64/Frame.hs: savePairs places (X29, X30) last at caller_sp - 16.
         * Saved callee-saved regs (bits 0..9 = X19..X28) are stored bottom-up
         * starting at sp + locals where saved_bytes = 16 * (1 + ((popcnt + 1) >> 1)). */
        unsigned cnt = mlf_sm_popcnt16(smask);
        size_t saved_bytes = 16u * (1u + ((cnt + 1u) >> 1));
        if (saved_bytes > site->frame_bytes) return;
        uintptr_t save_base = mlf_sp + ((uintptr_t)site->frame_bytes - (uintptr_t)saved_bytes);
        unsigned k = 0u;
        while (smask) {
            unsigned r = (unsigned)mlf_ctz64((uint64_t)smask);
            smask &= (uint16_t)(smask - 1u);
            if (r < MLF_SM_MAX_REGS) {
                reg_loc[r] = save_base + (uintptr_t)k * 8u;
            }
            ++k;
        }
    } else {
        /* X86_64/Frame.hs:
         *   SysV64 (HAS_FP=0): pushes in ascending reg order at caller_sp - 16 - 8*k.
         *   Win64  (HAS_FP=1): RBP at caller_sp - 16, pushes at caller_sp - 24 - 8*k. */
        unsigned cnt = mlf_sm_popcnt16(smask);
        size_t reserved = 8u * (1u + (((site->func_flags & MLF_SM_FUNC_HAS_FP) != 0u) ? 1u : 0u) + cnt);
        if (reserved > (size_t)site->frame_bytes) return;
        uintptr_t top_slot = ((site->func_flags & MLF_SM_FUNC_HAS_FP) != 0u)
            ? (mlf_caller_sp - 24u)
            : (mlf_caller_sp - 16u);
        unsigned k = 0u;
        while (smask) {
            unsigned r = (unsigned)mlf_ctz64((uint64_t)smask);
            smask &= (uint16_t)(smask - 1u);
            uintptr_t slot = top_slot - (uintptr_t)k * 8u;
            if (r < MLF_SM_MAX_REGS) {
                reg_loc[r] = slot;
                if (r == 5u && (site->func_flags & MLF_SM_FUNC_HAS_FP) == 0u) {
                    /* Track enclosing C frame's RBP across SysV64 FP-less MLF frames. */
                    uintptr_t saved_rbp = 0u;
                    memcpy(&saved_rbp, (const void *)slot, sizeof saved_rbp);
                    *cur_fp = saved_rbp;
                }
            }
            ++k;
        }
    }
}

/* Conservatively (read-only) flush all callee-saved register save slots held
 * in reg_loc[] whenever exiting MLF_CHAIN back to an enclosing C frame (normal
 * MLF->C transition, decode/bounds fallback, or max_frames cap).
 * Required when C_outer (e.g. mlf_force) keeps a live MlfValue* in a
 * callee-saved register r that MLF_1 saved in its prologue and then clobbered:
 * setjmp(regs) sees MLF_1's clobbered r and C_outer's stack slice does not
 * contain r, so reg_loc[r] is the sole location holding C_outer's live root. */
static MLF_NO_ASAN void mlf_sm_flush_reg_locs(
    uintptr_t const reg_loc[MLF_SM_MAX_REGS], const MlfSmVisitor *vis) {
    for (size_t r = 0u; r < MLF_SM_MAX_REGS; ++r) {
        if (reg_loc[r] != 0u) {
            uintptr_t w = 0u;
            memcpy(&w, (const void *)reg_loc[r], sizeof w);
            vis->visit_lptr_word(w);
            ++mlf_sm_stats.reg_loc_flushes;
        }
    }
}

#if MLF_SM_WIN64_SITES
/* Win64 Frame.hs lays out home space, stack arguments, then stack objects
 * and spills. A C callee can still read argument five at SP+32 (or later
 * arguments) after GC. MSM1 v1 carries no outgoing size. The first mapped
 * slot bounds this prefix, or use the start of the saves if none is mapped.
 * Leading zero bitmap words are legal. Only call on a validated site. */
static uint32_t mlf_sm_win64_c_prefix(const MlfSmDecodedSite *site) {
    uint32_t mask = site->inline_gc_mask;
    uint32_t i = 0u;
    while (!mask && (i < site->gc_slot_words || i < site->ptr_slot_words)) {
        uint32_t g = 0u, p = 0u;
        if (i < site->gc_slot_words) memcpy(&g, site->gc_bitmap_ptr + i * 4u, sizeof g);
        if (i < site->ptr_slot_words) memcpy(&p, site->ptr_bitmap_ptr + i * 4u, sizeof p);
        mask = g | p;
        if (!mask) ++i;
    }
    if (mask) return 8u * (site->base_slot_word + i * 32u + (uint32_t)mlf_ctz64(mask));
    return site->frame_bytes - 16u - 8u * mlf_sm_popcnt16(site->saved_reg_mask);
}
#endif

/* Walk interleaved C and precise MLF frames. Scan C slices (including
 * Win64 home space used by C callees) and unresolved tails conservatively.
 * Win64 uses the OS unwinder for C frames. Other targets follow the FP chain. */
static MLF_NOINLINE MLF_NO_ASAN int mlf_sm_walk_stack(
    uintptr_t lo, uintptr_t hi, uintptr_t start_fp, const MlfSmVisitor *vis) {
    if (!mlf_sm_active || lo >= hi) return 0;

    if (vis->is_major) ++mlf_sm_stats.major_walks;
    else ++mlf_sm_stats.minor_walks;

#if MLF_SM_WIN64_SEH
    /* Walk real C frames from this frame up to the scan boundary. Keep
     * the CONTEXT below lo, out of the conservative root set. */
    (void)start_fp;
    CONTEXT ctx = {0};
    RtlCaptureContext(&ctx);
    uintptr_t scan = lo;
    uintptr_t reg_loc[MLF_SM_MAX_REGS] = {0};
    int in_mlf = 0;
    int fallback = 0;
    while (ctx.Rip) { /* Both transitions require strictly increasing RSP. */
        uintptr_t sp = ctx.Rsp;
        if (sp >= hi) break;
        if (sp & 7u) {
            fallback = 1;
            break;
        }
        if (!in_mlf && hi - sp < 8u) break;

        MlfSmSiteLookup hit;
        if (!mlf_sm_lookup(ctx.Rip, &hit)) {
            if (in_mlf) {
                mlf_sm_flush_reg_locs(reg_loc, vis);
                memset(reg_loc, 0, sizeof reg_loc);
                in_mlf = 0;
            }
            DWORD64 image = 0, establisher = 0;
            PVOID data = NULL;
            PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(ctx.Rip, &image, NULL);
            /* A missing entry could mean a leaf or an opaque non-leaf.
             * Never guess which frame to visit next. */
            if (!fn) {
                fallback = 1;
                break;
            }
            RtlVirtualUnwind(UNW_FLAG_NHANDLER, image, ctx.Rip, fn,
                             &ctx, &data, &establisher, NULL);
            if (ctx.Rsp <= sp) {
                fallback = 1;
                break;
            }
            /* The scan bound can lie inside an ordinary C frame. */
            if (ctx.Rsp > hi) break;
            continue;
        }

        MlfSmDecodedSite site;
        if (sp < scan || (sp & 15u) || !mlf_sm_decode_site(&hit, &site) ||
            site.frame_bytes > hi - sp) {
            fallback = 1;
            break;
        }
        uintptr_t caller = sp + site.frame_bytes;
        if (ctx.Rbp != caller - 16u) {
            fallback = 1;
            break;
        }

        /* A direct MLF callee has already copied its incoming arguments
         * into its own homes before any safepoint (LowerMoves.receiveParams).
         * Scanning the caller's stale argument copies would pin exact roots. */
        if (!in_mlf) {
            uintptr_t end = sp + mlf_sm_win64_c_prefix(&site);
            vis->scan_c_range(scan, end);
            ++mlf_sm_stats.c_slices_scanned;
            mlf_sm_stats.c_bytes_scanned += end - scan;
            scan = end;
        }
        if (!mlf_sm_visit_frame_roots(&site, sp, caller, lo, reg_loc, vis)) {
            fallback = 1;
            break;
        }
        ++mlf_sm_stats.mlf_frames_walked;
        if (site.is_transient) ++mlf_sm_stats.transient_frames;
        mlf_sm_stats.mlf_bytes_skipped += caller - scan;
        uintptr_t unused_fp = 0;
        mlf_sm_update_saved_regs(&site, sp, caller, reg_loc, &unused_fp);
        /* RBP is fixed in MLF and absent from both root masks. Its
         * saved value may be an enclosing C caller's nonvolatile data.
         * Keep only the outermost save for the read-only exit flush. */
        reg_loc[5] = caller - 16u;
        /* Restore the GP state of the caller in the private context.
         * Nested MLF roots still refer to their actual stack locations. */
#define MLF_SM_RESTORE_GP(bit, field) \
        if (site.saved_reg_mask & (1u << (bit))) \
            memcpy(&ctx.field, (const void *)reg_loc[bit], sizeof ctx.field)
        MLF_SM_RESTORE_GP(3, Rbx);
        MLF_SM_RESTORE_GP(6, Rsi);
        MLF_SM_RESTORE_GP(7, Rdi);
        MLF_SM_RESTORE_GP(12, R12);
        MLF_SM_RESTORE_GP(13, R13);
        MLF_SM_RESTORE_GP(14, R14);
        MLF_SM_RESTORE_GP(15, R15);
#undef MLF_SM_RESTORE_GP
        memcpy(&ctx.Rbp, (const void *)(caller - 16u), sizeof ctx.Rbp);
        memcpy(&ctx.Rip, (const void *)(caller - 8u), sizeof ctx.Rip);
        ctx.Rsp = caller;
        scan = caller;
        in_mlf = 1;
    }
    if (in_mlf) mlf_sm_flush_reg_locs(reg_loc, vis);
    if (scan < hi) {
        vis->scan_c_range(scan, hi);
        ++mlf_sm_stats.c_slices_scanned;
        mlf_sm_stats.c_bytes_scanned += hi - scan;
        if (fallback) ++mlf_sm_stats.fallback_tails;
    }
    return 1;
#else
    uintptr_t fp_floor = (start_fp && start_fp < lo) ? start_fp : lo;
    uintptr_t conservative_lo = lo;
    uintptr_t fp = start_fp;

    /* Guard against pathological/corrupt frame loops. */
    size_t max_frames = 131072u;

    for (size_t steps = 0u; steps < max_frames; ++steps) {
        /* ---- C_CHAIN mode: walk C frame pointers until MLF return_pc hit ---- */
        if (!fp || (fp & 7u) != 0u || fp < fp_floor || fp > hi || (hi - fp) < 16u) {
            if (conservative_lo < hi) {
                vis->scan_c_range(conservative_lo, hi);
                ++mlf_sm_stats.c_slices_scanned;
                mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                ++mlf_sm_stats.fallback_tails;
            }
            return 1;
        }

        uintptr_t saved_fp = 0u;
        uintptr_t ret_pc = 0u;
        memcpy(&saved_fp, (const void *)fp, sizeof saved_fp);
        memcpy(&ret_pc, (const void *)(fp + 8u), sizeof ret_pc);

        MlfSmSiteLookup hit;
        if (!mlf_sm_lookup(ret_pc, &hit)) {
            if (saved_fp <= fp) {
                /* Reached top of C stack (saved_fp == 0) or non-monotonic FP. */
                if (conservative_lo < hi) {
                    vis->scan_c_range(conservative_lo, hi);
                    ++mlf_sm_stats.c_slices_scanned;
                    mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                }
                return 1;
            }
            fp = saved_fp;
            continue;
        }

        /* ---- C -> MLF boundary: hit MLF frame F_1 at ret_pc! ---- */
        MlfSmDecodedSite site;
        if (!mlf_sm_decode_site(&hit, &site) || site.frame_bytes == 0u || (site.frame_bytes & 15u) != 0u) {
            if (old_verify >= 1 || nursery_verify >= 1) {
                mlf_sm_verify_fail("invalid decoded MLF frame_bytes at C->MLF", fp, ret_pc, lo, hi);
            }
            if (conservative_lo < hi) {
                vis->scan_c_range(conservative_lo, hi);
                ++mlf_sm_stats.c_slices_scanned;
                mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                ++mlf_sm_stats.fallback_tails;
            }
            return 1;
        }

        uintptr_t mlf_sp = 0u;
        uintptr_t mlf_caller_sp = 0u;
        uintptr_t cur_fp = saved_fp;

        if ((site.func_flags & MLF_SM_FUNC_IS_ARM64) != 0u) {
            /* Arm64: every call-bearing MLF frame (normal & transient) sets
             * X29 = caller_sp - 16, so saved_fp == mlf_fp directly gives caller_sp!
             * Require frame_bytes <= saved_fp - fp so mlf_sp >= fp + 16 never
             * overlaps or truncates the enclosing C frame's [fp, fp + 16) pair. */
            if (!saved_fp || (saved_fp & 7u) != 0u || saved_fp <= fp ||
                saved_fp > hi || (hi - saved_fp) < 16u ||
                (uintptr_t)site.frame_bytes > saved_fp - fp) {
                if ((old_verify >= 1 || nursery_verify >= 1) &&
                    saved_fp > fp && saved_fp <= hi && (hi - saved_fp) >= 16u &&
                    (uintptr_t)site.frame_bytes > saved_fp - fp) {
                    mlf_sm_verify_fail("Arm64 MLF frame overlaps C frame at C->MLF", fp, saved_fp, lo, hi);
                }
                if (conservative_lo < hi) {
                    vis->scan_c_range(conservative_lo, hi);
                    ++mlf_sm_stats.c_slices_scanned;
                    mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                    ++mlf_sm_stats.fallback_tails;
                }
                return 1;
            }
            mlf_caller_sp = saved_fp + 16u;
            mlf_sp = mlf_caller_sp - (uintptr_t)site.frame_bytes;
        } else {
            /* SysV64: C prologue with -fno-omit-frame-pointer executes
             * `push rbp; mov rsp, rbp`, so caller MLF frame's RSP == fp + 16.
             * Overflow-safe: (hi - fp) >= 16u already proved above. */
            mlf_sp = fp + 16u;
            if ((uintptr_t)site.frame_bytes > hi - mlf_sp) {
                if (old_verify >= 1 || nursery_verify >= 1) {
                    mlf_sm_verify_fail("MLF frame exceeds stack hi at C->MLF", mlf_sp, ret_pc, fp_floor, hi);
                }
                if (conservative_lo < hi) {
                    vis->scan_c_range(conservative_lo, hi);
                    ++mlf_sm_stats.c_slices_scanned;
                    mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                    ++mlf_sm_stats.fallback_tails;
                }
                return 1;
            }
            mlf_caller_sp = mlf_sp + (uintptr_t)site.frame_bytes;
        }

        if (mlf_sp < fp_floor || mlf_caller_sp <= mlf_sp || mlf_caller_sp > hi ||
            (mlf_sp & 15u) != 0u || (mlf_caller_sp & 15u) != 0u) {
            if (old_verify >= 1 || nursery_verify >= 1) {
                mlf_sm_verify_fail("MLF frame bounds/alignment invalid at C->MLF", mlf_sp, ret_pc, fp_floor, hi);
            }
            if (conservative_lo < hi) {
                vis->scan_c_range(conservative_lo, hi);
                ++mlf_sm_stats.c_slices_scanned;
                mlf_sm_stats.c_bytes_scanned += (uint64_t)(hi - conservative_lo);
                ++mlf_sm_stats.fallback_tails;
            }
            return 1;
        }

        /* Scan the intervening C frames [conservative_lo, mlf_sp) conservatively. */
        if (mlf_sp > conservative_lo) {
            vis->scan_c_range(conservative_lo, mlf_sp);
            ++mlf_sm_stats.c_slices_scanned;
            mlf_sm_stats.c_bytes_scanned += (uint64_t)(mlf_sp - conservative_lo);
        }

        /* At every C -> MLF boundary, reset reg_loc[] to NULL because C's
         * conservative slice + setjmp(regs) already pins/marks live regs. */
        uintptr_t reg_loc[MLF_SM_MAX_REGS];
        memset(reg_loc, 0, sizeof reg_loc);

        /* ---- MLF_CHAIN mode: walk consecutive MLF frames precisely! ---- */
        for (; steps < max_frames; ++steps) {
            if (!mlf_sm_visit_frame_roots(&site, mlf_sp, mlf_caller_sp, fp_floor, reg_loc, vis)) {
                conservative_lo = mlf_sp;
                fp = 0u;
                break;
            }
            ++mlf_sm_stats.mlf_frames_walked;
            if (site.is_transient) ++mlf_sm_stats.transient_frames;
            mlf_sm_stats.mlf_bytes_skipped += (uint64_t)(mlf_caller_sp - mlf_sp);

            mlf_sm_update_saved_regs(&site, mlf_sp, mlf_caller_sp, reg_loc, &cur_fp);

            uintptr_t next_ret_pc = 0u;
            memcpy(&next_ret_pc, (const void *)(mlf_caller_sp - 8u), sizeof next_ret_pc);
            if ((site.func_flags & MLF_SM_FUNC_IS_ARM64) != 0u ||
                (site.func_flags & MLF_SM_FUNC_HAS_FP) != 0u) {
                uintptr_t next_fp_val = 0u;
                memcpy(&next_fp_val, (const void *)(mlf_caller_sp - 16u), sizeof next_fp_val);
                cur_fp = next_fp_val;
            }

            uintptr_t next_sp = mlf_caller_sp;
            if (!mlf_sm_lookup(next_ret_pc, &hit)) {
                /* ---- MLF -> C transition: resume C_CHAIN at cur_fp ---- */
                conservative_lo = next_sp;
                fp_floor = next_sp;
                fp = cur_fp;
                break;
            }

            if (!mlf_sm_decode_site(&hit, &site) || site.frame_bytes == 0u || (site.frame_bytes & 15u) != 0u) {
                if (old_verify >= 1 || nursery_verify >= 1) {
                    mlf_sm_verify_fail("invalid decoded MLF frame_bytes at MLF->MLF", next_sp, next_ret_pc, lo, hi);
                }
                conservative_lo = next_sp;
                fp = 0u;
                break;
            }

            if ((uintptr_t)site.frame_bytes > hi - next_sp) {
                if (old_verify >= 1 || nursery_verify >= 1) {
                    mlf_sm_verify_fail("MLF frame exceeds stack hi at MLF->MLF", next_sp, next_ret_pc, lo, hi);
                }
                conservative_lo = next_sp;
                fp = 0u;
                break;
            }
            mlf_sp = next_sp;
            mlf_caller_sp = mlf_sp + (uintptr_t)site.frame_bytes;
            if (mlf_caller_sp <= mlf_sp || (mlf_caller_sp & 15u) != 0u) {
                if (old_verify >= 1 || nursery_verify >= 1) {
                    mlf_sm_verify_fail("MLF frame bounds/alignment invalid at MLF->MLF", mlf_sp, next_ret_pc, lo, hi);
                }
                conservative_lo = next_sp;
                fp = 0u;
                break;
            }
            if ((site.func_flags & MLF_SM_FUNC_IS_ARM64) != 0u &&
                (cur_fp > mlf_caller_sp || (mlf_caller_sp - cur_fp) != 16u)) {
                /* Cross-check Arm64 X29 chain agrees with frame_bytes in BOTH
                 * production (VERIFY=0, fail-closed + flush) and VERIFY>=1! */
                if (old_verify >= 1 || nursery_verify >= 1) {
                    mlf_sm_verify_fail("Arm64 X29 mismatch with frame_bytes", cur_fp, mlf_caller_sp, mlf_sp, hi);
                }
                conservative_lo = next_sp;
                fp = 0u;
                break;
            }
        }
        /* Flush all saved callee-saved register slots back to the enclosing C
         * frame on EVERY exit from MLF_CHAIN (normal MLF->C, fallback, or cap). */
        mlf_sm_flush_reg_locs(reg_loc, vis);
    }

    if (conservative_lo < hi) {
        vis->scan_c_range(conservative_lo, hi);
        ++mlf_sm_stats.fallback_tails;
    }
    return 1;
#endif
}

/* ============================================================================
 * Concrete Minor-GC and Major-GC Visitor Adapters
 * ============================================================================ */

static MLF_NO_ASAN void mlf_sm_minor_scan_c_range(uintptr_t lo, uintptr_t hi) {
    if (lo > UINTPTR_MAX - 7u) return;
    const uintptr_t n_base = mlf_nursery_base;
    const uintptr_t n_span = mlf_nursery_span;
    const unsigned b_shift = nursery_block_shift;
    const size_t b_mask = nursery_block_size - 1u;
    lo = (lo + 7u) & ~(uintptr_t)7u;
    hi = hi & ~(uintptr_t)7u;
    for (uintptr_t cur = lo; cur < hi; cur += sizeof(uintptr_t)) {
        uintptr_t w = 0u;
        memcpy(&w, (const void *)cur, sizeof w);
        uintptr_t off = w - n_base;
        if (MLF_UNLIKELY(off <= n_span)) {
            size_t idx = off >> b_shift;
            if (off < n_span) nursery_pin_candidate(idx, w);
            if (idx && !(off & b_mask)) nursery_pin_candidate(idx - 1u, w - 1u);
        }
    }
}

static void mlf_sm_minor_visit_lgc(MlfValue **slot) {
    mlf_sm_gc_slots_push(slot);
}

static void mlf_sm_minor_visit_lptr(uintptr_t word) {
    nursery_pin_word(word);
}

static MLF_NOINLINE int mlf_sm_walk_minor(uintptr_t lo, uintptr_t hi, uintptr_t start_fp) {
    static const MlfSmVisitor vis = {
        0,
        mlf_sm_minor_scan_c_range,
        mlf_sm_minor_visit_lgc,
        mlf_sm_minor_visit_lptr,
    };
    return mlf_sm_walk_stack(lo, hi, start_fp, &vis);
}

static MLF_NO_ASAN void mlf_sm_major_scan_c_range(uintptr_t lo, uintptr_t hi) {
    if (lo > UINTPTR_MAX - 7u) return;
    lo = (lo + 7u) & ~(uintptr_t)7u;
    hi = hi & ~(uintptr_t)7u;
    for (uintptr_t cur = lo; cur < hi; cur += sizeof(uintptr_t)) {
        uintptr_t w = 0u;
        memcpy(&w, (const void *)cur, sizeof w);
        old_mark_conservative_word(w);
    }
}

static void mlf_sm_major_visit_lgc(MlfValue **slot) {
    /* Phase 1A + Phase 2 composition: exact LGc MLF stack slots participate
     * directly in Major-GC Old-Gen INDIRECT short-circuiting! */
    old_mark_val_slot(slot);
}

static void mlf_sm_major_visit_lptr(uintptr_t word) {
    /* Strictly read-only conservative mark: NEVER rewrite LPtr slots
     * (may hold MlfObj + 16 compact closure interior pseudo-envs). */
    old_mark_conservative_word(word);
}

static MLF_NOINLINE int old_scan_stack_hook(uintptr_t lo, uintptr_t hi, uintptr_t start_fp) {
    if (MLF_LIKELY(!mlf_sm_active)) return 0;
    static const MlfSmVisitor vis = {
        1,
        mlf_sm_major_scan_c_range,
        mlf_sm_major_visit_lgc,
        mlf_sm_major_visit_lptr,
    };
    return mlf_sm_walk_stack(lo, hi, start_fp, &vis);
}

/* ============================================================================
 * Test-Only Hooks (never exported in production mlf_runtime.o)
 * ============================================================================ */
#ifdef MLF_STACKMAP_TEST_HOOKS
int mlf_sm_test_load_buffer(const void *buf, size_t len) {
    gc_start();
    mlf_sm_loaded = 1;
    const char *env = getenv("MLF_STACKMAP");
    if (env && env[0] == '0') {
        mlf_sm_reset_index();
        return 0;
    }
    return mlf_sm_parse_buffer_impl((const uint8_t *)buf, len, 0);
}

void mlf_sm_test_clear(void) {
    mlf_sm_loaded = 1;
    mlf_sm_reset_index();
    memset(&mlf_sm_stats, 0, sizeof mlf_sm_stats);
}

int mlf_sm_test_is_loaded(void) {
    return mlf_sm_loaded;
}

unsigned mlf_sm_test_section_loads(void) {
    return mlf_sm_section_loads;
}

int mlf_sm_test_is_active(void) {
    return mlf_sm_active;
}

size_t mlf_sm_test_func_count(void) {
    return mlf_sm_func_count;
}

int mlf_sm_test_lookup(uintptr_t pc, uint32_t *out_frame_bytes, uint16_t *out_saved_mask,
                       uint16_t *out_gc_regs, uint16_t *out_ptr_regs, int *out_is_transient) {
    MlfSmSiteLookup hit;
    if (!mlf_sm_lookup(pc, &hit)) return 0;
    MlfSmDecodedSite site;
    if (!mlf_sm_decode_site(&hit, &site)) return 0;
    if (out_frame_bytes) *out_frame_bytes = site.frame_bytes;
    if (out_saved_mask) *out_saved_mask = site.saved_reg_mask;
    if (out_gc_regs) *out_gc_regs = site.gc_reg_mask;
    if (out_ptr_regs) *out_ptr_regs = site.ptr_reg_mask;
    if (out_is_transient) *out_is_transient = site.is_transient;
    return 1;
}

void mlf_sm_test_get_stats(MlfStackMapStats *out) {
    if (out) *out = mlf_sm_stats;
}

/* Direct negative-testing hooks for mlf_sm_decode_site, mlf_sm_visit_frame_roots,
 * and mlf_sm_walk_stack high-FP wrap-around (compiled ONLY with MLF_STACKMAP_TEST_HOOKS). */
static int mlf_sm_test_decode(uint32_t frame_bytes, uint8_t func_flags, uint8_t target_abi,
                              uint16_t saved_reg_mask, uint8_t site_flags, uint32_t payload,
                              const void *pool, uint32_t pool_bytes, MlfSmDecodedSite *out) {
    MlfSmFuncIndex fn;
    memset(&fn, 0, sizeof fn);
    fn.fn_addr = 0x10000u;
    fn.fn_end = 0x10100u;
    fn.frame_bytes = frame_bytes;
    fn.func_flags = func_flags;
    fn.target_abi = target_abi;
    fn.saved_reg_mask = saved_reg_mask;
    fn.pool_ptr = (const uint8_t *)pool;
    fn.pool_bytes = pool_bytes;
    MlfSmSiteLookup hit = { &fn, 4u, site_flags, payload };
    return mlf_sm_decode_site(&hit, out);
}

int mlf_sm_test_decode_raw(uint32_t frame_bytes, uint8_t func_flags, uint8_t target_abi,
                           uint16_t saved_reg_mask, uint8_t site_flags, uint32_t payload,
                           const void *pool, uint32_t pool_bytes) {
    MlfSmDecodedSite out;
    return mlf_sm_test_decode(frame_bytes, func_flags, target_abi, saved_reg_mask,
                              site_flags, payload, pool, pool_bytes, &out);
}

/* Return the byte offset of the first mapped slot or the start of saves.
 * Decode metadata only. No stack or host-specific unwind state is needed. */
uint32_t mlf_sm_test_win64_c_prefix(uint32_t frame_bytes, uint16_t saved_reg_mask,
                                    uint8_t site_flags, uint32_t payload,
                                    const void *pool, uint32_t pool_bytes) {
    MlfSmDecodedSite site;
    if (!mlf_sm_test_decode(frame_bytes, MLF_SM_FUNC_HAS_FP, MLF_SM_ABI_WIN64, saved_reg_mask,
                            site_flags, payload, pool, pool_bytes, &site)) return UINT32_MAX;
    return mlf_sm_win64_c_prefix(&site);
}

static uint64_t mlf_sm_test_probe_c_slices;
static uintptr_t mlf_sm_test_probe_c_lo;
static uintptr_t mlf_sm_test_probe_c_hi;
static uint64_t mlf_sm_test_probe_lgc_hits;
static uint64_t mlf_sm_test_probe_lptr_hits;

static void mlf_sm_test_probe_scan_c(uintptr_t lo, uintptr_t hi) {
    ++mlf_sm_test_probe_c_slices;
    mlf_sm_test_probe_c_lo = lo;
    mlf_sm_test_probe_c_hi = hi;
}
static void mlf_sm_test_probe_visit_lgc(MlfValue **slot) {
    (void)slot;
    ++mlf_sm_test_probe_lgc_hits;
}
static void mlf_sm_test_probe_visit_lptr(uintptr_t word) {
    (void)word;
    ++mlf_sm_test_probe_lptr_hits;
}

int mlf_sm_test_visit_oob_guard(uint8_t target_abi, uint32_t frame_bytes, uint8_t func_flags,
                                uint16_t saved_reg_mask, uint16_t gc_reg_mask, uint16_t ptr_reg_mask,
                                uint32_t base_slot_word, uint32_t inline_gc_mask,
                                const uint32_t *ov_gc_words, uint16_t gc_slot_words,
                                const uint32_t *ov_ptr_words, uint16_t ptr_slot_words,
                                uint64_t *out_lgc_hits, uint64_t *out_lptr_hits) {
    /* Temporarily test production (VERIFY=0) fail-closed path even under VERIFY=2. */
    int saved_nv = nursery_verify;
    int saved_ov = old_verify;
    nursery_verify = 0;
    old_verify = 0;

    MlfSmDecodedSite site;
    memset(&site, 0, sizeof site);
    site.target_abi = target_abi;
    site.frame_bytes = frame_bytes;
    site.saved_reg_mask = saved_reg_mask;
    site.func_flags = func_flags;
    site.gc_reg_mask = gc_reg_mask;
    site.ptr_reg_mask = ptr_reg_mask;
    site.base_slot_word = base_slot_word;
    site.inline_gc_mask = inline_gc_mask;
    site.gc_slot_words = gc_slot_words;
    site.gc_bitmap_ptr = (const uint8_t *)ov_gc_words;
    site.ptr_slot_words = ptr_slot_words;
    site.ptr_bitmap_ptr = (const uint8_t *)ov_ptr_words;

    uintptr_t reg_loc[MLF_SM_MAX_REGS];
    memset(reg_loc, 0, sizeof reg_loc);
    mlf_sm_test_probe_lgc_hits = 0u;
    mlf_sm_test_probe_lptr_hits = 0u;
    static const MlfSmVisitor vis = {
        0,
        mlf_sm_test_probe_scan_c,
        mlf_sm_test_probe_visit_lgc,
        mlf_sm_test_probe_visit_lptr,
    };
    int ok = mlf_sm_visit_frame_roots(&site, 32u, 32u + (uintptr_t)frame_bytes, 16u, reg_loc, &vis);

    nursery_verify = saved_nv;
    old_verify = saved_ov;
    if (out_lgc_hits) *out_lgc_hits = mlf_sm_test_probe_lgc_hits;
    if (out_lptr_hits) *out_lptr_hits = mlf_sm_test_probe_lptr_hits;
    return ok;
}

int mlf_sm_test_walk_bounds(uintptr_t lo, uintptr_t hi, uintptr_t start_fp,
                            uint64_t *out_c_slices, uintptr_t *out_c_lo, uintptr_t *out_c_hi,
                            uint64_t *out_fallback_delta, uint64_t *out_lgc_hits,
                            uint64_t *out_flush_delta) {
    /* Test production (VERIFY=0) fail-closed walker behavior on synthetic stacks. */
    int saved_nv = nursery_verify;
    int saved_ov = old_verify;
    nursery_verify = 0;
    old_verify = 0;

    uint64_t fb_before = mlf_sm_stats.fallback_tails;
    uint64_t fl_before = mlf_sm_stats.reg_loc_flushes;
    mlf_sm_test_probe_c_slices = 0u;
    mlf_sm_test_probe_c_lo = 0u;
    mlf_sm_test_probe_c_hi = 0u;
    mlf_sm_test_probe_lgc_hits = 0u;
    mlf_sm_test_probe_lptr_hits = 0u;
    static const MlfSmVisitor vis = {
        0,
        mlf_sm_test_probe_scan_c,
        mlf_sm_test_probe_visit_lgc,
        mlf_sm_test_probe_visit_lptr,
    };
    int ret = mlf_sm_walk_stack(lo, hi, start_fp, &vis);

    nursery_verify = saved_nv;
    old_verify = saved_ov;
    if (out_c_slices) *out_c_slices = mlf_sm_test_probe_c_slices;
    if (out_c_lo) *out_c_lo = mlf_sm_test_probe_c_lo;
    if (out_c_hi) *out_c_hi = mlf_sm_test_probe_c_hi;
    if (out_fallback_delta) *out_fallback_delta = mlf_sm_stats.fallback_tails - fb_before;
    if (out_lgc_hits) *out_lgc_hits = mlf_sm_test_probe_lgc_hits;
    if (out_flush_delta) *out_flush_delta = mlf_sm_stats.reg_loc_flushes - fl_before;
    return ret;
}
#endif

#endif /* MLF_STACKMAP_H */
