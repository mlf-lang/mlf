/* Standalone Tier-1 (Linux x86_64 SysV64 + Darwin Arm64) unit & hardware
 * MLF_GC_VERIFY=2 verification suite for runtime/mlf_stackmap.h (#495 Phase 2).
 *
 * Exercises:
 *   1. MSM1 binary parser: multi-unit concatenation with 8-byte zero padding,
 *      dead-stripped fn_addr==0 skip, unsorted Mach-O atom reordering, compact
 *      8B inline call-sites, overflow bitmaps (>16 slots, large base, LPtr,
 *      Arm64 X27/X28), and Defer.hs MLF_SM_SITE_TRANSIENT overrides.
 *   2. Real native assembly frames matching X86_64/Frame.hs (FP-less SysV64
 *      #449 with RBP-as-GP) and Arm64/Frame.hs (X29/X30 + savePairs):
 *      - C -> MLF_outer -> MLF_inner -> C_gc (direct MLF->MLF callee-saved reg
 *        evacuation & in-place update + spill slot evacuation)
 *      - C -> MLF_outer -> C_mid -> MLF_inner -> C_gc (interleaved C<->MLF
 *        frames + SysV64 RBP cur_fp tracking across FP-less MLF frames)
 *      - Zero false pinning of dead Nursery objects in unmapped MLF spill slots
 *      - LPtr read-only pinning (compact closure MlfObj+16 pseudo-env safety)
 *      - Phase 1A + Phase 2 composition (Major-GC INDIRECT short-circuit right
 *        on the MLF stack!)
 *      - Defer.hs MLF_SM_SITE_TRANSIENT frame unwind & in-place evacuation
 *      - MLF_GC_VERIFY=2 missing-root hardware PROT_NONE SIGSEGV/SIGBUS oracle
 */
#include "mlf_runtime.h"
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if !defined(_WIN32)
#include <sys/wait.h>
#include <unistd.h>
#endif

extern uintptr_t mlf_nursery_base;
extern uintptr_t mlf_nursery_span;
extern void mlf_nursery_collect_for_test(void);
extern void mlf_nursery_limit_stack_for_test(void *main_frame);
extern void mlf_gc_collect(void);
extern void mlf_oldgen_collect_no_pre_minor_for_test(void);
extern size_t mlf_gc_live_bytes(void);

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

extern int mlf_sm_test_load_buffer(const void *buf, size_t len);
extern void mlf_sm_test_clear(void);
extern int mlf_sm_test_is_loaded(void);
extern unsigned mlf_sm_test_section_loads(void);
extern int mlf_sm_test_is_active(void);
extern size_t mlf_sm_test_func_count(void);
extern int mlf_sm_test_lookup(uintptr_t pc, uint32_t *out_frame_bytes, uint16_t *out_saved_mask,
                              uint16_t *out_gc_regs, uint16_t *out_ptr_regs, int *out_is_transient);
extern void mlf_sm_test_get_stats(MlfStackMapStats *out);
extern int mlf_sm_test_decode_raw(uint32_t frame_bytes, uint8_t func_flags, uint8_t target_abi,
                                  uint16_t saved_reg_mask, uint8_t site_flags, uint32_t payload,
                                  const void *pool, uint32_t pool_bytes);
extern uint32_t mlf_sm_test_win64_c_prefix(uint32_t frame_bytes, uint16_t saved_reg_mask,
                                           uint8_t site_flags, uint32_t payload,
                                           const void *pool, uint32_t pool_bytes);
extern int mlf_sm_test_visit_oob_guard(uint8_t target_abi, uint32_t frame_bytes, uint8_t func_flags,
                                       uint16_t saved_reg_mask, uint16_t gc_reg_mask, uint16_t ptr_reg_mask,
                                       uint32_t base_slot_word, uint32_t inline_gc_mask,
                                       const uint32_t *ov_gc_words, uint16_t gc_slot_words,
                                       const uint32_t *ov_ptr_words, uint16_t ptr_slot_words,
                                       uint64_t *out_lgc_hits, uint64_t *out_lptr_hits);
extern int mlf_sm_test_walk_bounds(uintptr_t lo, uintptr_t hi, uintptr_t start_fp,
                                   uint64_t *out_c_slices, uintptr_t *out_c_lo, uintptr_t *out_c_hi,
                                   uint64_t *out_fallback_delta, uint64_t *out_lgc_hits,
                                   uint64_t *out_flush_delta);

#define MSM1_MAGIC            UINT32_C(0x4D534D31)
#define MSM1_VERSION          1u
#define MSM1_ABI_SYSV64       1u
#define MSM1_ABI_WIN64        2u
#define MSM1_ABI_DARWIN_ARM64 3u
#define MSM1_ABI_LINUX_ARM64  4u
#define MSM1_FUNC_HAS_FP      0x01u
#define MSM1_FUNC_IS_ARM64    0x02u
#define MSM1_SITE_OVERFLOW    0x01u
#define MSM1_SITE_TRANSIENT   0x02u
#define MSM1_SITE_HAS_PTR     0x04u

typedef struct {
    uint32_t magic;
    uint16_t version;
    uint16_t target_abi;
    uint32_t func_count;
    uint32_t site_count;
    uint32_t pool_bytes;
    uint32_t unit_bytes;
    uint64_t reserved;
} TestUnitHdr;

typedef struct {
    uint64_t fn_addr;
    uint32_t fn_size;
    uint32_t frame_bytes_and_flags;
    uint16_t saved_reg_mask;
    uint16_t site_count;
    uint32_t first_site;
} TestFunc;

typedef struct {
    uint32_t ret_off_and_flags;
    uint32_t payload;
} TestSite;

typedef struct {
    uint16_t gc_reg_mask;
    uint16_t ptr_reg_mask;
    uint16_t gc_slot_words;
    uint16_t ptr_slot_words;
    uint32_t base_slot_word;
} TestOverflowHead;

typedef struct {
    uint32_t transient_frame_bytes;
    uint16_t transient_saved_mask;
    uint16_t transient_flags;
} TestTransientExt;

static void require(int cond, const char *msg) {
    if (!cond) {
        fprintf(stderr, "runtime_stackmap FAIL: %s\n", msg);
        exit(90);
    }
}

static MlfValue *g_roots[16];

static uint16_t host_abi_code(void) {
#if defined(__x86_64__) && !defined(_WIN32)
    return MSM1_ABI_SYSV64;
#elif defined(__aarch64__) && defined(__APPLE__)
    return MSM1_ABI_DARWIN_ARM64;
#elif defined(__aarch64__) && defined(__linux__)
    return MSM1_ABI_LINUX_ARM64;
#else
    return 0u;
#endif
}

/* ============================================================================
 * Test 1: MSM1 Binary Parser, Zero-Padding Skip, Atom Reorder, Overflow, Defer
 * ============================================================================ */
/* Exercise Win64's decoder on every host, independently of section discovery.
 * Query byte offsets from metadata alone. No stack access is needed. */
static void test1_win64_site_contract(void) {
    const uint8_t fp = MSM1_FUNC_HAS_FP;
    const uint8_t abi = MSM1_ABI_WIN64;
    const uint8_t overflow = MSM1_SITE_OVERFLOW;
    require(!mlf_sm_test_decode_raw(32, fp, abi, 0, 0, 0, NULL, 0), "Win64 home plus FP and PC");
    require(mlf_sm_test_decode_raw(48, fp, abi, 0, 0, 0, NULL, 0), "Win64 minimum frame");
    require(!mlf_sm_test_decode_raw(48, fp, abi, 8, 0, 0, NULL, 0), "Win64 saves above home");
    require(!mlf_sm_test_decode_raw(64, 0, abi, 0, 0, 0, NULL, 0), "Win64 fixed FP");

    for (unsigned i = 0; i < 16; ++i) {
        uint16_t reg = (uint16_t)(1u << i);
        int allowed = (reg & 0xf0c8u) != 0;
        TestOverflowHead ov = {reg, 0, 0, 0, 0};
        require(mlf_sm_test_decode_raw(64, fp, abi, reg, 0, 0, NULL, 0) == allowed, "Win64 save mask");
        require(mlf_sm_test_decode_raw(64, fp, abi, 0, overflow, 0, &ov, sizeof ov) == allowed,
                "Win64 LGc mask");
        ov.gc_reg_mask = 0;
        ov.ptr_reg_mask = reg;
        require(mlf_sm_test_decode_raw(64, fp, abi, 0, overflow | MSM1_SITE_HAS_PTR, 0, &ov, sizeof ov) == allowed,
                "Win64 LPtr mask");
    }
    for (uint32_t mask = 0; mask < 256; ++mask) {
        require(mlf_sm_test_decode_raw(64, fp, abi, 0, 0, mask << 24, NULL, 0) == ((mask & 0xfdu) == mask),
                "Win64 compact mask reserves RBP");
    }
    /* Vary the bitmap base as well as the bit index. SP+32 is a legal
     * spill when the call has no stack arguments. */
    for (uint32_t base = 0; base <= 4; ++base) {
        for (uint32_t slot = base; slot <= 4; ++slot) {
            uint32_t bit = 1u << (slot - base);
            int allowed = slot == 4;
            struct { TestOverflowHead head; uint32_t bits; } pool = {{0, 0, 1, 0, base}, bit};
            require(mlf_sm_test_decode_raw(64, fp, abi, 0, 0, (base << 16) | bit, NULL, 0) == allowed,
                    "Win64 inline LGc outside home");
            require(mlf_sm_test_decode_raw(64, fp, abi, 0, overflow, 0, &pool, sizeof pool) == allowed,
                    "Win64 bitmap LGc outside home");
            pool.head.gc_slot_words = 0;
            pool.head.ptr_slot_words = 1;
            require(mlf_sm_test_decode_raw(64, fp, abi, 0, overflow | MSM1_SITE_HAS_PTR, 0,
                                           &pool, sizeof pool) == allowed, "Win64 bitmap LPtr outside home");
        }
    }

    /* Expected C scan ends in bytes from SP. Empty maps stop below
     * the return PC, RBP and saved GPs. Overflow stores LGc words first. */
    const uint8_t both = overflow | MSM1_SITE_HAS_PTR;
    typedef struct { TestOverflowHead head; uint32_t bits[4]; } PrefixPool;
    const PrefixPool empty = {{0, 0, 2, 2, 4}, {0, 0, 0, 0}};
    const PrefixPool ptr_only = {{0, 0, 0, 1, 5}, {2}};
    const PrefixPool ptr_first = {{0, 0, 1, 1, 4}, {0x40, 1}};
    const PrefixPool long_gc = {{0, 0, 3, 1, 5}, {0, 0, 4, 0}};
    const PrefixPool long_ptr = {{0, 0, 1, 3, 4}, {0, 0, 0, 2}};
    require(mlf_sm_test_win64_c_prefix(96, 0x48, 0, 0, NULL, 0) == 64, "Win64 empty inline saves");
    require(mlf_sm_test_win64_c_prefix(96, 8, both, 0, &empty, sizeof empty) == 72, "Win64 empty maps");
    require(mlf_sm_test_win64_c_prefix(96, 0, 0, (4u << 16) | 0x14u, NULL, 0) == 48, "Win64 inline LGc");
    require(mlf_sm_test_win64_c_prefix(96, 0, both, 0, &ptr_only, sizeof ptr_only) == 48, "Win64 LPtr only");
    require(mlf_sm_test_win64_c_prefix(128, 0, both, 0, &ptr_first, sizeof ptr_first) == 32,
            "Win64 LPtr before LGc");
    require(mlf_sm_test_win64_c_prefix(640, 0, both, 0, &long_gc, sizeof long_gc) == 568,
            "Win64 LGc slot 71 past shorter LPtr map");
    require(mlf_sm_test_win64_c_prefix(640, 0, both, 0, &long_ptr, sizeof long_ptr) == 552,
            "Win64 LPtr slot 69 past shorter LGc map");
}

static void test1_binary_parser_and_indexer(void) {
    uint16_t abi = host_abi_code();
    if (abi == 0u) return;

    uint8_t buf[4096];
    memset(buf, 0, sizeof buf);
    size_t pos = 0u;

    /* Leading 8-byte zero padding (simulates linker alignment padding). */
    pos += 8u;

    /* Unit 1: 2 functions in REVERSE address order (simulates Mach-O atom reorder)
     * plus 1 dead-stripped function (fn_addr == 0). */
    size_t u1_start = pos;
    TestUnitHdr h1;
    memset(&h1, 0, sizeof h1);
    h1.magic = MSM1_MAGIC;
    h1.version = MSM1_VERSION;
    h1.target_abi = abi;
    h1.func_count = 3u;
    h1.site_count = 3u;

    /* Pool for Unit 1: overflow entry (12B) + transient ext (8B) + 2 gc words (8B) + 1 ptr word (4B) = 32B */
    uint8_t pool1[32];
    memset(pool1, 0, sizeof pool1);
    TestOverflowHead ov1;
    ov1.gc_reg_mask = (abi == MSM1_ABI_SYSV64) ? (uint16_t)(1u << 14) : (uint16_t)(1u << 8); /* r14 or X27 */
    ov1.ptr_reg_mask = (abi == MSM1_ABI_SYSV64) ? (uint16_t)(1u << 15) : (uint16_t)(1u << 9); /* r15 or X28 */
    ov1.gc_slot_words = 2u;
    ov1.ptr_slot_words = 1u;
    ov1.base_slot_word = 300u;
    TestTransientExt tr1;
    tr1.transient_frame_bytes = 3072u;
    tr1.transient_saved_mask = 0u;
    tr1.transient_flags = (abi == MSM1_ABI_SYSV64) ? 0u : (uint16_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP);
    uint32_t gc_bm[2] = { 0x00000005u, 0x80000001u };
    uint32_t ptr_bm[1] = { 0x00000002u };
    memcpy(pool1 + 0, &ov1, sizeof ov1);
    memcpy(pool1 + 12, &tr1, sizeof tr1);
    memcpy(pool1 + 20, gc_bm, sizeof gc_bm);
    memcpy(pool1 + 28, ptr_bm, sizeof ptr_bm);

    h1.pool_bytes = (uint32_t)sizeof(pool1);
    h1.unit_bytes = (uint32_t)(sizeof(TestUnitHdr) + 3u * sizeof(TestFunc) + 3u * sizeof(TestSite) + sizeof(pool1));
    h1.unit_bytes = (h1.unit_bytes + 7u) & ~7u;

    uint32_t fflags = (abi == MSM1_ABI_SYSV64) ? 0u : ((uint32_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP) << 24);
    uint16_t f0_saved = (abi == MSM1_ABI_SYSV64) ? 0x1008u : 0x0003u; /* rbx|r12 or X19|X20 */
    TestFunc f1[3];
    /* Intentionally unsorted: higher addr first, dead-stripped second, lower addr third! */
    f1[0] = (TestFunc){ 0x20000u, 0x100u, 64u | fflags, f0_saved, 1u, 0u };
    f1[1] = (TestFunc){ 0u,       0x40u,  32u | fflags, 0u,       1u, 1u }; /* dead-stripped */
    f1[2] = (TestFunc){ 0x10000u, 0x80u,  0u  | fflags, 0u,       1u, 2u }; /* frameless w/ transient site */

    TestSite s1[3];
    /* Site 0: inline compact (SysV64: compact bit 2 = r12; Arm64: bit 0 = X19) */
    uint32_t compact_reg = (abi == MSM1_ABI_SYSV64) ? (1u << 2) : (1u << 0);
    s1[0] = (TestSite){ 0x24u, (0x0003u) | (2u << 16) | (compact_reg << 24) };
    s1[1] = (TestSite){ 0x10u, 0u };
    /* Site 2: transient + overflow at pool offset 0 */
    s1[2] = (TestSite){ 0x40u | ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_TRANSIENT | MSM1_SITE_HAS_PTR) << 24), 0u };

    memcpy(buf + pos, &h1, sizeof h1); pos += sizeof h1;
    memcpy(buf + pos, f1, sizeof f1);  pos += sizeof f1;
    memcpy(buf + pos, s1, sizeof s1);  pos += sizeof s1;
    memcpy(buf + pos, pool1, sizeof pool1);
    pos = u1_start + h1.unit_bytes;

    /* 16 bytes of inter-unit zero padding */
    pos += 16u;

    /* Unit 2: two ADJACENT functions [0x30000, 0x30050) and [0x30050, 0x300A0)
     * verifying half-open (fn_addr, fn_end] lookup at pc == 0x30050 hits fn0! */
    size_t u2_start = pos;
    TestUnitHdr h2;
    memset(&h2, 0, sizeof h2);
    h2.magic = MSM1_MAGIC;
    h2.version = MSM1_VERSION;
    h2.target_abi = abi;
    h2.func_count = 2u;
    h2.site_count = 2u;
    h2.pool_bytes = 0u;
    h2.unit_bytes = (uint32_t)((sizeof(TestUnitHdr) + 2u * sizeof(TestFunc) + 2u * sizeof(TestSite) + 7u) & ~7u);
    TestFunc f2[2] = {
        { 0x30000u, 0x50u, 80u | fflags, 0u, 1u, 0u },
        { 0x30050u, 0x50u, 96u | fflags, 0u, 1u, 1u },
    };
    TestSite s2[2] = {
        { 0x50u, 0x0001u }, /* pc == fn0.fn_end == fn1.fn_addr boundary */
        { 0x10u, 0x0001u },
    };
    memcpy(buf + pos, &h2, sizeof h2); pos += sizeof h2;
    memcpy(buf + pos, f2, sizeof f2);  pos += sizeof f2;
    memcpy(buf + pos, s2, sizeof s2);
    pos = u2_start + h2.unit_bytes;

    /* Trailing 8 bytes of zero padding */
    pos += 8u;

    require(mlf_sm_test_load_buffer(buf, pos) == 1, "t1 load multi-unit MSM1 buffer");
    require(mlf_sm_test_is_active() == 1, "t1 stackmap active");
    require(mlf_sm_test_func_count() == 4u, "t1 dead-stripped func skipped (4 live funcs)");

    uint32_t fb = 0u;
    uint16_t sm = 0u, gr = 0u, pr = 0u;
    int is_tr = 0;

    /* Lookup inline site in Unit 1 (unsorted func) */
    require(mlf_sm_test_lookup(0x20024u, &fb, &sm, &gr, &pr, &is_tr) == 1, "t1 hit inline site");
    require(fb == 64u && sm == f0_saved && is_tr == 0 && pr == 0u, "t1 inline decoded metadata");
    uint16_t want_gr = (abi == MSM1_ABI_SYSV64) ? (uint16_t)(1u << 12) : (uint16_t)(1u << 0);
    require(gr == want_gr, "t1 inline compact reg expanded properly");

    /* Lookup Defer.hs transient + overflow site */
    require(mlf_sm_test_lookup(0x10040u, &fb, &sm, &gr, &pr, &is_tr) == 1, "t1 hit transient site");
    require(fb == 3072u && sm == 0u && is_tr == 1 && gr == ov1.gc_reg_mask && pr == ov1.ptr_reg_mask,
            "t1 transient frame_bytes and overflow reg masks decoded");

    /* Lookup pc == fn0.fn_end == fn1.fn_addr in Unit 2 -> MUST resolve to fn0 (80B), not fn1 (96B)! */
    require(mlf_sm_test_lookup(0x30050u, &fb, &sm, &gr, &pr, &is_tr) == 1, "t1 hit adjacent fn_end site");
    require(fb == 80u && is_tr == 0, "t1 adjacent fn_end resolved to preceding function");
    require(mlf_sm_test_lookup(0x30060u, &fb, &sm, &gr, &pr, &is_tr) == 1 && fb == 96u,
            "t1 adjacent second function site resolved");

    /* Misses */
    require(mlf_sm_test_lookup(0x20028u, &fb, &sm, &gr, &pr, &is_tr) == 0, "t1 miss non-site offset");
    require(mlf_sm_test_lookup(0x05000u, &fb, &sm, &gr, &pr, &is_tr) == 0, "t1 miss below all funcs");
    require(mlf_sm_test_lookup(0x40000u, &fb, &sm, &gr, &pr, &is_tr) == 0, "t1 miss above all funcs");

    mlf_sm_test_clear();
}

/* ============================================================================
 * Test 6: Fail-Closed Negative Parser, Decoder & Frame-Bounds Guards
 *   1) Out-of-bounds spill slots (inline & overflow base_slot_word=8 in 64B
 *      frame, plus ret_pc overlap) rejected at parse, decode, AND VERIFY=0 scan.
 *   2) Duplicate (ret_off=4,4), descending (12,8), and >fn_size sites rejected.
 *   3) Illegal site flags (TRANSIENT|HAS_PTR without OVERFLOW: 0x06000004,
 *      0x02000004, 0x04000004, undefined bits 0x08/0x81) rejected at both
 *      parse and decode.
 *   4) High-address fp unsigned addition wrap-around (UINTPTR_MAX - 7u) caught
 *      without dereference and safely falls back to conservative C scan.
 * ============================================================================ */
static size_t build_single_func_unit(uint8_t *buf, size_t cap, uint16_t abi,
                                     uint32_t frame_bytes, uint8_t fflags, uint16_t saved_mask,
                                     const TestSite *sites, uint16_t site_count,
                                     const void *pool, uint32_t pool_bytes) {
    memset(buf, 0, cap);
    TestUnitHdr hdr;
    memset(&hdr, 0, sizeof hdr);
    hdr.magic = MSM1_MAGIC;
    hdr.version = MSM1_VERSION;
    hdr.target_abi = abi;
    hdr.func_count = 1u;
    hdr.site_count = site_count;
    hdr.pool_bytes = pool_bytes;
    size_t raw_bytes = sizeof(TestUnitHdr) + sizeof(TestFunc) +
                       (size_t)site_count * sizeof(TestSite) + (size_t)pool_bytes;
    hdr.unit_bytes = (uint32_t)((raw_bytes + 7u) & ~7u);
    require(hdr.unit_bytes <= cap, "t6 unit buffer too small");

    TestFunc fn;
    fn.fn_addr = 0x50000u;
    fn.fn_size = 0x80u;
    fn.frame_bytes_and_flags = (frame_bytes & 0x00FFFFFFu) | ((uint32_t)fflags << 24);
    fn.saved_reg_mask = saved_mask;
    fn.site_count = site_count;
    fn.first_site = 0u;

    size_t pos = 0u;
    memcpy(buf + pos, &hdr, sizeof hdr); pos += sizeof hdr;
    memcpy(buf + pos, &fn, sizeof fn);   pos += sizeof fn;
    memcpy(buf + pos, sites, (size_t)site_count * sizeof(TestSite));
    pos += (size_t)site_count * sizeof(TestSite);
    if (pool && pool_bytes > 0u) memcpy(buf + pos, pool, pool_bytes);
    return hdr.unit_bytes;
}

/* Exercise host admission separately from the platform-independent decoder. */
static void test_win64_activation(void) {
    uint8_t buf[128];
    TestSite site = { 0x04u, (4u << 16) | 1u }; /* First slot after the home area. */
    size_t n = build_single_func_unit(buf, sizeof buf, MSM1_ABI_WIN64, 64u, MSM1_FUNC_HAS_FP,
                                      0u, &site, 1u, NULL, 0u);
    int expected = 0;
#if defined(_WIN32) && (defined(__x86_64__) || defined(_M_X64)) && \
    (!defined(MLF_WIN64_STACKMAP_SEH) || MLF_WIN64_STACKMAP_SEH != 0)
    const char *setting = getenv("MLF_STACKMAP");
    expected = !setting || setting[0] != '0';
#endif
    require(mlf_sm_test_load_buffer(buf, n) == expected && mlf_sm_test_is_active() == expected &&
            mlf_sm_test_lookup(0x50004u, NULL, NULL, NULL, NULL, NULL) == expected,
            "Win64 host admission and stack map switches");
    require(mlf_sm_test_is_loaded(), "test buffer owns the index");
    mlf_sm_test_clear();
}

static void test6_negative_parser_and_bounds_guards(void) {
    uint16_t abi = host_abi_code();
    if (abi == 0u) return;
    uint8_t fflags = (abi == MSM1_ABI_SYSV64) ? 0u : (uint8_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP);
    uint8_t buf[512];

    /* --- 6a. P1 #1: Out-of-bounds spill slots in 64 B frame [32, 96) --- */
    /* Inline site with base_slot_word=8 (+64 B -> caller frame start 96): */
    {
        TestSite s_oob_inline = { 0x04u, (0x0001u) | (8u << 16) };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &s_oob_inline, 1u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6a parse_buffer must reject inline slot_off==frame_bytes (64B)");
        require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u, 0u, s_oob_inline.payload, NULL, 0u) == 0,
                "t6a decode_site must reject inline slot_off==frame_bytes");
        /* Also test ret_pc overlap at base_slot_word=7 (+56 B in 64B frame): */
        uint32_t ret_pc_payload = (0x0001u) | (7u << 16);
        require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u, 0u, ret_pc_payload, NULL, 0u) == 0,
                "t6a decode_site must reject inline slot overlapping ret_pc");
        /* Direct production (VERIFY=0) mlf_sm_visit_frame_roots fail-closed check: */
        uint64_t lgc_hits = 99u, lptr_hits = 99u;
        require(mlf_sm_test_visit_oob_guard((uint8_t)abi, 64u, fflags, 0u, 0u, 0u, 8u, 0x0001u,
                                            NULL, 0u, NULL, 0u, &lgc_hits, &lptr_hits) == 0 &&
                lgc_hits == 0u && lptr_hits == 0u,
                "t6a VERIFY=0 visit_frame_roots must reject inline OOB slot with 0 callbacks");
    }
    /* Overflow site with base_slot_word=8 (+64 B -> caller frame start 96): */
    {
        uint8_t pool[16];
        memset(pool, 0, sizeof pool);
        TestOverflowHead ov = { 0u, 0u, 1u, 0u, 8u };
        uint32_t bm = 0x00000001u;
        memcpy(pool + 0, &ov, sizeof ov);
        memcpy(pool + 12, &bm, 4u);
        TestSite s_oob_ov = { 0x08u | ((uint32_t)MSM1_SITE_OVERFLOW << 24), 0u };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &s_oob_ov, 1u, pool, sizeof pool);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6a parse_buffer must reject overflow GC slot_off==frame_bytes (64B)");
        require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u, MSM1_SITE_OVERFLOW, 0u, pool, sizeof pool) == 0,
                "t6a decode_site must reject overflow GC slot_off==frame_bytes");
        uint64_t lgc_hits = 99u, lptr_hits = 99u;
        require(mlf_sm_test_visit_oob_guard((uint8_t)abi, 64u, fflags, 0u, 0u, 0u, 8u, 0u,
                                            &bm, 1u, NULL, 0u, &lgc_hits, &lptr_hits) == 0 &&
                lgc_hits == 0u && lptr_hits == 0u,
                "t6a VERIFY=0 visit_frame_roots must reject overflow OOB slot with 0 callbacks");

        /* Overflow LPtr slot out-of-bounds: */
        TestOverflowHead ov_ptr = { 0u, 0u, 0u, 1u, 8u };
        memcpy(pool + 0, &ov_ptr, sizeof ov_ptr);
        memcpy(pool + 12, &bm, 4u);
        TestSite s_oob_ptr = { 0x08u | ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR) << 24), 0u };
        n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &s_oob_ptr, 1u, pool, sizeof pool);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6a parse_buffer must reject overflow LPtr slot_off==frame_bytes");
    }

    /* --- 6b. P1 #2 & P2 #1: Duplicate, descending, zero, and >fn_size ret_off rejected --- */
    {
        TestSite zero_site = { 0x00u, 0x0001u };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &zero_site, 1u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6b parse_buffer must reject ret_off == 0");

        TestSite dup_sites[2] = { { 0x04u, 0x0001u }, { 0x04u, 0x0002u } };
        n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, dup_sites, 2u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6b parse_buffer must reject duplicate ret_off (4, 4)");

        TestSite desc_sites[2] = { { 0x0Cu, 0x0001u }, { 0x08u, 0x0002u } };
        n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, desc_sites, 2u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6b parse_buffer must reject descending ret_off (12, 8)");

        TestSite oob_off = { 0x84u, 0x0001u }; /* fn_size == 0x80 */
        n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &oob_off, 1u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6b parse_buffer must reject ret_off > fn_size");
    }

    /* --- 6c. P1 #3: Illegal/reserved site flags (e.g. 0x06000004 without OVERFLOW) --- */
    {
        const uint32_t bad_words[] = {
            0x06000004u, /* TRANSIENT | HAS_PTR without OVERFLOW */
            0x02000004u, /* TRANSIENT without OVERFLOW */
            0x04000004u, /* HAS_PTR without OVERFLOW */
            0x08000004u, /* undefined flag bit 3 */
            0x81000004u, /* OVERFLOW + undefined flag bit 7 */
        };
        for (size_t i = 0u; i < sizeof(bad_words) / sizeof(bad_words[0]); ++i) {
            TestSite bad_s = { bad_words[i], 0u };
            size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &bad_s, 1u, NULL, 0u);
            require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                    "t6c parse_buffer must reject illegal/non-OVERFLOW site flags");
            uint8_t sflags = (uint8_t)(bad_words[i] >> 24);
            require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u, sflags, 0u, NULL, 0u) == 0,
                    "t6c decode_site must reject illegal/non-OVERFLOW site flags");
        }
    }

    /* --- 6d. R3 P1 #1: Per-ABI flags, saved_reg_mask, compact_reg_mask & root reg masks --- */
    {
        /* SysV64 inline compact bits 6/7 illegal: */
        require(mlf_sm_test_decode_raw(64u, 0u, MSM1_ABI_SYSV64, 0u, 0u, (0x40u << 24), NULL, 0u) == 0,
                "t6d SysV64 compact bit 6 must be rejected");
        require(mlf_sm_test_decode_raw(64u, 0u, MSM1_ABI_SYSV64, 0u, 0u, (0x80u << 24), NULL, 0u) == 0,
                "t6d SysV64 compact bit 7 must be rejected");
        /* SysV64 non-callee-saved reg bit (rax=bit 0) or IS_ARM64 flag illegal: */
        require(mlf_sm_test_decode_raw(64u, 0u, MSM1_ABI_SYSV64, 0x0001u, 0u, 0u, NULL, 0u) == 0,
                "t6d SysV64 non-callee saved_reg_mask bit 0 must be rejected");
        require(mlf_sm_test_decode_raw(64u, MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP, MSM1_ABI_SYSV64, 0u, 0u, 0u, NULL, 0u) == 0,
                "t6d SysV64 with IS_ARM64 flag must be rejected");
        /* Arm64 saved_reg_mask bit 12 (0x1008) out of X19..X28 (0x03FF) illegal: */
        uint8_t arm_flags = (uint8_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP);
        require(mlf_sm_test_decode_raw(64u, arm_flags, MSM1_ABI_DARWIN_ARM64, 0x1008u, 0u, 0u, NULL, 0u) == 0,
                "t6d Arm64 saved_reg_mask 0x1008 (bit 12) must be rejected");
        require(mlf_sm_test_decode_raw(64u, 0u, MSM1_ABI_DARWIN_ARM64, 0u, 0u, 0u, NULL, 0u) == 0,
                "t6d Arm64 missing IS_ARM64|HAS_FP flags must be rejected");
        /* Host-ABI parse_buffer check with illegal saved_reg_mask: */
        uint16_t bad_saved = (abi == MSM1_ABI_SYSV64) ? 0x0001u : 0x1008u;
        TestSite ok_s = { 0x04u, 0x0001u };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, bad_saved, &ok_s, 1u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6d parse_buffer must reject illegal per-ABI saved_reg_mask");
    }

    /* --- 6e. R3 P1 #2: Same-site LGc/LPtr mutual exclusion (regs & spill bitmaps) --- */
    {
        uint16_t valid_r = (abi == MSM1_ABI_SYSV64) ? (uint16_t)(1u << 12) : (uint16_t)(1u << 0);
        uint8_t pool[20];
        memset(pool, 0, sizeof pool);

        /* Conflicting register in both gc_reg_mask and ptr_reg_mask: */
        TestOverflowHead ov_reg = { valid_r, valid_r, 0u, 0u, 0u };
        memcpy(pool, &ov_reg, sizeof ov_reg);
        TestSite s_reg = { 0x04u | ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR) << 24), 0u };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &s_reg, 1u, pool, sizeof ov_reg);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6e parse_buffer must reject overlapping gc_reg_mask & ptr_reg_mask");
        require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u,
                                       MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR, 0u, pool, sizeof ov_reg) == 0,
                "t6e decode_site must reject overlapping gc_reg_mask & ptr_reg_mask");
        uint64_t lgc_hits = 99u, lptr_hits = 99u;
        require(mlf_sm_test_visit_oob_guard((uint8_t)abi, 64u, fflags, 0u, valid_r, valid_r, 0u, 0u,
                                            NULL, 0u, NULL, 0u, &lgc_hits, &lptr_hits) == 0 &&
                lgc_hits == 0u && lptr_hits == 0u,
                "t6e VERIFY=0 visit_frame_roots must reject LGc/LPtr reg conflict with 0 callbacks");

        /* Conflicting spill slot bit in both gc_bitmap and ptr_bitmap: */
        TestOverflowHead ov_slot = { 0u, 0u, 1u, 1u, 0u };
        uint32_t gbm = 0x00000003u, pbm = 0x00000002u; /* bit 1 overlaps! */
        memcpy(pool + 0, &ov_slot, sizeof ov_slot);
        memcpy(pool + 12, &gbm, 4u);
        memcpy(pool + 16, &pbm, 4u);
        n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &s_reg, 1u, pool, sizeof pool);
        require(mlf_sm_test_load_buffer(buf, n) == 0 && mlf_sm_test_is_active() == 0,
                "t6e parse_buffer must reject overlapping gc_bitmap & ptr_bitmap");
        require(mlf_sm_test_decode_raw(64u, fflags, (uint8_t)abi, 0u,
                                       MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR, 0u, pool, sizeof pool) == 0,
                "t6e decode_site must reject overlapping gc_bitmap & ptr_bitmap");
        lgc_hits = 99u; lptr_hits = 99u;
        require(mlf_sm_test_visit_oob_guard((uint8_t)abi, 64u, fflags, 0u, 0u, 0u, 0u, 0u,
                                            &gbm, 1u, &pbm, 1u, &lgc_hits, &lptr_hits) == 0 &&
                lgc_hits == 0u && lptr_hits == 0u,
                "t6e VERIFY=0 visit_frame_roots must reject LGc/LPtr slot conflict with 0 callbacks");
    }

    /* --- 6f. P1 #4 + R3 P1 #3: High-address fp wrap & Arm64 C<->MLF frame/X29 guards --- */
    {
        TestSite ok_site = { 0x04u, 0x0001u };
        size_t n = build_single_func_unit(buf, sizeof buf, abi, 64u, fflags, 0u, &ok_site, 1u, NULL, 0u);
        require(mlf_sm_test_load_buffer(buf, n) == 1 && mlf_sm_test_is_active() == 1,
                "t6f valid single-site unit must load");

        uint64_t slices = 0u, fb_delta = 0u, lgc_hits = 0u, fl_delta = 0u;
        uintptr_t c_lo = 0u, c_hi = 0u;

        /* Case 1: fp = UINTPTR_MAX - 7u (8B-aligned) where fp + 16u wraps to 8u <= hi! */
        require(mlf_sm_test_walk_bounds(0x1000u, 0x2000u, UINTPTR_MAX - 7u,
                                        &slices, &c_lo, &c_hi, &fb_delta, &lgc_hits, &fl_delta) == 1,
                "t6f high-fp wrap walk returns 1");
        require(slices == 1u && c_lo == 0x1000u && c_hi == 0x2000u && fb_delta == 1u,
                "t6f high-fp UINTPTR_MAX-7 must fail-closed to conservative scan without deref");

        /* Case 2: hi == UINTPTR_MAX and fp == UINTPTR_MAX - 7u (hi - fp == 7 < 16). */
        require(mlf_sm_test_walk_bounds(0x1000u, UINTPTR_MAX, UINTPTR_MAX - 7u,
                                        &slices, &c_lo, &c_hi, &fb_delta, &lgc_hits, &fl_delta) == 1,
                "t6f high-hi wrap walk returns 1");
        require(slices == 1u && c_lo == 0x1000u && c_hi == UINTPTR_MAX && fb_delta == 1u,
                "t6f hi==UINTPTR_MAX with fp==UINTPTR_MAX-7 must fail-closed without deref");

        /* Case 3: fp == hi - 8u (only 8 bytes left, < 16 bytes for [saved_fp, ret_pc]). */
        require(mlf_sm_test_walk_bounds(0x1000u, 0x2000u, 0x1FF8u,
                                        &slices, &c_lo, &c_hi, &fb_delta, &lgc_hits, &fl_delta) == 1,
                "t6f near-hi fp walk returns 1");
        require(slices == 1u && c_lo == 0x1000u && c_hi == 0x2000u && fb_delta == 1u,
                "t6f fp==hi-8 must fail-closed without deref");

        /* Case 4 (Arm64): C->MLF overlap (frame_bytes > saved_fp - fp) and
         * MLF->MLF X29 mismatch in production (VERIFY=0) must fail-closed! */
        if (abi != MSM1_ABI_SYSV64) {
            /* Build a 2-function Arm64 unit: F1 (0x50000, frame=64, saves X19) and
             * F2 (0x60000, frame=64, saves none). */
            TestUnitHdr hdr;
            memset(&hdr, 0, sizeof hdr);
            hdr.magic = MSM1_MAGIC;
            hdr.version = MSM1_VERSION;
            hdr.target_abi = abi;
            hdr.func_count = 2u;
            hdr.site_count = 2u;
            hdr.unit_bytes = (uint32_t)((sizeof(TestUnitHdr) + 2u * sizeof(TestFunc) + 2u * sizeof(TestSite) + 7u) & ~7u);
            TestFunc fns[2] = {
                { 0x50000u, 0x80u, 64u | ((uint32_t)fflags << 24), 0x0001u, 1u, 0u },
                { 0x60000u, 0x80u, 64u | ((uint32_t)fflags << 24), 0x0000u, 1u, 1u },
            };
            TestSite sts[2] = {
                { 0x04u, 0x0001u },
                { 0x04u, 0x0001u },
            };
            memset(buf, 0, sizeof buf);
            size_t p = 0u;
            memcpy(buf + p, &hdr, sizeof hdr); p += sizeof hdr;
            memcpy(buf + p, fns, sizeof fns);  p += sizeof fns;
            memcpy(buf + p, sts, sizeof sts);
            require(mlf_sm_test_load_buffer(buf, hdr.unit_bytes) == 1, "t6f load Arm64 2-func unit");

            /* Aligned 512-byte stack workspace representing [lo, hi): */
            uint64_t stack_mem[64] __attribute__((aligned(16)));
            memset(stack_mem, 0, sizeof stack_mem);
            uintptr_t s_lo = (uintptr_t)&stack_mem[0];
            uintptr_t s_hi = (uintptr_t)&stack_mem[64];

            /* 4a: C->MLF overlap: fp = s_lo + 16, saved_fp = s_lo + 48 -> saved_fp - fp = 32 < 64! */
            uintptr_t fp_c = s_lo + 16u;
            uintptr_t bad_saved_fp = s_lo + 48u;
            stack_mem[2] = (uint64_t)bad_saved_fp; /* [fp_c + 0] = saved_fp */
            stack_mem[3] = 0x50004u;               /* [fp_c + 8] = ret_pc into F1 */
            require(mlf_sm_test_walk_bounds(s_lo, s_hi, fp_c,
                                            &slices, &c_lo, &c_hi, &fb_delta, &lgc_hits, &fl_delta) == 1,
                    "t6f Arm64 C->MLF overlap walk returns 1");
            require(slices == 1u && c_lo == s_lo && c_hi == s_hi && fb_delta == 1u && lgc_hits == 0u,
                    "t6f Arm64 C->MLF frame_bytes > saved_fp-fp must fail-closed covering full C range with 0 roots");

            /* 4b: Valid C->MLF F1 at [s_lo+32, s_lo+96), calling MLF F2 at [s_lo+96, s_lo+160),
             * but F1's saved X29 points to s_lo + 128 instead of s_lo + 144 (caller_sp - 16)! */
            memset(stack_mem, 0, sizeof stack_mem);
            uintptr_t f1_fp = s_lo + 80u;  /* mlf_caller_sp = f1_fp + 16 = s_lo + 96, mlf_sp = s_lo + 32 >= fp_c + 16 */
            stack_mem[2] = (uint64_t)f1_fp;        /* [fp_c + 0] = F1 X29 */
            stack_mem[3] = 0x50004u;               /* [fp_c + 8] = ret_pc into F1 */
            stack_mem[10] = (uint64_t)(s_lo + 128u); /* [f1_fp + 0] = CORRUPT F2 X29 (want s_lo + 144!) */
            stack_mem[11] = 0x60004u;                /* [f1_fp + 8] = ret_pc into F2 */
            require(mlf_sm_test_walk_bounds(s_lo, s_hi, fp_c,
                                            &slices, &c_lo, &c_hi, &fb_delta, &lgc_hits, &fl_delta) == 1,
                    "t6f Arm64 MLF->MLF X29 mismatch walk returns 1");
            /* F1 visited (1 lgc_hit, 1 X19 reg_loc flush), then F2 rejected -> conservative fallback [s_lo+96, s_hi)! */
            require(lgc_hits == 1u && fl_delta == 1u && fb_delta == 1u &&
                    slices == 2u && c_lo == s_lo + 96u && c_hi == s_hi,
                    "t6f Arm64 production X29 mismatch must flush reg_loc and fail-closed on F2");
        }
    }

    mlf_sm_test_clear();
}

/* ============================================================================
 * Test 2..5: Real Tier-1 Native Assembly Frames (Darwin Arm64 & Linux x86_64)
 * ============================================================================ */
#if (defined(__x86_64__) && !defined(_WIN32)) || (defined(__aarch64__) && (defined(__APPLE__) || defined(__linux__)))

static MlfValue *mk_small(int64_t n) {
    return (MlfValue *)(uintptr_t)(((uint64_t)n << 1) | 1u);
}

static int64_t rd_small(const MlfValue *v) {
    return (int64_t)(intptr_t)v >> 1;
}

static int is_nursery_addr(const void *p) {
    return mlf_nursery_span != 0u &&
           ((uintptr_t)p - mlf_nursery_base) < mlf_nursery_span;
}

static void *untag_val(MlfValue *v) {
    return (void *)((char *)v - ((uintptr_t)v & 8u));
}

static void *rd_ptr_at(const void *base, size_t off) {
    void *p = NULL;
    memcpy(&p, (const char *)base + off, sizeof p);
    return p;
}

static void wr_ptr_at(void *base, size_t off, void *p) {
    memcpy((char *)base + off, &p, sizeof p);
}

static __attribute__((noinline)) void scrub_stack(void) {
    volatile uint64_t buf[256];
    for (size_t i = 0; i < 256u; ++i) buf[i] = 0u;
    (void)buf[0];
}

typedef struct FrameIO {
    MlfValue *live_spill_lgc;   /* nursery LGc -> must evacuate & update in-place! */
    MlfValue *live_reg_lgc;     /* nursery LGc held in outer callee-saved reg (r12 / x19) */
    MlfValue *dead_spill_lgc;   /* dead nursery LGc in unmapped MLF spill -> must NOT pin! */
    MlfValue *ind_spill_lgc;    /* Old-Gen INDIRECT -> WHNF -> must short-circuit on Major GC! */
    void     *lptr_spill_val;   /* nursery MlfEnv* / compact pseudo-env -> pinned, NOT rewritten! */
    MlfValue *inner_spill_lgc;  /* nursery LGc in inner MLF frame */
    MlfValue *inner_dead_lgc;   /* dead nursery LGc in inner unmapped spill */
    MlfValue *c_mid_sentinel;   /* nursery LGc held on C_mid stack -> must stay pinned! */
    MlfValue *transient_lgc;    /* nursery LGc in Defer.hs transient frame -> evacuated in-place! */
    int       do_major;
    int       via_c_mid;
    /* Out-values read back from live MLF slots/regs AFTER returning through GC: */
    MlfValue *out_spill_lgc;
    MlfValue *out_reg_lgc;
    MlfValue *out_ind_lgc;
    void     *out_lptr_val;
    MlfValue *out_inner_lgc;
    MlfValue *out_transient_lgc;
} FrameIO;

typedef void (*StepFn)(FrameIO *io);

extern void mlf_asm_outer(FrameIO *io, StepFn next_fn);
extern const uint8_t mlf_asm_outer_ret[];
extern const uint8_t mlf_asm_outer_end[];

extern void mlf_asm_outer_to_inner(FrameIO *io, StepFn gc_fn);
extern const uint8_t mlf_asm_outer_to_inner_ret[];
extern const uint8_t mlf_asm_outer_to_inner_end[];

extern void mlf_asm_inner(FrameIO *io, StepFn gc_fn);
extern const uint8_t mlf_asm_inner_ret[];
extern const uint8_t mlf_asm_inner_end[];

extern void mlf_asm_transient(FrameIO *io, StepFn gc_fn);
extern const uint8_t mlf_asm_transient_ret[];
extern const uint8_t mlf_asm_transient_end[];

/* C_outer assembly helper (NOT in stack maps!) simulating a real C function
 * like mlf_force that keeps a live Nursery MlfValue* strictly in callee-saved
 * register r12 (SysV64) / X19 (Arm64) across a call to mlf_asm_inner (which
 * saves & clobbers r12/X19 before triggering GC). Tests Bug #1 reg_loc flush! */
extern MlfValue *c_outer_callee_saved_reg_driver(FrameIO *io, StepFn gc_fn, MlfValue *live_in_reg);

#if defined(__APPLE__)
#define ASM_SYM(name) "_" #name
#else
#define ASM_SYM(name) #name
#endif

#if defined(__x86_64__) && !defined(_WIN32)
/* Exact X86_64/Frame.hs FP-less SysV64 (#449) prologues & epilogues:
 *
 * mlf_asm_outer(rdi=io, rsi=next_fn):
 *   push rbx; push r12          (saved_reg_mask = (1<<3)|(1<<12), 2 pushes = 16 B)
 *   sub rsp, 40                 (locals = 40 -> 8 + 16 + 40 = 64 B, 16B aligned!)
 *   frame_bytes = 64
 *   [rsp +  0] = live_spill_lgc (slot 0, LGc)
 *   [rsp +  8] = ind_spill_lgc  (slot 1, LGc)
 *   [rsp + 16] = lptr_spill_val (slot 2, LPtr)
 *   [rsp + 24] = dead_spill_lgc (slot 3, DEAD / unmapped!)
 *   [rsp + 32] = io             (slot 4, C pointer / unmapped)
 *   r12        = live_reg_lgc   (LGc in callee-saved reg r12!)
 *   call *rsi  (next_fn(io, c_gc_trigger))
 *
 * mlf_asm_inner(rdi=io, rsi=gc_fn):
 *   push rbx; push rbp; push r12 (saved_reg_mask = (1<<3)|(1<<5)|(1<<12), 3 pushes = 24 B)
 *   sub rsp, 32                  (locals = 32 -> 8 + 24 + 32 = 64 B!)
 *   frame_bytes = 64
 *   mov rbp, live_reg_lgc_junk   (clobbers RBP as GP #449! saved RBP at caller_sp - 24!)
 *   [rsp +  0] = inner_spill_lgc (slot 0, LGc)
 *   [rsp +  8] = inner_dead_lgc  (slot 1, DEAD / unmapped!)
 *   [rsp + 16] = io              (slot 2, unmapped)
 *   call *rsi  (gc_fn(io))
 *
 * mlf_asm_transient(rdi=io, rsi=gc_fn):
 *   Frameless entry (func.frame_bytes = 0); cold call wraps transient frame:
 *   push rdi                     (volatile save, 8 B)
 *   sub rsp, 16                  (locals = 16 -> 8 + 8 + 16 = 32 B!)
 *   transient_frame_bytes = 32, transient_saved_mask = 0
 *   [rsp +  0] = transient_lgc   (slot 0, LGc)
 *   call *rsi
 */
__asm__(
".text\n"
".p2align 4\n"
".globl " ASM_SYM(mlf_asm_outer) "\n"
ASM_SYM(mlf_asm_outer) ":\n"
"  pushq %rbx\n"
"  pushq %r12\n"
"  subq $40, %rsp\n"
"  movq %rdi, 32(%rsp)\n"
"  movq 0(%rdi), %rax\n"
"  movq %rax, 0(%rsp)\n"
"  movq 24(%rdi), %rax\n"
"  movq %rax, 8(%rsp)\n"
"  movq 32(%rdi), %rax\n"
"  movq %rax, 16(%rsp)\n"
"  movq 16(%rdi), %rax\n"
"  movq %rax, 24(%rsp)\n"
"  movq 8(%rdi), %r12\n"
"  movq $0, 0(%rdi)\n"
"  movq $0, 8(%rdi)\n"
"  movq $0, 16(%rdi)\n"
"  movq $0, 24(%rdi)\n"
"  movq $0, 32(%rdi)\n"
"  xorq %rax, %rax\n"
"  xorq %rbx, %rbx\n"
"  callq *%rsi\n"
".globl " ASM_SYM(mlf_asm_outer_ret) "\n"
ASM_SYM(mlf_asm_outer_ret) ":\n"
"  movq 32(%rsp), %rdi\n"
"  movq 0(%rsp), %rax\n"
"  movq %rax, 80(%rdi)\n"
"  movq %r12, 88(%rdi)\n"
"  movq 8(%rsp), %rax\n"
"  movq %rax, 96(%rdi)\n"
"  movq 16(%rsp), %rax\n"
"  movq %rax, 104(%rdi)\n"
"  addq $40, %rsp\n"
"  popq %r12\n"
"  popq %rbx\n"
"  retq\n"
".globl " ASM_SYM(mlf_asm_outer_end) "\n"
ASM_SYM(mlf_asm_outer_end) ":\n"

".p2align 4\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner) "\n"
ASM_SYM(mlf_asm_outer_to_inner) ":\n"
"  pushq %rbx\n"
"  pushq %r12\n"
"  subq $40, %rsp\n"
"  movq %rdi, 32(%rsp)\n"
"  movq 0(%rdi), %rax\n"
"  movq %rax, 0(%rsp)\n"
"  movq 24(%rdi), %rax\n"
"  movq %rax, 8(%rsp)\n"
"  movq 32(%rdi), %rax\n"
"  movq %rax, 16(%rsp)\n"
"  movq 16(%rdi), %rax\n"
"  movq %rax, 24(%rsp)\n"
"  movq 8(%rdi), %r12\n"
"  movq $0, 0(%rdi)\n"
"  movq $0, 8(%rdi)\n"
"  movq $0, 16(%rdi)\n"
"  movq $0, 24(%rdi)\n"
"  movq $0, 32(%rdi)\n"
"  xorq %rax, %rax\n"
"  xorq %rbx, %rbx\n"
"  callq " ASM_SYM(mlf_asm_inner) "\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner_ret) "\n"
ASM_SYM(mlf_asm_outer_to_inner_ret) ":\n"
"  movq 32(%rsp), %rdi\n"
"  movq 0(%rsp), %rax\n"
"  movq %rax, 80(%rdi)\n"
"  movq %r12, 88(%rdi)\n"
"  movq 8(%rsp), %rax\n"
"  movq %rax, 96(%rdi)\n"
"  movq 16(%rsp), %rax\n"
"  movq %rax, 104(%rdi)\n"
"  addq $40, %rsp\n"
"  popq %r12\n"
"  popq %rbx\n"
"  retq\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner_end) "\n"
ASM_SYM(mlf_asm_outer_to_inner_end) ":\n"

".p2align 4\n"
".globl " ASM_SYM(mlf_asm_inner) "\n"
ASM_SYM(mlf_asm_inner) ":\n"
"  pushq %rbx\n"
"  pushq %rbp\n"
"  pushq %r12\n"
"  subq $32, %rsp\n"
"  movq %rdi, 16(%rsp)\n"
"  movq 40(%rdi), %rax\n"
"  movq %rax, 0(%rsp)\n"
"  movq 48(%rdi), %rax\n"
"  movq %rax, 8(%rsp)\n"
"  movq $0, 40(%rdi)\n"
"  movq $0, 48(%rdi)\n"
"  movq $0x12345679, %rbp\n"
"  xorq %rax, %rax\n"
"  xorq %rbx, %rbx\n"
"  xorq %r12, %r12\n"
"  callq *%rsi\n"
".globl " ASM_SYM(mlf_asm_inner_ret) "\n"
ASM_SYM(mlf_asm_inner_ret) ":\n"
"  movq 16(%rsp), %rdi\n"
"  movq 0(%rsp), %rax\n"
"  movq %rax, 112(%rdi)\n"
"  addq $32, %rsp\n"
"  popq %r12\n"
"  popq %rbp\n"
"  popq %rbx\n"
"  retq\n"
".globl " ASM_SYM(mlf_asm_inner_end) "\n"
ASM_SYM(mlf_asm_inner_end) ":\n"

".p2align 4\n"
".globl " ASM_SYM(mlf_asm_transient) "\n"
ASM_SYM(mlf_asm_transient) ":\n"
"  pushq %rdi\n"
"  subq $16, %rsp\n"
"  movq 64(%rdi), %rax\n"
"  movq %rax, 0(%rsp)\n"
"  movq $0, 64(%rdi)\n"
"  xorq %rax, %rax\n"
"  callq *%rsi\n"
".globl " ASM_SYM(mlf_asm_transient_ret) "\n"
ASM_SYM(mlf_asm_transient_ret) ":\n"
"  movq 16(%rsp), %rdi\n"
"  movq 0(%rsp), %rax\n"
"  movq %rax, 120(%rdi)\n"
"  addq $16, %rsp\n"
"  popq %rdi\n"
"  retq\n"
".globl " ASM_SYM(mlf_asm_transient_end) "\n"
ASM_SYM(mlf_asm_transient_end) ":\n"

".p2align 4\n"
".globl " ASM_SYM(c_outer_callee_saved_reg_driver) "\n"
ASM_SYM(c_outer_callee_saved_reg_driver) ":\n"
"  pushq %rbp\n"
"  movq %rsp, %rbp\n"
"  pushq %r12\n"
"  subq $8, %rsp\n"
"  movq %rdx, %r12\n"
"  xorq %rdx, %rdx\n"
"  callq " ASM_SYM(mlf_asm_inner) "\n"
"  movq %r12, %rax\n"
"  addq $8, %rsp\n"
"  popq %r12\n"
"  popq %rbp\n"
"  retq\n"
);

#elif defined(__aarch64__)
/* Exact Arm64/Frame.hs prologues & epilogues:
 *
 * mlf_asm_outer(x0=io, x1=next_fn):
 *   stp x19, x20, [sp, #-32]!  (saved_reg_mask = (1<<0)|(1<<1) = X19,X20)
 *   stp x29, x30, [sp, #16]
 *   add x29, sp, #16
 *   sub sp, sp, #48            (locals = 48 -> frame_bytes = 48 + 32 = 80 B!)
 *   [sp +  0] = live_spill_lgc (slot 0, LGc)
 *   [sp +  8] = ind_spill_lgc  (slot 1, LGc)
 *   [sp + 16] = lptr_spill_val (slot 2, LPtr)
 *   [sp + 24] = dead_spill_lgc (slot 3, DEAD / unmapped!)
 *   [sp + 32] = io             (slot 4, unmapped)
 *   x19       = live_reg_lgc   (LGc in callee-saved reg X19!)
 *   blr x1
 *
 * mlf_asm_inner(x0=io, x1=gc_fn):
 *   stp x19, x20, [sp, #-32]!  (saved_reg_mask = (1<<0)|(1<<1) = X19,X20)
 *   stp x29, x30, [sp, #16]
 *   add x29, sp, #16
 *   sub sp, sp, #32            (locals = 32 -> frame_bytes = 32 + 32 = 64 B!)
 *   [sp +  0] = inner_spill_lgc (slot 0, LGc)
 *   [sp +  8] = inner_dead_lgc  (slot 1, DEAD / unmapped!)
 *   [sp + 16] = io              (slot 2, unmapped)
 *   blr x1
 *
 * mlf_asm_transient(x0=io, x1=gc_fn):
 *   Frameless entry (func.frame_bytes = 0); Defer.hs transient frame:
 *   stp x9, xzr, [sp, #-32]!   (volatile save + (x29,x30) pair = 32 B)
 *   stp x29, x30, [sp, #16]
 *   add x29, sp, #16
 *   sub sp, sp, #16            (locals = 16 -> transient_frame_bytes = 48 B, saved_mask = 0!)
 *   [sp +  0] = transient_lgc  (slot 0, LGc)
 *   [sp +  8] = io             (slot 1, unmapped)
 *   blr x1
 */
__asm__(
".text\n"
".p2align 2\n"
".globl " ASM_SYM(mlf_asm_outer) "\n"
ASM_SYM(mlf_asm_outer) ":\n"
"  stp x19, x20, [sp, #-32]!\n"
"  stp x29, x30, [sp, #16]\n"
"  add x29, sp, #16\n"
"  sub sp, sp, #48\n"
"  str x0, [sp, #32]\n"
"  ldr x9, [x0, #0]\n"
"  str x9, [sp, #0]\n"
"  ldr x9, [x0, #24]\n"
"  str x9, [sp, #8]\n"
"  ldr x9, [x0, #32]\n"
"  str x9, [sp, #16]\n"
"  ldr x9, [x0, #16]\n"
"  str x9, [sp, #24]\n"
"  ldr x19, [x0, #8]\n"
"  str xzr, [x0, #0]\n"
"  str xzr, [x0, #8]\n"
"  str xzr, [x0, #16]\n"
"  str xzr, [x0, #24]\n"
"  str xzr, [x0, #32]\n"
"  mov x9, #0\n"
"  mov x20, #0\n"
"  blr x1\n"
".globl " ASM_SYM(mlf_asm_outer_ret) "\n"
ASM_SYM(mlf_asm_outer_ret) ":\n"
"  ldr x0, [sp, #32]\n"
"  ldr x9, [sp, #0]\n"
"  str x9, [x0, #80]\n"
"  str x19, [x0, #88]\n"
"  ldr x9, [sp, #8]\n"
"  str x9, [x0, #96]\n"
"  ldr x9, [sp, #16]\n"
"  str x9, [x0, #104]\n"
"  add sp, sp, #48\n"
"  ldp x29, x30, [sp, #16]\n"
"  ldp x19, x20, [sp], #32\n"
"  ret\n"
".globl " ASM_SYM(mlf_asm_outer_end) "\n"
ASM_SYM(mlf_asm_outer_end) ":\n"

".p2align 2\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner) "\n"
ASM_SYM(mlf_asm_outer_to_inner) ":\n"
"  stp x19, x20, [sp, #-32]!\n"
"  stp x29, x30, [sp, #16]\n"
"  add x29, sp, #16\n"
"  sub sp, sp, #48\n"
"  str x0, [sp, #32]\n"
"  ldr x9, [x0, #0]\n"
"  str x9, [sp, #0]\n"
"  ldr x9, [x0, #24]\n"
"  str x9, [sp, #8]\n"
"  ldr x9, [x0, #32]\n"
"  str x9, [sp, #16]\n"
"  ldr x9, [x0, #16]\n"
"  str x9, [sp, #24]\n"
"  ldr x19, [x0, #8]\n"
"  str xzr, [x0, #0]\n"
"  str xzr, [x0, #8]\n"
"  str xzr, [x0, #16]\n"
"  str xzr, [x0, #24]\n"
"  str xzr, [x0, #32]\n"
"  mov x9, #0\n"
"  mov x20, #0\n"
"  bl " ASM_SYM(mlf_asm_inner) "\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner_ret) "\n"
ASM_SYM(mlf_asm_outer_to_inner_ret) ":\n"
"  ldr x0, [sp, #32]\n"
"  ldr x9, [sp, #0]\n"
"  str x9, [x0, #80]\n"
"  str x19, [x0, #88]\n"
"  ldr x9, [sp, #8]\n"
"  str x9, [x0, #96]\n"
"  ldr x9, [sp, #16]\n"
"  str x9, [x0, #104]\n"
"  add sp, sp, #48\n"
"  ldp x29, x30, [sp, #16]\n"
"  ldp x19, x20, [sp], #32\n"
"  ret\n"
".globl " ASM_SYM(mlf_asm_outer_to_inner_end) "\n"
ASM_SYM(mlf_asm_outer_to_inner_end) ":\n"

".p2align 2\n"
".globl " ASM_SYM(mlf_asm_inner) "\n"
ASM_SYM(mlf_asm_inner) ":\n"
"  stp x19, x20, [sp, #-32]!\n"
"  stp x29, x30, [sp, #16]\n"
"  add x29, sp, #16\n"
"  sub sp, sp, #32\n"
"  str x0, [sp, #16]\n"
"  ldr x9, [x0, #40]\n"
"  str x9, [sp, #0]\n"
"  ldr x9, [x0, #48]\n"
"  str x9, [sp, #8]\n"
"  str xzr, [x0, #40]\n"
"  str xzr, [x0, #48]\n"
"  mov x9, #0\n"
"  mov x19, #0\n"
"  mov x20, #0\n"
"  blr x1\n"
".globl " ASM_SYM(mlf_asm_inner_ret) "\n"
ASM_SYM(mlf_asm_inner_ret) ":\n"
"  ldr x0, [sp, #16]\n"
"  ldr x9, [sp, #0]\n"
"  str x9, [x0, #112]\n"
"  add sp, sp, #32\n"
"  ldp x29, x30, [sp, #16]\n"
"  ldp x19, x20, [sp], #32\n"
"  ret\n"
".globl " ASM_SYM(mlf_asm_inner_end) "\n"
ASM_SYM(mlf_asm_inner_end) ":\n"

".p2align 2\n"
".globl " ASM_SYM(mlf_asm_transient) "\n"
ASM_SYM(mlf_asm_transient) ":\n"
"  stp x9, xzr, [sp, #-32]!\n"
"  stp x29, x30, [sp, #16]\n"
"  add x29, sp, #16\n"
"  sub sp, sp, #16\n"
"  str x0, [sp, #8]\n"
"  ldr x9, [x0, #64]\n"
"  str x9, [sp, #0]\n"
"  str xzr, [x0, #64]\n"
"  mov x9, #0\n"
"  blr x1\n"
".globl " ASM_SYM(mlf_asm_transient_ret) "\n"
ASM_SYM(mlf_asm_transient_ret) ":\n"
"  ldr x0, [sp, #8]\n"
"  ldr x9, [sp, #0]\n"
"  str x9, [x0, #120]\n"
"  add sp, sp, #16\n"
"  ldp x29, x30, [sp, #16]\n"
"  ldp x9, xzr, [sp], #32\n"
"  ret\n"
".globl " ASM_SYM(mlf_asm_transient_end) "\n"
ASM_SYM(mlf_asm_transient_end) ":\n"

".p2align 2\n"
".globl " ASM_SYM(c_outer_callee_saved_reg_driver) "\n"
ASM_SYM(c_outer_callee_saved_reg_driver) ":\n"
"  stp x19, xzr, [sp, #-32]!\n"
"  stp x29, x30, [sp, #16]\n"
"  add x29, sp, #16\n"
"  mov x19, x2\n"
"  mov x2, #0\n"
"  bl " ASM_SYM(mlf_asm_inner) "\n"
"  mov x0, x19\n"
"  ldp x29, x30, [sp, #16]\n"
"  ldp x19, xzr, [sp], #32\n"
"  ret\n"
);
#endif

_Static_assert(offsetof(FrameIO, live_spill_lgc) == 0 &&
               offsetof(FrameIO, live_reg_lgc) == 8 &&
               offsetof(FrameIO, dead_spill_lgc) == 16 &&
               offsetof(FrameIO, ind_spill_lgc) == 24 &&
               offsetof(FrameIO, lptr_spill_val) == 32 &&
               offsetof(FrameIO, inner_spill_lgc) == 40 &&
               offsetof(FrameIO, inner_dead_lgc) == 48 &&
               offsetof(FrameIO, c_mid_sentinel) == 56 &&
               offsetof(FrameIO, transient_lgc) == 64 &&
               offsetof(FrameIO, out_spill_lgc) == 80 &&
               offsetof(FrameIO, out_reg_lgc) == 88 &&
               offsetof(FrameIO, out_ind_lgc) == 96 &&
               offsetof(FrameIO, out_lptr_val) == 104 &&
               offsetof(FrameIO, out_inner_lgc) == 112 &&
               offsetof(FrameIO, out_transient_lgc) == 120,
               "FrameIO offsets must match assembly stubs");

static __attribute__((noinline)) void c_gc_trigger(FrameIO *io) {
    if (io->do_major) {
        mlf_gc_collect();
    } else {
        mlf_nursery_collect_for_test();
    }
}

static __attribute__((noinline)) void c_mid_bridge(FrameIO *io) {
    /* Keep a live Nursery object strictly on C_mid's C stack frame! */
    MlfValue * volatile c_local = io->c_mid_sentinel;
    io->c_mid_sentinel = NULL;
    mlf_asm_inner(io, c_gc_trigger);
    /* Verify C_mid's conservative frame was scanned and kept c_local intact! */
    require(mlf_tag(c_local) == 907 && rd_small(mlf_field(c_local, 0)) == 7777,
            "C_mid conservative stack object survived interleaved MLF->C->MLF walk");
    if (mlf_nursery_span != 0u) {
        require(is_nursery_addr(c_local), "C_mid local must stay pinned in Nursery");
    }
}

/* Build MSM1 binary table for mlf_asm_outer, mlf_asm_inner, and mlf_asm_transient.
 * When omit_outer_slot0 != 0, intentionally omits slot 0 of mlf_asm_outer to
 * exercise the MLF_GC_VERIFY=2 missing-root hardware PROT_NONE oracle! */
static size_t build_asm_stackmap(uint8_t *out, size_t cap, int omit_outer_slot0) {
    memset(out, 0, cap);
    uint16_t abi = host_abi_code();
    int is_arm64 = (abi != MSM1_ABI_SYSV64);
    uint32_t fflags = is_arm64 ? ((uint32_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP) << 24) : 0u;

    /* Overflow pool:
     *   offset 0 (20 B): mlf_asm_outer overflow (gc_reg + gc_slots {0,1} + ptr_slots {2})
     *   offset 20 (24 B): mlf_asm_transient overflow + transient ext (gc_slots {0}) */
    uint8_t pool[48];
    memset(pool, 0, sizeof pool);

    TestOverflowHead ov_outer;
    ov_outer.gc_reg_mask = is_arm64 ? (uint16_t)(1u << 0) : (uint16_t)(1u << 12); /* X19 or R12 */
    ov_outer.ptr_reg_mask = 0u;
    ov_outer.gc_slot_words = 1u;
    ov_outer.ptr_slot_words = 1u;
    ov_outer.base_slot_word = 0u;
    uint32_t outer_gc_bm = omit_outer_slot0 ? 0x00000002u : 0x00000003u; /* slots 0,1 (or only 1) */
    uint32_t outer_ptr_bm = 0x00000004u;                                  /* slot 2 = LPtr */
    memcpy(pool + 0, &ov_outer, sizeof ov_outer);
    memcpy(pool + 12, &outer_gc_bm, 4u);
    memcpy(pool + 16, &outer_ptr_bm, 4u);

    TestOverflowHead ov_tr;
    ov_tr.gc_reg_mask = 0u;
    ov_tr.ptr_reg_mask = 0u;
    ov_tr.gc_slot_words = 1u;
    ov_tr.ptr_slot_words = 0u;
    ov_tr.base_slot_word = 0u;
    TestTransientExt tr_ext;
    tr_ext.transient_frame_bytes = is_arm64 ? 48u : 32u;
    tr_ext.transient_saved_mask = 0u;
    tr_ext.transient_flags = is_arm64 ? (uint16_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP) : 0u;
    uint32_t tr_gc_bm = 0x00000001u; /* slot 0 */
    memcpy(pool + 20, &ov_tr, sizeof ov_tr);
    memcpy(pool + 32, &tr_ext, sizeof tr_ext);
    memcpy(pool + 40, &tr_gc_bm, 4u);

    uintptr_t a_outer = (uintptr_t)&mlf_asm_outer;
    uintptr_t a_o2i   = (uintptr_t)&mlf_asm_outer_to_inner;
    uintptr_t a_inner = (uintptr_t)&mlf_asm_inner;
    uintptr_t a_trans = (uintptr_t)&mlf_asm_transient;

    TestFunc funcs[4];
    funcs[0] = (TestFunc){
        (uint64_t)a_outer,
        (uint32_t)((uintptr_t)mlf_asm_outer_end - a_outer),
        (is_arm64 ? 80u : 64u) | fflags,
        is_arm64 ? (uint16_t)((1u << 0) | (1u << 1)) : (uint16_t)((1u << 3) | (1u << 12)),
        1u, 0u
    };
    funcs[1] = (TestFunc){
        (uint64_t)a_o2i,
        (uint32_t)((uintptr_t)mlf_asm_outer_to_inner_end - a_o2i),
        (is_arm64 ? 80u : 64u) | fflags,
        is_arm64 ? (uint16_t)((1u << 0) | (1u << 1)) : (uint16_t)((1u << 3) | (1u << 12)),
        1u, 1u
    };
    funcs[2] = (TestFunc){
        (uint64_t)a_inner,
        (uint32_t)((uintptr_t)mlf_asm_inner_end - a_inner),
        64u | fflags,
        is_arm64 ? (uint16_t)((1u << 0) | (1u << 1)) : (uint16_t)((1u << 3) | (1u << 5) | (1u << 12)),
        1u, 2u
    };
    funcs[3] = (TestFunc){
        (uint64_t)a_trans,
        (uint32_t)((uintptr_t)mlf_asm_transient_end - a_trans),
        0u | fflags, /* frameless entry; transient site supplies transient_frame_bytes! */
        0u,
        1u, 3u
    };

    TestSite sites[4];
    sites[0] = (TestSite){
        (uint32_t)((uintptr_t)mlf_asm_outer_ret - a_outer) |
            ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR) << 24),
        0u
    };
    sites[1] = (TestSite){
        (uint32_t)((uintptr_t)mlf_asm_outer_to_inner_ret - a_o2i) |
            ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_HAS_PTR) << 24),
        0u
    };
    /* mlf_asm_inner: inline compact 8B entry, slot 0 = LGc, base = 0, gc_reg = 0 */
    sites[2] = (TestSite){
        (uint32_t)((uintptr_t)mlf_asm_inner_ret - a_inner),
        0x0001u
    };
    sites[3] = (TestSite){
        (uint32_t)((uintptr_t)mlf_asm_transient_ret - a_trans) |
            ((uint32_t)(MSM1_SITE_OVERFLOW | MSM1_SITE_TRANSIENT) << 24),
        20u
    };

    TestUnitHdr hdr;
    memset(&hdr, 0, sizeof hdr);
    hdr.magic = MSM1_MAGIC;
    hdr.version = MSM1_VERSION;
    hdr.target_abi = abi;
    hdr.func_count = 4u;
    hdr.site_count = 4u;
    hdr.pool_bytes = (uint32_t)sizeof(pool);
    hdr.unit_bytes = (uint32_t)((sizeof(TestUnitHdr) + sizeof(funcs) + sizeof(sites) + sizeof(pool) + 7u) & ~7u);

    size_t pos = 0u;
    memcpy(out + pos, &hdr, sizeof hdr); pos += sizeof hdr;
    memcpy(out + pos, funcs, sizeof funcs); pos += sizeof funcs;
    memcpy(out + pos, sites, sizeof sites); pos += sizeof sites;
    memcpy(out + pos, pool, sizeof pool);
    return hdr.unit_bytes;
}

static MlfValue *t_dummy_closure_cb(MlfEnv *env, MlfValue *arg) {
    (void)arg;
    return (MlfValue *)rd_ptr_at(env, 8u);
}

static __attribute__((noinline)) void prep_nursery_inputs(FrameIO *io, int with_c_mid) {
    /* Allocate each nursery object inside a separate helper call so no local C
     * stack frame in the test driver pins them! */
    io->live_spill_lgc = mlf_constructor2(901, mk_small(1111), mk_small(1112));
    io->live_reg_lgc = mlf_constructor2(902, mk_small(2221), mk_small(2222));
    io->dead_spill_lgc = mlf_constructor2(903, mk_small(3331), mk_small(3332));
    /* Compact closure interior pseudo-env (MlfObj + 16) in Nursery as LPtr! */
    MlfValue *compact = mlf_closure_new(t_dummy_closure_cb, 1);
    wr_ptr_at(untag_val(compact), 16u, mk_small(4444));
    io->lptr_spill_val = (char *)untag_val(compact) + 16u;
    io->inner_spill_lgc = mlf_constructor1(904, mk_small(5555));
    io->inner_dead_lgc = mlf_constructor1(905, mk_small(6666));
    io->c_mid_sentinel = with_c_mid ? mlf_constructor1(907, mk_small(7777)) : NULL;
    io->transient_lgc = mlf_constructor1(908, mk_small(8888));
}

static __attribute__((noinline)) void test2_direct_and_interleaved_minor_major(void) {
    uint8_t sm_buf[1024];
    size_t sm_len = build_asm_stackmap(sm_buf, sizeof sm_buf, 0);
    require(mlf_sm_test_load_buffer(sm_buf, sm_len) == 1, "t2 load live asm MSM1");

    /* Prepare an Old-Gen INDIRECT -> WHNF target in g_roots[0] for Phase 1A + Phase 2 test! */
    for (int i = 0; i < 16; ++i) g_roots[i] = NULL;
    FrameIO io;
    memset(&io, 0, sizeof io);
    __asm__ volatile("" : : "r"(&io) : "memory"); /* Exclude stale conservative roots before the first collection. */
    g_roots[0] = mlf_constructor1(910, mk_small(9999));
    g_roots[1] = mlf_hole();
    scrub_stack();
    mlf_nursery_collect_for_test();
    require(!is_nursery_addr(g_roots[0]), "t2 WHNF target promoted before fill");
    require(!is_nursery_addr(g_roots[1]), "t2 hole promoted before fill");
    mlf_fill(g_roots[1], g_roots[0]); /* Old-Gen INDIRECT -> WHNF */

    /* ---- 2A: Direct MLF_outer -> MLF_inner -> C_gc Minor GC ----
     * Proves:
     *   - MLF_outer's spill slot 0 (live_spill_lgc) evacuated to Old-Gen in-place!
     *   - MLF_outer's callee-saved reg (r12/X19, saved in MLF_inner) evacuated in-place!
     *   - MLF_inner's spill slot 0 (inner_spill_lgc) evacuated in-place!
     *   - MLF_outer's LPtr (compact MlfObj+16 pseudo-env) pinned & NOT rewritten! */
    memset(&io, 0, sizeof io);
    prep_nursery_inputs(&io, 0);
    io.ind_spill_lgc = g_roots[1];
    void *orig_lptr = io.lptr_spill_val;
    int had_nursery = (mlf_nursery_span != 0u);
    if (had_nursery) {
        require(is_nursery_addr(io.live_spill_lgc), "t2a live_spill_lgc starts in Nursery");
        require(is_nursery_addr(io.live_reg_lgc), "t2a live_reg_lgc starts in Nursery");
        require(is_nursery_addr(io.inner_spill_lgc), "t2a inner_spill_lgc starts in Nursery");
    }
    io.do_major = 0;
    scrub_stack();
    /* Direct MLF_outer_to_inner -> MLF_inner -> C_gc (ZERO C frame between them!):
     * Exercises direct MLF->MLF callee-saved reg (r12/X19) evacuation & in-place update! */
    mlf_asm_outer_to_inner(&io, c_gc_trigger);

    require(io.out_spill_lgc && mlf_tag(io.out_spill_lgc) == 901 &&
            rd_small(mlf_field(io.out_spill_lgc, 0)) == 1111 &&
            rd_small(mlf_field(io.out_spill_lgc, 1)) == 1112,
            "t2a MLF_outer LGc spill slot survived Minor GC");
    require(io.out_reg_lgc && mlf_tag(io.out_reg_lgc) == 902 &&
            rd_small(mlf_field(io.out_reg_lgc, 0)) == 2221 &&
            rd_small(mlf_field(io.out_reg_lgc, 1)) == 2222,
            "t2a MLF_outer LGc callee-saved reg survived direct MLF->MLF Minor GC");
    require(io.out_inner_lgc && mlf_tag(io.out_inner_lgc) == 904 &&
            rd_small(mlf_field(io.out_inner_lgc, 0)) == 5555,
            "t2a MLF_inner LGc spill slot survived Minor GC");
    require(io.out_lptr_val == orig_lptr &&
            rd_small((MlfValue *)rd_ptr_at(io.out_lptr_val, 0u)) == 4444,
            "t2a MLF_outer LPtr compact pseudo-env pinned intact without rewrite");

    MlfStackMapStats st;
    mlf_sm_test_get_stats(&st);
    require(st.minor_walks >= 1u && st.mlf_frames_walked >= 2u,
            "t2a walked >= 2 real MLF assembly frames during Minor GC");
    require(st.gc_slots_visited >= 3u && st.gc_regs_visited >= 1u && st.ptr_slots_visited >= 1u,
            "t2a visited exact LGc slots, MLF->MLF callee-saved reg, and LPtr slot");

    /* ---- 2B: Interleaved C -> MLF_outer -> C_mid -> MLF_inner -> C_gc + Major GC ----
     * Proves:
     *   - SysV64 #449 RBP clobbering in MLF_inner still recovers C_mid's exact RBP!
     *   - Phase 1A + Phase 2: Old-Gen INDIRECT in MLF_outer slot 1 short-circuits IN-PLACE
     *     to WHNF g_roots[0] during Major GC! */
    memset(&io, 0, sizeof io);
    prep_nursery_inputs(&io, 1);
    io.ind_spill_lgc = g_roots[1];
    orig_lptr = io.lptr_spill_val;
    io.do_major = 1;
    g_roots[1] = NULL; /* ONLY MLF_outer's stack slot 1 holds the INDIRECT! */
    scrub_stack();
    mlf_asm_outer(&io, c_mid_bridge);

    require(io.out_ind_lgc == g_roots[0] && (((uintptr_t)io.out_ind_lgc & 15u) == 8u),
            "t2b Phase 1A + Phase 2: Major GC short-circuited Old-Gen INDIRECT right on MLF stack!");
    require(io.out_spill_lgc && mlf_tag(io.out_spill_lgc) == 901 &&
            rd_small(mlf_field(io.out_spill_lgc, 0)) == 1111,
            "t2b MLF_outer LGc spill slot survived Major GC");
    require(io.out_inner_lgc && mlf_tag(io.out_inner_lgc) == 904 &&
            rd_small(mlf_field(io.out_inner_lgc, 0)) == 5555,
            "t2b MLF_inner LGc spill slot survived Major GC");
    require(io.out_lptr_val == orig_lptr &&
            rd_small((MlfValue *)rd_ptr_at(io.out_lptr_val, 0u)) == 4444,
            "t2b LPtr compact pseudo-env survived Major GC read-only without rewrite");

    mlf_sm_test_get_stats(&st);
    require(st.major_walks >= 1u && st.mlf_frames_walked >= 4u,
            "t2b Major GC walked interleaved MLF_inner -> C_mid -> MLF_outer frames");

    /* ---- 2C: Defer.hs MLF_SM_SITE_TRANSIENT frame unwind & in-place evacuation ---- */
    memset(&io, 0, sizeof io);
    prep_nursery_inputs(&io, 0);
    io.do_major = 0;
    scrub_stack();
    mlf_asm_transient(&io, c_gc_trigger);

    require(io.out_transient_lgc && mlf_tag(io.out_transient_lgc) == 908 &&
            rd_small(mlf_field(io.out_transient_lgc, 0)) == 8888,
            "t2c Defer.hs transient frame LGc slot survived Minor GC");
    if (had_nursery) {
        require(!is_nursery_addr(io.out_transient_lgc),
                "t2c Defer.hs transient frame LGc slot evacuated IN-PLACE to Old-Gen (zero pin!)");
    }
    mlf_sm_test_get_stats(&st);
    require(st.transient_frames >= 1u, "t2c transient_frames counter incremented");

    /* ---- 2D: Zero false pinning of dead Nursery objects in MLF frames ----
     * Allocate a live object (slot 0) and a dead object (unmapped slot 3) on
     * DIFFERENT 8 KiB nursery blocks (via 9 KiB spacer), run Minor GC through
     * mlf_asm_transient / mlf_asm_outer, verify live slot 0 was EVACUATED (not
     * pinned in nursery!) — proving MLF frame was NOT conservatively scanned! */
    if (had_nursery) {
        memset(&io, 0, sizeof io);
        /* Put live_spill_lgc in its own fresh nursery block (no C stack pin!). */
        io.live_spill_lgc = mlf_constructor2(901, mk_small(1234), mk_small(5678));
        /* Spacer fills remaining ~8 KiB so live_spill_lgc is isolated from any C local. */
        for (int k = 0; k < 400; ++k) (void)mlf_constructor2(999, mk_small(k), mk_small(k + 1));
        io.ind_spill_lgc = g_roots[0];
        io.lptr_spill_val = NULL;
        io.live_reg_lgc = mk_small(7);
        io.dead_spill_lgc = mlf_constructor2(903, mk_small(9), mk_small(10));
        io.do_major = 0;
        require(is_nursery_addr(io.live_spill_lgc), "t2d live_spill_lgc starts in Nursery");
        scrub_stack();
        mlf_asm_outer(&io, c_gc_trigger);
        require(!is_nursery_addr(io.live_spill_lgc), "t2d io cleared before GC");
        require(io.out_spill_lgc && !is_nursery_addr(io.out_spill_lgc),
                "t2d MLF_outer live LGc spill slot evacuated to Old-Gen with ZERO nursery pin!");
        require(mlf_tag(io.out_spill_lgc) == 901 &&
                rd_small(mlf_field(io.out_spill_lgc, 0)) == 1234 &&
                rd_small(mlf_field(io.out_spill_lgc, 1)) == 5678,
                "t2d evacuated Old-Gen payload exact");
    }

    mlf_sm_test_clear();
    for (int i = 0; i < 16; ++i) g_roots[i] = NULL;
}

/* ============================================================================
 * Test 4 (Bug #1 Regression): C_outer callee-saved reg saved & clobbered by
 * MLF_1 across Minor GC & Major GC (requires reg_loc[] flush on MLF->C exit!)
 * ============================================================================ */
static __attribute__((noinline)) MlfValue *alloc_isolated_nursery_ctor(int64_t tag, int64_t payload) {
    MlfValue *v = mlf_constructor2(tag, mk_small(payload), mk_small(payload + 1));
    /* Fill >16 KiB of dead spacer objects so v sits in an isolated nursery block
     * that cannot be accidentally pinned by any neighboring object. */
    for (int k = 0; k < 700; ++k) (void)mlf_constructor2(999, mk_small(k), mk_small(k + 2));
    return v;
}

static __attribute__((noinline)) void test4_c_outer_callee_saved_reg_flush(void) {
    uint8_t sm_buf[1024];
    size_t sm_len = build_asm_stackmap(sm_buf, sizeof sm_buf, 0);
    require(mlf_sm_test_load_buffer(sm_buf, sm_len) == 1, "t4 load asm MSM1");

    int had_nursery = (mlf_nursery_span != 0u);
    /* Run 4 iterations (both Minor GC and Major GC) with C_outer holding an
     * isolated Nursery object strictly in r12 (x86_64) / X19 (Arm64) while
     * mlf_asm_inner saves and zeros r12/X19 before triggering GC! */
    for (int iter = 0; iter < 4; ++iter) {
        FrameIO io;
        memset(&io, 0, sizeof io);
        io.inner_spill_lgc = mlf_constructor1(904, mk_small(5000 + iter));
        io.inner_dead_lgc = mlf_constructor1(905, mk_small(6000 + iter));
        io.do_major = (iter >= 2) ? 1 : 0;

        MlfValue *c_reg_obj = alloc_isolated_nursery_ctor(920, 42000 + iter);
        if (had_nursery) {
            require(is_nursery_addr(c_reg_obj), "t4 c_reg_obj must start in Nursery");
        }
        MlfValue *returned = c_outer_callee_saved_reg_driver(&io, c_gc_trigger, c_reg_obj);
        /* Note: c_reg_obj was kept alive ONLY in mlf_asm_inner's prologue save slot!
         * Without reg_loc[] flush on MLF->C exit, VERIFY=2 PROT_NONE traps here! */
        require(returned == c_reg_obj, "t4 C_outer callee-saved reg must stay un-rewritten");
        require(mlf_tag(returned) == 920 &&
                rd_small(mlf_field(returned, 0)) == 42000 + iter &&
                rd_small(mlf_field(returned, 1)) == 42001 + iter,
                "t4 C_outer callee-saved reg object survived MLF_1 save+clobber+GC intact");
        require(io.out_inner_lgc && mlf_tag(io.out_inner_lgc) == 904 &&
                rd_small(mlf_field(io.out_inner_lgc, 0)) == 5000 + iter,
                "t4 MLF_inner own LGc spill slot survived alongside reg_loc flush");
        c_reg_obj = NULL;
        returned = NULL;
        scrub_stack();
    }

    MlfStackMapStats st;
    mlf_sm_test_get_stats(&st);
    require(st.reg_loc_flushes >= 4u, "t4 reg_loc_flushes must fire on every MLF->C exit");
    mlf_sm_test_clear();
}

/* ============================================================================
 * Test 5 (Bug #2 Regression): Minor GC populates mlf_sm_gc_slots -> MLF frame
 * returns & stack memory is overwritten with bogus pointer pattern -> Major GC
 * runs old_verify_after_sweep_hook() -> nursery_verify_invariants(1) without
 * dereferencing stale stack-slot addresses!
 * ============================================================================ */
static __attribute__((noinline)) void trash_stack_8kb(void) {
    volatile uintptr_t poison[1024];
    for (size_t i = 0; i < 1024u; ++i) {
        /* Looks like an aligned bogus WHNF pointer into unmapped memory. */
        poison[i] = (uintptr_t)UINT64_C(0x00007FFFDEAD0008);
    }
    (void)poison[0];
}

static __attribute__((noinline)) void test5_no_stale_gc_slots_after_minor(void) {
    uint8_t sm_buf[1024];
    size_t sm_len = build_asm_stackmap(sm_buf, sizeof sm_buf, 0);
    require(mlf_sm_test_load_buffer(sm_buf, sm_len) == 1, "t5 load asm MSM1");

    FrameIO io;
    memset(&io, 0, sizeof io);
    io.live_spill_lgc = mlf_constructor2(901, mk_small(31), mk_small(32));
    io.live_reg_lgc = mk_small(33);
    io.ind_spill_lgc = mk_small(34);
    io.lptr_spill_val = NULL;
    io.do_major = 0;
    scrub_stack();
    mlf_asm_outer(&io, c_gc_trigger);
    require(io.out_spill_lgc && mlf_tag(io.out_spill_lgc) == 901,
            "t5 minor GC via stackmap succeeded");

    /* Overwrite the returned mlf_asm_outer stack frame with bogus WHNF-like words,
     * then run a Major GC (which calls old_verify_after_sweep_hook ->
     * nursery_verify_invariants(1) with nursery_in_gc == 0). */
    trash_stack_8kb();
    mlf_gc_collect();
    trash_stack_8kb();
    mlf_gc_collect();

    mlf_sm_test_clear();
}

/* ============================================================================
 * Test 3: MLF_GC_VERIFY=2 Missing-Root Hardware PROT_NONE SIGSEGV/SIGBUS Oracle
 * ============================================================================ */
#if !defined(_WIN32)
static void test3_verify2_missing_root_hardware_oracle(void) {
    const char *v = getenv("MLF_GC_VERIFY");
    if (!v || v[0] != '2' || mlf_nursery_span == 0u) return;

    pid_t pid = fork();
    require(pid >= 0, "t3 fork() failed");
    if (pid == 0) {
        /* Child: load stack map that INTENTIONALLY omits mlf_asm_outer's slot 0!
         * Because VERIFY=2 runs precise-only (no conservative fallback on MLF frames)
         * and mprotect(..., PROT_NONE)s all evacuated nursery blocks, reading
         * io.out_spill_lgc after return MUST trap with hardware SIGSEGV/SIGBUS! */
        uint8_t sm_buf[1024];
        size_t sm_len = build_asm_stackmap(sm_buf, sizeof sm_buf, 1 /* omit slot 0! */);
        if (mlf_sm_test_load_buffer(sm_buf, sm_len) != 1) _exit(91);

        FrameIO io;
        memset(&io, 0, sizeof io);
        io.live_spill_lgc = mlf_constructor2(901, mk_small(1357), mk_small(2468));
        /* Fill rest of 8 KiB block + next block so nothing else pins slot 0's block. */
        for (int k = 0; k < 600; ++k) (void)mlf_constructor2(999, mk_small(k), mk_small(k));
        io.live_reg_lgc = mk_small(1);
        io.ind_spill_lgc = mk_small(2);
        io.lptr_spill_val = NULL;
        io.do_major = 0;
        scrub_stack();
        mlf_asm_outer(&io, c_gc_trigger);
        /* Dereference the dangling un-evacuated nursery pointer -> hardware SIGSEGV/SIGBUS! */
        volatile int64_t boom = mlf_tag(io.out_spill_lgc);
        (void)boom;
        _exit(92); /* Should NEVER reach here! */
    }

    int status = 0;
    require(waitpid(pid, &status, 0) == pid, "t3 waitpid failed");
#if defined(__SANITIZE_ADDRESS__)
    int asan_build = 1;
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
    int asan_build = 1;
#else
    int asan_build = 0;
#endif
#else
    int asan_build = 0;
#endif
    int trapped = (WIFSIGNALED(status) &&
                   (WTERMSIG(status) == 11 || WTERMSIG(status) == 10 || WTERMSIG(status) == 7)) ||
                  (asan_build &&
                   ((WIFSIGNALED(status) && WTERMSIG(status) == 6) ||
                    (WIFEXITED(status) && WEXITSTATUS(status) == 1)));
    require(trapped, "t3 VERIFY=2 missing-root oracle must trap via hardware SIGSEGV/SIGBUS");
}
#endif

#endif /* Tier-1 x86_64 SysV64 / Arm64 */

int main(int argc, char **argv) {
    mlf_require_runtime_v10_abi();
    mlf_register_roots(&g_roots[0], &g_roots[16]);
    mlf_nursery_limit_stack_for_test(&argc);

    const char *sm_env = getenv("MLF_STACKMAP");
    int disabled = sm_env && sm_env[0] == '0';
    require(mlf_sm_test_is_loaded() == disabled && !mlf_sm_test_section_loads() &&
            !mlf_sm_test_is_active() && !mlf_sm_test_func_count(), "no discovery at startup");

    /* Run each first collector in a fresh process without a linked section. */
    if (argc == 2) {
        void (*collect)(void) = mlf_gc_collect;
        unsigned expected = disabled ? 0u : 1u;
        if (!strcmp(argv[1], "minor")) collect = mlf_nursery_collect_for_test;
        else if (!strcmp(argv[1], "direct")) collect = mlf_oldgen_collect_no_pre_minor_for_test;
        else if (!strcmp(argv[1], "clear")) {
            mlf_sm_test_clear();
            expected = 0u;
        } else require(!strcmp(argv[1], "major"), "unknown first collector");
        for (int i = 0; i < 2; ++i) {
            collect();
            require(mlf_sm_test_is_loaded() && mlf_sm_test_section_loads() == expected &&
                    !mlf_sm_test_is_active() && !mlf_sm_test_func_count(), "one-shot discovery");
        }
        return 0;
    }

    test_win64_activation();
    if (disabled) {
        uint16_t abi = host_abi_code();
        if (abi != 0u) {
            uint8_t valid_buf[256];
            uint8_t fflags = (abi == MSM1_ABI_SYSV64) ? 0u : (uint8_t)(MSM1_FUNC_IS_ARM64 | MSM1_FUNC_HAS_FP);
            TestSite ok_site = { 0x04u, 0x0001u };
            size_t n = build_single_func_unit(valid_buf, sizeof valid_buf, abi, 64u, fflags, 0u, &ok_site, 1u, NULL, 0u);
            require(mlf_sm_test_load_buffer(valid_buf, n) == 0 &&
                    mlf_sm_test_is_active() == 0,
                    "MLF_STACKMAP=0 kill-switch must disable even a valid stack map");
        }
        puts("runtime stackmap: MSM1 parser, Tier-1 C<->MLF unwind, Phase 1A+2 composition and VERIFY=2 oracle passed");
        return 0;
    }

    test1_win64_site_contract();
    test1_binary_parser_and_indexer();
    test6_negative_parser_and_bounds_guards();
#if (defined(__x86_64__) && !defined(_WIN32)) || (defined(__aarch64__) && (defined(__APPLE__) || defined(__linux__)))
    test2_direct_and_interleaved_minor_major();
    test4_c_outer_callee_saved_reg_flush();
    test5_no_stale_gc_slots_after_minor();
#if !defined(_WIN32)
    test3_verify2_missing_root_hardware_oracle();
#endif
#endif

    puts("runtime stackmap: MSM1 parser, Tier-1 C<->MLF unwind, Phase 1A+2 composition and VERIFY=2 oracle passed");
    return 0;
}
