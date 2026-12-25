/* Cross-platform ABI oracle. These symbols are the actual LowIR helper definitions,
 * with export visibility for this test only. */
#include "mlf_runtime.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifndef _WIN32
#include <sys/mman.h>
#include <unistd.h>
#endif

#ifdef __APPLE__
#define MLF_ASM(name) __asm__("_" name)
#else
#define MLF_ASM(name) __asm__(name)
#endif

typedef MlfValue V;
extern V *force(V *) MLF_ASM("mlf.force");
extern V *force_app(V *, V *) MLF_ASM("mlf.force.application");
extern V *thunk(MlfCode, MlfEnv *) MLF_ASM("mlf.thunk.inline");
extern V *thunk2(MlfCode, V *, V *) MLF_ASM("mlf.allocate.thunk.fill.2");
extern V *closure(MlfCode, MlfEnv *) MLF_ASM("mlf.closure.inline");
extern V *closure1(MlfCode, V *) MLF_ASM("mlf.closure.capture.1");
extern V *application(V *, V *) MLF_ASM("mlf.application.inline");
extern V *closure_multi(MlfCode, MlfEnv *, const MlfMultiDesc *) MLF_ASM("mlf.closure.multi.inline");
extern V *pair(int64_t, V *, V *) MLF_ASM("mlf.construct.2");
extern V *unary(int64_t, V *) MLF_ASM("mlf.construct.1");
extern V *ctor3(int64_t, V *, V *, V *) MLF_ASM("mlf.construct.3");
extern V *ctor4(int64_t, V *, V *, V *, V *) MLF_ASM("mlf.construct.4");
extern V *ctor5(int64_t, V *, V *, V *, V *, V *) MLF_ASM("mlf.construct.5");
extern V *ctor6(int64_t, V *, V *, V *, V *, V *, V *) MLF_ASM("mlf.construct.6");
extern V *ctor7(int64_t, V *, V *, V *, V *, V *, V *, V *) MLF_ASM("mlf.construct.7");
extern V *wide(int64_t, uint64_t) MLF_ASM("mlf.construct.wide");
extern V *fixture_construct_batch(V *, V *);
extern V *fixture_bad_desc_arity1(V *, V *);
extern V *fixture_bad_desc_null_enter(V *, V *);
extern int64_t fixture_rbp_gc_cold_frame(int64_t, int64_t, int64_t);
extern int64_t fixture_rbp_gc_normal(int64_t (*)(int64_t), int64_t);
extern void mlf_nursery_collect_for_test(void);
extern V *rows(const uintptr_t *, size_t, int64_t, int64_t, V *) MLF_ASM("mlf.construct.rows.2");
extern V *strides(int64_t, int64_t, int64_t, int64_t, size_t, int64_t,
                  int64_t, V *) MLF_ASM("mlf.construct.strides.2");
extern V *eq_string(V *, V *) MLF_ASM("mlf.eq.string");
extern V *cmp_string(V *, V *) MLF_ASM("mlf.compare.string");
extern V *apply1(V *, V *) MLF_ASM("mlf.apply.1");
extern V *apply2(V *, V *, V *) MLF_ASM("mlf.apply.2");
extern V *chain(MlfEnv *, V *, int64_t, const void *) MLF_ASM("mlf.closure.chain");

extern V *fixture_text(void), *fixture_pair(void), *fixture_add(void), *fixture_wide(void);
extern V *fixture_zero(void), *fixture_large(void), *fixture_one(void), *fixture_multi(void);
extern V *fixture_binary(void), *fixture_compact(void), *fixture_env(void);
extern V *fixture_env62(void), *fixture_env63(void);
extern V *fixture_unary_97(V *), *fixture_unary_shared_97(V *);
extern V *fixture_unary_98(V *), *fixture_unary_shared_98(V *);
extern V *fixture_unary_113(V *), *fixture_unary_shared_113(V *);
extern V *fixture_unary_114(V *), *fixture_unary_shared_114(V *);
extern V *fixture_unary_115(V *), *fixture_unary_shared_115(V *);
extern V *fixture_unary_fold_113_0(void), *fixture_unary_fold_114_0(void), *fixture_unary_fold_115_0(void);
extern V *fixture_unary_fold_113_neg1(void), *fixture_unary_fold_115_neg1(void), *fixture_unary_fold_98_surr(void);
extern V *fixture_lsr_imm1(V *), *fixture_lsr_imm2(V *);
extern V *fixture_str_code_reg(V *, V *), *fixture_str_code_imm0(V *), *fixture_str_code_imm2(V *);
extern V *fixture_small_cmp_lt(V *, V *), *fixture_small_cmp_gt(V *, V *);
extern V *fixture_masked(V *, V *), *fixture_masked_sparse(V *, V *), *fixture_masked_zero(V *, V *);
extern V *fixture_small_code_ops(V *, V *);
extern V *fixture_small_lsr_k0(V *, V *), *fixture_small_lsr_k1(V *, V *);
extern V *fixture_small_lsr_k2(V *, V *), *fixture_small_lsr_k63(V *, V *);
extern V *fixture_small_asr_k0(V *, V *), *fixture_small_asr_k63(V *, V *);
extern V *fixture_small_rem_neg_div2(V *, V *), *fixture_small_rem_div_neg2(V *, V *);
extern V *fixture_small_rem_min_neg1(V *, V *), *fixture_small_rem_zero(V *, V *);
extern V *fixture_small_bitcounts(V *, V *), *fixture_small_char_check(V *, V *);
extern V *fixture_small_str_code(V *, V *, V *), *fixture_small_eq_same_unknown(V *);
extern int64_t unbox_int64(V *) MLF_ASM("mlf.unbox.int64");
extern int64_t fixture_unbox_int64_spec(V *);

static V *thunk_true(MlfEnv *env, V *arg) {
    (void)env;
    (void)arg;
    return mlf_boolean(1);
}

static V *thunk_int64_max(MlfEnv *env, V *arg) {
    (void)env;
    (void)arg;
    return mlf_box_int64(INT64_MAX);
}

static V *small(int64_t x) {
    return (V *)(uintptr_t)(2 * x + 1);
}

static uintptr_t word(void *base, size_t index) {
    uintptr_t result;
    memcpy(&result, (char *)base + 8 * index, sizeof result);
    return result;
}

V *fixture_identity(MlfEnv *env, V *argument) {
    (void)env;
    return argument;
}

V *fixture_sum(MlfEnv *env, V *a, V *b) {
    (void)env;
    return mlf_add_int(a, b);
}

V *fixture_terminal(MlfEnv *env, V *last) {
    size_t count = word((void *)word(env, 1), 2);
    assert(count == 2 || count == 7 || count == 11 || count == 62 || count == 63);
    assert(last == small(count));
    for (size_t i = 1; i < count; i++) {
        assert(word(env, i + 1) == (uintptr_t)small(i));
    }
    return last;
}

static V *finish_chain(MlfEnv *env, V *arg) {
    for (size_t i = 0; i < 4; i++) {
        assert(mlf_env_get(env, i) == small((int64_t)i + 1));
    }
    return arg;
}

static int evaluations;

static V *increment(MlfEnv *env, V *arg) {
    return mlf_add_int((V *)word(env, 1), arg);
}

static V *compute(MlfEnv *env, V *arg) {
    assert(!arg);
    evaluations++;
    /* Entering the thunk preserves its compact captures in the BUSY header. */
    assert(word((char *)env - 8,0) == (UINT64_C(2) << 16 | 1));
    mlf_gc_collect();
    assert(word((char *)env - 8,0) == (UINT64_C(2) << 16 | 1));
    return mlf_add_int((V *)word(env, 1), (V *)word(env, 2));
}

static V *produce(MlfEnv *env, V *arg) {
    assert(!arg);
    evaluations++;
    return pair(17, mlf_env_get(env, 0), small(2));
}

extern V *fixture_inline(V *, V *), *fixture_standard(V *, V *), *fixture_st(V *, V *);
extern V *fixture_batch(V *, V *);
static int lazy_calls;

V *fixture_pick(MlfEnv *env, V *arg) {
    uint16_t count;
    memcpy(&count, (char *)env - 6, 2);
    assert(count == 3 || count == 5 || count == 7);
    assert((arg != NULL) == (count == 5));
    return (V *)word(env, count == 5 ? 3 : count);
}

extern V *thunk7(MlfCode, V *, V *, V *, V *, V *, V *, V *)
    MLF_ASM("mlf.allocate.thunk.fill.7");
extern V *closure7(MlfCode, V *, V *, V *, V *, V *, V *, V *)
    MLF_ASM("mlf.closure.capture.7");

static V *last_capture(MlfEnv *env, V *arg) {
    uint16_t count;
    memcpy(&count,(char *)env - 6,2);
    assert(count == 7);
    V *first = (V *)word(env,1), *last = (V *)word(env,7);
    assert(mlf_tag(first) == 57);
    assert(mlf_field(first,0) == last);
    return arg ? first : last;
}

static void shared_captures(void) {
    for (int i = 0; i < 9000; i++) {
        V *last = small(i), *first = unary(57,last);
        V *lazy = thunk7(last_capture,first,small(2),small(3),small(4),small(5),small(6),last);
        V *fun = closure7(last_capture,first,small(2),small(3),small(4),small(5),small(6),last);
        if (i % 3000 == 0) mlf_gc_collect();
        assert(force(lazy) == last && mlf_apply1(fun,small(1)) == first);
    }
}

static void batches(void) {
    for (int i = 0; i < 8000; i++) {
        V *result = fixture_batch(small(i), small(-i));
        if (i % 1024 == 0) mlf_gc_collect();
        assert(mlf_tag(result) == 52);
        V *target = mlf_field(result, 1);
        assert(force(mlf_field(result, 0)) == target);
        V *cell = mlf_apply1(target, small(1));
        assert(mlf_tag(cell) == 51 && mlf_field(cell, 1) == small(-i));
        assert(mlf_field(mlf_field(cell, 0), 0) == small(i));
    }
}

V *fixture_lazy(MlfEnv *env, V *arg) {
    assert(!arg);
    lazy_calls++;
    return mlf_add_int((V *)word(env, 1), (V *)word(env, 2));
}

V *fixture_addenv(MlfEnv *env, V *arg) {
    return increment(env, arg);
}

V *fixture_constant(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    lazy_calls++;
    return small(9);
}

static void clients(void) {
    for (int i = 0; i < 8000; i++) {
        V *value = fixture_inline(small(i), small(11));
        assert(mlf_tag(value) == 24);
        V *first = mlf_field(value, 0);
        assert(mlf_tag(first) == 23 && mlf_field(first, 0) == small(2 * (i + 11)));
        assert(force(mlf_field(value, 1)) == small(i + 11));
        assert(lazy_calls == 2 * i + 1);
        V *triple = fixture_standard(small(0), small(1));
        assert(mlf_tag(triple) == 32);
        V *promise = mlf_field(triple, 0);
        V *identity = mlf_field(triple, 1);
        V *sum = mlf_field(triple, 2);
        V *snapshot = fixture_st(promise, small(i));
        assert(mlf_field(snapshot, 0) == promise && mlf_field(snapshot, 1) == small(i));
        assert(lazy_calls == 2 * i + 1);
        assert(mlf_apply1(identity, promise) == small(9));
        assert(mlf_apply2(sum, promise, small(i)) == small(i + 9));
        assert(lazy_calls == 2 * i + 2);
    }
}

extern V *text_code(V *, V *) MLF_ASM("mlf.code.string");
extern V *text_len(V *) MLF_ASM("mlf.length.string");
extern V *text_utf(V *) MLF_ASM("mlf.length.utf8");

static int text_order;
static V *defer_text(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    text_order = text_order * 10 + 1;
    return mlf_string("a\0b",3);
}
static V *defer_index(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    text_order = text_order * 10 + 2;
    return small(1);
}

static void text_indices(void) {
    V *empty = mlf_string("",0);
    assert(text_len(empty) == small(0) && text_utf(empty) == small(0));
    V *a = mlf_string("a\0b",3);
    assert(text_code(a,small(0)) == small('a'));
    assert(word(a,2) == (uintptr_t)&mlf_ascii_string_indices);
    assert(text_code(a,small(1)) == small(0) && text_code(a,small(2)) == small('b'));
    assert(text_len(a) == small(3) && text_utf(a) == small(3));
    V *text = thunk(defer_text,NULL), *index = thunk(defer_index,NULL);
    assert(text_code(text,index) == small(0) && text_order == 12);
    assert(text_code(text,index) == small(0) && text_order == 12);
    V *dense = fixture_text();
    assert(text_utf(dense) == small(5) && text_len(dense) == small(2));
    assert(text_code(dense,small(0)) == small(0x3bb));
    assert(text_code(dense,small(1)) == small(0x96ea));
    const char sparse_bytes[] = "a雪bcdefghijklmnopqrstuvwxyz";
    V *sparse = mlf_string(sparse_bytes,sizeof sparse_bytes - 1);
    assert(text_len(sparse) == small(27) && text_utf(sparse) == small(29));
    assert(text_code(sparse,small(26)) == small('z'));
    assert(text_code(sparse,small(1)) == small(0x96ea));
    assert(text_code(sparse,small(0)) == small('a'));
}

static int text_calls;

static V *suspended_text(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    text_calls++;
    return fixture_text();
}

static void compare_bytes(void) {
    static const struct { const char *data; size_t length; } strings[] = {
        {"",0}, {"a",1}, {"b",1}, {"abc",3}, {"abc",3}, {"aB",2},
        {"λ",2}, {"雪",3}, {"λ雪",5}, {"a\0b",3}, {"a\0c",3},
        {"x0123456789abcdefghijk",22}, {"x0123456789abcdefghijl",22}
    };
    const size_t count = sizeof strings / sizeof strings[0];
    for (size_t i = 0; i < count; ++i) {
        size_t n = strings[i].length;
        V *a = mlf_string(strings[i].data, n);
        assert(mlf_truth(eq_string(a,a)) && cmp_string(a,a) == small(0));
        for (size_t j = 0; j < count; ++j) {
            size_t m = strings[j].length;
            V *b = mlf_string(strings[j].data, m);
            int cmp = memcmp(strings[i].data, strings[j].data, n < m ? n : m);
            int order = cmp ? (cmp > 0) - (cmp < 0) : (n > m) - (n < m);
            assert(mlf_truth(eq_string(a,b)) == (order == 0));
            assert(cmp_string(a,b) == small(order));
        }
    }
    V *promise = thunk(suspended_text, NULL);
    assert(mlf_truth(eq_string(promise,promise)) && text_calls == 1);
    V *rhs = thunk(suspended_text, NULL);
    assert(cmp_string(promise,rhs) == small(0) && text_calls == 2);
    V *same_cmp = thunk(suspended_text, NULL);
    assert(cmp_string(same_cmp, same_cmp) == small(0) && text_calls == 3);

    /* Equal-XOR cancel trap across 16B/32B chunks: OR reduction must reject. */
    static const char trap16_a[16] = {'A',0,0,0,0,0,0,0,'A',0,0,0,0,0,0,0};
    static const char trap16_b[16] = {'B',0,0,0,0,0,0,0,'B',0,0,0,0,0,0,0};
    V *ta = mlf_string(trap16_a, 16), *tb = mlf_string(trap16_b, 16);
    assert(!mlf_truth(eq_string(ta, tb)) && cmp_string(ta, tb) == small(-1) && cmp_string(tb, ta) == small(1));
    char trap32_a[32], trap32_b[32];
    memcpy(trap32_a, trap16_a, 16); memcpy(trap32_a + 16, trap16_a, 16);
    memcpy(trap32_b, trap16_b, 16); memcpy(trap32_b + 16, trap16_b, 16);
    V *ta32 = mlf_string(trap32_a, 32), *tb32 = mlf_string(trap32_b, 32);
    assert(!mlf_truth(eq_string(ta32, tb32)) && cmp_string(ta32, tb32) == small(-1));

    /* Later bytes must not outweigh the first mismatch in a packed word.
     * Shared zero bytes precede an unsigned 0x7f/0x80 boundary. */
    for (size_t len = 4; len <= 20; len += 4) {
        for (size_t pos = 0; pos < len; ++pos) {
            char earlier[20] = {0}, later[20] = {0};
            earlier[pos] = 0x7f;
            later[pos] = (char)0x80;
            memset(earlier + pos + 1, 0xff, len - pos - 1);
            V *u = mlf_string(earlier, len), *v = mlf_string(later, len);
            assert(cmp_string(u, v) == small(-1));
            assert(cmp_string(v, u) == small(1));
        }
    }

    /* Lengths spanning 0..65 including every 16B/8B/4B/1B boundary, every
     * differing byte position, embedded NUL, and unsigned 0x00/0x7f/0x80/0xff
     * across all byte lanes, cross-checked against C mlf_prim2 oracle. */
    static const size_t lens[] = {
        0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,
        19,20,21,22,23,24,25,27,28,29,30,31,32,33,36,40,44,47,48,52,63,64,65
    };
    for (size_t li = 0; li < sizeof lens / sizeof lens[0]; ++li) {
        size_t len = lens[li];
        char buf1[66], buf2[66];
        for (size_t k = 0; k < len; ++k) buf1[k] = (char)(k & 3 ? ('a' + (k % 23)) : 0);
        memcpy(buf2, buf1, len);
        V *s1 = mlf_string(buf1, len), *s2 = mlf_string(buf2, len);
        assert(mlf_truth(eq_string(s1, s2)) && cmp_string(s1, s2) == small(0));
        assert(eq_string(s1, s2) == mlf_prim2(12, s1, s2));
        assert(cmp_string(s1, s2) == mlf_prim2(50, s1, s2));
        if (len > 0) {
            V *pref = mlf_string(buf1, len - 1);
            assert(!mlf_truth(eq_string(pref, s1)) && cmp_string(pref, s1) == small(-1) && cmp_string(s1, pref) == small(1));
            assert(eq_string(pref, s1) == mlf_prim2(12, pref, s1));
            assert(cmp_string(pref, s1) == mlf_prim2(50, pref, s1));
            assert(cmp_string(s1, pref) == mlf_prim2(50, s1, pref));
        }
        for (size_t pos = 0; pos < len; ++pos) {
            static const unsigned char pairs[][2] = {{0x00, 0x01}, {0x7f, 0x80}, {0x00, 0xff}, {0x80, 0xff}};
            for (size_t pi = 0; pi < sizeof pairs / sizeof pairs[0]; ++pi) {
                memcpy(buf2, buf1, len);
                buf1[pos] = (char)pairs[pi][0];
                buf2[pos] = (char)pairs[pi][1];
                V *u1 = mlf_string(buf1, len), *u2 = mlf_string(buf2, len);
                assert(!mlf_truth(eq_string(u1, u2)));
                assert(eq_string(u1, u2) == mlf_prim2(12, u1, u2));
                assert(cmp_string(u1, u2) == small(-1) && cmp_string(u2, u1) == small(1));
                assert(cmp_string(u1, u2) == mlf_prim2(50, u1, u2));
                assert(cmp_string(u2, u1) == mlf_prim2(50, u2, u1));
            }
            buf1[pos] = (char)(pos & 3 ? ('a' + (pos % 23)) : 0);
        }
    }

#ifndef _WIN32
    /* Hardware guard-page end test: zero over-read past bytes + len (across
     * 16B/8B/4B/1B loops and unaligned offsets 0..7) and zero payload
     * dereference on empty strings pointing directly at PROT_NONE. */
    {
        long ps = sysconf(_SC_PAGESIZE);
        assert(ps > 0);
        size_t psz = (size_t)ps;
        char *region = (char *)mmap(NULL, 2 * psz, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
        assert(region != MAP_FAILED);
        assert(mprotect(region + psz, psz, PROT_NONE) == 0);
        struct __attribute__((aligned(16))) {
            uint64_t hdr;
            uint64_t len;
            const char *bytes;
            void *indices;
        } sa = {8, 0, region + psz, NULL}, sb = {8, 0, region + psz, NULL};
        V *va = (V *)((char *)&sa + 8), *vb = (V *)((char *)&sb + 8);
        /* Empty string pointing directly at PROT_NONE page must not fault (both equal and unequal lengths). */
        assert(mlf_truth(eq_string(va, vb)) && cmp_string(va, vb) == small(0));
        {
            char *p1 = region + psz - 1;
            p1[0] = 'Z';
            sb.len = 1; sb.bytes = p1;
            assert(!mlf_truth(eq_string(va, vb)) && cmp_string(va, vb) == small(-1) && cmp_string(vb, va) == small(1));
            assert(eq_string(va, vb) == mlf_prim2(12, va, vb));
            assert(cmp_string(va, vb) == mlf_prim2(50, va, vb));
            assert(cmp_string(vb, va) == mlf_prim2(50, vb, va));
            sb.len = 0; sb.bytes = region + psz;
        }
        for (size_t len = 1; len <= 33; ++len) {
            for (size_t skew = 0; skew < 8; ++skew) {
                char *pa = region + psz - len;
                char *pb = region + psz - len - 64 + skew;
                for (size_t k = 0; k < len; ++k) { pa[k] = (char)(0x41 + (k % 26)); pb[k] = pa[k]; }
                sa.len = len; sa.bytes = pa;
                sb.len = len; sb.bytes = pb;
                assert(mlf_truth(eq_string(va, vb)) && cmp_string(va, vb) == small(0));
                /* Check diffs across last up to 8 bytes (covers 4B chunk + 1B tail). */
                size_t start = len > 8 ? len - 8 : 0;
                for (size_t dp = start; dp < len; ++dp) {
                    char orig = pb[dp];
                    pb[dp] = (char)((unsigned char)orig + 1);
                    assert(!mlf_truth(eq_string(va, vb)) && cmp_string(va, vb) == small(-1) && cmp_string(vb, va) == small(1));
                    pb[dp] = orig;
                }
            }
            /* Unequal-length prefix ending flush at guard page (no over-read, both left/right). */
            if (len > 1) {
                char *pa2 = region + psz - len - 64;
                char *pb2 = region + psz - (len - 1);
                for (size_t k = 0; k < len; ++k) pa2[k] = (char)(0x41 + (k % 26));
                memcpy(pb2, pa2, len - 1);
                sa.len = len; sa.bytes = pa2;
                sb.len = len - 1; sb.bytes = pb2;
                assert(!mlf_truth(eq_string(va, vb)) && cmp_string(va, vb) == small(1) && cmp_string(vb, va) == small(-1));
                assert(!mlf_truth(eq_string(vb, va)));
            }
        }
        assert(munmap(region, 2 * psz) == 0);
    }
#endif
    /* Multi-byte UTF-8 boundary cases spanning 8B/16B/4B/1B paths + C oracle differential. */
    {
        static const struct { const char *a; size_t na; const char *b; size_t nb; } utf8_cases[] = {
            /* 9B: diff in 1B tail after 8B equal UTF-8 prefix */
            {"\xce\xbb\xe9\x9b\xaa\xe6\xb5\xb7\x80", 9, "\xce\xbb\xe9\x9b\xaa\xe6\xb5\xb7\x81", 9},
            /* 12B: diff in 4B tail after 8B equal prefix */
            {"\xe9\x9b\xaa\xe9\x9b\xaa\xce\xbb\xf0\x9f\x98\x80", 12, "\xe9\x9b\xaa\xe9\x9b\xaa\xce\xbb\xf0\x9f\x98\x81", 12},
            /* 16B: diff in second 8B word of 16B unrolled loop */
            {"\xe6\xb5\xb7\xe6\xb5\xb7\xce\xbb\xe9\x9b\xaa\xe9\x9b\xaa\xce\xbb", 16, "\xe6\xb5\xb7\xe6\xb5\xb7\xce\xbb\xe9\x9b\xaa\xe9\x9b\xaa\xce\xbc", 16},
            /* 21B: 16B loop + 4B tail + 1B tail with high UTF-8 bytes */
            {"\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa", 21, "\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xaa\xe9\x9b\xab", 21},
            /* 20B vs 17B prefix with high bytes */
            {"\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80", 20, "\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0\x9f\x9a\x80\xf0", 17}
        };
        for (size_t ui = 0; ui < sizeof utf8_cases / sizeof utf8_cases[0]; ++ui) {
            V *ua = mlf_string(utf8_cases[ui].a, utf8_cases[ui].na);
            V *ub = mlf_string(utf8_cases[ui].b, utf8_cases[ui].nb);
            assert(eq_string(ua, ub) == mlf_prim2(12, ua, ub));
            assert(eq_string(ub, ua) == mlf_prim2(12, ub, ua));
            assert(cmp_string(ua, ub) == mlf_prim2(50, ua, ub));
            assert(cmp_string(ub, ua) == mlf_prim2(50, ub, ua));
        }
        /* Thunk vs direct string on left and right operands (exercises non-string fallback). */
        V *direct_hi = mlf_string("hi", 2);
        V *th_l = thunk(suspended_text, NULL);
        V *th_r = thunk(suspended_text, NULL);
        assert(eq_string(th_l, direct_hi) == mlf_prim2(12, th_l, direct_hi));
        assert(cmp_string(direct_hi, th_r) == mlf_prim2(50, direct_hi, th_r));
    }
    /* Explicit length-9 diff at offset 8 (catches double +1 transition bug from loop8 -> loop1). */
    {
        V *a9 = mlf_string("01234567A", 9), *b9 = mlf_string("01234567B", 9);
        assert(!mlf_truth(eq_string(a9, b9)));
        assert(cmp_string(a9, b9) == small(-1) && cmp_string(b9, a9) == small(1));
        V *a9_0 = mlf_string("A12345678", 9), *b9_0 = mlf_string("B12345678", 9);
        assert(cmp_string(a9_0, b9_0) == small(-1) && cmp_string(b9_0, a9_0) == small(1));
        V *a1 = mlf_string("x", 1), *b2 = mlf_string("xy", 2);
        assert(cmp_string(a1, b2) == small(-1) && cmp_string(b2, a1) == small(1));
    }
}

extern V *st_return(V *) MLF_ASM("mlf.st.return");
extern V *st_new(V *,V *) MLF_ASM("mlf.st.new");
extern V *st_read(V *,V *) MLF_ASM("mlf.st.read");
extern V *st_write(V *,V *,V *) MLF_ASM("mlf.st.write");
extern V *st_length(V *) MLF_ASM("mlf.st.length");
extern V *st_freeze(V *) MLF_ASM("mlf.st.freeze");

static V *pass_action(MlfEnv *env, V *arg) {
    assert(!env);
    return st_return(arg);
}

static void lazy_actions(void) {
    int before = text_calls;
    V *value = thunk(suspended_text,NULL);
    V *action = st_return(value);
    V *step = closure(pass_action,NULL);
    /* Real stBind must still recognize and iteratively unwind its own code. */
    for (int i = 0; i < 5000; ++i) action = mlf_prim2(67,action,step);
    assert(mlf_execute_st_lazy(action) == value && text_calls == before);
    V *a = mlf_execute_st_lazy(st_new(small(4),value));
    assert(mlf_execute_st_lazy(st_length(a)) == small(4));
    V *read = st_read(a,small(1));
    V *write = st_write(a,small(1),small(37));
    V *pending = st_freeze(a);
    mlf_gc_collect();
    assert(mlf_execute_st_lazy(read) == value && text_calls == before);
    assert(mlf_tag(mlf_execute_st_lazy(write)) == 1);
    assert(mlf_execute_st_lazy(read) == small(37));
    V *snapshot = mlf_execute_st_lazy(pending);
    (void)mlf_execute_st_lazy(st_write(a,small(1),small(41)));
    mlf_gc_collect();
    assert(mlf_apply1(snapshot,small(1)) == small(37));
    assert(mlf_execute_st_lazy(read) == small(41));
    assert(text_calls == before);
}

static void constants(void) {
    V *literal = fixture_text();
    V *dynamic = mlf_string("λ雪", 5);
    assert(mlf_string_length(literal) == small(2));
    assert(mlf_string_utf8_length(literal) == small(5));
    assert(mlf_string_code_at(literal, small(1)) == small(0x96ea));
    assert(mlf_truth(eq_string(literal, dynamic)));
    assert(cmp_string(literal, dynamic) == small(0));
    assert(mlf_tag(fixture_pair()) == 29 && mlf_field(fixture_pair(), 0) == literal);
    assert(mlf_field(fixture_pair(), 1) == small(18));
    assert(mlf_tag(fixture_wide()) == 111 && mlf_field(fixture_wide(), 255) == small(13));
    assert(word(fixture_zero(), 0) == UINT64_C(0x8000000000000000));
    assert(mlf_truth(mlf_eq_int(fixture_large(), mlf_integer("9223372036854775807"))));
    assert(mlf_apply2(fixture_add(), small(-42), small(6)) == small(-36));
    assert(mlf_apply2(fixture_multi(), small(17), small(4)) == small(21));
    assert(force_app(fixture_multi(), small(17)) == small(17));
}

static int entries;
static V *next_thunk(MlfEnv *env, V *arg) {
    assert(!arg);
    if (++entries == 50000) mlf_gc_collect();
    return (V *)word(env,1);
}

static void deep_spine(void) {
    V *root = small(42), *middle = NULL;
    for (int i = 0; i < 100000; ++i) {
        root = thunk2(next_thunk,root,small(i));
        if (i == 49999) middle = root;
    }
    assert(force(root) == small(42) && entries == 100000);
    assert(force(middle) == small(42) && entries == 100000);
    assert(word(root,0) == 2 && !word(root,2));
    mlf_gc_collect();
    assert(mlf_force(root) == small(42) && entries == 100000);
}

/* Allocate an old compact cell larger than every tested nursery block.
 * Clear the fresh-object queue before its callback returns a young pair. */
static V *young_pair(MlfEnv *env, V *arg) {
    assert(!arg);
    assert(word((char *)env - 8,0) == (UINT64_C(1024) << 16 | 1));
    return pair(93,(V *)word(env,1),(V *)word(env,1024));
}

static V *defer_immediate(MlfEnv *env, V *arg) {
    assert(!arg);
    return thunk2(next_thunk,(V *)word(env,1),small(0));
}

__attribute__((noinline)) static void publish_pair(V *root) {
    V *result = force(root);
    assert(mlf_tag(result) == 93 && (uintptr_t)result == word(root,1));
    assert(mlf_peek(root) == result);
}

static void old_update(void) {
    V *root = mlf_thunk_new(young_pair,1024);
    for (int i = 0; i < 1024; i++) {
        V *entry = small(i);
        memcpy((char *)root + 16 + 8*i,&entry,8);
    }
    mlf_gc_collect();
    publish_pair(root);
    mlf_gc_collect();
    V *value = force(root);
    assert(mlf_field(value,0) == small(0) && mlf_field(value,1) == small(1023));

    /* Force a deferred callback result that looks in range but is tagged
     * as an immediate. It must never be interpreted as a nursery pointer. */
    V *immediate = (V *)(mlf_nursery_base | (uintptr_t)1);
    V *outer = mlf_thunk_new(defer_immediate,1024);
    for (int i = 0; i < 1024; i++)
        memcpy((char *)outer + 16 + 8*i,&immediate,8);
    mlf_gc_collect();
    assert(force(outer) == immediate);
    mlf_gc_collect();
    assert(mlf_peek(outer) == immediate && force(outer) == immediate);
}

static void lazy(void) {
    V *promise = thunk2(compute, small(20), small(22));
    V *value = pair(15, promise, small(-1));
    assert(mlf_field(force(value), 0) == promise && evaluations == 0);
    assert(force(promise) == small(42) && evaluations == 1);
    assert(force(promise) == small(42) && evaluations == 1);
    assert(mlf_force(promise) == small(42) && evaluations == 1);
    V *func = closure1(increment, small(3));
    assert(force_app(func, promise) == small(45));
    assert(force(application(func, small(5))) == small(8));
    V *alias = mlf_hole();
    mlf_fill(alias, application(func, small(9)));
    assert(force(alias) == small(12));
    assert(force(alias) == small(12) && mlf_peek(alias) == small(12));
    assert(force_app(closure(fixture_identity, NULL), promise) == small(42));
    V *plus = force_app(fixture_add(), small(18));
    assert(force_app(plus, small(7)) == small(25));
    MlfEnv *env = mlf_env_new(1);
    mlf_env_set(env, 0, small(13));
    V *deferred = thunk(produce, env);
    mlf_gc_collect();
    assert(mlf_tag(force(deferred)) == 17);
    mlf_gc_collect();
    assert(mlf_field(force(deferred), 0) == small(13));
    assert(evaluations == 2);
}

static void curried(V *entry, int64_t count) {
    V *result = entry;
    for (int64_t i = 1; i <= count; i++) {
        result = mlf_apply1(result, small(i));
        if (count >= 62 && (i == 31 || i >= 60)) mlf_gc_collect();
    }
    assert(result == small(count));
}

/* Retain a shared prefix across collections. No argument may be
 * evaluated while the chain is built or when the terminal is closed. */
static int demands;
static V *chain_thunk(MlfEnv *env, V *arg) {
    assert(!arg);
    demands++;
    return (V *)env;
}

static V *finish_wide_chain(MlfEnv *env, V *arg) {
    mlf_gc_collect();
    for (int i = 0; i < 259; ++i) {
        V *expected = i < 129 ? small(i) : small(i + (int64_t)(uintptr_t)arg);
        assert(mlf_force(mlf_env_get(env, i)) == expected);
    }
    return arg;
}

static void shared_chain(void) {
    static const struct { MlfCode terminal; uint64_t count; } layout = {finish_wide_chain, 259};
    V *prefix = chain(NULL, mlf_thunk(chain_thunk, (MlfEnv *)small(0)), 0, &layout);
    for (int i = 1; i < 129; ++i) {
        prefix = mlf_apply1(prefix, mlf_thunk(chain_thunk, (MlfEnv *)small(i)));
    }
    mlf_gc_collect();
    for (int j = 0; j < 2; ++j) {
        V *suffix = prefix, *last = small(j);
        int before = demands;
        for (int i = 129; i < 259; ++i) {
            V *item = small(i + (int64_t)(uintptr_t)last);
            suffix = mlf_apply1(suffix, mlf_thunk(chain_thunk, (MlfEnv *)item));
            if (i % 61 == 0) mlf_gc_collect();
        }
        assert(demands == before);
        assert(mlf_apply1(suffix, last) == last);
        assert(demands == 129 + 130 * (j + 1));
    }
}

static void chains(void) {
    static const struct { MlfCode terminal; uint64_t count; } layout = {finish_chain, 4};
    V *begin = chain(NULL, small(1), 0, &layout);
    assert(mlf_apply4(begin, small(2), small(3), small(4), small(5)) == small(5));
    V *direct = chain((MlfEnv *)small(1), small(2), -1, &layout);
    assert(mlf_apply3(direct, small(3), small(4), small(5)) == small(5));
}

extern int64_t shared_tag(V *) MLF_ASM("mlf.tag");
extern V *shared_field(V *,uint64_t) MLF_ASM("mlf.field");
extern int64_t fixture_tag(V *);
extern V *fixture_read(V *), *fixture_last(V *), *fixture_slot(V *), *fixture_case(V *);

static V *lazy_pair(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    return pair(77,small(9),small(11));
}

static void projections(void) {
    assert(shared_tag(mlf_constructor(INT64_C(1) << 59,0)) == (INT64_C(1) << 59));
    assert(shared_tag(fixture_wide()) == 111);
    assert(shared_field(fixture_wide(),255) == small(13));
    assert(shared_tag(thunk(lazy_pair,NULL)) == 77);
    assert(shared_field(thunk(lazy_pair,NULL),0) == small(9));
    V *nullable = pair(31,NULL,small(2));
    assert(shared_tag(nullable) == 31);
    assert(!shared_field(nullable,0) && shared_field(nullable,1) == small(2));
    assert(fixture_tag(mlf_constructor(19,0)) == 19);
    assert(fixture_case(mlf_constructor(19,0)) == small(11));
    assert(fixture_case(mlf_constructor(20,0)) == small(6));
    assert(fixture_tag(mlf_constructor(INT64_C(1) << 59,0)) == (INT64_C(1) << 59));
    assert(fixture_tag(unary((INT64_C(1) << 47)-1,small(2))) == (INT64_C(1) << 47)-1);
    assert(fixture_tag(fixture_wide()) == 111);
    assert(fixture_last(fixture_wide()) == small(13));
    assert(fixture_slot(fixture_wide()) == small(13));
    assert(fixture_tag(thunk(lazy_pair, NULL)) == 77);
    V *swapped = fixture_read(thunk(lazy_pair, NULL));
    assert(mlf_field(swapped,0) == small(11) && mlf_field(swapped,1) == small(9));
    V *large = wide(41, 255);
    for (int i = 0; i < 255; i++) {
        V *v = small(42 + i);
        memcpy((char *)large + 8*i, &v, 8);
    }
    assert(shared_field(large,254) == small(296));
    assert(fixture_case(large) == small(44));
    assert(fixture_slot(large) == small(44));
    V *flipped = fixture_read(large);
    assert(mlf_field(flipped,0) == small(43) && mlf_field(flipped,1) == small(42));
}

extern V *fixture_environment(V *, V *), *fixture_old_environment(V *, V *);
extern V *fixture_recursive_environment(V *, V *), *fixture_tail_environment(V *, V *);

V *fixture_lookup(MlfEnv *env, V *index) {
    return mlf_env_get(env, ((uintptr_t)index) >> 1);
}

__attribute__((noinline)) static V *large_environment(void) {
    /* The first young value should survive solely through the old
     * environment. Its final slot is deliberately an immediate. */
    return fixture_old_environment(unary(79, small(117)), small(1));
}

static void environments(void) {
    int before = text_calls;
    V *a = fixture_environment(thunk(suspended_text, NULL), small(51));
    assert(mlf_apply1(a, small(7)) == small(51));
    assert(text_calls == before);
    assert(mlf_apply1(a, small(10)) == fixture_text());
    assert(text_calls == before + 1);
    V *b = fixture_recursive_environment(small(6), small(7));
    for (int i = 0; i < 12; i++) {
        assert(mlf_apply1(b, small(i)) == small(6 + (i & 1)));
    }
    V *tail = fixture_tail_environment(small(3), small(55));
    assert(mlf_apply1(tail, small(10)) == small(55));
    V *c = large_environment();
    for (int i = 0; i < 150000; i++) {
        (void)pair(93, small(i), small(-i));
    }
    mlf_gc_collect();
    V *first = mlf_apply1(c, small(0));
    assert(mlf_tag(first) == 79 && mlf_field(first, 0) == small(117));
    for (int i = 1; i < 404; i++) {
        assert(mlf_apply1(c, small(i)) == small(i));
    }
}

typedef V *(*Binary)(V *, V *);
extern V *fixture_branch_10(V *, V *), *fixture_branch_11(V *, V *), *fixture_branch_128(V *, V *);
#define BINARY(n) \
    extern V *fixture_int_##n(V *, V *), *fixture_shared_##n(V *, V *), *fixture_lit_##n(V *, V *), *fixture_fold_##n(V *, V *);
BINARY(8) BINARY(9) BINARY(10) BINARY(11) BINARY(14)
BINARY(45) BINARY(108) BINARY(109) BINARY(128)
BINARY(15) BINARY(16) BINARY(110) BINARY(111) BINARY(112)
#undef BINARY

#define OP(n) {n, fixture_int_##n, fixture_shared_##n, fixture_lit_##n, fixture_fold_##n}
static const struct { int code; Binary both, shared, literal, folded; } integer_ops[] = {
    OP(8), OP(9), OP(10), OP(11), OP(14), OP(45), OP(108), OP(109), OP(128),
    OP(15), OP(16), OP(110), OP(111), OP(112)
};
#undef OP

static void check_result(int op, V *value, int64_t x, int64_t y) {
    uint64_t a = (uint64_t)x, b = (uint64_t)y, bits;
    switch (op) {
    case 8: bits = a + b; break;
    case 9: bits = a - b; break;
    case 14: bits = a * b; break;
    case 15: bits = (uint64_t)(x / y); break;
    case 16: bits = x == INT64_MIN && y == -1 ? 0 : (uint64_t)(x % y); break;
    case 110: bits = b >= 64 ? 0 : a << b; break;
    case 111: bits = b >= 64 ? (x < 0 ? UINT64_MAX : 0) : (uint64_t)(x >> b); break;
    case 112: bits = b >= 64 ? 0 : a >> b; break;
    case 45: bits = a & b; break;
    case 108: bits = a | b; break;
    case 109: bits = a ^ b; break;
    case 10: assert(mlf_truth(value) == (x == y)); return;
    case 11: assert(mlf_truth(value) == (x < y)); return;
    case 128: assert(mlf_truth(value) == (a < b)); return;
    default: assert(0); return;
    }
    int64_t expected;
    memcpy(&expected, &bits, sizeof expected);
    if (expected >= -(INT64_C(1) << 62) && expected < (INT64_C(1) << 62)) {
        assert((uintptr_t)value == (bits * 2 + 1));
    } else {
        assert(((uintptr_t)value & 15) == 8 && word(value,0) == bits);
        assert(mlf_truth(mlf_eq_int(value, mlf_box_int64(expected))));
    }
}

static int force_order;
static V *left_int(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    force_order = 10 * force_order + 1;
    return small(9);
}
static V *right_int(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    force_order = 10 * force_order + 2;
    return small(-7);
}

static V *right_count(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    force_order = 10 * force_order + 2;
    return small(7);
}

static void integers(void) {
    const int64_t bound = INT64_C(1) << 62;
    const int64_t values[] = {
        INT64_MIN, -bound-1, -bound, -bound+1, -3037000500, -2, -1, 0,
        1, 2, 31, 32, 61, 62, 63, 64, 65, 3037000500, bound-2, bound-1, bound, INT64_MAX
    };
    const size_t count = sizeof values / sizeof values[0];
    /* Use unsigned arithmetic to check wrapped products independently.
     * Both tagged and boxed arguments must produce the same tagged result. */
    for (size_t i = 0; i < count; i++) {
        for (size_t j = 0; j < count; j++) {
            V *x = mlf_box_int64(values[i]), *w = mlf_box_int64(values[j]);
            uint64_t a = (uint64_t)values[i], b = (uint64_t)values[j];
            uint64_t full = ((a * UINT64_C(1099511628211)) ^ b) & UINT64_C(0x3fffffffffffffff);
            uint64_t sparse = ((a * (uint64_t)-457) ^ b) & UINT64_C(0x10000000003);
            assert(fixture_masked(x, w) == small((int64_t)full));
            assert(fixture_masked_sparse(x, w) == small((int64_t)sparse));
            assert(fixture_masked_zero(x, w) == small(0));
        }
    }
    force_order = 0;
    V *first = thunk(left_int, NULL), *second = thunk(right_int, NULL);
    uint64_t mixed = ((9 * UINT64_C(1099511628211)) ^ (uint64_t)-7) & UINT64_C(0x3fffffffffffffff);
    assert(fixture_masked(first, second) == small((int64_t)mixed));
    assert(force_order == 12);
    /* Even an identically zero result must demand both inputs in order. */
    force_order = 0;
    assert(fixture_masked_zero(thunk(left_int, NULL), thunk(right_int, NULL)) == small(0));
    assert(force_order == 12);
    for (size_t k = 0; k < sizeof integer_ops / sizeof integer_ops[0]; k++) {
        int op = integer_ops[k].code;
        int shift = op >= 110 && op <= 112;
        int rhs = shift ? 1 : -1;
        check_result(op, integer_ops[k].folded(small(1),small(2)), bound-1, rhs);
        for (size_t i = 0; i < count; i++) {
            int64_t x = values[i];
            V *a = mlf_box_int64(x);
            if (op != 15 || x != INT64_MIN)
                check_result(op, integer_ops[k].literal(a,small(1)), x, rhs);
            for (size_t j = 0; j < count; j++) {
                int64_t y = values[j];
                if ((op == 15 || op == 16) && !y) continue;
                if (op == 15 && x == INT64_MIN && y == -1) continue;
                if (shift && y < 0) continue;
                V *b = mlf_box_int64(y);
                check_result(op, integer_ops[k].both(a,b), x, y);
                check_result(op, integer_ops[k].shared(a,b), x, y);
                if (op == 10) assert(fixture_branch_10(a,b) == small(x == y ? 11 : 9));
                if (op == 11) assert(fixture_branch_11(a,b) == small(x < y ? 11 : 9));
                if (op == 128) assert(fixture_branch_128(a,b) == small((uint64_t)x < (uint64_t)y ? 11 : 9));
            }
        }
        for (int shared = 0; shared < 2; shared++) {
            force_order = 0;
            V *left = thunk(left_int,NULL), *right = thunk(shift ? right_count : right_int,NULL);
            Binary call = shared ? integer_ops[k].shared : integer_ops[k].both;
            check_result(op, call(left,right), 9, shift ? 7 : -7);
            assert(force_order == 12);
        }
    }
}

/* Re-enter a compact BUSY cell through the selected force path.
 * The capture count is live until the callback finishes. */
static V *busy_again(MlfEnv *env, V *arg) {
    assert(env && !arg);
    V *owner = (V *)((char *)env - 8);
    assert(word(owner,0) == (UINT64_C(2) << 16 | 1));
    return (V *)word(env,1) == small(1) ? force(owner) : mlf_force(owner);
}

/* Run one invalid operation per subprocess, comparing stderr and
 * termination with the same C ABI call. */
static int nursery_is_enabled(void) {
    const char *env_nursery = getenv("MLF_NURSERY");
    const char *env_disable = getenv("MLF_NURSERY_DISABLE");
    return (env_nursery && strcmp(env_nursery, "1") == 0)
        || ((!env_nursery || strcmp(env_nursery, "0") != 0) &&
            (!env_disable || strcmp(env_disable, "1") != 0) && mlf_nursery_span != 0);
}

static void warm_nursery_for_spec_test(void) {
    /* Explicitly warm nursery (>= 64 B free, start granule <= 60 mod 64 so a
     * 64 B batch cannot straddle a bitmap word) before entering specialized
     * fixtures so any regression inlining Standard 41 LTryBump takes the fast
     * path instead of falling back on a cold NULL cursor. */
    (void)unary(90, small(0));
    for (int step = 0; step < 64; ++step) {
        if (mlf_nursery_fast.cursor != NULL && mlf_nursery_fast.block_start != NULL &&
            mlf_nursery_fast.limit > mlf_nursery_fast.cursor &&
            (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) >= 64u &&
            ((((size_t)(mlf_nursery_fast.cursor - mlf_nursery_fast.block_start) >> 4) & 63u) <= 60u)) {
            break;
        }
        (void)unary(90, small(step + 1));
    }
    assert(mlf_nursery_span > 0 && mlf_nursery_fast.cursor != NULL && mlf_nursery_fast.block_start != NULL);
    assert(mlf_nursery_fast.limit > mlf_nursery_fast.cursor);
    assert((size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) >= 64u);
    assert((((size_t)(mlf_nursery_fast.cursor - mlf_nursery_fast.block_start) >> 4) & 63u) <= 60u);
}

static void invalid(const char *name, int direct) {
    if (!strcmp(name,"st-null-first")) {
        if (direct) st_return(NULL); else mlf_prim1(66,NULL);
    } else if (!strcmp(name,"st-null-second")) {
        if (direct) st_new(small(1),NULL); else mlf_prim2(69,small(1),NULL);
    } else if (!strcmp(name,"st-null-third")) {
        if (direct) st_write(small(1),small(1),NULL); else mlf_prim3(71,small(1),small(1),NULL);
    } else if (!strcmp(name,"st-index")) {
        V *array = mlf_st_new_array(small(1),small(0));
        V *action = direct ? st_read(array,small(1)) : mlf_prim2(70,array,small(1));
        mlf_execute_st_lazy(action);
    } else if (!strcmp(name,"force-null")) {
        if (direct) force(NULL); else mlf_force(NULL);
    } else if (!strcmp(name,"force-hole")) {
        V *hole = mlf_hole();
        if (direct) force(hole); else mlf_force(hole);
    } else if (!strcmp(name,"force-busy")) {
        V *value = thunk2(busy_again,small(direct),small(0));
        if (direct) force(value); else mlf_force(value);
    } else if (!strcmp(name,"cyclic-update")) {
        V *hole = mlf_hole();
        V *value = thunk2(next_thunk,hole,small(0));
        mlf_fill(hole,value);
        if (direct) force(value); else mlf_force(value);
    } else if (!strcmp(name,"shared-div-zero")) {
        if (direct) fixture_shared_15(small(1),small(0)); else mlf_prim2(15,small(1),small(0));
    } else if (!strcmp(name,"shared-shift-negative")) {
        if (direct) fixture_shared_112(small(2),small(-1)); else mlf_prim2(112,small(2),small(-1));
    } else if (!strcmp(name,"null-thunk-code")) {
        if (direct) thunk2(NULL,small(1),small(2)); else mlf_thunk_new(NULL,2);
    } else if (!strcmp(name,"null-closure-code")) {
        if (direct) closure1(NULL,small(1)); else mlf_closure_new(NULL,1);
    } else if (!strcmp(name,"shared-partial")) {
        V *value = mlf_constructor(11,3);
        if (direct) shared_tag(value); else mlf_tag(value);
    } else if (!strcmp(name,"shared-uninitialized")) {
        V *value = wide(23,3);
        if (direct) shared_field(value,2); else mlf_field(value,2);
    } else if (!strcmp(name,"shared-index")) {
        V *value = pair(23,small(2),small(3));
        if (direct) shared_field(value,UINT64_MAX); else mlf_field(value,UINT64_MAX);
    } else if (!strcmp(name,"branch-type")) {
        V *a = mlf_boolean(0);
        if (direct) fixture_branch_11(a,a); else mlf_lt_int(a,a);
    } else if (!strncmp(name,"text-",5)) {
        V *s = mlf_string("abc",3);
        assert(mlf_string_length(s) == small(3));
        V *i = small(0);
        if (!strcmp(name,"text-negative")) i = small(-1);
        else if (!strcmp(name,"text-upper")) i = small(3);
        else if (!strcmp(name,"text-big")) i = mlf_box_int64(INT64_MAX);
        else if (!strcmp(name,"text-index-type")) i = mlf_boolean(1);
        else if (!strcmp(name,"text-type")) s = fixture_large();
        else if (!strcmp(name,"text-empty")) s = mlf_string("",0);
        else if (!strcmp(name,"text-invalid")) s = mlf_string("\xff",1);
        else assert(0);
        if (direct) text_code(s,i); else mlf_string_code_at(s,i);
    } else if (!strcmp(name,"bad-utf8")) {
        V *s = mlf_string("\xc0\x80",2);
        if (direct) text_utf(s); else mlf_string_utf8_length(s);
    } else if (!strcmp(name,"bad-unicode")) {
        V *s = mlf_string("\x80",1);
        if (direct) text_len(s); else mlf_string_length(s);
    } else if (!strcmp(name, "quot-zero")) {
        if (direct) fixture_int_15(small(1),small(0)); else mlf_prim2(15,small(1),small(0));
    } else if (!strcmp(name, "rem-zero")) {
        if (direct) fixture_int_16(small(1),small(0)); else mlf_prim2(16,small(1),small(0));
    } else if (!strcmp(name, "quot-overflow")) {
        V *a = mlf_box_int64(INT64_MIN);
        if (direct) fixture_lit_15(a,a); else mlf_prim2(15,a,small(-1));
    } else if (!strcmp(name, "negative-shift")) {
        if (direct) fixture_int_110(small(1),small(-1)); else mlf_prim2(110,small(1),small(-1));
    } else if (!strcmp(name, "int-type")) {
        V *a = mlf_boolean(1);
        if (direct) fixture_int_10(a,a); else mlf_eq_int(a,a);
    } else if (!strcmp(name, "null-tail")) {
        if (direct) fixture_tail_environment(small(3), NULL);
        else mlf_env_set(mlf_env_new(11), 10, NULL);
    } else if (!strcmp(name, "null-first") || !strcmp(name, "null-second")) {
        V *a = !strcmp(name, "null-first") ? NULL : small(5);
        V *b = !strcmp(name, "null-second") ? NULL : small(6);
        if (direct) fixture_environment(a,b);
        else {
            MlfEnv *env = mlf_env_new(12);
            mlf_env_set(env,0,a);
            mlf_env_set(env,1,b);
        }
    } else if (!strcmp(name, "partial")) {
        V *value = mlf_constructor(11,3);
        if (direct) fixture_tag(value); else mlf_tag(value);
    } else if (!strcmp(name, "uninitialized")) {
        V *value = wide(23,3);
        if (direct) fixture_slot(value); else mlf_field(value,2);
    } else if (!strcmp(name, "wrong-type")) {
        if (direct) fixture_tag(small(8)); else mlf_tag(small(8));
    } else if (!strcmp(name, "construct1-neg")) {
        if (direct) unary(-1, small(1)); else mlf_constructor1(-1, small(1));
    } else if (!strcmp(name, "construct1-high")) {
        if (direct) unary(INT64_C(1) << 47, small(1)); else mlf_constructor1(INT64_C(1) << 47, small(1));
    } else if (!strcmp(name, "construct2-neg")) {
        if (direct) pair(-1, small(1), small(2)); else mlf_constructor2(-1, small(1), small(2));
    } else if (!strcmp(name, "construct2-high")) {
        if (direct) pair(INT64_C(1) << 47, small(1), small(2)); else mlf_constructor2(INT64_C(1) << 47, small(1), small(2));
    } else if (!strcmp(name, "construct3-neg")) {
        if (direct) ctor3(-1, small(1), small(2), small(3)); else mlf_constructor_new(-1, 3);
    } else if (!strcmp(name, "construct3-high")) {
        if (direct) ctor3(INT64_C(1) << 47, small(1), small(2), small(3)); else mlf_constructor_new(INT64_C(1) << 47, 3);
    } else if (!strcmp(name, "construct7-neg")) {
        if (direct) ctor7(-1, small(1), small(2), small(3), small(4), small(5), small(6), small(7));
        else mlf_constructor_new(-1, 7);
    } else if (!strcmp(name, "construct7-high")) {
        if (direct) ctor7(INT64_C(1) << 47, small(1), small(2), small(3), small(4), small(5), small(6), small(7));
        else mlf_constructor_new(INT64_C(1) << 47, 7);
    } else if (!strcmp(name, "inline-thunk-null")) {
        if (direct) thunk(NULL, NULL); else mlf_thunk(NULL, NULL);
    } else if (!strcmp(name, "inline-closure-null")) {
        if (direct) closure(NULL, NULL); else mlf_closure(NULL, NULL);
    } else if (!strcmp(name, "multi-null-code")) {
        static const MlfMultiDesc good = {2, {.enter2 = fixture_sum}};
        if (direct) closure_multi(NULL, NULL, &good); else mlf_closure_multi(NULL, NULL, &good);
    } else if (!strcmp(name, "multi-null-desc")) {
        if (direct) closure_multi(fixture_identity, NULL, NULL); else mlf_closure_multi(fixture_identity, NULL, NULL);
    } else if (!strcmp(name, "multi-bad-arity0")) {
        static const MlfMultiDesc bad = {0, {.enter2 = fixture_sum}};
        if (direct) closure_multi(fixture_identity, NULL, &bad); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "multi-bad-arity1")) {
        static const MlfMultiDesc bad = {1, {.enter2 = fixture_sum}};
        if (direct) closure_multi(fixture_identity, NULL, &bad); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "multi-bad-arity5")) {
        static const MlfMultiDesc bad = {5, {.enter2 = fixture_sum}};
        if (direct) closure_multi(fixture_identity, NULL, &bad); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "multi-null-enter")) {
        static const MlfMultiDesc bad = {2, {.enter2 = NULL}};
        if (direct) closure_multi(fixture_identity, NULL, &bad); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "spec-multi-bad-arity1")) {
        static const MlfMultiDesc bad = {1, {.enter2 = fixture_sum}};
        warm_nursery_for_spec_test();
        if (direct) fixture_bad_desc_arity1(small(1), small(2)); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "spec-multi-null-enter")) {
        static const MlfMultiDesc bad = {2, {.enter2 = NULL}};
        warm_nursery_for_spec_test();
        if (direct) fixture_bad_desc_null_enter(small(1), small(2)); else mlf_closure_multi(fixture_identity, NULL, &bad);
    } else if (!strcmp(name, "apply1-nonfn")) {
        if (direct) apply1(small(5), small(1)); else mlf_apply1(small(5), small(1));
    } else if (!strcmp(name, "apply2-nonfn")) {
        if (direct) apply2(small(5), small(1), small(2)); else mlf_apply2(small(5), small(1), small(2));
    } else if (!strcmp(name, "apply2-corrupt-env-hi")) {
        V *s = mlf_string("abc", 3);
        V *prim = mlf_primitive(50);
        MlfEnv *empty = mlf_env_new(0);
        size_t count = 0;
        memcpy(&count, empty, sizeof count);
        count ^= (size_t)1u << 32;
        memcpy(empty, &count, sizeof count);
        if (direct) apply2(prim, s, s); else mlf_apply2(prim, s, s);
    } else if (!strcmp(name, "apply2-wrong-magic-word")) {
        /* Exact buggy decimal constant from earlier memo draft (0xC54E54E35F8E0000):
         * must be rejected by mlf.apply.2 and abort identically to C under VERIFY>=1. */
        V *s = mlf_string("abc", 3);
        V *prim = mlf_primitive(50);
        MlfEnv *empty = mlf_env_new(0);
        uint64_t bad = UINT64_C(0xC54E54E35F8E0000);
        memcpy(empty, &bad, sizeof bad);
        if (direct) apply2(prim, s, s); else mlf_apply2(prim, s, s);
    } else if (!strcmp(name, "apply2-corrupt-env-lo")) {
        V *s = mlf_string("abc", 3);
        V *prim = mlf_primitive(50);
        MlfEnv *empty = mlf_env_new(0);
        size_t count = 0;
        memcpy(&count, empty, sizeof count);
        /* Set low 32 bits to 2 (>= arity) while preserving valid high tag so C
         * fails cleanly with "primitive arity mismatch" before reading slots[0]. */
        count = (count & ~((size_t)UINT32_MAX)) | (size_t)2u;
        memcpy(empty, &count, sizeof count);
        if (direct) apply2(prim, s, s); else mlf_apply2(prim, s, s);
    } else if (!strcmp(name, "apply2-diff-addr-bad-lo")) {
        /* Same high magic header at a different env address with count=2: must
         * fall back to C and fail cleanly with "primitive arity mismatch". */
        V *s = mlf_string("abc", 3);
        struct __attribute__((aligned(16))) {
            uint64_t count;
        } alt_env = { (UINT64_C(0xC54E5601) << 32) | 2u };
        struct __attribute__((aligned(16))) {
            uint64_t hdr;
            uint64_t code;
            void *env;
            uint64_t pad;
        } fake_prim = { 10u, 50u, &alt_env, 0u };
        V *p = (V *)((char *)&fake_prim + 8);
        if (direct) apply2(p, s, s); else mlf_apply2(p, s, s);
    } else if (!strcmp(name, "eqstr-same-nonstring")) {
        if (direct) eq_string(small(7), small(7)); else mlf_prim2(12, small(7), small(7));
    } else if (!strcmp(name, "cmpstr-same-nonstring")) {
        if (direct) cmp_string(small(7), small(7)); else mlf_prim2(50, small(7), small(7));
    } else if (!strcmp(name, "eqstr-same-boxed-nonstring")) {
        V *one = fixture_one();
        if (direct) eq_string(one, one); else mlf_prim2(12, one, one);
    } else if (!strcmp(name, "cmpstr-same-boxed-nonstring")) {
        V *one = fixture_one();
        if (direct) cmp_string(one, one); else mlf_prim2(50, one, one);
    } else if (!strcmp(name, "eqstr-left-err")) {
        V *r = thunk(busy_again, NULL);
        if (direct) eq_string(small(7), r); else mlf_prim2(12, small(7), r);
    } else if (!strcmp(name, "cmpstr-left-err")) {
        V *r = thunk(busy_again, NULL);
        if (direct) cmp_string(small(7), r); else mlf_prim2(50, small(7), r);
    } else if (!strcmp(name, "small-rem-zero")) {
        V *s = mlf_string("abc", 3);
        if (direct) fixture_small_rem_zero(s, small(0)); else mlf_prim2(16, small('a'), small(0));
    } else if (!strcmp(name, "small-char-neg")) {
        V *a = mlf_string("a", 1), *b = mlf_string("b", 1);
        if (direct) fixture_small_char_check(a, b); else mlf_prim1(98, small(-1));
    } else if (!strcmp(name, "small-str-neg")) {
        V *s = mlf_string("xyz", 3), *a = mlf_string("a", 1), *b = mlf_string("b", 1);
        if (direct) fixture_small_str_code(s, a, b); else mlf_string_code_at(s, small(-1));
    } else if (!strcmp(name, "small-str-oob")) {
        V *s = mlf_string("x", 1), *a = mlf_string("b", 1), *b = mlf_string("a", 1);
        if (direct) fixture_small_str_code(s, a, b); else mlf_string_code_at(s, small(1));
    } else if (!strcmp(name, "small-eq-same-bool")) {
        V *b = mlf_boolean(1);
        if (direct) fixture_small_eq_same_unknown(b); else mlf_eq_int(b, b);
    } else if (!strcmp(name, "unbox-raw-false")) {
        V *b = mlf_boolean(0);
        if (direct) (void)unbox_int64(b); else (void)mlf_add_int(b, small(1));
    } else if (!strcmp(name, "unbox-raw-true")) {
        V *b = mlf_boolean(1);
        if (direct) (void)unbox_int64(b); else (void)mlf_add_int(b, small(1));
    } else if (!strcmp(name, "unbox-raw-ctor")) {
        V *u = mlf_constructor(1, 0);
        if (direct) (void)unbox_int64(u); else (void)mlf_add_int(u, small(1));
    } else if (!strcmp(name, "unbox-raw-null")) {
        if (direct) (void)unbox_int64(NULL); else (void)mlf_add_int(NULL, small(1));
    } else if (!strcmp(name, "unbox-raw-string")) {
        V *s = mlf_string("abc", 3);
        if (direct) (void)unbox_int64(s); else (void)mlf_add_int(s, small(1));
    } else if (!strcmp(name, "unbox-raw-thunk-bool")) {
        V *t = thunk(thunk_true, NULL);
        if (direct) (void)unbox_int64(t); else (void)mlf_add_int(t, small(1));
    } else if (!strcmp(name, "unbox-spec-false")) {
        V *b = mlf_boolean(0);
        if (direct) (void)fixture_unbox_int64_spec(b); else (void)mlf_add_int(b, small(1));
    } else if (!strcmp(name, "unbox-spec-true")) {
        V *b = mlf_boolean(1);
        if (direct) (void)fixture_unbox_int64_spec(b); else (void)mlf_add_int(b, small(1));
    } else if (!strcmp(name, "unbox-spec-ctor")) {
        V *u = mlf_constructor(1, 0);
        if (direct) (void)fixture_unbox_int64_spec(u); else (void)mlf_add_int(u, small(1));
    } else if (!strcmp(name, "unbox-spec-null")) {
        if (direct) (void)fixture_unbox_int64_spec(NULL); else (void)mlf_add_int(NULL, small(1));
    } else if (!strcmp(name, "masked-left-error")) {
        /* The type error on the left must precede any force of this thunk. */
        V *x = mlf_boolean(0), *w = thunk(busy_again, NULL);
        if (direct) fixture_masked(x, w); else mlf_prim2(14, x, small(INT64_C(1099511628211)));
    } else if (!strcmp(name, "masked-right-error")) {
        V *x = small(1), *w = mlf_boolean(0);
        if (direct) fixture_masked(x, w); else mlf_prim2(109, small(INT64_C(1099511628211)), w);
    } else if (!strcmp(name, "unary-char-neg")) {
        if (direct) fixture_unary_98(small(-1)); else mlf_prim1(98, small(-1));
    } else if (!strcmp(name, "unary-char-high")) {
        if (direct) fixture_unary_98(small(0x110000)); else mlf_prim1(98, small(0x110000));
    } else if (!strcmp(name, "unary-char-type")) {
        if (direct) fixture_unary_97(mlf_boolean(0)); else mlf_prim1(97, mlf_boolean(0));
    } else if (!strcmp(name, "unary-clz-type")) {
        V *s = mlf_string("bad", 3);
        if (direct) fixture_unary_113(s); else mlf_prim1(113, s);
    } else if (!strcmp(name, "shared-unary-char-neg")) {
        if (direct) fixture_unary_shared_98(small(-1)); else mlf_prim1(98, small(-1));
    } else if (!strcmp(name, "shared-unary-char-high")) {
        if (direct) fixture_unary_shared_98(small(0x110000)); else mlf_prim1(98, small(0x110000));
    } else if (!strcmp(name, "shared-unary-clz-type")) {
        V *s = mlf_string("bad", 3);
        if (direct) fixture_unary_shared_113(s); else mlf_prim1(113, s);
    } else if (!strcmp(name, "shift-false-rhs")) {
        V *sb = mlf_box_int64(INT64_MIN);
        if (direct) fixture_int_112(sb, mlf_boolean(0)); else mlf_prim2(112, sb, mlf_boolean(0));
    } else if (!strcmp(name, "shared-shift-false-rhs")) {
        V *sb = mlf_box_int64(INT64_MIN);
        if (direct) fixture_shared_112(sb, mlf_boolean(0)); else mlf_prim2(112, sb, mlf_boolean(0));
    } else if (!strcmp(name, "spec-str-neg")) {
        V *s = mlf_string("abc", 3);
        if (direct) fixture_str_code_reg(s, small(-1)); else mlf_string_code_at(s, small(-1));
    } else if (!strcmp(name, "spec-str-oob")) {
        V *s = mlf_string("abc", 3);
        if (direct) fixture_str_code_reg(s, small(3)); else mlf_string_code_at(s, small(3));
    } else if (!strcmp(name, "spec-str-utf8-oob")) {
        V *s = mlf_string("a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x98\x80", 10);
        if (direct) fixture_str_code_reg(s, small(4)); else mlf_string_code_at(s, small(4));
    } else if (!strcmp(name, "spec-str-imm-oob")) {
        V *s = mlf_string("ab", 2);
        if (direct) fixture_str_code_imm2(s); else mlf_string_code_at(s, small(2));
    } else if (!strcmp(name, "spec-str-bad-ix")) {
        V *s = mlf_string("abc", 3);
        if (direct) fixture_str_code_reg(s, mlf_boolean(1)); else mlf_string_code_at(s, mlf_boolean(1));
    } else if (!strcmp(name, "spec-str-bad-str")) {
        if (direct) fixture_str_code_reg(small(7), small(0)); else mlf_string_code_at(small(7), small(0));
    } else if (!strcmp(name, "bounds")) {
        V *value = pair(91,small(1),small(2));
        if (direct) fixture_slot(value); else mlf_field(value,2);
    } else {
        fprintf(stderr, "unknown invalid test case: %s\n", name);
        abort();
    }
}

static V *deferred_sum2(MlfEnv *env, V *a, V *b) {
    (void)env;
    return thunk2(compute, a, b);
}

static V *gc_then_inner(MlfEnv *env, V *arg) {
    (void)env;
    return mlf_add_int((V *)word(env, 1), mlf_field(arg, 0));
}

static V *gc_first_stage(MlfEnv *env, V *a0) {
    (void)env;
    for (int i = 0; i < 4000; ++i) (void)pair(95, small(i), small(-i));
    mlf_gc_collect();
    return closure1(gc_then_inner, a0);
}

static V *gc_first_stage_compact(MlfEnv *env, V *a0) {
    V *cap = (V *)word(env, 1);
    for (int i = 0; i < 4000; ++i) (void)pair(95, small(i), small(-i));
    mlf_gc_collect();
    return closure1(gc_then_inner, mlf_add_int(cap, a0));
}

static V *multi2_env_enter(MlfEnv *env, V *a0, V *a1) {
    return mlf_add_int(mlf_add_int(mlf_env_get(env, 0), a0), a1);
}

static V *multi3_gc_step0(MlfEnv *env, V *a0) {
    (void)env;
    for (int i = 0; i < 4000; ++i) (void)pair(96, small(i), small(-i));
    mlf_gc_collect();
    return closure1(gc_then_inner, a0);
}

static V *multi3_step2(MlfEnv *env, V *a2) {
    V *a0 = mlf_env_get(env, 0);
    V *a1 = mlf_env_get(env, 1);
    return mlf_add_int(mlf_add_int(a0, a1), a2);
}

static V *multi3_step1(MlfEnv *env, V *a1) {
    MlfEnv *next = mlf_env_new(2);
    mlf_env_set(next, 0, mlf_env_get(env, 0));
    mlf_env_set(next, 1, a1);
    return closure(multi3_step2, next);
}

static V *multi3_step0(MlfEnv *env, V *a0) {
    (void)env;
    MlfEnv *next = mlf_env_new(1);
    mlf_env_set(next, 0, a0);
    return closure(multi3_step1, next);
}

static V *multi3_enter(MlfEnv *env, V *a0, V *a1, V *a2) {
    (void)env;
    return mlf_add_int(mlf_add_int(a0, a1), a2);
}

static V *defer_fn_inc(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    return closure1(increment, small(5));
}

static V *defer_fn_multi(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    return fixture_multi();
}

static V *return_deferred(MlfEnv *env, V *arg) {
    (void)env;
    return thunk2(compute, arg, small(10));
}

static void apply_fast_tests(void) {
    /* mlf.apply.1: compact CLOSURE, standard CLOSURE, CLOSURE_MULTI, deferred fn,
     * deferred callback return, PRIMITIVE, and CONSTRUCTOR. */
    V *inc5 = closure1(increment, small(5));
    assert(apply1(inc5, small(7)) == small(12));
    assert(apply1(closure(fixture_identity, NULL), small(33)) == small(33));
    assert(apply1(fixture_multi(), small(17)) == small(17));
    assert(apply1(thunk(defer_fn_inc, NULL), small(9)) == small(14));
    V *forced_res = apply1(closure(return_deferred, NULL), small(32));
    assert(forced_res == small(42));
    assert(apply1(apply1(fixture_add(), small(10)), small(32)) == small(42));
    V *ctor_res = apply1(apply1(mlf_constructor(99, 2), small(1)), small(2));
    assert(mlf_tag(ctor_res) == 99 && mlf_field(ctor_res, 0) == small(1) && mlf_field(ctor_res, 1) == small(2));

    /* mlf.apply.2: CLOSURE_MULTI arity 2 (direct + deferred return), arity 3 (under-applied),
     * curried CLOSURE with GC inside first callback keeping a1 live as LGc root,
     * PRIMITIVE 50/10/12 + other binary + partial have>0, CONSTRUCTOR, deferred operands. */
    assert(apply2(fixture_multi(), small(17), small(4)) == small(21));
    static const MlfMultiDesc deferred_desc = {2, {.enter2 = deferred_sum2}};
    V *def_multi = mlf_closure_multi(fixture_identity, NULL, &deferred_desc);
    assert(apply2(def_multi, small(19), small(23)) == small(42));
    static const MlfMultiDesc desc3 = {3, {.enter3 = multi3_enter}};
    V *m3 = mlf_closure_multi(multi3_step0, NULL, &desc3);
    V *m3_partial = apply2(m3, small(10), small(20));
    assert(apply1(m3_partial, small(12)) == small(42));

    /* GC inside first callback while a1 is a fresh young unary cell:
     * exercises standard CLOSURE (fn-6 == 0), compact CLOSURE (fn-6 != 0),
     * and CLOSURE_MULTI arity > 2, plus CLOSURE_MULTI arity 2 with non-null env. */
    V *curried_gc = closure(gc_first_stage, NULL);
    V *compact_gc = closure1(gc_first_stage_compact, small(5));
    static const MlfMultiDesc desc3_gc = {3, {.enter3 = multi3_enter}};
    V *multi3_gc = mlf_closure_multi(multi3_gc_step0, NULL, &desc3_gc);
    for (int i = 0; i < 6; ++i) {
        V *young_a1 = unary(88, small(100 + i));
        assert(apply2(curried_gc, small(23), young_a1) == small(123 + i));
        V *young_a2 = unary(89, small(200 + i));
        assert(apply2(compact_gc, small(17), young_a2) == small(222 + i));
        V *young_a3 = unary(90, small(300 + i));
        assert(apply2(multi3_gc, small(11), young_a3) == small(311 + i));
    }
    MlfEnv *m2_env = mlf_env_new(1);
    mlf_env_set(m2_env, 0, small(100));
    static const MlfMultiDesc desc2_env = {2, {.enter2 = multi2_env_enter}};
    V *m2_with_env = mlf_closure_multi(fixture_identity, m2_env, &desc2_env);
    assert(apply2(m2_with_env, small(19), small(23)) == small(142));

    /* Same-header different-address standalone empty env on PRIMITIVE(50):
     * pointer inequality falls back to C mlf_apply2 and still computes exact result. */
    {
        struct __attribute__((aligned(16))) {
            uint64_t count;
        } alt_env = { UINT64_C(0xC54E5601) << 32 };
        struct __attribute__((aligned(16))) {
            uint64_t hdr;
            uint64_t code;
            void *env;
            uint64_t pad;
        } alt_prim = { 10u, 50u, &alt_env, 0u };
        V *ap = (V *)((char *)&alt_prim + 8);
        V *x = mlf_string("alpha", 5), *y = mlf_string("beta", 4);
        assert(apply2(ap, x, y) == small(-1) && apply2(ap, y, x) == small(1) && apply2(ap, x, x) == small(0));
    }

    /* Hot binary primitives (50=compare.string, 10=eq.int, 12=eq.string) vs C oracle. */
    V *p_cmp = mlf_primitive(50), *p_eqi = mlf_primitive(10), *p_eqs = mlf_primitive(12);
    V *sa = mlf_string("alpha", 5), *sb = mlf_string("beta", 4);
    assert(apply2(p_cmp, sa, sb) == mlf_apply2(p_cmp, sa, sb));
    assert(apply2(p_cmp, sa, sa) == small(0));
    assert(apply2(p_eqs, sa, sa) == mlf_apply2(p_eqs, sa, sa));
    assert(apply2(p_eqs, sa, sb) == mlf_apply2(p_eqs, sa, sb));
    assert(apply2(p_eqi, small(7), small(7)) == mlf_apply2(p_eqi, small(7), small(7)));
    assert(apply2(p_eqi, fixture_large(), mlf_box_int64(INT64_MAX)) == mlf_apply2(p_eqi, fixture_large(), mlf_box_int64(INT64_MAX)));
    assert(apply2(fixture_add(), small(18), small(24)) == small(42));

    /* Partial 3-arg primitive (have == 1, non-empty env) takes slow fallback. */
    V *st_arr = mlf_execute_st_lazy(st_new(small(2), small(0)));
    V *partial_write = apply1(mlf_primitive(71), st_arr);
    V *w_act = apply2(partial_write, small(1), small(99));
    assert(mlf_tag(mlf_execute_st_lazy(w_act)) == 1);
    assert(mlf_execute_st_lazy(st_read(st_arr, small(1))) == small(99));

    /* Constructor and deferred function/arguments through apply2. */
    V *c2 = apply2(mlf_constructor(77, 2), small(8), small(9));
    assert(mlf_tag(c2) == 77 && mlf_field(c2, 0) == small(8) && mlf_field(c2, 1) == small(9));
    V *da = thunk2(compute, small(10), small(11));
    V *db = thunk2(compute, small(20), small(1));
    assert(apply2(thunk(defer_fn_multi, NULL), da, db) == small(42));
}

static void construct_fixed_tests(void) {
    /* Max valid 47-bit identity and zero identity, plus NULL fields. */
    const int64_t max_id = (INT64_C(1) << 47) - 1;
    V *u0 = unary(0, small(11));
    V *um = unary(max_id, NULL);
    V *p0 = pair(0, NULL, small(22));
    V *pm = pair(max_id, small(33), NULL);
    assert(mlf_tag(u0) == 0 && mlf_field(u0, 0) == small(11));
    assert(mlf_tag(um) == max_id && mlf_field(um, 0) == NULL);
    assert(mlf_tag(p0) == 0 && mlf_field(p0, 0) == NULL && mlf_field(p0, 1) == small(22));
    assert(mlf_tag(pm) == max_id && mlf_field(pm, 0) == small(33) && mlf_field(pm, 1) == NULL);
    /* Binary cell +24 padding word must be zero even under VERIFY poison. */
    assert(word((char *)p0 - 8, 3) == 0 && word((char *)pm - 8, 3) == 0);

    /* Cross nursery block boundaries, bit-63 word boundary, exact-to-end (16B/32B),
     * and 1-granule-short (16B left for pair) when nursery is enabled. */
    int nursery_active = (mlf_nursery_fast.cursor != NULL && mlf_nursery_fast.limit > mlf_nursery_fast.cursor);
    size_t block_bytes = nursery_active ? (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.block_start) : 0u;
    int hit_bit63 = 0, hit_bit63_pair = 0, hit_rem16 = 0, hit_full = 0;
    for (int i = 0; i < 6000; ++i) {
        V *a = unary(43, small(i));
        V *b = pair(44, a, small(-i));
        assert(word((char *)b - 8, 3) == 0);
        assert(mlf_tag(a) == 43 && mlf_field(a, 0) == small(i));
        assert(mlf_tag(b) == 44 && mlf_field(b, 0) == a && mlf_field(b, 1) == small(-i));
    }
    if (nursery_active) {
        /* Deterministically walk with 16B unary until granule 63 (mod 64) to exercise
         * bit-63 word-boundary start_bits update (32B pair on >=2KiB blocks, 16B unary on 1KiB). */
        for (int step = 0; step < 512 && !hit_bit63; ++step) {
            if (mlf_nursery_fast.cursor != NULL &&
                mlf_nursery_fast.limit > mlf_nursery_fast.cursor &&
                (((size_t)(mlf_nursery_fast.cursor - mlf_nursery_fast.block_start) >> 4) & 63u) == 63u) {
                size_t rem = (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor);
                if (rem >= 32u) {
                    hit_bit63 = 1;
                    hit_bit63_pair = 1;
                    V *bp = pair(44, small(63), small(64));
                    assert(mlf_tag(bp) == 44 && mlf_field(bp, 0) == small(63) && mlf_field(bp, 1) == small(64));
                    assert(word((char *)bp - 8, 3) == 0);
                } else if (rem == 16u) {
                    hit_bit63 = 1;
                    V *bu = unary(43, small(63));
                    assert(mlf_tag(bu) == 43 && mlf_field(bu, 0) == small(63));
                }
                break;
            }
            V *u = unary(45, small(step));
            assert(mlf_tag(u) == 45);
        }
        /* Ensure active block has >= 16B before walking down to exactly 16B remaining. */
        if (mlf_nursery_fast.cursor == NULL ||
            (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < 16u) {
            V *open_u = unary(45, small(0));
            assert(mlf_tag(open_u) == 45);
        }
        /* Advance with unary (16B) until exactly 16B remain: test 1-granule-short pair. */
        while (mlf_nursery_fast.cursor != NULL &&
               (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) > 16u) {
            V *u = unary(45, small(1));
            assert(mlf_tag(u) == 45);
        }
        if (mlf_nursery_fast.cursor != NULL &&
            (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) == 16u) {
            hit_rem16 = 1;
            V *short_pair = pair(46, small(7), small(8));
            assert(mlf_tag(short_pair) == 46 && mlf_field(short_pair, 0) == small(7) && mlf_field(short_pair, 1) == small(8));
            assert(word((char *)short_pair - 8, 3) == 0);
        }
        /* Advance to exact-to-end (0B remaining, non-zero cursor == limit). */
        while (mlf_nursery_fast.cursor != NULL &&
               (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) >= 16u) {
            V *u = unary(47, small(2));
            assert(mlf_tag(u) == 47);
        }
        if (mlf_nursery_fast.cursor != NULL && mlf_nursery_fast.cursor == mlf_nursery_fast.limit) {
            hit_full = 1;
            V *full_u = unary(48, small(9));
            V *full_p = pair(49, full_u, small(10));
            assert(mlf_tag(full_u) == 48 && mlf_field(full_u, 0) == small(9));
            assert(mlf_tag(full_p) == 49 && mlf_field(full_p, 0) == full_u && mlf_field(full_p, 1) == small(10));
            assert(word((char *)full_p - 8, 3) == 0);
        }
        assert(hit_bit63);
        assert(hit_rem16);
        assert(hit_full);
        if (block_bytes >= 2048u) assert(hit_bit63_pair);
    }
    mlf_gc_collect();
    assert(mlf_tag(u0) == 0 && mlf_field(u0, 0) == small(11));
    assert(mlf_tag(pm) == max_id && mlf_field(pm, 0) == small(33));
}

static int in_nursery_ptr(const V *v) {
    if (!v || mlf_nursery_span == 0) return 0;
    uintptr_t a = (uintptr_t)v;
    return (a - mlf_nursery_base) < mlf_nursery_span;
}

__attribute__((noinline)) static void scrub_stack_frame(void) {
    volatile unsigned char wipe[16384];
    for (size_t i = 0; i < sizeof wipe; ++i) wipe[i] = 0;
}

/* Allocate a 3..7-field constructor via mlf.construct.w with fresh young nursery
 * fields while 100% of nursery blocks are pinned on this stack frame so
 * mlf_constructor_new MUST land in OldGen (FRESH_OLD_CONSTRUCTOR_PACKED). */
__attribute__((noinline)) static V *build_oldgen_ctor_via_helper(int width, int64_t tag, int base_val) {
    V * volatile pins[1100];
    for (size_t i = 0; i < 1100; ++i) pins[i] = NULL;
    V *f[7];
    for (int j = 0; j < width; ++j) {
        f[j] = unary(120 + j, small(base_val + j));
        assert(in_nursery_ptr(f[j]));
    }
    size_t pinned_n = 0;
    for (size_t i = 0; i < 1100; ++i) {
        V *pin = unary(139, small((int64_t)i));
        if (!in_nursery_ptr(pin)) break;
        pins[pinned_n++] = pin;
        char *cur_blk = mlf_nursery_fast.block_start;
        if (!cur_blk) break;
        for (int pad = 0; pad < 256 && mlf_nursery_fast.block_start == cur_blk; ++pad) {
            (void)pair(138, small(pad), small((int64_t)i));
        }
        if (!mlf_nursery_fast.block_start) break;
    }
    mlf_nursery_collect_for_test();
    assert(mlf_nursery_fast.cursor == NULL && mlf_nursery_fast.limit == NULL);
    for (int j = 0; j < width; ++j) assert(in_nursery_ptr(f[j]));
    V *obj = NULL;
    switch (width) {
    case 3: obj = ctor3(tag, f[0], f[1], f[2]); break;
    case 4: obj = ctor4(tag, f[0], f[1], f[2], f[3]); break;
    case 5: obj = ctor5(tag, f[0], f[1], f[2], f[3], f[4]); break;
    case 6: obj = ctor6(tag, f[0], f[1], f[2], f[3], f[4], f[5]); break;
    case 7: obj = ctor7(tag, f[0], f[1], f[2], f[3], f[4], f[5], f[6]); break;
    default: assert(0);
    }
    assert(!in_nursery_ptr(obj));
    for (size_t i = 0; i < pinned_n; ++i) pins[i] = NULL;
    return obj;
}

static void construct_wide_and_standard_tests(void) {
    const int64_t max_id = (INT64_C(1) << 47) - 1;
    V *c3 = ctor3(0, small(1), small(2), small(3));
    V *c4 = ctor4(max_id, small(10), small(20), small(30), small(40));
    V *c5 = ctor5(55, small(1), small(2), small(3), small(4), small(5));
    V *c6 = ctor6(66, small(1), small(2), small(3), small(4), small(5), small(6));
    V *c7 = ctor7(max_id, small(1), small(2), small(3), small(4), small(5), small(6), small(7));
    assert(mlf_tag(c3) == 0 && mlf_field(c3, 0) == small(1) && mlf_field(c3, 2) == small(3));
    assert(mlf_tag(c4) == max_id && mlf_field(c4, 3) == small(40));
    assert(word((char *)c4 - 8, 5) == 0); /* +40 D13 tail pad */
    assert(mlf_tag(c5) == 55 && mlf_field(c5, 4) == small(5));
    assert(mlf_tag(c6) == 66 && mlf_field(c6, 5) == small(6));
    assert(word((char *)c6 - 8, 7) == 0); /* +56 D13 tail pad */
    assert(mlf_tag(c7) == max_id && mlf_field(c7, 6) == small(7));

    /* Standard 32-byte native bump helpers: layout, handle tag, D13 +24 zeroing. */
    V *th = thunk(fixture_identity, NULL);
    V *cl = closure(fixture_identity, NULL);
    V *ap = application(cl, small(42));
    static const MlfMultiDesc d2 = {2, {.enter2 = fixture_sum}};
    static const MlfMultiDesc d3 = {3, {.enter3 = multi3_enter}};
    V *cm2 = closure_multi(fixture_identity, NULL, &d2);
    V *cm3 = closure_multi(multi3_step0, NULL, &d3);
    assert(((uintptr_t)th & 15u) == 0u && word(th, 3) == 0u);
    assert(((uintptr_t)cl & 15u) == 8u && word((char *)cl - 8, 3) == 0u);
    assert(((uintptr_t)ap & 15u) == 0u && word(ap, 3) == 0u);
    assert(force(ap) == small(42));
    assert(((uintptr_t)cm2 & 15u) == 8u && word((char *)cm2 - 8, 3) == (uintptr_t)&d2);
    assert(apply2(cm2, small(19), small(23)) == small(42));
    assert(((uintptr_t)cm3 & 15u) == 8u && word((char *)cm3 - 8, 3) == (uintptr_t)&d3);
    assert(apply1(apply2(cm3, small(10), small(20)), small(12)) == small(42));

    /* Batched 3..7-field constructors (fixture_construct_batch) across nursery refills. */
    for (int i = 0; i < 4000; ++i) {
        V *b = fixture_construct_batch(small(i), small(-i));
        assert(mlf_tag(b) == 67 && mlf_field(b, 5) == small(i) && mlf_field(b, 4) == small(-i));
        V *b6 = mlf_field(b, 0);
        assert(mlf_tag(b6) == 66 && word((char *)b6 - 8, 7) == 0);
        V *b4 = mlf_field(mlf_field(b6, 0), 0);
        assert(mlf_tag(b4) == 64 && word((char *)b4 - 8, 5) == 0);
    }

    /* Boundary stress & OldGen 3..7 proof whenever nursery is enabled (never
     * silently skip when a preceding loop leaves cursor == NULL or cursor == limit). */
    if (!nursery_is_enabled()) {
        assert(mlf_nursery_span == 0);
    } else {
        assert(mlf_nursery_span > 0);
        if (mlf_nursery_fast.cursor == NULL || mlf_nursery_fast.cursor >= mlf_nursery_fast.limit) {
            (void)unary(90, small(0));
        }
        assert(mlf_nursery_fast.cursor != NULL && mlf_nursery_fast.limit > mlf_nursery_fast.cursor);
        int hit_rem16 = 0, hit_rem32 = 0, hit_rem48 = 0, hit_exact32 = 0, hit_exact48 = 0, hit_exact64 = 0;
        for (int round = 0; round < 6; ++round) {
            if (mlf_nursery_fast.cursor == NULL ||
                (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) < 64u) {
                (void)ctor7(90, small(1), small(2), small(3), small(4), small(5), small(6), small(7));
            }
            size_t target_rem = (round == 0) ? 16u : (round == 1) ? 32u : (round == 2) ? 48u
                              : (round == 3) ? 32u : (round == 4) ? 48u : 64u;
            while (mlf_nursery_fast.cursor != NULL &&
                   (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) > target_rem) {
                (void)unary(91, small(round));
            }
            if (mlf_nursery_fast.cursor != NULL &&
                (size_t)(mlf_nursery_fast.limit - mlf_nursery_fast.cursor) == target_rem) {
                if (round == 0) {
                    hit_rem16 = 1;
                    V *s3 = ctor3(73, small(1), small(2), small(3));
                    V *sm = closure_multi(fixture_identity, NULL, &d2);
                    assert(mlf_tag(s3) == 73 && mlf_field(s3, 2) == small(3));
                    assert(apply2(sm, small(4), small(5)) == small(9));
                } else if (round == 1) {
                    hit_rem32 = 1;
                    V *s4 = ctor4(74, small(1), small(2), small(3), small(4));
                    assert(mlf_tag(s4) == 74 && word((char *)s4 - 8, 5) == 0);
                } else if (round == 2) {
                    hit_rem48 = 1;
                    V *s6 = ctor6(76, small(1), small(2), small(3), small(4), small(5), small(6));
                    assert(mlf_tag(s6) == 76 && word((char *)s6 - 8, 7) == 0);
                } else if (round == 3) {
                    hit_exact32 = 1;
                    /* Odd width 3 occupies exact final 32B: must not touch +32! */
                    V *e3 = ctor3(83, small(1), small(2), small(3));
                    assert(mlf_tag(e3) == 83 && mlf_field(e3, 2) == small(3));
                } else if (round == 4) {
                    hit_exact48 = 1;
                    /* Odd width 5 occupies exact final 48B: must not touch +48! */
                    V *e5 = ctor5(85, small(1), small(2), small(3), small(4), small(5));
                    assert(mlf_tag(e5) == 85 && mlf_field(e5, 4) == small(5));
                } else {
                    hit_exact64 = 1;
                    /* Odd width 7 occupies exact final 64B: must not touch +64! */
                    V *e7 = ctor7(87, small(1), small(2), small(3), small(4), small(5), small(6), small(7));
                    assert(mlf_tag(e7) == 87 && mlf_field(e7, 6) == small(7));
                }
            }
        }
        assert(hit_rem16 && hit_rem32 && hit_rem48 && hit_exact32 && hit_exact48 && hit_exact64);

        /* P1-1 strong proof + P2-2 explicit accounting: force mlf.construct.{3..7}
         * slow path into OldGen (FRESH_OLD_CONSTRUCTOR_PACKED) with young nursery fields,
         * scrub extra stack roots, run TWO minor GCs, and explicitly assert all 5 widths
         * (3..7) completed and kept every young field intact. */
        unsigned oldgen_widths_mask = 0u;
        int oldgen_widths_done = 0;
        for (int w = 3; w <= 7; ++w) {
            mlf_nursery_collect_for_test();
            V *old_obj = build_oldgen_ctor_via_helper(w, 200 + w, 500 * w);
            scrub_stack_frame();
            assert(!in_nursery_ptr(old_obj));
            for (int gc_round = 0; gc_round < 2; ++gc_round) {
                for (int k = 0; k < 4000; ++k) (void)pair(97, small(k), small(-k));
                mlf_nursery_collect_for_test();
            }
            assert(mlf_tag(old_obj) == 200 + w);
            for (int j = 0; j < w; ++j) {
                V *fld = mlf_field(old_obj, (uint64_t)j);
                assert(mlf_tag(fld) == 120 + j);
                assert(mlf_field(fld, 0) == small(500 * w + j));
            }
            oldgen_widths_mask |= (1u << (unsigned)w);
            ++oldgen_widths_done;
        }
        assert(oldgen_widths_done == 5 &&
               oldgen_widths_mask == ((1u << 3) | (1u << 4) | (1u << 5) | (1u << 6) | (1u << 7)));
    }
    mlf_gc_collect();
    assert(mlf_tag(c3) == 0 && mlf_tag(c4) == max_id && mlf_tag(c7) == max_id);
}

static void constructors(void) {
    V *empty = mlf_constructor(1, 0);
    assert(mlf_field(unary(33, small(3)), 0) == small(3));
    V *large = wide(71, 255);
    for (int i = 0; i < 255; ++i) {
        V *v = small(i);
        memcpy((char *)large + i * 8, &v, 8);
    }
    assert(mlf_field(large, 254) == small(254));
    const uintptr_t table[] = {3, 17, 7, 15, 11, 13};
    V *a = rows(table, 3, 91, 93, empty);
    V *b = strides(3, 17, 4, -2, 3, 91, 93, empty);
    for (int i = 2; i >= 0; i--) {
        assert(mlf_tag(a) == 93 && mlf_tag(b) == 93);
        V *first = mlf_field(a, 0), *second = mlf_field(b, 0);
        assert(mlf_tag(first) == 91 && mlf_tag(second) == 91);
        for (int j = 0; j < 2; j++) {
            assert(mlf_field(first, j) == (V *)table[2*i+j]);
            assert(mlf_field(second, j) == (V *)table[2*i+j]);
        }
        a = mlf_field(a, 1);
        b = mlf_field(b, 1);
    }
    assert(a == empty && b == empty);
    assert(rows(NULL, 0, 91, 93, empty) == empty);
    /* Repeat with enough live cells to cross nursery block and GC boundaries. */
    const int n = 40000;
    V *list = strides(1, 3, 2, 2, n, 91, 93, empty);
    for (int i = n - 1; i >= 0; i--) {
        V *row = mlf_field(list, 0);
        assert(mlf_field(row, 0) == small(i));
        assert(mlf_field(row, 1) == small(i+1));
        list = mlf_field(list, 1);
    }
    assert(list == empty);
}

#define STACK_ARGS int64_t a, int64_t b, int64_t c, int64_t d, int64_t e, int64_t f, int64_t g, int64_t h, \
    double i, double j, double k, double l, double m, double n, double o, double p, \
    uint8_t q, uint16_t r, uint32_t s, uint64_t t, double u, uint16_t v, uint8_t w

extern int64_t fixture_stack_args(STACK_ARGS);
extern int64_t fixture_stack_from_zero(void);

int64_t fixture_stack_oracle(STACK_ARGS) {
    assert(a == 1 && b == 2 && c == 3 && d == 4 && e == 5 && f == 6 && g == 7 && h == 8);
    assert(i == 9 && j == 10 && k == 11 && l == 12 && m == 13 && n == 14 && o == 15 && p == 16);
    assert(q == 17 && r == 18 && s == 19 && t == 20 && u == 21 && v == 22 && w == 23);
    return 101;
}

static void stack_args(void) {
    assert(fixture_stack_args(8, 7, 6, 5, 4, 3, 2, 1, 16, 15, 14, 13, 12, 11, 10, 9,
                              17, 18, 19, 20, 21, 22, 23) == 101);
    assert(fixture_stack_from_zero() == 101);
}

static volatile int64_t rbp_gc_sink = 0;
static const uintptr_t RBP_GC_MASK = (uintptr_t)UINT64_C(0xA5A55A5AF0F00F0F);
static uintptr_t rbp_gc_masked_addr = 0;
static int rbp_gc_was_nursery = 0;
static V *rbp_gc_exact_slot = NULL;

static V *rbp_gc_make_graph(int64_t seed) {
    char buf[32];
    int n = snprintf(buf, sizeof(buf), "rbp-gc-root-%lld", (long long)seed);
    assert(n > 0 && (size_t)n < sizeof(buf));
    V *s = mlf_string(buf, (size_t)n);
    return mlf_constructor2(77, s, small(seed));
}

V *fixture_rbp_gc_alloc(int64_t seed) {
    V *v = rbp_gc_make_graph(seed);
    V *s = mlf_field(v, 0);
    if (mlf_nursery_span != 0) {
        assert(in_nursery_ptr(v) && in_nursery_ptr(s));
        rbp_gc_was_nursery = 1;
    } else {
        assert(!in_nursery_ptr(v) && !in_nursery_ptr(s));
        rbp_gc_was_nursery = 0;
    }
    rbp_gc_masked_addr = (uintptr_t)v ^ RBP_GC_MASK;
    return v;
}

int64_t fixture_rbp_gc_trigger(int64_t mode) {
    mlf_nursery_collect_for_test();
    for (int i = 0; i < 64; ++i) {
        V *tmp = mlf_constructor2(19, small(i), small(mode));
        rbp_gc_sink ^= (int64_t)(uintptr_t)tmp;
    }
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    for (int i = 0; i < 64; ++i) {
        V *tmp = mlf_string("churn-dead-payload-0123456789", 29);
        rbp_gc_sink ^= (int64_t)(uintptr_t)tmp;
    }
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    return mode * 10;
}

int64_t fixture_rbp_gc_verify(V *v) {
    const char *expected = "rbp-gc-root-42";
    const size_t len = 14;
    assert(in_nursery_ptr(v) == rbp_gc_was_nursery);
    assert(((uintptr_t)v ^ RBP_GC_MASK) == rbp_gc_masked_addr);
    assert(mlf_tag(v) == 77);
    V *s = mlf_field(v, 0);
    assert(mlf_field(v, 1) == small(42));
    assert(mlf_string_utf8_length(s) == small((int64_t)len));
    for (size_t i = 0; i < len; ++i) {
        assert(mlf_string_code_at(s, small((int64_t)i)) == small((int64_t)(unsigned char)expected[i]));
    }
    rbp_gc_masked_addr = 0;
    return 1001;
}

__attribute__((noinline)) static void rbp_gc_alloc_exact_only(void) {
    V *v = rbp_gc_make_graph(42);
    V *s = mlf_field(v, 0);
    assert(in_nursery_ptr(v) && in_nursery_ptr(s));
    rbp_gc_masked_addr = (uintptr_t)v ^ RBP_GC_MASK;
    rbp_gc_exact_slot = v;
}

__attribute__((noinline)) static void rbp_gc_check_exact_promoted(void) {
    V *v = rbp_gc_exact_slot;
    assert(v != NULL);
    assert(!in_nursery_ptr(v));
    assert(((uintptr_t)v ^ RBP_GC_MASK) != rbp_gc_masked_addr);
    assert(mlf_tag(v) == 77);
    V *s = mlf_field(v, 0);
    assert(!in_nursery_ptr(s));
    assert(mlf_field(v, 1) == small(42));
    assert(mlf_string_utf8_length(s) == small(14));
}

/* Observable nursery negative control: with only an exact MlfRoots handle and
 * no RBP/conservative root after frame exit + volatile stack scrub, minor GC
 * MUST evacuate the identical-shape graph out of nursery (changing its address). */
__attribute__((noinline)) static void rbp_gc_exact_evacuation_control(void) {
    if (mlf_nursery_span == 0) return;
    MlfRoots roots;
    rbp_gc_exact_slot = NULL;
    mlf_roots_enter(&roots, 1, &rbp_gc_exact_slot);
    rbp_gc_alloc_exact_only();
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    rbp_gc_check_exact_promoted();
    rbp_gc_exact_slot = NULL;
    rbp_gc_masked_addr = 0;
    mlf_roots_leave(&roots);
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
}

__attribute__((noinline)) static V *rbp_gc_make_oldgen_graph(int64_t seed) {
    char payload[2048];
    memset(payload, (int)('A' + (seed & 15)), sizeof(payload));
    V *s = mlf_string(payload, sizeof(payload));
    return mlf_constructor2(77, s, small(seed));
}

__attribute__((noinline)) static void rbp_gc_alloc_oldgen_rooted_into_slot(void) {
    rbp_gc_exact_slot = rbp_gc_make_oldgen_graph(42);
}

__attribute__((noinline)) static void rbp_gc_alloc_unrooted_oldgen_burst(void) {
    for (int i = 0; i < 8; ++i) {
        V *tmp = rbp_gc_make_oldgen_graph(100 + i);
        rbp_gc_sink ^= (int64_t)(uintptr_t)tmp;
    }
}

/* Observable oldgen reclamation negative control (never dereferences freed objects):
 * rooted OldGen graph raises live_bytes above baseline; dropping the root, leaving
 * MlfRoots, scrubbing the stack with volatile writes, and collecting returns
 * live_bytes to <= baseline. */
__attribute__((noinline)) static void rbp_gc_oldgen_reclaim_control(void) {
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    size_t baseline_live = mlf_gc_live_bytes();

    MlfRoots roots;
    rbp_gc_exact_slot = NULL;
    mlf_roots_enter(&roots, 1, &rbp_gc_exact_slot);
    rbp_gc_alloc_oldgen_rooted_into_slot();
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    assert(!in_nursery_ptr(rbp_gc_exact_slot));
    assert(!in_nursery_ptr(mlf_field(rbp_gc_exact_slot, 0)));
    assert(mlf_gc_live_bytes() > baseline_live);
    rbp_gc_exact_slot = NULL;
    mlf_roots_leave(&roots);

    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    assert(mlf_gc_live_bytes() <= baseline_live);

    rbp_gc_alloc_unrooted_oldgen_burst();
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    assert(mlf_gc_live_bytes() <= baseline_live);
}

static void rbp_gc_root_tests(void) {
    /* Fast hot path avoids cold transient frame entirely. */
    assert(fixture_rbp_gc_cold_frame(0, 10, 20) == 30);
    /* Start from a freshly collected state so nursery allocations land in nursery. */
    scrub_stack_frame();
    mlf_nursery_collect_for_test();
    mlf_gc_collect();
    /* Sole live LGc handle stays in RBP (GP 5) on SysV64 across direct,
     * deferred cold (hasFP=False, saved=0), and indirect GC-triggering calls.
     * Note: #449 unmangled RBP capture and valid callee-saved slots in
     * intervening C frames work together to preserve the handle. */
    assert(fixture_rbp_gc_normal(fixture_rbp_gc_trigger, 42) == 10 + 40 + 20 + 1001);
    rbp_gc_exact_evacuation_control();
    rbp_gc_oldgen_reclaim_control();
}

static V *deferred_ascii_str(MlfEnv *env, V *arg) {
    assert(!env && !arg);
    return mlf_string("xyz", 3);
}

static void pr3c1_fastpath_tests(void) {
    /* 1. Static boxed INTEGER 1 vs immediate small 1: must compare equal and
     * decode both operands across inline, shared, and comparisonBranch paths. */
    V *one = fixture_one();
    assert(((uintptr_t)one & 15) == 8 && word(one, 0) == 1);
    assert(mlf_truth(fixture_int_10(one, small(1))) == 1);
    assert(mlf_truth(fixture_int_10(small(1), one)) == 1);
    assert(mlf_truth(fixture_int_10(one, one)) == 1);
    assert(mlf_truth(fixture_int_10(one, small(2))) == 0);
    assert(mlf_truth(fixture_shared_10(one, small(1))) == 1);
    assert(mlf_truth(fixture_shared_10(small(1), one)) == 1);
    assert(fixture_branch_10(one, small(1)) == small(11));
    assert(fixture_branch_10(small(1), one) == small(11));
    assert(fixture_branch_10(one, small(2)) == small(9));
    assert(mlf_truth(fixture_int_11(one, small(1))) == 0);
    assert(mlf_truth(fixture_int_11(one, small(2))) == 1);
    assert(mlf_truth(fixture_int_11(small(0), one)) == 1);
    assert(mlf_truth(fixture_shared_11(one, small(1))) == 0);
    assert(mlf_truth(fixture_shared_11(small(0), one)) == 1);
    assert(fixture_branch_11(one, small(1)) == small(9));
    assert(fixture_branch_11(small(0), one) == small(11));
    assert(mlf_truth(fixture_int_128(one, small(1))) == 0);
    assert(mlf_truth(fixture_int_128(one, small(-1))) == 1);
    assert(mlf_truth(fixture_int_128(small(-1), one)) == 0);
    assert(mlf_truth(fixture_shared_128(one, small(-1))) == 1);
    assert(fixture_branch_128(one, small(-1)) == small(11));
    assert(fixture_branch_128(small(-1), one) == small(9));
    assert(fixture_int_45(one, small(3)) == small(1));
    assert(fixture_int_108(one, small(2)) == small(3));
    assert(fixture_int_109(one, small(3)) == small(2));
    assert(fixture_shared_110(one, small(3)) == small(8));
    assert(fixture_shared_111(one, small(0)) == small(1));
    assert(fixture_shared_112(one, small(0)) == small(1));

    /* 2. signBit lsr 1 overflows small Int and must fall back to C boxed 2^62;
     * signBit lsr 2 fits immediate small 2^61 directly. */
    V *sb = mlf_box_int64(INT64_MIN);
    V *lsr1_in = fixture_int_112(sb, small(1));
    V *lsr1_sh = fixture_shared_112(sb, small(1));
    V *lsr1_im = fixture_lsr_imm1(sb);
    assert(((uintptr_t)lsr1_in & 15) == 8 && word(lsr1_in, 0) == (UINT64_C(1) << 62));
    assert(((uintptr_t)lsr1_sh & 15) == 8 && word(lsr1_sh, 0) == (UINT64_C(1) << 62));
    assert(((uintptr_t)lsr1_im & 15) == 8 && word(lsr1_im, 0) == (UINT64_C(1) << 62));
    assert(fixture_int_112(sb, small(2)) == small(INT64_C(1) << 61));
    assert(fixture_shared_112(sb, small(2)) == small(INT64_C(1) << 61));
    assert(fixture_lsr_imm2(sb) == small(INT64_C(1) << 61));

    /* 3. Unary bit counts (clz/ctz/popcount) and CharCode/CharFromCode (incl. surrogates). */
    assert(fixture_unary_fold_113_0() == small(64));
    assert(fixture_unary_fold_114_0() == small(64));
    assert(fixture_unary_fold_115_0() == small(0));
    assert(fixture_unary_fold_113_neg1() == small(0));
    assert(fixture_unary_fold_115_neg1() == small(64));
    assert(fixture_unary_fold_98_surr() == small(0xD800));
    V *bit_inputs[] = {
        small(0), small(-1), small(1), one, sb, mlf_box_int64(INT64_MAX),
        thunk(left_int, NULL)
    };
    for (size_t i = 0; i < sizeof bit_inputs / sizeof bit_inputs[0]; ++i) {
        V *v = bit_inputs[i];
        V *e113 = mlf_prim1(113, v), *e114 = mlf_prim1(114, v), *e115 = mlf_prim1(115, v);
        assert(fixture_unary_113(v) == e113 && fixture_unary_shared_113(v) == e113);
        assert(fixture_unary_114(v) == e114 && fixture_unary_shared_114(v) == e114);
        assert(fixture_unary_115(v) == e115 && fixture_unary_shared_115(v) == e115);
    }
    V *char_inputs[] = {
        small(0), small('A'), small(0xD800), small(0xDFFF), small(0x10FFFF),
        one, thunk(left_int, NULL)
    };
    for (size_t i = 0; i < sizeof char_inputs / sizeof char_inputs[0]; ++i) {
        V *v = char_inputs[i];
        V *e97 = mlf_prim1(97, v), *e98 = mlf_prim1(98, v);
        assert(fixture_unary_97(v) == e97 && fixture_unary_shared_97(v) == e97);
        assert(fixture_unary_98(v) == e98 && fixture_unary_shared_98(v) == e98);
    }

    /* 4. Inline mlf.code.string: ASCII fast path, static singleton, multi-byte UTF-8,
     * static non-ASCII fixture_text(), and deferred thunk fallback. */
    V *ascii = mlf_string("Hello, MLF!", 11);
    for (int64_t i = 0; i < 11; ++i) {
        assert(fixture_str_code_reg(ascii, small(i)) == small((unsigned char)"Hello, MLF!"[i]));
    }
    assert(fixture_str_code_imm0(ascii) == small('H'));
    assert(fixture_str_code_imm2(ascii) == small('l'));
    V *one_byte = mlf_string("A", 1);
    assert(fixture_str_code_reg(one_byte, small(0)) == small('A'));
    assert(fixture_str_code_imm0(one_byte) == small('A'));
    V *utf8 = mlf_string("a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x98\x80", 10);
    const int64_t utf8_cps[4] = {0x61, 0xE9, 0x4E2D, 0x1F600};
    for (int64_t i = 0; i < 4; ++i) {
        assert(fixture_str_code_reg(utf8, small(i)) == small(utf8_cps[i]));
    }
    assert(fixture_str_code_imm0(utf8) == small(0x61));
    assert(fixture_str_code_imm2(utf8) == small(0x4E2D));
    assert(fixture_str_code_reg(fixture_text(), small(0)) == small(0x03BB));
    assert(fixture_str_code_reg(fixture_text(), small(1)) == small(0x96EA));
    assert(fixture_str_code_imm0(fixture_text()) == small(0x03BB));
    assert(fixture_str_code_reg(thunk(deferred_ascii_str, NULL), small(1)) == small('y'));
    assert(fixture_str_code_imm2(thunk(deferred_ascii_str, NULL)) == small('z'));
}

static void pr3e1_smallint_tests(void) {
    V *sa = mlf_string("alpha", 5), *sb = mlf_string("beta", 4);
    /* Post-compare.string < 0 / > 0 fused SmallInt branches. */
    assert(fixture_small_cmp_lt(sa, sb) == small(1));
    assert(fixture_small_cmp_lt(sa, sa) == small(0));
    assert(fixture_small_cmp_lt(sb, sa) == small(0));
    assert(fixture_small_cmp_gt(sb, sa) == small(1));
    assert(fixture_small_cmp_gt(sa, sa) == small(0));
    assert(fixture_small_cmp_gt(sa, sb) == small(0));

    /* Chained stringCodeAt -> AND -> OR -> XOR -> ASR -> LSR(2) -> REM(7). */
    V *ascii = mlf_string("AZaz09", 6);
    for (int64_t i = 0; i < 6; ++i) {
        int64_t c = (unsigned char)"AZaz09"[i];
        int64_t exp = ((((((c & 127) | 256) ^ 85) >> 1) >> 2) % 7);
        assert(fixture_small_code_ops(ascii, small(i)) == small(exp));
    }

    /* Shifts on known-SmallInt (-1, 0, 1): LSR k=1 MUST box (-1)>>>1 = 2^63-1! */
    assert(fixture_small_lsr_k0(sa, sb) == small(-1));
    assert(fixture_small_lsr_k0(sa, sa) == small(0));
    assert(fixture_small_lsr_k0(sb, sa) == small(1));
    V *lsr1_neg1 = fixture_small_lsr_k1(sa, sb);
    assert(((uintptr_t)lsr1_neg1 & 15) == 8 && word(lsr1_neg1, 0) == (uint64_t)INT64_MAX);
    assert(fixture_small_lsr_k1(sa, sa) == small(0));
    assert(fixture_small_lsr_k1(sb, sa) == small(0));
    assert(fixture_small_lsr_k2(sa, sb) == small((INT64_C(1) << 62) - 1));
    assert(fixture_small_lsr_k63(sa, sb) == small(1));
    assert(fixture_small_lsr_k63(sb, sa) == small(0));
    assert(fixture_small_asr_k0(sa, sb) == small(-1));
    assert(fixture_small_asr_k63(sa, sb) == small(-1));
    assert(fixture_small_asr_k63(sb, sa) == small(0));

    /* REM on known-SmallInt: -5 rem 2 == -1, 5 rem -2 == 1, -2^62 rem -1 == 0,
     * plus boxed INT64_MIN rem -1 == 0 via fixture_lit_16. */
    static const char bytes[] = {4, 5, 6, 7};
    V *bs = mlf_string(bytes, 4);
    assert(fixture_small_rem_neg_div2(bs, small(0)) == small(-1)); /* (-5) rem 2 == -1 */
    assert(fixture_small_rem_neg_div2(bs, small(1)) == small(0));  /* (-6) rem 2 == 0 */
    assert(fixture_small_rem_div_neg2(bs, small(1)) == small(1));  /* 5 rem (-2) == 1 */
    assert(fixture_small_rem_div_neg2(bs, small(2)) == small(0));  /* 6 rem (-2) == 0 */
    assert(fixture_small_rem_min_neg1(sa, sa) == small(0));        /* (-2^62) rem (-1) == 0 */
    assert(fixture_lit_16(mlf_box_int64(INT64_MIN), small(0)) == small(0));

    /* Straight-line UnaryBitCount on known-SmallInt (-1, 0, 1). */
    assert(fixture_small_bitcounts(sa, sb) == small(0 + 0 + 64));
    assert(fixture_small_bitcounts(sa, sa) == small(64 + 64 + 0));
    assert(fixture_small_bitcounts(sb, sa) == small(63 + 0 + 1));

    /* UnaryCharCode (98) on known-SmallInt valid values (0, 1). */
    assert(fixture_small_char_check(sa, sa) == small(0));
    assert(fixture_small_char_check(sb, sa) == small(1));

    /* stringCodeAt with known-SmallInt index (0, 1) and skipped chkIdx. */
    assert(fixture_small_str_code(ascii, sa, sa) == small('A'));
    assert(fixture_small_str_code(ascii, sb, sa) == small('Z'));

    /* Raw and specialized mlf.unbox.int64 on SmallInt, full-width Int64, and deferred thunks. */
    assert(unbox_int64(small(0)) == 0);
    assert(unbox_int64(small(-1)) == -1);
    assert(unbox_int64(small(42)) == 42);
    assert(unbox_int64(mlf_box_int64(INT64_MIN)) == INT64_MIN);
    assert(unbox_int64(mlf_box_int64(INT64_MAX)) == INT64_MAX);
    assert(unbox_int64(thunk(thunk_int64_max, NULL)) == INT64_MAX);
    assert(fixture_unbox_int64_spec(small(0)) == 0);
    assert(fixture_unbox_int64_spec(small(-1)) == -1);
    assert(fixture_unbox_int64_spec(small(42)) == 42);
    assert(fixture_unbox_int64_spec(mlf_box_int64(INT64_MIN)) == INT64_MIN);
    assert(fixture_unbox_int64_spec(mlf_box_int64(INT64_MAX)) == INT64_MAX);
    assert(fixture_unbox_int64_spec(thunk(thunk_int64_max, NULL)) == INT64_MAX);
}

int main(int argc, char **argv) {
    mlf_require_runtime_v10_abi();
    mlf_set_args(argc, argv);
    if (argc == 2 && !strcmp(argv[1],"spine")) {
        deep_spine();
        return 0;
    }
    if (argc == 3) {
        invalid(argv[1], !strcmp(argv[2],"direct"));
        return 0;
    }
    stack_args();
    integers();
    projections();
    text_indices();
    constants();
    compare_bytes();
    lazy_actions();
    environments();
    lazy();
    old_update();
    curried(fixture_binary(), 2);
    curried(fixture_compact(), 7);
    curried(fixture_env(), 11);
    /* Exactly 512 bytes at 62 slots, then the checked C fallback. */
    curried(fixture_env62(), 62);
    curried(fixture_env63(), 63);
    chains();
    shared_chain();
    clients();
    shared_captures();
    batches();
    constructors();
    construct_fixed_tests();
    construct_wide_and_standard_tests();
    apply_fast_tests();
    pr3c1_fastpath_tests();
    pr3e1_smallint_tests();
    rbp_gc_root_tests();
    puts("native runtime helpers passed");
    return 0;
}
