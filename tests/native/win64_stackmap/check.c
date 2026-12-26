/* Standalone Win64 test modelled on tests/native/runtime_stackmap.c t2/t4.
 * No test loader or artificial stack. Only roots[] is registered. */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include "mlf_runtime.h"
#include <stdarg.h>
#include <stdio.h>
#include <inttypes.h>
#include <stdlib.h>
#include <string.h>

extern void mlf_nursery_collect_for_test(void);
extern void mlf_nursery_limit_stack_for_test(void *);
extern void mlf_nursery_geometry_for_test(size_t *, size_t *, size_t *, int *);
extern void sm_outer(void), sm_inner(void), sm_gap(void);
typedef MlfValue *V;
V in_args[3], out_args[3];
static uintptr_t before_args[3];
V in_outer, in_inner, in_regs[8], out_outer, out_inner, out_regs[8];
void *in_ptr, *out_ptr;
static V roots[2];
static uintptr_t before_outer, before_inner, before_regs[8], before_ptr, expected;
static uintptr_t before_tail;
static int major;
#define CHECK(c)                                                                                       \
    do {                                                                                               \
        if (!(c)) {                                                                                    \
            fprintf(stderr, "FAIL %d %s\n", __LINE__, #c);                                             \
            exit(90);                                                                                  \
        }                                                                                              \
    } while (0)
#define NI __attribute__((noinline))
static V small(unsigned n) {
    return (V)(uintptr_t)(2u * n + 1u);
}
static V code(MlfEnv *env, V arg) {
    (void)env;
    return arg;
}
static int young(void *v) {
    return (uintptr_t)v - mlf_nursery_base < mlf_nursery_span;
}
static NI void scrub(void) {
    volatile uintptr_t zeros[2048];
    for (size_t i = 0; i < 2048; ++i)
        zeros[i] = 0;
    __asm__ volatile("" : : "r"(zeros) : "memory");
}
static NI void prepare_old(void) {
    (void)mlf_constructor1(909, small(0));
    roots[0] = mlf_constructor1(910, small(9999));
    roots[1] = mlf_hole();
    CHECK(young(roots[0]) && young(roots[1]));
}
/* As in runtime_stackmap.c t4, put each register root in a separate
 * nursery block so another conservative root cannot mask a missed save. */
static NI void spacer(void) {
    for (unsigned i = 0; i < 700; ++i)
        (void)mlf_constructor2(999, small(i), small(i + 2));
}
static NI void prepare(int direct, V volatile *tail) {
    (void)mlf_constructor1(900, small(0));
    if (major) {
        CHECK(!young(roots[0]) && !young(roots[1]));
        mlf_fill(roots[1], roots[0]);
        expected = ~(uintptr_t)roots[0];
        in_outer = roots[1];
        roots[0] = roots[1] = NULL;
    } else {
        in_outer = mlf_constructor1(901, small(1111));
        CHECK(young(in_outer));
    }
    for (unsigned i = 0; i < 3; ++i) {
        spacer();
        in_args[i] = mlf_constructor1(940 + i, small(880 + i));
        CHECK(young(in_args[i]));
        before_args[i] = ~(uintptr_t)in_args[i];
        CHECK((uintptr_t)in_args[i] / 8192 != (uintptr_t)in_outer / 8192);
        if (i)
            CHECK((uintptr_t)in_args[i] / 8192 != (uintptr_t)in_args[i - 1] / 8192);
    }
    spacer();
    in_inner = mlf_constructor1(904, small(5555));
    CHECK(young(in_inner) && (uintptr_t)in_inner / 8192 != (uintptr_t)in_args[2] / 8192);
    V closure = mlf_closure_new(code, 1);
    V payload = small(4444);
    in_ptr = (char *)closure - ((uintptr_t)closure & 8u) + 16;
    memcpy(in_ptr, &payload, sizeof payload);
    CHECK(young(closure));
    before_outer = ~(uintptr_t)in_outer;
    before_inner = ~(uintptr_t)in_inner;
    before_ptr = ~(uintptr_t)in_ptr;
    for (unsigned i = 0; i < (direct ? 1u : 8u); ++i) {
        spacer();
        in_regs[i] = mlf_constructor1(920 + i, small(8000 + i));
        CHECK(young(in_regs[i]));
        CHECK((uintptr_t)in_regs[i] / 8192 != (uintptr_t)in_ptr / 8192);
        for (unsigned j = 0; j < i; ++j)
            CHECK((uintptr_t)in_regs[i] / 8192 != (uintptr_t)in_regs[j] / 8192);
        before_regs[i] = ~(uintptr_t)in_regs[i];
    }
    if (tail) {
        spacer();
        *tail = mlf_constructor1(950, small(1234));
        CHECK(young(*tail) && (uintptr_t)*tail / 8192 != (uintptr_t)in_regs[7] / 8192);
        before_tail = ~(uintptr_t)*tail;
    }
}
/* Delay consumption until after the collection. The three live values
 * exist in separate nursery blocks and are not registered as roots. */
NI void sm_collect(int count, ...) {
    va_list ap;
    va_start(ap, count);
    if (major)
        mlf_gc_collect();
    else
        mlf_nursery_collect_for_test();
    CHECK(count == 5);
    out_args[0] = va_arg(ap, V);
    CHECK(va_arg(ap, V) == NULL);
    CHECK(va_arg(ap, V) == NULL);
    out_args[1] = va_arg(ap, V);
    out_args[2] = va_arg(ap, V);
    va_end(ap);
}
/* Pin all eight nonvolatile C GPs across the inner MLF frame. RBP is
 * a C root here even though it cannot be an MLF register root. */
NI void sm_mid(void) {
    register V a __asm__("rbx") = in_regs[0];
    register V b __asm__("rsi") = in_regs[1];
    register V c __asm__("rdi") = in_regs[2];
    register V d __asm__("r12") = in_regs[3];
    register V e __asm__("r13") = in_regs[4];
    register V f __asm__("r14") = in_regs[5];
    register V g __asm__("r15") = in_regs[6];
    register V h __asm__("rbp") = in_regs[7];
    memset(in_regs, 0, sizeof in_regs);
#define LIVE()                                                                                         \
    __asm__ volatile(""                                                                                \
                     : "+r"(a), "+r"(b), "+r"(c), "+r"(d), "+r"(e), "+r"(f), "+r"(g), "+r"(h)          \
                     :                                                                                 \
                     : "memory")
    LIVE();
    sm_inner();
    LIVE();
    out_regs[0] = a;
    out_regs[1] = b;
    out_regs[2] = c;
    out_regs[3] = d;
    out_regs[4] = e;
    out_regs[5] = f;
    out_regs[6] = g;
    out_regs[7] = h;
}
NI int sm_leaf(int n) {
    return n + 1;
}
static int has_entry(uintptr_t pc) {
    DWORD64 base = 0;
    return RtlLookupFunctionEntry(pc, &base, NULL) != NULL;
}
int main(int argc, char **argv) {
    CHECK(argc == 4);
    major = atoi(argv[1]);
    int mode = atoi(argv[2]), on = atoi(argv[3]);
    CHECK((major == 0 || major == 1) && mode >= 0 && mode <= 3 && (on == 0 || on == 1));
    int direct = mode == 2;
    int gap = has_entry((uintptr_t)sm_gap);
    int leaf = has_entry((uintptr_t)sm_leaf);
    printf("major=%d mode=%d expect=%d leaf_entry=%d gap_entry=%d mid_entry=%d\n", major, mode, on,
           leaf, gap, has_entry((uintptr_t)sm_mid));
    CHECK(!leaf && gap == (mode != 1) && has_entry((uintptr_t)sm_mid));
    mlf_require_runtime_v10_abi();
    mlf_register_roots(roots, roots + 2);
    int verify = 0;
    size_t block = 0;
    mlf_nursery_geometry_for_test(&block, NULL, NULL, &verify);
    CHECK(verify == 2 && block == 8192 && mlf_nursery_span);
    if (major) {
        prepare_old();
        scrub();
        mlf_nursery_collect_for_test();
    }
    /* End the nursery scan inside main, one word beyond a live C root.
     * Unwinding main crosses this limit normally. The last slice is live. */
    V volatile tail[2] = {NULL, NULL};
    if (mode == 0)
        mlf_nursery_limit_stack_for_test((void *)&tail[1]);
    prepare(direct, mode == 0 ? tail : NULL);
    scrub();
    sm_outer();
    if (mode == 0) {
        CHECK(young(tail[0]) && (uintptr_t)tail[0] == ~before_tail);
        CHECK(mlf_tag(tail[0]) == 950 && mlf_field(tail[0], 0) == small(1234));
        printf("tail_slot=%p hi=%p tail_kept=1\n", (void *)&tail[0], (void *)&tail[1]);
    }
    for (unsigned i = 0; i < 3; ++i) {
        CHECK(!in_args[i] && (uintptr_t)out_args[i] == ~before_args[i]);
        CHECK(young(out_args[i]) && mlf_tag(out_args[i]) == 940 + i);
        CHECK(mlf_field(out_args[i], 0) == small(880 + i));
    }
    int moved_outer = (uintptr_t)out_outer != ~before_outer;
    int moved_inner = (uintptr_t)out_inner != ~before_inner;
    printf("verify=%d block=%zu outer=%p->%p inner=%p->%p lptr=%p->%p\n", verify, block,
           (void *)~before_outer, (void *)out_outer, (void *)~before_inner, (void *)out_inner,
           (void *)~before_ptr, out_ptr);
    CHECK(out_inner && moved_inner == on && young(out_inner) != on);
    CHECK(out_outer && moved_outer == (on && mode != 1));
    CHECK(major ? (!moved_outer || (uintptr_t)out_outer == ~expected)
                : young(out_outer) != moved_outer);
    CHECK(mlf_tag(out_outer) == (major ? 910 : 901));
    CHECK(mlf_field(out_outer, 0) == small(major ? 9999 : 1111));
    CHECK(mlf_tag(out_inner) == 904 && mlf_field(out_inner, 0) == small(5555));
    CHECK((uintptr_t)out_ptr == ~before_ptr && young(out_ptr));
    V payload = NULL;
    memcpy(&payload, out_ptr, sizeof payload);
    CHECK(payload == small(4444));
    unsigned n = direct ? 1u : 8u;
    for (unsigned i = 0; i < n; ++i) {
        CHECK(!in_regs[i] && out_regs[i]);
        CHECK(((uintptr_t)out_regs[i] != ~before_regs[i]) == (on && direct));
        if (!direct) {
            CHECK(young(out_regs[i]));
            printf("c_reg=%u block=%" PRIuPTR " same_address=1\n", i,
                   ((uintptr_t)out_regs[i] - mlf_nursery_base) / 8192);
        }
        CHECK(mlf_tag(out_regs[i]) == 920 + i && mlf_field(out_regs[i], 0) == small(8000 + i));
    }
    printf("PASS outer_changed=%d inner_changed=%d indirect_exact=%d lptr_kept=1 c_args=3 c_regs=%u "
           "mlf_rbx_moved=%d\n",
           moved_outer, moved_inner, major && moved_outer, direct ? 0u : n, direct && on);
    return 0;
}
