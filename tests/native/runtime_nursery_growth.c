/* mlf-test: native-runtime/nursery
 * Use the actual collector to reach the growth threshold without allocating a
 * quarter GiB of test data. A native caller can hold a pinned value address.
 */
#ifdef NDEBUG
#undef NDEBUG
#endif
#include "mlf_runtime.c"
#include <assert.h>

static MlfValue *roots[2];

int main(int argc, char **argv) {
    assert(argc == 3);
    size_t initial = (size_t)strtoul(argv[1], NULL, 10) << 20;
    size_t expected = (size_t)strtoul(argv[2], NULL, 10) << 20;
    gc_start();
    assert(mlf_nursery_span == initial);
    if (initial) {
        uintptr_t base = mlf_nursery_base;
        size_t blocks = nursery_block_count;
        NurseryBlock *descriptors = nursery_blocks;
        mlf_register_roots(roots, roots + 2);
        MlfValue *field = mlf_integer("23");
        roots[0] = mlf_constructor2(9, field, field);
        MlfValue *volatile handle = roots[0];
        assert(is_nursery_ptr(handle));

        old_stats.live_bytes = 4u * initial - 1u;
        nursery_minor_gc_impl(0);
        assert(mlf_nursery_span == initial);
        old_stats.live_bytes = 4u * initial;
        nursery_minor_gc_impl(1);
        assert(mlf_nursery_span == initial);
        nursery_minor_gc_impl(0);
        assert(mlf_nursery_base == base && mlf_nursery_span == expected);
        assert(nursery_blocks == descriptors && roots[0] == handle);
        assert(mlf_field(handle, 0) == field);
        assert(in_nursery((void *)(base + expected - 1u)));
        assert(!in_nursery((void *)(base + expected)));
        if (expected > initial) {
            assert(nursery_blocks[blocks].start == (char *)(base + initial));
            nursery_next_free_scan = blocks;
            roots[1] = mlf_constructor2(10, roots[0], field);
            uintptr_t raw = (uintptr_t)mlf_untag(roots[1]);
            assert(raw >= base + initial && raw < base + expected);
            nursery_minor_gc_impl(0);
            assert(mlf_field(mlf_field(roots[1], 0), 1) == field);
        }
    } else {
        assert(!nursery_enabled && !expected);
    }
    puts("adaptive nursery bounds and pinned roots passed");
    return 0;
}
