/* Compile with the private inline tracer so UBSan sees the object's extent. */
#include "mlf_runtime.c"
#include <assert.h>

/* The old generation suballocates a larger span. Expose the actual slot
 * size to the compiler without replacing the runtime's allocator. */
static __attribute__((noinline, alloc_size(1), assume_aligned(16)))
void *unary(size_t size, MlfValue *field) {
    MlfObj *p = mlf_untag(mlf_constructor1(42, field));
    assert(!is_nursery_ptr(p));
    assert(((uintptr_t)p & 15u) == 0u);
    assert(old_obj_slot_size(p, 0) == size);
    return p;
}

int main(void) {
    MlfValue *child = mlf_constructor2(17, small(1), small(2));
    void *p = unary(16u, child);
    size_t before = old_mark_top;
    old_trace_obj_hook(p, 16u, 0);
    assert(old_mark_top == before + 1u);
    assert((old_mark_stack[before] & OLD_MARK_PTR_MASK) == (uintptr_t)mlf_untag(child));
    return 0;
}
