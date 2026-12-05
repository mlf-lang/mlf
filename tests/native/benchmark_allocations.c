/* Untimed allocation audit for benchmarks/binary-trees/mlf/main.emlf.
 * Linked only by benchmark-harness-tests, never by benchmark executables. */
#include "mlf_runtime.h"
#include <inttypes.h>
#include <stdio.h>

/* LLVM boundary v3 reserves constructor tags 0..68, and the compiler-owned
 * shared Prelude (mlf:builtin-shared-haskell-v1) occupies the next 6 tags
 * (69..74). The benchmark declares Tree first, with Nil (75) then Node (76). */
enum { TREE_NODE_CONSTRUCTOR_TAG = 69 + 6 + 1 };
static uint64_t tree_nodes;
int32_t mlf_original_run(MlfValue *root, int64_t is_io);

void mlf_bench_constructed_node(int64_t tag) {
    if (tag == TREE_NODE_CONSTRUCTOR_TAG) ++tree_nodes;
}

int32_t mlf_run(MlfValue *root, int64_t is_io) {
    int32_t result = mlf_original_run(root, is_io);
    fprintf(stderr, "allocated_tree_nodes=%" PRIu64 "\n", tree_nodes);
    return result;
}
