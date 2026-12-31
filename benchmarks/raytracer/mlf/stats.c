// Linked only into the separate allocation run. mlf_double bypasses the
// nursery, so MLF_GC_STATS alone misses its allocation traffic.
#include "mlf_runtime.h"
#include <stdio.h>

__attribute__((destructor)) static void report_old(void) {
    fprintf(stderr, "RAY_OLD_BYTES=%zu\n", mlf_gc_total_alloc_bytes());
}
