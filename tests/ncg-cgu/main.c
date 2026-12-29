#include "mlf_runtime.h"
#include <stdint.h>
#include <stdio.h>

extern MlfValue *mlf_entry(void);
extern MlfValue *mlf_large_frame(void);

int main(int argc, char **argv) {
    mlf_set_args(argc, argv);
    (void)mlf_gc_major_count();
    if ((uintptr_t)mlf_large_frame() != 29) return 2;
    uintptr_t result = (uintptr_t)mlf_entry();
    if (result != 29) return 1;
    puts("29");
    return 0;
}
