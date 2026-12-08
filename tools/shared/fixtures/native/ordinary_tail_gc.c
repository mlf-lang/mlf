#include <gc.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
extern int32_t tail_program_main(int32_t, char **);
extern int mlf_gc_is_oldgen_active(void);
extern uint64_t mlf_gc_major_count(void);
int main(int argc, char **argv) {
    if (!mlf_gc_is_oldgen_active()) {
        GC_set_free_space_divisor(64);
    }
    uint64_t before = mlf_gc_major_count();
    int result = tail_program_main(argc, argv);
    printf("collections=%" PRIu64 "\n", mlf_gc_major_count() - before);
    return result;
}
