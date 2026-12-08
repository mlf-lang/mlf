/* Test-only observation: production allocation and collection are untouched. */
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

extern uint64_t mlf_gc_major_count(void);

__attribute__((destructor)) static void report_concat_gc(void) {
    const char *path = getenv("MLF_CONCAT_GC_REPORT");
    if (path && path[0]) {
        FILE *report = fopen(path, "w");
        if (!report) { perror("concat GC report"); return; }
        int failed = fprintf(report, "%" PRIu64 "\n", mlf_gc_major_count()) < 0;
        if (fclose(report) != 0) failed = 1;
        if (failed) fputs("concat GC report write failed\n", stderr);
    }
}
