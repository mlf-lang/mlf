/* Diagnostic probe for a single native compiler process on one worker.
 * c rows report tag, arity, allocations and 16-byte-rounded requested bytes.
 * s rows report helper family, capture width and number of calls. Helpers
 * can nest. Width 65 contains all widths of 65 or more.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <inttypes.h>

struct R { uint64_t tag, n, bytes, arity; };
static struct R rows[32768];
static uint64_t calls[7][66];

void mlf67_note_constructor(uint64_t tag, uint64_t arity, uint64_t len) {
    uint64_t hash = (tag * UINT64_C(11400714819323198485)) >> 49;
    for (unsigned i = 0; i < 32768; i++) {
        struct R *r = &rows[(hash + i) & 32767];
        if (!r->n) {
            r->tag = tag;
            r->arity = arity;
        }
        if (r->tag == tag && r->arity == arity) {
            r->n++;
            r->bytes += (len + 15) & ~UINT64_C(15);
            return;
        }
    }
    abort();
}

void mlf67_note_alloc(uint64_t kind, uint64_t n) {
    if (kind >= 7) abort();
    ++calls[kind][n < 65 ? n : 65];
}

__attribute__((destructor)) static void done(void) {
    const char *out = getenv("MLF67_ALLOC_SHAPES");
    if (!out) return;
    FILE *fp = fopen(out, "wx");
    if (!fp) abort();
    for (unsigned i = 0; i < 32768; i++) {
        struct R *r = rows + i;
        if (r->n) {
            fprintf(fp, "c %" PRIu64 " %" PRIu64 " %" PRIu64 " %" PRIu64 "\n",
                    r->tag, r->arity, r->n, r->bytes);
        }
    }
    for (unsigned k = 0; k < 7; k++) {
        for (unsigned w = 0; w < 66; w++) {
            if (calls[k][w]) fprintf(fp, "s %u %u %" PRIu64 "\n", k, w, calls[k][w]);
        }
    }
    if (fclose(fp)) abort();
}
