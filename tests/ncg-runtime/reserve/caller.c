#include <assert.h>
#include <stdint.h>
#include <stdlib.h>

typedef uint64_t Word;

// Reuse one nursery block. No object can escape between calls.
// GC and the real slow paths are exercised by ../run.py.
_Alignas(16) static Word space[512];
static Word bits[4];
struct Nursery {
    Word *cursor, *limit, *base, *bits;
} mlf_nursery_fast = {space, space + 512, space, bits};

extern Word worker_1(Word);
Word fallback(Word tag, Word field) __asm__("_mlf.construct.1");
Word fallback(Word tag, Word field) {
    (void)tag;
    (void)field;
    abort();
}

int main(int argc, char **argv) {
    assert(argc == 2);
    unsigned n = (unsigned)strtoul(argv[1], NULL, 10);
    assert(n > 0);
    for (unsigned i = 0; i < n; ++i) {
        mlf_nursery_fast.cursor = space;
        Word x = worker_1((Word)i * 2 + 1);
        assert(x == (Word)(space + 11));
    }
    assert(bits[0] == 63 && !bits[1] && !bits[2] && !bits[3]);
    assert(mlf_nursery_fast.cursor == space + 12);
    for (unsigned i = 0; i < 6; ++i) {
        Word child = i ? (Word)(space + 2 * i - 1) : (Word)n * 2 - 1;
        assert(space[2 * i] == ((Word)(i + 1) << 16) + 268);
        assert(space[2 * i + 1] == child);
    }
}
