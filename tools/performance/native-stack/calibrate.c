/* One shallow loop and one live 256-byte frame per recursive step.
 * Both compute the number of odd integers in [1,n]. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static __attribute__((noinline)) unsigned grow(unsigned n) {
    volatile unsigned char frame[256];
    if (!n) return 0;
    frame[n % sizeof(frame)] = n & 1;
    unsigned result = grow(n - 1);
    return result + frame[n % sizeof(frame)];
}

int main(int argc, char **argv) {
    if (argc != 3) return 2;
    unsigned n = (unsigned)strtoul(argv[2], NULL, 10);
    unsigned total = 0;
    if (!strcmp(argv[1], "recursive")) total = grow(n);
    else if (!strcmp(argv[1], "shallow")) {
        for (unsigned i = 1; i <= n; i++) total += i & 1;
    } else return 2;
    printf("%u\n", total);
    return 0;
}
