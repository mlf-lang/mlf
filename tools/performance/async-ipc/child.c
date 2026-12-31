#define _POSIX_C_SOURCE 200809L
#include <fcntl.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

static int64_t now(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts)) exit(2);
    return (int64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

/* One atomic release for all 100. The capped RSS replay uses private
 * gates so a newly admitted job cannot steal a previous cohort's byte. */
static void arrive(unsigned char id, const char *mode) {
    alarm(30);
    char path[32] = "release";
    if (strcmp(mode, "private") == 0)
        snprintf(path, sizeof path, "release-%u", (unsigned)id);
    else if (strcmp(mode, "all") != 0)
        exit(3);
    int gate = open(path, O_RDONLY);
    int ready = open("ready", O_WRONLY);
    char go;
    if (gate < 0 || ready < 0 || write(ready, &id, 1) != 1 ||
        read(gate, &go, 1) != 1 || go != 'g')
        exit(4);
    close(ready);
    close(gate);
}

int main(int argc, char **argv) {
    int64_t start = now();
    if (argc != 3 || !getenv("LC_ALL") || strcmp(getenv("LC_ALL"), "C"))
        return 5;
    /* The supervisor adds this containment variable after fork. */
    const char *scope = getenv("MLF_BUILD_SCOPE");
    if (scope && strtol(scope, NULL, 10) != (long)getpid()) return 6;
    char *end;
    long id = strtol(argv[1], &end, 10);
    if (!*argv[1] || *end || id < 0 || id >= 100) return 7;
    if (strcmp(argv[2], "free")) arrive((unsigned char)id, argv[2]);
    uint32_t digest = (uint32_t)id + 558u;
    for (uint32_t i = 0; i < 4096; ++i)
        digest = digest * 1664525u + i + 1013904223u;
    printf("%ld %ld %ld %" PRId64 " %" PRId64 " %" PRIu32 "\n",
           id, (long)getpid(), (long)getppid(), start, now(), digest);
    return fflush(stdout) || ferror(stdout);
}
