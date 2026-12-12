/* Report actual launches while retaining the ordinary host transport and
 * the readiness suite's exact byte-level probe. Compile that probe with
 * -Dmain=mlf_probe_main, independently of the host and spawn wrappers. */
#include <inttypes.h>
#include <stdio.h>
extern int mlf_probe_main(int, char **);
extern int64_t mlf_spawn_stat(int);

int main(int argc, char **argv) {
    int result = mlf_probe_main(argc, argv);
    for (int i = 0; i < 8; ++i)
        fprintf(stderr, "%s%" PRId64, i ? " " : "", mlf_spawn_stat(i));
    fputc('\n', stderr);
    return result;
}
