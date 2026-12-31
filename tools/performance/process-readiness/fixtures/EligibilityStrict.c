/* Test-only instrumentation for the ordinary Linux GHC eligibility fixture. */
#define _DEFAULT_SOURCE 1
#include <dirent.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/syscall.h>
#include <unistd.h>

static int64_t attempts, opened, closed, polls, cloexec;
static int owned = -1;

static int negative(const char *name) {
    const char *mode = getenv("MLF_TEST_PIDFD_FD_FAILURE");
    return mode && strcmp(mode, name) == 0;
}

static _Noreturn void fd_failure(const char *operation) {
    fprintf(stderr, "pidfd eligibility: %s failed\n", operation);
    exit(73);
}

long mlf_wait_test_syscall(long number, ...) {
    va_list args;
    va_start(args, number);
    long pid = va_arg(args, long);
    long flags = va_arg(args, long);
    va_end(args);
    if (number != SYS_pidfd_open || flags != 0 || owned != -1) abort();
    ++attempts;
    long fd = syscall(number, pid, flags);
    if (fd >= 0) {
        ++opened;
        owned = (int)fd;
        int status = fcntl(owned, F_GETFD);
        if (negative("getfd")) status = -1;
        if (status == -1) fd_failure("F_GETFD");
        if (status & FD_CLOEXEC) ++cloexec;
    }
    return fd;
}

int mlf_wait_test_poll(struct pollfd *fds, nfds_t count, int timeout) {
    if (count != 1 || timeout <= 0 || timeout > 3000 || owned < 0 ||
        fds[0].fd != owned || fds[0].events != POLLIN) abort();
    ++polls;
    return poll(fds, count, timeout);
}

int mlf_wait_test_close(int fd) {
    if (owned < 0 || fd != owned) return close(fd);
    int status = close(fd);
    /* Even the injected failure releases the actual descriptor. */
    if (negative("close")) status = -1;
    if (status != 0) fd_failure("close");
    ++closed;
    owned = -1;
    return 0;
}

int64_t mlf_wait_test_stat(int which) {
    struct sigaction action;
    int eligible = !sigaction(SIGCHLD, NULL, &action) &&
        action.sa_handler == SIG_DFL && !(action.sa_flags & SA_NOCLDWAIT);
    const int64_t values[] = {attempts, opened, closed, polls, cloexec, eligible};
    if (which < 0 || which > 5) abort();
    return values[which];
}

int mlf_wait_test_fd_count(void) {
    DIR *dir = opendir("/proc/self/fd");
    if (!dir) return -1;
    int total = 0;
    struct dirent *entry;
    while ((entry = readdir(dir))) if (entry->d_name[0] != '.') ++total;
    if (closedir(dir)) return -1;
    return total;
}
