/* POSIX host IO. Package policy, manifests and build decisions live in MLF. */
#ifndef MLF_SYSTEM_H
#define MLF_SYSTEM_H
/* This transport is also included directly by the GHC host adapter. */
#ifndef MLF_NOINLINE
#if defined(_MSC_VER)
#define MLF_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#define MLF_NOINLINE __attribute__((noinline))
#else
#define MLF_NOINLINE
#endif
#endif
#ifdef _WIN32
#include "mlf_system_windows.h"
#else
#include <dirent.h>
#include <fcntl.h>
#include <signal.h>
#include <sys/wait.h>
#include <time.h>
#if defined(__linux__)
#include <poll.h>
#include <sys/syscall.h>
/* Modern glibc reports setup and exec failures to the caller. This lets
 * us fall back to execvp for executable text and preserve 126 vs 127.
 * Use __USE_MISC (_DEFAULT_SOURCE) rather than _GNU_SOURCE so glibc does not
 * inject the __USE_GNU extern-inline getline() wrapper over test interposition. */
#if defined(__GLIBC__) && defined(__GLIBC_PREREQ)
#if __GLIBC_PREREQ(2, 24)
#include <spawn.h>
extern char **environ;
#define MLF_GLIBC_SPAWN 1
#if __GLIBC_PREREQ(2, 29) && (defined(__USE_MISC) || defined(__USE_GNU))
/* glibc 2.29-2.36 export the ABI symbol but guard its <spawn.h> prototype under
 * __USE_GNU (2.37+ moved it to __USE_MISC). Provide the exact ABI prototype when
 * __USE_GNU is absent so 2.29+ keeps cwd spawn without enabling _GNU_SOURCE. */
#if !__GLIBC_PREREQ(2, 37) && !defined(__USE_GNU)
extern int posix_spawn_file_actions_addchdir_np(posix_spawn_file_actions_t *restrict,
                                                const char *restrict);
#endif
#define MLF_GLIBC_SPAWN_CHDIR 1
#endif
#endif
#endif
#elif defined(__APPLE__)
#include <sys/event.h>
#include <crt_externs.h>
#include <spawn.h>
#endif

static MlfValue *os_getEnv(MlfValue *name) {
    const char *key = file_path(name);
    if (!*key || strchr(key,'=')) fail("IO error: getEnv failed");
    const char *text = getenv(key);
    if (!text) text = "";
    if (!valid_utf8((const unsigned char *)text,strlen(text))) fail("IO error: invalid UTF-8 input");
    return mlf_string(text,strlen(text));
}
static MlfValue *os_setEnv(MlfValue *name, MlfValue *contents) {
    /* Sequence the language operands explicitly; C argument evaluation order
     * must not choose which panic or path-validation failure is observed.
     * Extract raw byte pointers only after both operands are forced so a
     * Nursery inline string cannot move while its bytes pointer is held. */
    MlfObj *name_obj = expect(name, STRING);
    if (memchr(name_obj->as.string.bytes, 0, name_obj->as.string.length)) fail("file path contains NUL");
    MlfObj *contents_obj = expect(contents, STRING);
    if (memchr(contents_obj->as.string.bytes, 0, contents_obj->as.string.length)) fail("file path contains NUL");
    int rc = setenv(name_obj->as.string.bytes, contents_obj->as.string.bytes, 1);
#if defined(MLF_RUNTIME_H)
    MLF_KEEP_ALIVE(name_obj);
    MLF_KEEP_ALIVE(contents_obj);
#endif
    if (rc) fail("IO error: setEnv failed");
    return mlf_constructor(1,0);
}
static MlfValue *os_unsetEnv(MlfValue *name) {
    if (unsetenv(file_path(name))) fail("IO error: unsetEnv failed");
    return mlf_constructor(1,0);
}
static MlfValue *os_directoryExists(MlfValue *name) {
    struct stat st;
    return mlf_boolean(!stat(file_path(name),&st) && S_ISDIR(st.st_mode));
}
static MLF_NOINLINE MlfValue *os_listDirectory(MlfValue *name) {
    DIR *dir = opendir(file_path(name));
    if (!dir) fail("IO error: listDirectory failed");
    size_t size = 0, capacity = 256;
    char *text = allocate(capacity);
    struct dirent *entry;
    errno = 0;
    while ((entry = readdir(dir))) {
        if (!strcmp(entry->d_name,".") || !strcmp(entry->d_name,"..")) continue;
        size_t n = strlen(entry->d_name) + 1;
        if (n > SIZE_MAX-size) fail("directory too large");
        if (size+n > capacity) { capacity = (size+n)*2; text = realloc(text,capacity); if (!text) fail("out of memory"); }
        memcpy(text+size,entry->d_name,n); size += n;
        errno = 0;
    }
    int failed = errno;
    if (closedir(dir)) failed = 1;
    if (failed) { free(text); fail("IO error: listDirectory failed"); }
    if (!valid_utf8((unsigned char *)text,size)) { free(text); fail("IO error: invalid UTF-8 input"); }
    MlfValue *result = mlf_string(text,size); free(text); return result;
}
static intptr_t os_file_lock(const char *path) {
    int fd = open(path,O_RDWR|O_CREAT|O_CLOEXEC,0600);
    struct flock lock = {0}; lock.l_type = F_WRLCK; lock.l_whence = SEEK_SET;
    if (fd < 0) return -1;
    while (fcntl(fd,F_SETLKW,&lock) < 0) if (errno != EINTR) { close(fd); return -1; }
    return fd;
}
/* Non-blocking exclusive lock attempt for cooperative schedulers.
 * Returns fd >= 0 on success, -2 if held by another process, -1 on error. */
static intptr_t os_try_file_lock(const char *path) {
    int fd = open(path,O_RDWR|O_CREAT|O_CLOEXEC,0600);
    struct flock lock = {0}; lock.l_type = F_WRLCK; lock.l_whence = SEEK_SET;
    if (fd < 0) return -1;
    for (;;) {
        if (fcntl(fd,F_SETLK,&lock) == 0) return fd;
        if (errno == EINTR) continue;
        int blocked = (errno == EACCES || errno == EAGAIN);
        close(fd);
        return blocked ? -2 : -1;
    }
}
static MlfValue *os_acquireFileLock(MlfValue *name) {
    intptr_t handle = os_file_lock(file_path(name));
    if (handle < 0) fail("IO error: acquireFileLock failed");
    return small(handle);
}
static MlfValue *os_releaseFileLock(MlfValue *handle) {
    int fd = (int)bounded_integer(handle,INT_MAX,"invalid file lock");
    if (close(fd)) fail("IO error: releaseFileLock failed");
    return mlf_constructor(1,0);
}

/* cwd, plus NUL-terminated fields: timeout seconds, stdin file, stdout file,
 * stderr file, executable, arguments. Empty redirections inherit streams;
 * equal nonempty stdout/stderr paths share one descriptor. No shell is used. */
static MLF_NOINLINE MlfValue *os_runProcess(MlfValue *directory, MlfValue *specification) {
    MlfObj *dir_obj = expect(directory, STRING);
    if (memchr(dir_obj->as.string.bytes, 0, dir_obj->as.string.length)) fail("file path contains NUL");
    MlfObj *spec_obj = expect(specification, STRING);
    size_t length = spec_obj->as.string.length, count = 0;
    const char *text = spec_obj->as.string.bytes;
    if (!length || text[length-1]) fail("IO error: invalid process specification");
    for (size_t i=0; i<length; ++i) if (!text[i]) ++count;
    if (count < 5) fail("IO error: invalid process specification");
    char **parts = allocate((count+1)*sizeof(char *));
    const char *cwd = dir_obj->as.string.bytes;
    text = spec_obj->as.string.bytes;
    size_t j=0; parts[j++] = (char *)text;
    for (size_t i=0; i+1<length; ++i) if (!text[i]) parts[j++] = (char *)text+i+1;
    parts[count] = NULL;
    char *end; errno=0;
    long seconds = strtol(parts[0],&end,10);
    if (errno || *end || seconds <= 0 || seconds > 2147483647 || !*parts[4]) { free(parts); fail("IO error: invalid process specification"); }
    /* Build workers belong to a runner-owned lifetime. Descendants must stay
     * in that process group so the guardian can clean them after worker,
     * coordinator, or runner death. The exact group check rejects stale env. */
    const char *scope = getenv("MLF_BUILD_SCOPE");
    char *scope_end = NULL;
    long scope_id = scope && *scope ? strtol(scope,&scope_end,10) : 0;
    int supervised = scope_id > 0 && scope_end && !*scope_end && scope_id == (long)getpgrp();
    fflush(NULL);
#if defined(__APPLE__) || defined(MLF_GLIBC_SPAWN)
    pid_t pid = -1;
    /* An explicit cwd is safe for an absolute executable with inherited
     * streams. Relative executables still use execvp after chdir for PATH
     * resolution. Any failed or unavailable spawn operation falls back. */
    if ((!*cwd || parts[4][0] == '/') && !*parts[1] && !*parts[2] && !*parts[3]) {
        posix_spawnattr_t attributes;
        if (!posix_spawnattr_init(&attributes)) {
            int ready = supervised ||
                (!posix_spawnattr_setpgroup(&attributes,0) &&
                 !posix_spawnattr_setflags(&attributes,POSIX_SPAWN_SETPGROUP));
            posix_spawn_file_actions_t *actions = NULL;
#if defined(__MAC_26_0) && __MAC_OS_X_VERSION_MAX_ALLOWED >= __MAC_26_0
            posix_spawn_file_actions_t local;
            if (*cwd && ready) {
                ready = 0;
                if (__builtin_available(macOS 26.0, *)) {
                    if (!posix_spawn_file_actions_init(&local)) {
                        actions = &local;
                        ready = !posix_spawn_file_actions_addchdir(actions,cwd);
                    }
                }
            }
#elif defined(MLF_GLIBC_SPAWN_CHDIR)
            posix_spawn_file_actions_t local;
            if (*cwd && ready) {
                ready = !posix_spawn_file_actions_init(&local);
                if (ready) {
                    actions = &local;
                    ready = !posix_spawn_file_actions_addchdir_np(actions,cwd);
                }
            }
#else
            if (*cwd) ready = 0;
#endif
#if defined(__APPLE__)
            char **environment = *_NSGetEnviron();
#else
            char **environment = environ;
#endif
            pid_t spawned;
            if (ready && !posix_spawnp(&spawned,parts[4],actions,&attributes,
                                      parts+4,environment)) pid = spawned;
            if (actions) posix_spawn_file_actions_destroy(actions);
            /* A failed spawn leaves its PID unspecified; never use it. */
            posix_spawnattr_destroy(&attributes);
        }
    }
    if (pid < 0) pid = fork();
#else
    pid_t pid = fork();
#endif
    if (pid < 0) { free(parts); fail("IO error: runProcess failed"); }
    if (!pid) {
        /* Only the child establishes its group. Concurrent parent/child
         * setpgid calls can fail with EPERM on Darwin. Verify the required
         * postcondition if the group was already established by the host. */
        if (!supervised && setpgid(0,0) && getpgrp()!=getpid()) _exit(126);
        if (*cwd && chdir(cwd)) _exit(126);
        for (int i=0;i<3;++i) {
            if (i==2 && *parts[3] && !strcmp(parts[2],parts[3])) { if (dup2(1,2)<0) _exit(126); continue; }
            if (!*parts[i+1]) continue;
            int fd = open(parts[i+1],i ? O_WRONLY|O_CREAT|O_TRUNC : O_RDONLY,0666);
            if (fd<0 || dup2(fd,i)<0) _exit(126);
            if (fd!=i) close(fd);
        }
        execvp(parts[4],parts+4);
        _exit(errno==ENOENT ? 127 : 126);
    }
    free(parts);
#if defined(MLF_RUNTIME_H)
    MLF_KEEP_ALIVE(dir_obj);
    MLF_KEEP_ALIVE(spec_obj);
#endif
    struct timespec start,now,pause = {0,10000000};
    if (clock_gettime(CLOCK_MONOTONIC,&start)) { kill(-pid,SIGKILL); kill(pid,SIGKILL); waitpid(pid,NULL,0); fail("IO error: runProcess failed"); }
    /* Readiness only shortens the existing pause. waitpid remains the sole
     * status/reaping authority; unsupported hosts retain the old path. */
    int ready_fd = -1;
#if defined(__linux__) && defined(SYS_pidfd_open)
    struct sigaction child_action;
    if (!sigaction(SIGCHLD,NULL,&child_action) &&
        child_action.sa_handler == SIG_DFL && !(child_action.sa_flags & SA_NOCLDWAIT))
        ready_fd = (int)syscall(SYS_pidfd_open,(long)pid,0L);
#elif defined(__APPLE__)
    struct sigaction child_action;
    if (!sigaction(SIGCHLD,NULL,&child_action) &&
        child_action.sa_handler == SIG_DFL && !(child_action.sa_flags & SA_NOCLDWAIT)) {
        ready_fd = kqueue();
        if (ready_fd>=0) {
            struct kevent change;
            EV_SET(&change,(uintptr_t)pid,EVFILT_PROC,EV_ADD|EV_ONESHOT,NOTE_EXIT,0,NULL);
            if (fcntl(ready_fd,F_SETFD,FD_CLOEXEC)<0 ||
                kevent(ready_fd,&change,1,NULL,0,NULL)<0) {
                close(ready_fd); ready_fd = -1;
            }
        }
    }
#endif
    int status;
    for (;;) {
        pid_t done = waitpid(pid,&status,WNOHANG);
        if (done == pid) break;
        if (done<0 && errno!=EINTR) {
            if (ready_fd>=0) close(ready_fd);
            fail("IO error: runProcess failed");
        }
        clock_gettime(CLOCK_MONOTONIC,&now);
        if (now.tv_sec-start.tv_sec >= seconds && (now.tv_sec-start.tv_sec>seconds || now.tv_nsec>=start.tv_nsec)) {
            /* A timed-out supervised subprocess invalidates the whole action.
             * Killing its enclosing scope also stops grandchildren. */
            if (ready_fd>=0) close(ready_fd);
            kill(supervised ? -getpgrp() : -pid,SIGKILL); kill(pid,SIGKILL); while (waitpid(pid,&status,0)<0 && errno==EINTR) {}
            return small(124);
        }
#if defined(__linux__) && defined(SYS_pidfd_open)
        if (ready_fd>=0) {
            struct pollfd event = {ready_fd,POLLIN,0};
            int ready = poll(&event,1,10);
            if (ready>=0 && !(event.revents & (POLLERR|POLLNVAL))) continue;
            if (ready<0 && errno==EINTR) continue;
            /* Disable an unusable wake source, without repeated-error spins.
             * Linux close is not retried: its fd number may already be free. */
            close(ready_fd); ready_fd = -1;
        }
#elif defined(__APPLE__)
        if (ready_fd>=0) {
            struct kevent event;
            int ready = kevent(ready_fd,NULL,0,&event,1,&pause);
            if (ready==0 || (ready==1 && event.ident==(uintptr_t)pid &&
                event.filter==EVFILT_PROC && !(event.flags&EV_ERROR) &&
                (event.fflags&NOTE_EXIT))) continue;
            if (ready<0 && errno==EINTR) continue;
            close(ready_fd); ready_fd = -1;
        }
#endif
        nanosleep(&pause,NULL);
    }
    if (ready_fd>=0) close(ready_fd);
    return small(WIFEXITED(status) ? WEXITSTATUS(status) : 128+WTERMSIG(status));
}

#endif
/* SHA-256, streaming binary files; independent of text encoding and tools. */
#if defined(__APPLE__) && !defined(MLF_TEST_FORCE_PORTABLE_SHA256)
#include <CommonCrypto/CommonDigest.h>
#else
#include "mlf_build_runner_hash.h"
#endif
static MLF_NOINLINE MlfValue *os_fileDigest(MlfValue *name) {
    FILE *file = fopen(file_path(name),"rb");
    if (!file) fail("IO error: fileDigest failed");
#if defined(__APPLE__) && !defined(MLF_TEST_FORCE_PORTABLE_SHA256)
    CC_SHA256_CTX context;
    if (!CC_SHA256_Init(&context)) { fclose(file); fail("IO error: fileDigest failed"); }
    unsigned char buffer[65536], digest[CC_SHA256_DIGEST_LENGTH];
    size_t n; int failed=0;
    while ((n=fread(buffer,1,sizeof(buffer),file))) {
        if (!CC_SHA256_Update(&context,buffer,(CC_LONG)n)) { failed=1; break; }
    }
    if(ferror(file))failed=1;
    if(fclose(file))failed=1;
    if(failed || !CC_SHA256_Final(digest,&context))fail("IO error: fileDigest failed");
    char hex[65];
    static const char digits[]="0123456789abcdef";
    for(int i=0;i<CC_SHA256_DIGEST_LENGTH;++i){hex[2*i]=digits[digest[i]>>4];hex[2*i+1]=digits[digest[i]&15];}
    hex[64]=0;
    return mlf_string(hex,64);
#else
    uint32_t h[8]={0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19};
    unsigned char buffer[65536],tail[128]={0};
    size_t n,remaining=0; uint64_t total=0;
    while ((n=fread(buffer,1,sizeof(buffer),file))) {
        total += n;
        size_t pos=0;
        if (remaining) { size_t take=n < 64-remaining ? n : 64-remaining; memcpy(tail+remaining,buffer,take); remaining+=take;pos+=take;if(remaining==64){build_sha_block(h,tail);remaining=0;} }
        pos += build_sha_full_blocks(h, buffer + pos, n - pos);
        if(pos<n){remaining=n-pos;memcpy(tail,buffer+pos,remaining);}
    }
    int failed=ferror(file);if(fclose(file))failed=1;if(failed)fail("IO error: fileDigest failed");
    size_t size=remaining<56?64:128;memset(tail+remaining,0,size-remaining);tail[remaining]=128;
    uint64_t bits=total*8;for(int i=0;i<8;++i)tail[size-1-i]=(unsigned char)(bits>>(8*i));
    build_sha_block(h,tail);if(size==128)build_sha_block(h,tail+64);
    char hex[65];for(int i=0;i<8;++i)snprintf(hex+8*i,9,"%08" PRIx32,h[i]);
    return mlf_string(hex,64);
#endif
}
#endif
