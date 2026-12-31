/* Private, single-coordinator reactor. Include after mlf_process_supervisor.h.
 * A wake is only a hint. The caller owns all reads, reaps and transitions. */
#ifndef MLF_REACTOR_H
#define MLF_REACTOR_H
#include <errno.h>
#include <limits.h>
#include <stdint.h>
#ifndef _WIN32
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <sys/event.h>
#elif defined(__linux__)
#include <sys/epoll.h>
#include <sys/syscall.h>
#endif

/* Negative means infinite. Clamp before scaling or narrowing. */
static inline int mlf_rx_timeout(double until,double now) {
    if(until<0.0) return -1;
    double left=until-now;
    if(!(left>0.0)) return 0;
    if(left>=(double)INT_MAX/1000.0) return INT_MAX;
    double ms=left*1000.0;
    int whole=(int)ms;
    return whole<INT_MAX && (double)whole<ms ? whole+1 : whole;
}
static inline struct timespec mlf_rx_delay(int ms) {
    return (struct timespec){ms/1000,(long)(ms%1000)*1000000L};
}

/* Private queue operations shared by the long-lived coordinator and
 * the short-lived guardian. No kernel event carries a userspace pointer. */
static inline int mlf_rx_open(void) {
#ifdef __APPLE__
    int q=kqueue();
    if(q>=0 && fcntl(q,F_SETFD,FD_CLOEXEC)<0) { close(q); return -1; }
    return q;
#elif defined(__linux__)
    return epoll_create1(EPOLL_CLOEXEC);
#else
    return -1;
#endif
}
static inline int mlf_rx_change(int q,int fd,pid_t child,int add) {
#ifdef __APPLE__
    struct kevent change;
    if(child>0) {
        EV_SET(&change,(uintptr_t)child,EVFILT_PROC,add ? (EV_ADD|EV_ONESHOT) : EV_DELETE,
               add ? NOTE_EXIT : 0,0,NULL);
    } else {
        EV_SET(&change,(uintptr_t)fd,EVFILT_READ,add ? EV_ADD : EV_DELETE,0,0,NULL);
    }
    if(kevent(q,&change,1,NULL,0,NULL)>=0) return 1;
    /* A delivered one-shot was already removed by the kernel. */
    return !add && child>0 && (errno==ENOENT || errno==ESRCH);
#elif defined(__linux__)
    (void)child;
    struct epoll_event ev={.events=EPOLLIN};
    return epoll_ctl(q,add ? EPOLL_CTL_ADD : EPOLL_CTL_DEL,fd,add ? &ev : NULL)==0;
#else
    (void)q; (void)fd; (void)child; (void)add;
    return 0;
#endif
}
#if defined(__linux__) && defined(SYS_pidfd_open)
static inline int mlf_rx_pidfd(pid_t child) {
    return (int)syscall(SYS_pidfd_open,(long)child,0L); /* CLOEXEC */
}
#endif
/* The caller owns any returned descriptor, even on a failed ADD. */
static inline int mlf_rx_watch_exit(int q,pid_t child,int *owned) {
    *owned=-1;
#if defined(__linux__) && defined(SYS_pidfd_open)
    *owned=mlf_rx_pidfd(child);
    if(*owned<0) return 0;
#elif !defined(__APPLE__)
    (void)q; (void)child; return 0;
#endif
    return q>=0 && mlf_rx_change(q,*owned,child,1);
}

static inline int mlf_rx_retry_ms(int ms) {
    return ms<0 || ms>5 ? 5 : ms;
}

/* One synchronous child needs only one descriptor, with waitpid as the
 * post-registration check. Never watch a PID that another reaper may reuse. */
static inline int mlf_rx_child_open(pid_t pid) {
#if defined(__APPLE__) || (defined(__linux__) && defined(SYS_pidfd_open))
    struct sigaction action;
    if(sigaction(SIGCHLD,NULL,&action) || action.sa_handler!=SIG_DFL ||
       (action.sa_flags&SA_NOCLDWAIT)) return -1;
#ifdef __APPLE__
    int q=mlf_rx_open();
    if(q>=0 && !mlf_rx_change(q,-1,pid,1)) { close(q); return -1; }
    return q;
#else
    return mlf_rx_pidfd(pid);
#endif
#else
    (void)pid;
    return -1;
#endif
}

/* The host supplies a positive signed 32-bit budget in seconds. Keep the
 * expiry test exact even for a long uptime and never round a live tail to 0. */
static inline int mlf_rx_child_ms(struct timespec start,struct timespec now,long seconds) {
    time_t elapsed=now.tv_sec-start.tv_sec;
    if(elapsed>seconds) return 0;
    int64_t ns=(seconds-elapsed)*INT64_C(1000000000)+start.tv_nsec-now.tv_nsec;
    if(ns<=0) return 0;
    int64_t ms=(ns+999999)/1000000;
    return ms>INT_MAX ? INT_MAX : (int)ms;
}

/* Return to waitpid after every hint, interrupt or failure. Retire a
 * broken descriptor once. A delivered kqueue one-shot is spent even if
 * status is not waitable yet. Never block on the empty queue again. */
static inline void mlf_rx_child_wait(int *source,int ms) {
    if(*source<0) {
        struct timespec delay=mlf_rx_delay(mlf_rx_retry_ms(ms));
        (void)nanosleep(&delay,NULL);
        return;
    }
#ifdef __APPLE__
    struct kevent event;
    struct timespec delay=mlf_rx_delay(ms);
    int n=kevent(*source,NULL,0,&event,1,&delay);
    if(n==0 || (n<0 && errno==EINTR)) return;
    /* One private watch. Even malformed replies only retire this source,
     * never select a PID or decide a child's status. */
#elif defined(__linux__) && defined(SYS_pidfd_open)
    struct pollfd event={*source,POLLIN,0};
    int n=poll(&event,1,ms);
    if(n==0 || (n<0 && errno==EINTR)) return;
    if(n==1 && (event.revents&(POLLIN|POLLHUP)) && !(event.revents&(POLLERR|POLLNVAL))) return;
#endif
    close(*source);
    *source=-1;
}

/* A temporary wait borrows up to three fds, including at most one owned pidfd. */
struct mlf_rx {
    struct pollfd *fds;
    size_t count;
    int queue,owned,ready,degraded;
};
static inline struct mlf_rx mlf_rx_begin(struct pollfd *fds) {
    struct mlf_rx rx={fds,0,mlf_rx_open(),-1,0,0};
    if(rx.queue<0) rx.degraded=1;
    return rx;
}
static inline void mlf_rx_read(struct mlf_rx *rx,int fd) {
    if(fd<0) { rx->degraded=1; return; }
    rx->fds[rx->count++]=(struct pollfd){fd,POLLIN,0};
    if(!rx->degraded && !mlf_rx_change(rx->queue,fd,0,1)) rx->degraded=1;
}
/* Only inspect an owned direct child. Absence (including ECHILD) sends
 * control back to the owner's error path, never to a guessed PID. */
static inline int mlf_rx_check(pid_t pid) {
    siginfo_t si={0};
    int rc=waitid(P_PID,(id_t)pid,&si,WEXITED|WNOHANG|WNOWAIT);
    return rc<0 ? -1 : si.si_pid==pid;
}
#ifdef __APPLE__
/* A failed PROC ADD (ESRCH) or NOTE_EXIT can precede waitable status.
 * Share one budget across a delivered batch. Bound both the number
 * of probes and the time available for microsecond backoff. */
static inline double mlf_rx_exit_limit(double until) {
    double limit=mlf_process_monotonic_seconds()+0.001;
    return until>=0.0 && until<limit ? until : limit;
}
static inline int mlf_rx_confirm_exit(pid_t pid,double limit) {
    int ready=mlf_rx_check(pid);
    const struct timespec delay={0,1000};
    for(int i=0;!ready && i<1000 && mlf_process_monotonic_seconds()+0.000001<limit;++i) {
        (void)nanosleep(&delay,NULL);
        ready=mlf_rx_check(pid);
    }
    return ready;
}
#endif
/* Check after ADD even if registration failed. Inspect errno before
 * waitid, and only if we actually submitted a change to kqueue. */
static inline int mlf_rx_register_exit(int q,pid_t pid,int *owned,double until,int *ready) {
    int armed=mlf_rx_watch_exit(q,pid,owned);
#ifdef __APPLE__
    if(!armed && q>=0 && errno==ESRCH) {
        *ready=mlf_rx_confirm_exit(pid,mlf_rx_exit_limit(until));
        return 0;
    }
#else
    (void)until;
#endif
    *ready=mlf_rx_check(pid);
    return armed;
}
static inline void mlf_rx_exit(struct mlf_rx *rx,pid_t pid,double until) {
    if(rx->ready) return;
    if(pid<=0 || mlf_rx_check(pid)!=0) { rx->ready=1; return; }
    int ready;
    if(!mlf_rx_register_exit(rx->queue,pid,&rx->owned,until,&ready)) rx->degraded=1;
    if(rx->owned>=0) rx->fds[rx->count++]=(struct pollfd){rx->owned,POLLIN,0};
    if(ready!=0) rx->ready=1;
}

/* Only incomplete coverage or a failed backend permits a short recheck.
 * Retain all available pipes and pidfds. Avoid spinning on a broken fd. */
static inline void mlf_rx_fallback(struct mlf_rx *rx,double until) {
    int ms=mlf_rx_timeout(until,mlf_process_monotonic_seconds());
    if(!ms) return;
    ms=mlf_rx_retry_ms(ms);
    if(rx && rx->count && (size_t)(nfds_t)rx->count==rx->count) {
        int n=poll(rx->fds,(nfds_t)rx->count,ms);
        if(!n || (n<0 && errno==EINTR)) return;
        if(n>0) for(size_t i=0;i<rx->count;++i)
            if(rx->fds[i].revents&(POLLIN|POLLHUP)) return;
    }
    struct timespec delay=mlf_rx_delay(ms);
    (void)nanosleep(&delay,NULL);
}
/* Drain a bounded batch. Only the owner pump reads reports and reaps.
 * Before trusting a consumed one-shot, confirm its zombie remains visible.
 * If not, the caller must invalidate the queue and recheck within 5 ms. */
static inline int mlf_rx_events(int q,double until) {
    int ms=mlf_rx_timeout(until,mlf_process_monotonic_seconds());
    if(!ms) return 1;
#ifdef __APPLE__
    struct kevent ev[32];
    struct timespec delay=mlf_rx_delay(ms<0 ? 0 : ms);
    int n=kevent(q,NULL,0,ev,32,ms<0 ? NULL : &delay);
    if(n<0) return errno==EINTR;
    double limit=mlf_rx_exit_limit(until);
    for(int i=0;i<n;++i) {
        if(ev[i].flags&EV_ERROR) return 0;
        if(ev[i].filter==EVFILT_READ) continue;
        if(ev[i].filter!=EVFILT_PROC || !(ev[i].fflags&NOTE_EXIT) ||
           !ev[i].ident || ev[i].ident>(uintptr_t)INT_MAX ||
           mlf_rx_confirm_exit((pid_t)ev[i].ident,limit)!=1) return 0;
    }
    return 1;
#elif defined(__linux__)
    struct epoll_event ev[32];
    int n=epoll_wait(q,ev,32,ms);
    if(n<0) return errno==EINTR;
    for(int i=0;i<n;++i) if(!(ev[i].events&(EPOLLIN|EPOLLHUP))) return 0;
    return 1;
#else
    (void)q; return 0;
#endif
}
static inline void mlf_rx_wait(struct mlf_rx *rx,double until) {
    if(!rx->ready && (rx->degraded || !mlf_rx_events(rx->queue,until)))
        mlf_rx_fallback(rx,until);
}
static inline void mlf_rx_end(struct mlf_rx *rx) {
    if(rx->queue>=0) close(rx->queue);
    if(rx->owned>=0) close(rx->owned);
}
#else
#include <stdlib.h>
#include <windows.h>

/* Reserve INFINITE for the absence of a deadline. */
static inline DWORD mlf_rx_timeout(double until,double now) {
    if(until<0.0) return INFINITE;
    double left=until-now;
    if(!(left>0.0)) return 0;
    if(left>=(double)(INFINITE-1)/1000.0) return INFINITE-1;
    double ms=left*1000.0;
    DWORD whole=(DWORD)ms;
    return whole<INFINITE-1 && (double)whole<ms ? whole+1 : whole;
}
/* Apply the retry bound after rounding. A synthetic now + 0.005 can round up to 6 ms. */
static inline DWORD mlf_rx_wait_ms(double until,DWORD cap) {
    if(until<0.0) return cap;
    DWORD ms=mlf_rx_timeout(until,mlf_process_monotonic_seconds());
    return ms>cap ? cap : ms;
}
static VOID CALLBACK mlf_rx_signal(PTP_CALLBACK_INSTANCE instance,PVOID event,PTP_WAIT wait,TP_WAIT_RESULT result) {
    (void)instance; (void)wait; (void)result;
    SetEvent((HANDLE)event);
}
/* Each handle is a distinct, borrowed process handle. The coordinator
 * keeps every one open until the last callback has been drained. */
static inline DWORD mlf_rx_wait_handles(const HANDLE *handles,size_t count,double until,DWORD cap) {
    if(!count) { SetLastError(ERROR_INVALID_PARAMETER); return WAIT_FAILED; }
    if(count<=MAXIMUM_WAIT_OBJECTS) {
        DWORD ms=mlf_rx_wait_ms(until,cap);
        return count==1 ? WaitForSingleObject(handles[0],ms)
                        : WaitForMultipleObjects((DWORD)count,handles,FALSE,ms);
    }
    PTP_WAIT *waits=count<=SIZE_MAX/sizeof(*waits) ? calloc(count,sizeof(*waits)) : NULL;
    if(!waits) { SetLastError(ERROR_NOT_ENOUGH_MEMORY); return WAIT_FAILED; }
    HANDLE event=CreateEventW(NULL,TRUE,FALSE,NULL);
    size_t n=0;
    DWORD status=WAIT_FAILED;
    if(event) {
        for(;n<count;++n) {
            waits[n]=CreateThreadpoolWait(mlf_rx_signal,event,NULL);
            if(!waits[n]) break;
            SetThreadpoolWait(waits[n],handles[n],NULL);
        }
        if(n==count) {
            /* Catch exits during registration without waiting for dispatch.
             * The one-shot manual event also holds any wake after this scan. */
            for(size_t i=0;i<count;++i) {
                status=WaitForSingleObject(handles[i],0);
                if(status!=WAIT_TIMEOUT) break;
            }
            if(status==WAIT_TIMEOUT)
                status=WaitForSingleObject(event,mlf_rx_wait_ms(until,cap));
        }
    }
    DWORD error=GetLastError();
    for(size_t i=0;i<n;++i) SetThreadpoolWait(waits[i],NULL,NULL);
    for(size_t i=0;i<n;++i) {
        WaitForThreadpoolWaitCallbacks(waits[i],TRUE);
        CloseThreadpoolWait(waits[i]);
    }
    if(event) CloseHandle(event);
    free(waits);
    if(status==WAIT_FAILED) SetLastError(error);
    return status;
}
/* GetTickCount64 and the synchronous host budget are already in ms.
 * Split very long finite waits without ever passing the INFINITE sentinel. */
static inline DWORD mlf_rx_wait_process(HANDLE process,ULONGLONG budget) {
    ULONGLONG start=GetTickCount64(),elapsed=0;
    do {
        ULONGLONG left=budget-elapsed;
        DWORD ms=left>=INFINITE ? INFINITE-1 : (DWORD)left;
        DWORD status=mlf_rx_wait_handles(&process,1,-1.0,ms);
        if(status!=WAIT_TIMEOUT) return status;
        elapsed=GetTickCount64()-start;
    } while(elapsed<budget);
    return WAIT_TIMEOUT;
}
#endif

/* Timer-only wait. No descriptor creation or process dispatch. Callers
 * bound each slice to one second and recheck their own absolute deadlines. */
static inline void mlf_rx_pause(uint32_t ms) {
#ifdef _WIN32
    Sleep(ms);
#else
    double until=mlf_process_monotonic_seconds()+(double)ms/1000.0;
    int left=(int)ms;
    while(left>0) {
        struct timespec delay=mlf_rx_delay(left);
        if(!nanosleep(&delay,NULL) || errno!=EINTR) break;
        left=mlf_rx_timeout(until,mlf_process_monotonic_seconds());
    }
#endif
}
#endif
