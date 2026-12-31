/* Standalone POSIX stress probe. Build from the repository root:
 * clang -std=c11 -O2 -DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR \
 *   tests/native/reactor_stress.c runtime/mlf_runtime.c \
 *   $(pkg-config --cflags --libs gmp) -lm -o /tmp/reactor-stress
 * Run with a soft fd limit >= 256 and MLF_GC_VERIFY=2. All substitutions
 * are local to this test TU, including the last-check-to-wait signal. */
#define _POSIX_C_SOURCE 200809L
#define _DEFAULT_SOURCE 1
#define _DARWIN_C_SOURCE 1
#include <assert.h>
#include <errno.h>
#include <float.h>
#include <signal.h>
#include <unistd.h>
#include <sys/wait.h>
#include "../../runtime/mlf_runtime.h"

static int deny_queue,deny_exit,interrupts,signal_in_wait,exit_registered;
static pid_t owner;
static int forbidden=-1,permit_case,release_during_registration=-1;
static unsigned fallbacks,adds,deletes;
static int reject_add,reject_delete;
static int change_request(int add) {
    if(add) ++adds; else ++deletes;
    if(add ? reject_add : reject_delete) { errno=EIO; return -1; }
    return 0;
}
static void gate(int fd,int sending);
static void registration(pid_t child) {
    if(release_during_registration<0) return;
    gate(release_during_registration,1);
    release_during_registration=-1;
    siginfo_t si={0};
    assert(!waitid(P_PID,(id_t)child,&si,WEXITED|WNOWAIT));
    assert(si.si_pid==child);
}

static int before_wait(void) {
    if(interrupts>0) { --interrupts; errno=EINTR; return -1; }
    if(signal_in_wait && getpid()!=owner && exit_registered) {
        signal_in_wait=0;
        assert(raise(SIGTERM)==0);
    }
    return 0;
}
#ifdef __linux__
#include <sys/epoll.h>
#include <sys/syscall.h>
#ifdef TEST_NO_PIDFD
#undef SYS_pidfd_open
#endif
static int test_ctl(int queue,int op,int fd,struct epoll_event *event) {
    if(op==EPOLL_CTL_ADD) assert(fd!=forbidden);
    if(change_request(op==EPOLL_CTL_ADD)) return -1;
    return epoll_ctl(queue,op,fd,event);
}
#define epoll_ctl test_ctl
static int test_epoll(int flags) {
    if(deny_queue) { errno=EMFILE; return -1; }
    return epoll_create1(flags);
}
static int test_wait(int fd,struct epoll_event *events,int count,int timeout) {
    if(before_wait()) return -1;
    return epoll_wait(fd,events,count,timeout);
}
#define epoll_create1 test_epoll
#define epoll_wait test_wait
#ifdef SYS_pidfd_open
static long test_pidfd(long number,long child,long flags) {
    assert(number==SYS_pidfd_open);
    registration((pid_t)child);
    if(deny_exit) { errno=deny_exit; return -1; }
    long fd=syscall(number,child,flags);
    if(fd>=0) exit_registered=1;
    return fd;
}
#define syscall test_pidfd
#endif
#elif defined(__APPLE__)
#include <sys/event.h>
static int event_error;
/* Model NOTE_EXIT or ESRCH arriving before a real zombie is visible. */
static int hide_status,hide_after_add;
static int test_waitid(idtype_t type,id_t pid,siginfo_t *info,int flags) {
    if(hide_status && (flags&WNOHANG)) {
        --hide_status;
        *info=(siginfo_t){0};
        return 0;
    }
    return waitid(type,pid,info,flags);
}
#define waitid test_waitid
static int test_queue(void) {
    if(deny_queue) { errno=EMFILE; return -1; }
    return kqueue();
}
static int test_event(int fd,const struct kevent *changes,int n,struct kevent *ev,
                      int cap,const struct timespec *delay) {
    if(n && change_request((changes[0].flags&EV_ADD)!=0)) return -1;
    if(n && (changes[0].flags&EV_DELETE)) return kevent(fd,changes,n,ev,cap,delay);
    if(n && changes[0].filter==EVFILT_PROC) {
        registration((pid_t)changes[0].ident);
        hide_status=hide_after_add;
        if(deny_exit) { errno=deny_exit; return -1; }
        exit_registered=1;
    }
    if(n && changes[0].filter==EVFILT_READ) assert((int)changes[0].ident!=forbidden);
    if(!n && before_wait()) return -1;
    if(!n && event_error) {
        event_error=0;
        EV_SET(ev,0,EVFILT_PROC,EV_ERROR,0,ESRCH,NULL);
        return 1;
    }
    return kevent(fd,changes,n,ev,cap,delay);
}
#define kqueue test_queue
#define kevent(...) test_event(__VA_ARGS__)
#endif

#include <poll.h>
static int test_poll(struct pollfd *fds,nfds_t count,int ms) {
    for(nfds_t i=0;i<count;++i) assert(fds[i].fd!=forbidden);
    assert(ms>0 && ms<=5);
    ++fallbacks;
    if(before_wait()) return -1;
    return poll(fds,count,ms);
}
static ssize_t test_write(int fd,const void *p,size_t size);
#define write test_write
#define poll test_poll
/* Freeze only the completion driver's clock during the deadline checks.
 * The supervisor itself always uses the real clock, including shutdown. */
#define mlf_process_monotonic_seconds supervisor_clock
#include "../../runtime/mlf_process_supervisor.c"
#undef mlf_process_monotonic_seconds
static double completion_time;
double mlf_process_monotonic_seconds(void) {
    return completion_time ? completion_time : supervisor_clock();
}
#ifdef __APPLE__
#undef waitid
#endif
#undef poll
#undef write
static ssize_t test_write(int fd,const void *p,size_t size) {
    if(size==1 && *(const char *)p=='G' && permit_case==2) {
        errno=EPIPE; return -1;
    }
    ssize_t n=write(fd,p,size);
    if(size==sizeof(struct mlf_ps_child_result) && n==(ssize_t)size) {
        struct mlf_ps_child_result record;
        memcpy(&record,p,size);
        if(record.is_handshake) {
            if(permit_case==1) assert(raise(SIGTERM)==0);
            exit_registered=1;
        }
    }
    return n;
}

static void transfer(int fd,void *bytes,size_t size,int sending) {
    unsigned char *p=bytes;
    while(size) {
        ssize_t n=sending ? write(fd,p,size) : read(fd,p,size);
        if(n<0 && errno==EINTR) continue;
        assert(n>0);
        size-=(size_t)n; p+=n;
    }
}
static void gate(int fd,int sending) {
    char byte='x';
    transfer(fd,&byte,1,sending);
}
static int fd_count(void) {
    int count=0;
    for(int i=0;i<4096;++i)
        if(fcntl(i,F_GETFD)>=0) ++count;
    return count;
}
static void check_clean(int before) {
    assert(mlf_ps_active==NULL && mlf_ps_scopes==NULL && mlf_ps_queue<0);
    assert(waitpid(-1,NULL,WNOHANG)==-1 && errno==ECHILD);
    assert(fd_count()==before);
}

/* Simulate an embedding process forking between waits. The child cannot
 * modify the parent's queue or reuse a stale Darwin descriptor number. */
static void inherited_queue(struct mlf_ps_process *t) {
    int q=mlf_ps_queue,fd=t->guard_pidfd;
    assert(q>=0);
    pid_t copy=fork();
    assert(copy>=0);
    if(!copy) {
#ifdef __APPLE__
        assert(fcntl(q,F_GETFD)<0 && errno==EBADF);
        assert(dup2(t->result,q)==q);
#endif
        unsigned old=deletes;
        mlf_process_shutdown();
        assert(mlf_ps_queue<0 && !mlf_ps_active && !mlf_ps_scopes && deletes==old);
#ifdef __APPLE__
        assert(fcntl(q,F_GETFD)>=0);
#else
        assert(fcntl(q,F_GETFD)<0 && errno==EBADF);
#endif
        assert(fd<0 || (fcntl(fd,F_GETFD)<0 && errno==EBADF));
        _exit(0);
    }
    int status=0;
    assert(waitpid(copy,&status,0)==copy && WIFEXITED(status) && !WEXITSTATUS(status));
    assert(mlf_ps_queue==q && fcntl(q,F_GETFD)>=0);
    assert(fd<0 || fcntl(fd,F_GETFD)>=0);
}
static void brief_wait(void) {
    mlf_ps_wait_ready(mlf_process_monotonic_seconds()+0.003,NULL);
}

/* A real guardian report may arrive in pieces. Keep the writer alive
 * after close to distinguish sticky HUP from actual process exit. */
static void report_gap(int complete) {
    int data[2],ack[2],go[2];
    assert(!pipe(data) && !pipe(ack) && !pipe(go));
    assert(!fcntl(data[0],F_SETFL,O_NONBLOCK));
    pid_t pid=fork();
    assert(pid>=0);
    if(!pid) {
        close(data[0]);
        struct mlf_ps_child_result record={.code=7};
        transfer(data[1],&record,1,1); gate(ack[1],1); gate(go[0],0);
        if(complete) transfer(data[1],(char *)&record+1,sizeof(record)-1,1);
        close(data[1]); gate(ack[1],1); gate(go[0],0);
        _exit(0);
    }
    close(data[1]);
    struct mlf_ps_process t={.guard=pid,.control=-1,.result=data[0],.guard_pidfd=-1};
    mlf_ps_check_owner();
    mlf_ps_active=&t;
    gate(ack[0],0);
    assert(!mlf_ps_platform_poll(&t) && t.result_got==1 && !t.result_eof);
    int copy=dup(t.result);
    assert(copy>=0);
    reject_add=1; brief_wait(); reject_add=0;
    assert(mlf_ps_queue<0 && t.watch==MLF_PS_NONE);
    unsigned a=adds,d=deletes;
    brief_wait(); brief_wait();
    assert(adds==a+1 && t.watch==MLF_PS_RESULT_FD);
    inherited_queue(&t);
    gate(go[1],1); gate(ack[0],0);
    assert(!mlf_ps_platform_poll(&t) && t.result_eof && t.has_final_record==complete);
    forbidden=t.result;
    reject_delete=!complete;
    brief_wait();
    assert(deletes==d+1);
    if(reject_delete) {
        assert(t.watch==MLF_PS_NONE && mlf_ps_queue<0);
        reject_delete=0;
        brief_wait();
    }
#if defined(__APPLE__) || defined(SYS_pidfd_open)
    assert(t.watch==MLF_PS_GUARD_WATCH);
    inherited_queue(&t);
    brief_wait();
    assert(adds==a+2);
#else
    assert(t.watch==MLF_PS_NONE && mlf_ps_queue<0);
#endif
    mlf_ps_wait_ready(mlf_process_monotonic_seconds()+0.01,&t);
    forbidden=-1;
    gate(go[1],1);
    while(!mlf_ps_poll_task(&t)) mlf_ps_wait_ready(-1,NULL);
    assert(t.watch==MLF_PS_NONE && t.guard_pidfd<0 && t.result<0);
#if defined(__APPLE__) || defined(SYS_pidfd_open)
    assert(deletes==d+2);
#endif
    close(copy);
    assert(t.exit_code==(complete ? 7 : 126));
    assert(!!t.cleanup_error==!complete);
    close(ack[0]); close(ack[1]); close(go[0]); close(go[1]);
}

static void child_exit(void) {
    int gatefd[2];
    assert(!pipe(gatefd));
    pid_t child=fork();
    assert(child>=0);
    if(!child) { gate(gatefd[0],0); _exit(7); }
    struct pollfd slots[2];
    struct mlf_rx rx=mlf_rx_begin(slots);
    mlf_rx_read(&rx,gatefd[0]);
    mlf_rx_exit(&rx,child,-1);
    if(deny_exit || deny_queue) assert(rx.degraded);
    /* No notification yet. Interruptions and failed registrations must
     * return to the owner without consuming the child. */
    mlf_rx_wait(&rx,mlf_process_monotonic_seconds()+0.02);
    mlf_rx_end(&rx);
    assert(mlf_rx_check(child)==0);
    gate(gatefd[1],1);
    siginfo_t si={0};
    assert(!waitid(P_PID,(id_t)child,&si,WEXITED|WNOWAIT));
    rx=mlf_rx_begin(slots);
    mlf_rx_exit(&rx,child,-1);
    assert(rx.ready);
    mlf_rx_wait(&rx,-1); mlf_rx_end(&rx);
    int status=0;
    assert(waitpid(child,&status,WNOHANG)==child && WEXITSTATUS(status)==7);
    close(gatefd[0]); close(gatefd[1]);
}

static void registration_race(void) {
    int fds[2];
    assert(!pipe(fds));
    pid_t child=fork();
    assert(child>=0);
    if(!child) { gate(fds[0],0); _exit(0); }
    struct pollfd slot;
    struct mlf_rx rx=mlf_rx_begin(&slot);
    release_during_registration=fds[1];
#if defined(__linux__) && !defined(SYS_pidfd_open)
    registration(child);
#endif
    mlf_rx_exit(&rx,child,-1);
    assert(release_during_registration<0 && rx.ready);
    mlf_rx_wait(&rx,-1); mlf_rx_end(&rx);
    assert(waitpid(child,NULL,WNOHANG)==child);
    close(fds[0]); close(fds[1]);
}
#if defined(__APPLE__) || defined(SYS_pidfd_open)
/* Force exit between the precheck and a failed ADD. On Linux this fails
 * epoll_ctl after obtaining a real pidfd. Keep the queue and no extra fd. */
static void failed_exit_add(void) {
    int fds[2];
    assert(!pipe(fds));
    pid_t child=fork();
    assert(child>=0);
    if(!child) { gate(fds[0],0); _exit(0); }
    struct mlf_ps_process t={.guard=child,.control=-1,.result=-1,.guard_pidfd=-1,.result_eof=1};
    mlf_ps_check_owner();
    mlf_ps_active=&t;
    int q=mlf_ps_queue=mlf_rx_open();
    assert(q>=0);
    int before=fd_count();
    unsigned a=adds;
    release_during_registration=fds[1];
#ifdef __APPLE__
    deny_exit=ESRCH;
#else
    reject_add=1;
#endif
    mlf_ps_wait_all(-1);
    deny_exit=reject_add=0;
    assert(release_during_registration<0 && adds==a+1);
    assert(mlf_ps_queue==q && fcntl(q,F_GETFD)>=0 && fd_count()==before);
    assert(t.guard_pidfd<0 && t.watch==MLF_PS_NONE);
    assert(waitpid(child,NULL,WNOHANG)==child);
    mlf_ps_drop_queue(0); mlf_ps_active=NULL;
    close(fds[0]); close(fds[1]);
}
#endif
#ifdef __APPLE__
static void early_exit(void) {
    hide_after_add=1;
    failed_exit_add();
    assert(!hide_status);
    hide_after_add=0;
    int fds[2];
    assert(!pipe(fds));
    pid_t child=fork();
    assert(child>=0);
    if(!child) { gate(fds[0],0); _exit(0); }
    int q=mlf_rx_open();
    assert(q>=0 && mlf_rx_change(q,-1,child,1));
    release_during_registration=fds[1];
    registration(child);
    hide_status=1;
    assert(mlf_rx_events(q,-1) && !hide_status);
    /* A spent deadline still permits the initial check, never a retry. */
    hide_status=2;
    assert(!mlf_rx_confirm_exit(child,mlf_rx_exit_limit(0)) && hide_status==1);
    hide_status=0;
    assert(waitpid(child,NULL,WNOHANG)==child);
    close(q); close(fds[0]); close(fds[1]);
}
#endif
static void broken_permit(void) {
    mlf_process_options opts={1,1,1};
    mlf_process_scope s;
    mlf_process_handle h;
    mlf_process_outcome o;
    const char *args[]={"/bin/true",NULL};
    mlf_process_spec spec={.executable=args[0],.argv=args};
    assert(!mlf_process_scope_create(&opts,&s));
    assert(!mlf_process_submit(s,&spec,&h));
    assert(!mlf_process_await(s,h,5,&o));
    assert(!o.cleanup_error && o.exit_code==(permit_case==1 ? 125 : 126));
    assert(!mlf_process_scope_close(s,MLF_PROCESS_CLOSE_JOIN));
}
static const char *self;
static mlf_process_scope start_group(int count,int *release) {
    int ready[2],go[2];
    assert(!pipe(ready) && !pipe(go));
    char a[32],b[32];
    snprintf(a,sizeof(a),"%d",ready[1]); snprintf(b,sizeof(b),"%d",go[0]);
    const char *args[]={self,"worker",a,b,signal_in_wait ? "1" : "0",NULL};
    mlf_process_spec spec={.executable=self,.argv=args};
    mlf_process_scope s;
    mlf_process_options options={(uint32_t)count,1,(uint32_t)count};
    assert(mlf_process_scope_create(&options,&s)==MLF_PROCESS_OK);
    for(int i=0;i<count;++i) {
        mlf_process_handle h;
        assert(mlf_process_submit(s,&spec,&h)==MLF_PROCESS_OK);
        assert(h.scope==s && h.slot==(uint32_t)i);
    }
    close(go[0]); close(ready[1]);
    if(!signal_in_wait) for(int i=0;i<count;++i) gate(ready[0],0);
    close(ready[0]);
    *release=go[1];
    return s;
}
static void exercise_group(int count) {
    int release;
    mlf_process_scope s=start_group(count,&release);
    mlf_process_event event;
    if(!signal_in_wait) {
        assert(mlf_process_wait_next(s,0,&event)==MLF_PROCESS_WOULD_BLOCK);
        assert(mlf_process_wait_next(s,0.002,&event)==MLF_PROCESS_WAIT_TIMEOUT);
        for(int i=0;i<count;++i) gate(release,1);
    }
    int seen[100]={0};
    for(int i=0;i<count;++i) {
        assert(mlf_process_wait_next(s,10,&event)==MLF_PROCESS_OK);
        assert(event.handle.scope==s && event.handle.slot<(uint32_t)count);
        assert(!seen[event.handle.slot]++);
        assert(!event.outcome.cleanup_error);
        assert(event.outcome.exit_code==(signal_in_wait ? 125 : 7));
    }
    assert(mlf_process_poll(s,&event)==MLF_PROCESS_EMPTY);
    assert(mlf_process_scope_close(s,MLF_PROCESS_CLOSE_JOIN)==MLF_PROCESS_OK);
    close(release);
}

/* Exercise primitive 94 through the IO driver with an unrelated active
 * lifetime. No timer means EMPTY even for an indefinite wait. */
static MlfValue *scope_value,*timer,*early;
static unsigned stage;
static const char *bad_wait;
static MlfValue *pass(MlfEnv *env,MlfValue *value) {
    (void)env; return mlf_prim1(0,value);
}
static MlfValue *poison(MlfEnv *env,MlfValue *value) {
    (void)env; (void)value; abort();
}
static MlfValue *drive(MlfEnv *env,MlfValue *value) {
    (void)env;
    MlfValue *op;
    static const char *expected[]={
        NULL,NULL,NULL,"1","1","1",NULL,"1","0","1",NULL,"0",NULL,"3",
        NULL,"-1",NULL,"4294967295",NULL,"500","500","375","0","4294967170",
        "0","-1","1",NULL,"-3"
    };
    assert(stage<sizeof(expected)/sizeof(expected[0]));
    if(expected[stage]) assert(mlf_truth(mlf_eq_int(value,mlf_integer(expected[stage]))));
    switch(stage++) {
    case 0:
        scope_value=value;
        op=mlf_prim3(85,scope_value,mlf_closure(pass,mlf_env_new(0)),mlf_thunk(poison,mlf_env_new(0)));
        break;
    case 1: op=mlf_prim2(88,value,mlf_closure(poison,mlf_env_new(0))); break;
    case 2: op=mlf_prim2(94,scope_value,mlf_integer(bad_wait ? bad_wait : "-1")); break;
    case 3: op=mlf_prim2(94,scope_value,mlf_integer("0")); break;
    case 4: op=mlf_prim2(94,scope_value,mlf_integer("4294967295")); break;
    case 5: op=mlf_prim3(93,scope_value,mlf_integer("4294967295"),mlf_thunk(poison,mlf_env_new(0))); break;
    case 6: timer=value; op=mlf_prim2(94,scope_value,mlf_integer("1")); break;
    case 7: op=mlf_prim1(90,timer); break;
    case 8: op=mlf_prim2(94,scope_value,mlf_integer("-1")); break;
    case 9: op=mlf_prim3(93,scope_value,mlf_integer("0"),mlf_thunk(poison,mlf_env_new(0))); break;
    case 10: op=mlf_prim2(94,scope_value,mlf_integer("0")); break;
    case 11: op=mlf_prim1(84,scope_value); break;
    case 12: op=mlf_prim2(94,scope_value,mlf_integer("-1")); break;
    case 13: op=mlf_prim2(83,mlf_integer("0"),mlf_integer("2")); break;
    case 14:
        scope_value=value;
        completion_time=86400.0;
        op=mlf_prim1(158,scope_value);
        break;
    case 15: op=mlf_prim3(93,scope_value,mlf_integer("4294967295"),mlf_thunk(poison,mlf_env_new(0))); break;
    case 16: timer=value; op=mlf_prim1(158,scope_value); break;
    case 17: op=mlf_prim3(93,scope_value,mlf_integer("500"),mlf_thunk(poison,mlf_env_new(0))); break;
    case 18: early=value; op=mlf_prim1(158,scope_value); break;
    case 19: op=mlf_apply1(mlf_primitive(158),scope_value); break;
    case 20: completion_time+=0.125; op=mlf_prim1(158,scope_value); break;
    case 21: op=mlf_prim1(90,early); break;
    case 22: op=mlf_prim1(158,scope_value); break;
    case 23: op=mlf_prim1(90,timer); break;
    case 24: op=mlf_prim1(158,scope_value); break;
    case 25: op=mlf_prim2(94,scope_value,mlf_integer("-1")); break;
    case 26: completion_time=0; op=mlf_prim1(84,scope_value); break;
    case 27: op=mlf_prim1(158,scope_value); break;
    default: return mlf_prim1(0,mlf_constructor(0,0));
    }
    return mlf_prim2(1,op,mlf_closure(drive,mlf_env_new(0)));
}
static void wait_contract(void) {
    int release=-1;
    mlf_process_scope s=bad_wait ? 0 : start_group(1,&release);
    mlf_register_roots(&scope_value,&scope_value+1);
    mlf_register_roots(&timer,&timer+1);
    mlf_register_roots(&early,&early+1);
    MlfValue *start=mlf_prim2(83,mlf_integer("1"),mlf_integer("2"));
    assert(!mlf_run(mlf_prim2(1,start,mlf_closure(drive,mlf_env_new(0))),1));
    assert(!bad_wait && stage==29);
    /* mlf_run shuts down all process scopes on exit. */
    mlf_process_event ev;
    assert(mlf_process_poll(s,&ev)==MLF_PROCESS_INVALID_SCOPE);
    close(release);
}
int main(int argc,char **argv) {
    if(argc==5) {
        if(!atoi(argv[4])) gate(atoi(argv[2]),1);
        gate(atoi(argv[3]),0);
        return 7;
    }
    if(argc==2) { bad_wait=argv[1]; wait_contract(); return 2; }
    assert(argc==1);
    self=argv[0]; owner=getpid();
    alarm(90);
    int before=fd_count();
    assert(mlf_rx_timeout(-1,10)==-1 && mlf_rx_timeout(10,10)==0);
    assert(mlf_rx_timeout(10.0001,10)==1 && mlf_rx_timeout(DBL_MAX,10)==INT_MAX);
    report_gap(0); report_gap(1); child_exit(); registration_race(); check_clean(before);
#if defined(__APPLE__) || defined(SYS_pidfd_open)
    failed_exit_add(); check_clean(before);
    puts("PASS reactor/failed-exit-add-keeps-queue");
#endif
#ifdef __APPLE__
    early_exit(); check_clean(before);
    puts("PASS reactor/early-esrch-and-note-exit");
#endif
    permit_case=1; broken_permit();
    permit_case=2; broken_permit();
    permit_case=0; check_clean(before);
    puts("PASS reactor/persistent-watch-delete-and-fork");
    puts("PASS reactor/permit-cancel-and-epipe");
    puts("PASS reactor/report-gap-early-exit-deadlines");
    int errors[]={ENOSYS,EPERM,EMFILE,ESRCH,EINTR};
    for(size_t i=0;i<sizeof(errors)/sizeof(*errors);++i) {
        deny_exit=errors[i];
        child_exit(); exercise_group(1); check_clean(before);
    }
    assert(fallbacks>0);
    printf("Fallback waits <= 5 ms: %u\n",fallbacks);
    deny_exit=0; deny_queue=1;
    child_exit(); exercise_group(1); check_clean(before);
    deny_queue=0;
#ifdef __APPLE__
    event_error=1; child_exit(); assert(!event_error);
#endif
    puts("PASS reactor/registration-fallback");
    interrupts=12;
    for(int i=0;i<12;++i) child_exit();
    assert(!interrupts); check_clean(before);
    exit_registered=0; signal_in_wait=1;
    exercise_group(1); check_clean(before);
    signal_in_wait=0;
    puts("PASS reactor/interruption-and-signal-before-wait");
    exercise_group(100); check_clean(before);
    int a,b;
    mlf_process_scope s=start_group(1,&a);
    brief_wait();
    assert(mlf_ps_active && mlf_ps_active->watch==MLF_PS_RESULT_FD);
    inherited_queue(mlf_ps_active);
    (void)start_group(1,&b);
    assert(mlf_process_scope_close(s,MLF_PROCESS_CLOSE_CANCEL)==MLF_PROCESS_OK);
    mlf_process_shutdown(); close(a); close(b); check_clean(before);
    puts("PASS reactor/100-child-and-multi-scope-shutdown");
    wait_contract(); check_clean(before);
    puts("PASS reactor/primitive-94");
    return 0;
}
