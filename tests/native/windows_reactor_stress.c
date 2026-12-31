/* Standalone Win64 test. Compile this TU alone with -std=c11 -O2 -municode -lpsapi.
 * Force races at the Win32 API boundary without hooks in runtime objects. */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <tlhelp32.h>
#include <stdio.h>
#include <float.h>
#include <stdlib.h>

#define CHECK(x) do { if(!(x)) { fprintf(stderr,"line %d: %s (Win32 %lu)\n",__LINE__,#x,GetLastError()); abort(); } } while(0)
static unsigned created,armed,joined,closed,partial,multiple,slept,verified,denied;
static HANDLE wake,trigger,entered,release_callback,delayed_job;
static int late,deny,wrong_job,fail_accounting,fail_multi;
static int fixed_clock;
static DWORD submitted_ms;
static int synchronous;
static unsigned slices;
static ULONGLONG ticks;
static ULONGLONG read_ticks(void) { return synchronous ? ticks : GetTickCount64(); }
static PTP_WAIT_CALLBACK signal_callback;

static BOOL read_counter(LARGE_INTEGER *ticks) {
    if(!fixed_clock) return QueryPerformanceCounter(ticks);
    CHECK(QueryPerformanceFrequency(ticks));
    ticks->QuadPart*=86400;
    return TRUE;
}
static VOID CALLBACK delayed_callback(PTP_CALLBACK_INSTANCE i,PVOID ctx,PTP_WAIT w,TP_WAIT_RESULT r) {
    CHECK(SetEvent(entered));
    CHECK(WaitForSingleObject(release_callback,5000)==WAIT_OBJECT_0);
    signal_callback(i,ctx,w,r);
}
static PTP_WAIT create_wait(PTP_WAIT_CALLBACK cb,PVOID ctx,PTP_CALLBACK_ENVIRON env) {
    if(partial && created==partial) { SetLastError(ERROR_NOT_ENOUGH_MEMORY); return NULL; }
    if(!created) { wake=ctx; signal_callback=cb; }
    CHECK(ctx==wake && cb==signal_callback);
    PTP_WAIT w=CreateThreadpoolWait(late ? delayed_callback : cb,ctx,env);
    CHECK(w);
    ++created;
    return w;
}
static void bind_wait(PTP_WAIT w,HANDLE h,PFILETIME t) {
    if(h) ++armed;
    else { CHECK(armed); --armed; }
    SetThreadpoolWait(w,h,t);
}
static void join_wait(PTP_WAIT w,BOOL cancel) {
    CHECK(!armed && cancel);
    if(late) CHECK(SetEvent(release_callback));
    WaitForThreadpoolWaitCallbacks(w,cancel);
    ++joined;
}
static void close_wait(PTP_WAIT w) {
    CHECK(joined>closed);
    CloseThreadpoolWait(w);
    ++closed;
}
static BOOL close_handle(HANDLE h) {
    if(h==wake) { CHECK(closed==created); wake=NULL; }
    return CloseHandle(h);
}
static DWORD wait_one(HANDLE h,DWORD ms) {
    submitted_ms=ms;
    if(synchronous) {
        CHECK(ms && ms!=INFINITE && ++slices<=2);
        ticks+=ms;
        return synchronous==1 ? WAIT_TIMEOUT : WAIT_FAILED;
    }
    if(late && h==wake) {
        CHECK(SetEvent(trigger));
        CHECK(WaitForSingleObject(entered,5000)==WAIT_OBJECT_0);
        /* The callback is live but cannot signal until teardown begins. */
        CHECK(WaitForSingleObject(h,0)==WAIT_TIMEOUT);
        return WAIT_TIMEOUT;
    }
    return WaitForSingleObject(h,ms);
}
static DWORD wait_many(DWORD n,const HANDLE *h,BOOL all,DWORD ms) {
    CHECK(!all && n>=2 && n<=MAXIMUM_WAIT_OBJECTS);
    submitted_ms=ms;
    multiple=n;
    if(fail_multi) { SetLastError(ERROR_GEN_FAILURE); return WAIT_FAILED; }
    return WaitForMultipleObjects(n,h,all,ms);
}
static void fallback(DWORD ms) { CHECK(ms && ms<=5); ++slept; Sleep(ms); }
static BOOL terminate_job(HANDLE h,UINT code) {
    if(h==delayed_job) return TRUE;
    return TerminateJobObject(h,code);
}
static BOOL query_job(HANDLE h,JOBOBJECTINFOCLASS cls,LPVOID out,DWORD n,LPDWORD used) {
    if(fail_accounting && cls==JobObjectBasicAccountingInformation) {
        SetLastError(ERROR_ACCESS_DENIED);
        return FALSE;
    }
    return QueryInformationJobObject(h,cls,out,n,used);
}
static HANDLE open_process(DWORD rights,BOOL inherit,DWORD pid) {
    if(deny) {
        CHECK(rights==(SYNCHRONIZE|PROCESS_QUERY_LIMITED_INFORMATION) && !inherit);
        ++denied;
        SetLastError(ERROR_ACCESS_DENIED);
        return NULL;
    }
    return OpenProcess(rights,inherit,pid);
}
static BOOL check_job(HANDLE process,HANDLE job,PBOOL member) {
    BOOL ok=IsProcessInJob(process,job,member);
    if(ok && *member) ++verified;
    if(wrong_job) *member=FALSE;
    return ok;
}
#define GetTickCount64 read_ticks
#define QueryPerformanceCounter read_counter
#define CreateThreadpoolWait create_wait
#define SetThreadpoolWait bind_wait
#define WaitForThreadpoolWaitCallbacks join_wait
#define CloseThreadpoolWait close_wait
#define CloseHandle close_handle
#define WaitForSingleObject wait_one
#define WaitForMultipleObjects wait_many
#define Sleep fallback
#define TerminateJobObject terminate_job
#define QueryInformationJobObject query_job
#define OpenProcess open_process
#define IsProcessInJob check_job
#include "../../runtime/mlf_process_supervisor.c"
#undef IsProcessInJob
#undef OpenProcess
#undef QueryInformationJobObject
#undef TerminateJobObject
#undef Sleep
#undef WaitForMultipleObjects
#undef WaitForSingleObject
#undef CloseHandle
#undef CloseThreadpoolWait
#undef WaitForThreadpoolWaitCallbacks
#undef SetThreadpoolWait
#undef CreateThreadpoolWait
#undef QueryPerformanceCounter
#undef GetTickCount64

static double now(void) { return mlf_process_monotonic_seconds(); }
static void reset(void) {
    CHECK(!armed && created==joined && joined==closed && !wake);
    created=joined=closed=multiple=slept=0;
}
static DWORD threads(void) {
    HANDLE snap=CreateToolhelp32Snapshot(TH32CS_SNAPTHREAD,0);
    THREADENTRY32 t={0}; t.dwSize=sizeof(t);
    DWORD n=0;
    CHECK(snap!=INVALID_HANDLE_VALUE && Thread32First(snap,&t));
    do { if(t.th32OwnerProcessID==GetCurrentProcessId()) ++n; } while(Thread32Next(snap,&t));
    CHECK(CloseHandle(snap));
    return n;
}
static DWORD handles(void) {
    DWORD n;
    CHECK(GetProcessHandleCount(GetCurrentProcess(),&n));
    return n;
}
static DWORD WINAPI fire(LPVOID arg) {
    Sleep(10);
    CHECK(SetEvent(arg));
    return 0;
}
static void waits(void) {
    CHECK(mlf_rx_timeout(-1,42)==INFINITE && !mlf_rx_timeout(0,0) && !mlf_rx_timeout(41,42));
    CHECK(mlf_rx_timeout(0.00001,0)==1 && mlf_rx_timeout(DBL_MAX,0)==INFINITE-1);
    CHECK(mlf_rx_wait_handles(NULL,0,-1,INFINITE)==WAIT_FAILED && GetLastError()==ERROR_INVALID_PARAMETER);
    synchronous=1;
    CHECK(mlf_rx_wait_process(GetCurrentProcess(),1000)==WAIT_TIMEOUT && slices==1 && submitted_ms==1000);
    slices=0;
    CHECK(mlf_rx_wait_process(GetCurrentProcess(),UINT64_C(4294968000))==WAIT_TIMEOUT);
    CHECK(slices==2 && submitted_ms==706);
    slices=0;
    synchronous=2;
    CHECK(mlf_rx_wait_process(GetCurrentProcess(),1000)==WAIT_FAILED && slices==1);
    synchronous=0;
    puts("synchronous process deadline, finite DWORD split and wait failure passed");
    HANDLE h[100];
    struct mlf_ps_process p[100]={0};
    for(int i=0;i<100;++i) {
        h[i]=p[i].process=CreateEventW(NULL,TRUE,FALSE,NULL);
        CHECK(h[i]);
        if(i) p[i].next=&p[i-1];
    }
    unsigned counts[]={1,63,64,65,100};
    for(unsigned i=0;i<sizeof(counts)/sizeof(counts[0]);++i) {
        unsigned n=counts[i];
        reset();
        HANDLE thread=CreateThread(NULL,0,fire,h[n-1],0,NULL);
        CHECK(thread);
        DWORD s=mlf_rx_wait_handles(h,n,now()+5,INFINITE);
        CHECK(s==(n<=64 ? n-1 : WAIT_OBJECT_0) && WaitForSingleObject(h[n-1],0)==WAIT_OBJECT_0);
        CHECK(WaitForSingleObject(thread,5000)==WAIT_OBJECT_0 && CloseHandle(thread));
        CHECK(created==(n>64 ? n : 0) && multiple==(n>=2 && n<=64 ? n : 0));
        CHECK(SetEvent(h[0]));
        reset();
        CHECK(mlf_rx_wait_handles(h,n,-1,INFINITE)==WAIT_OBJECT_0);
        CHECK(ResetEvent(h[0]) && ResetEvent(h[n-1]));
        reset();
        CHECK(mlf_rx_wait_handles(h,n,now()+0.002,INFINITE)==WAIT_TIMEOUT);
        printf("wait %u last first, simultaneous and timeout passed\n",n);
    }
    for(unsigned n=63;n<=64;++n) {
        reset();
        mlf_ps_active=&p[n-1];
        CHECK(SetEvent(h[n]));
        mlf_ps_wait_windows(now()+5,NULL,h[n]);
        CHECK((n==63 ? multiple==64 : created==65) && !slept);
        CHECK(ResetEvent(h[n]));
    }
    CHECK(SetEvent(h[0]));
    reset();
    double t=now();
    mlf_ps_wait_ready(t+0.010,&p[63]);
    CHECK(now()>=t+0.009 && !multiple && !created && !slept);
    CHECK(ResetEvent(h[0]));
    fail_multi=1;
    mlf_ps_wait_windows(-1,NULL,NULL);
    CHECK(GetLastError()==ERROR_GEN_FAILURE && slept==1);
    fail_multi=0;
    mlf_ps_active=NULL;
    reset();
    partial=17;
    CHECK(mlf_rx_wait_handles(h,100,-1,INFINITE)==WAIT_FAILED && GetLastError()==ERROR_NOT_ENOUGH_MEMORY);
    CHECK(created==17);
    partial=0;
    reset();
    entered=CreateEventW(NULL,TRUE,FALSE,NULL);
    release_callback=CreateEventW(NULL,TRUE,FALSE,NULL);
    CHECK(entered && release_callback);
    late=1; trigger=h[99];
    CHECK(mlf_rx_wait_handles(h,100,now()+0.002,INFINITE)==WAIT_TIMEOUT);
    late=0;
    CHECK(WaitForSingleObject(entered,0)==WAIT_OBJECT_0 && ResetEvent(trigger));
    CHECK(CloseHandle(entered) && CloseHandle(release_callback));
    reset();
    puts("owner 64/65, targeted join, failure, partial registration and late callback passed");
    DWORD base_h=0,base_t=0;
    for(unsigned block=0;block<6;++block) {
        for(unsigned j=0;j<100;++j) {
            if(j&1) CHECK(SetEvent(h[99]));
            CHECK(mlf_rx_wait_handles(h,100,0,INFINITE)==(j&1 ? WAIT_OBJECT_0 : WAIT_TIMEOUT));
            reset();
            CHECK(ResetEvent(h[99]));
        }
        DWORD nt=threads(),nh=handles();
        printf("rounds=%u handles=%lu threads=%lu\n",100*(block+1),nh,nt);
        if(!block) { base_h=nh; base_t=nt; }
        else CHECK(nh<=base_h+4 && nt<=base_t+2);
    }
    for(int i=0;i<100;++i) CHECK(CloseHandle(h[i]));
}

/* Keep a real descendant alive after its parent exits. Only the termination
 * request for this Job is deferred, never the kernel's membership/accounting. */
static char self[4096],gate_name[80];
static int spawn_descendant(const wchar_t *gate) {
    HANDLE start=OpenEventW(SYNCHRONIZE,FALSE,gate);
    CHECK(start && WaitForSingleObject(start,5000)==WAIT_OBJECT_0);
    CHECK(CloseHandle(start));
    wchar_t path[2048],cmd[]=L"child hold";
    DWORD n=GetModuleFileNameW(NULL,path,2048);
    STARTUPINFOW si={0}; si.cb=sizeof(si);
    PROCESS_INFORMATION pi={0};
    CHECK(n && n<2048 && CreateProcessW(path,cmd,NULL,NULL,FALSE,0,NULL,NULL,&si,&pi));
    CHECK(CloseHandle(pi.hThread) && CloseHandle(pi.hProcess));
    return 23;
}
static mlf_process_scope scope(void) {
    mlf_process_scope id;
    mlf_process_options opts={1,2,3};
    CHECK(!mlf_process_scope_create(&opts,&id));
    return id;
}
static DWORD mixed_wait(unsigned n,double until,HANDLE owner) {
    reset();
    unsigned before=denied;
    submitted_ms=0;
    mlf_ps_wait_windows(until,NULL,owner);
    CHECK(!slept && (!deny || denied>before));
    CHECK(multiple==(n==64 ? n : 0) && created==(n==65 ? n : 0));
    return submitted_ms;
}
/* At this tick (now + 0.005) - now is just over 5 ms. Observe the
 * Win32 argument, independently of scheduler and timer resolution. */
static void mixed_waits(void) {
    struct mlf_ps_process *job=mlf_ps_active,extra[64]={0};
    HANDLE owner=CreateEventW(NULL,TRUE,FALSE,NULL);
    CHECK(owner && job && job->draining && !job->next);
    for(unsigned i=0;i<64;++i) {
        extra[i].process=CreateEventW(NULL,TRUE,FALSE,NULL);
        CHECK(extra[i].process);
        extra[i].next=i ? &extra[i-1] : job;
    }
    fixed_clock=1;
    CHECK(now()==86400.0);
    unsigned counts[]={1,64,65};
    int bounded=1;
    for(unsigned i=0;i<sizeof(counts)/sizeof(counts[0]);++i) {
        unsigned n=counts[i];
        mlf_ps_active=n==1 ? job : &extra[n-2];
        deny=1;
        DWORD retry=mixed_wait(n,now()+1,owner);
        DWORD early=mixed_wait(n,now()+1.0/512,owner);
        deny=0;
        /* The verified member replaces the owner in the wait set. */
        DWORD normal=mixed_wait(n,now()+1.0/128,NULL);
        printf("tick=%.1f handles=%u retry=%lu early=%lu normal=%lu ms\n",now(),n,retry,early,normal);
        bounded&=retry==5;
        CHECK(early==2 && normal==8);
    }
    mlf_ps_active=job;
    CHECK(SetEvent(owner));
    reset();
    mlf_ps_wait_windows(-1,NULL,owner);
    CHECK(multiple==2 && submitted_ms==INFINITE && !slept);
    fixed_clock=0;
    for(unsigned i=0;i<64;++i) CHECK(CloseHandle(extra[i].process));
    CHECK(CloseHandle(owner));
    CHECK(bounded);
}
static void jobs(void) {
    const char *tree[]={self,"tree",gate_name,NULL},*hold[]={self,"hold",NULL};
    mlf_process_spec spec={.executable=self,.argv=tree};
    HANDLE gate=CreateEventA(NULL,TRUE,FALSE,gate_name);
    CHECK(gate && GetLastError()!=ERROR_ALREADY_EXISTS);
    mlf_process_scope a=scope(),b=scope();
    mlf_process_handle h,k;
    mlf_process_event e;
    CHECK(!mlf_process_submit(a,&spec,&h));
    struct mlf_ps_scope *s=mlf_ps_find_scope(a);
    struct mlf_ps_process *p=&s->entries[h.slot].native;
    delayed_job=p->job;
    CHECK(delayed_job && SetEvent(gate));
    CHECK(WaitForSingleObject(p->process,5000)==WAIT_OBJECT_0);
    CHECK(mlf_process_poll(a,&e)==MLF_PROCESS_WOULD_BLOCK && p->draining && p->exit_code==23 && p->rss);
    CHECK(!mlf_process_request_cancel(a,h,77));
    CHECK(mlf_process_submit_if_clean(a,&spec,&k)==MLF_PROCESS_WOULD_BLOCK && s->running==1 && s->used==1);
    HANDLE member=mlf_ps_job_witness(delayed_job);
    CHECK(member && verified && WaitForSingleObject(member,0)==WAIT_TIMEOUT);
    DWORD before=handles();
    reset();
    deny=1;
    mlf_ps_wait_ready(-1,NULL);
    CHECK(slept==1 && denied);
    deny=0; wrong_job=1;
    mlf_ps_wait_ready(-1,NULL);
    CHECK(slept==2 && handles()==before);
    wrong_job=0;
    mixed_waits();
    reset();
    spec.argv=hold; spec.running_timeout_seconds=0.080;
    CHECK(!mlf_process_submit(b,&spec,&k));
    double start=now();
    CHECK(!mlf_process_wait_next(b,2,&e));
    CHECK(e.handle.scope==b && e.outcome.kind==MLF_PROCESS_TIMED_OUT && e.outcome.exit_code==124 && !e.outcome.cleanup_error);
    CHECK(WaitForSingleObject(member,0)==WAIT_TIMEOUT && p->draining && verified>=3 && multiple==2);
    printf("deadline while descendant live: %.3f ms, verified=%u, denied=%u\n",(now()-start)*1000,verified,denied);
    HANDLE audit=NULL;
    CHECK(DuplicateHandle(GetCurrentProcess(),delayed_job,GetCurrentProcess(),&audit,JOB_OBJECT_QUERY,FALSE,0));
    CHECK(TerminateJobObject(delayed_job,125));
    delayed_job=NULL;
    CHECK(!mlf_process_wait_next(a,5,&e));
    CHECK(e.outcome.kind==MLF_PROCESS_EXITED && e.outcome.exit_code==23 && !e.outcome.cleanup_error);
    CHECK(!s->running && !p->job && !p->process);
    JOBOBJECT_BASIC_ACCOUNTING_INFORMATION info={0};
    CHECK(QueryInformationJobObject(audit,JobObjectBasicAccountingInformation,&info,sizeof(info),NULL));
    CHECK(!info.ActiveProcesses && CloseHandle(audit));
    /* A process object can signal after the Job has accounted for its exit. */
    printf("active=%lu descendant wait at commit=%lu\n",info.ActiveProcesses,WaitForSingleObject(member,0));
    CHECK(WaitForSingleObject(member,5000)==WAIT_OBJECT_0);
    CHECK(CloseHandle(member) && CloseHandle(gate));
    CHECK(mlf_process_poll(a,&e)==MLF_PROCESS_EMPTY);
    CHECK(!mlf_process_scope_close(a,MLF_PROCESS_CLOSE_JOIN) && !mlf_process_scope_close(b,MLF_PROCESS_CLOSE_JOIN));

    a=scope();
    spec.running_timeout_seconds=0;
    CHECK(!mlf_process_submit(a,&spec,&h));
    CHECK(!mlf_process_request_cancel(a,h,11) && !mlf_process_request_cancel(a,h,22));
    CHECK(!mlf_process_wait_next(a,5,&e) && e.outcome.kind==MLF_PROCESS_CANCELLED);
    CHECK(e.outcome.cancel_reason==11 && e.outcome.exit_code==125 && !e.outcome.cleanup_error);
    CHECK(!mlf_process_submit(a,&spec,&h));
    CHECK(!mlf_process_request_cancel(a,h,33));
    fail_accounting=1;
    CHECK(!mlf_process_wait_next(a,5,&e) && e.outcome.cleanup_error==ERROR_ACCESS_DENIED);
    fail_accounting=0;
    CHECK(mlf_process_scope_close(a,MLF_PROCESS_CLOSE_JOIN)==MLF_PROCESS_SYSTEM_ERROR);
    CHECK(!mlf_ps_active);
    puts("nonblocking Job drain, slot, clean admission, cancel, denied, stale PID and cleanup error passed");
}
int wmain(int argc,wchar_t **argv) {
    if(argc==3 && !wcscmp(argv[1],L"tree")) return spawn_descendant(argv[2]);
    if(argc==2 && !wcscmp(argv[1],L"hold")) { Sleep(30000); return 99; }
    wchar_t path[2048];
    DWORD n=GetModuleFileNameW(NULL,path,2048);
    CHECK(n && n<2048 && WideCharToMultiByte(CP_UTF8,0,path,-1,self,sizeof(self),NULL,NULL));
    snprintf(gate_name,sizeof(gate_name),"Local\\mlf-reactor-%lu",GetCurrentProcessId());
    setvbuf(stdout,NULL,_IONBF,0);
    waits();
    jobs();
    puts("Windows reactor stress passed");
    return 0;
}
