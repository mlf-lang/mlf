/* Session membership survives reparenting and subprocess-created groups. This
 * covers seed compilers whose older runProcess does not know MLF_BUILD_SCOPE.
 * Task programs must not deliberately escape their lifetime with setsid(). */
#ifndef MLF_PROCESS_SUPERVISOR_POSIX_H
#define MLF_PROCESS_SUPERVISOR_POSIX_H
#ifdef __APPLE__
#include <libproc.h>
#include <sys/proc.h>
#else
#include <dirent.h>
#endif
struct mlf_ps_process_sample { pid_t pid, session; uint64_t rss; };
static struct mlf_ps_process_sample *mlf_ps_process_samples(size_t *count,int memory) {
    *count=0; size_t capacity=256; struct mlf_ps_process_sample *samples=mlf_ps_checked_alloc(capacity,sizeof(*samples));
    if(!samples) return NULL;
#ifdef __APPLE__
    int needed=proc_listallpids(NULL,0); if(needed<1) { free(samples); return NULL; }
    size_t available=(size_t)needed+256; pid_t *ids=mlf_ps_checked_alloc(available,sizeof(pid_t));
    if(!ids || available>(size_t)INT_MAX/sizeof(pid_t)) { free(ids); free(samples); return NULL; }
    int found=proc_listallpids(ids,(int)(available*sizeof(pid_t)));
    if(found<0 || (size_t)found>=available) { free(ids); free(samples); return NULL; }
    for(int i=0;i<found;++i) { pid_t pid=ids[i];
#else
    DIR *directory=opendir("/proc"); if(!directory) { free(samples); return NULL; }
    struct dirent *entry;
    while((entry=readdir(directory))) {
        char *end; long value=strtol(entry->d_name,&end,10); if(!*entry->d_name || *end || value<=0 || value>INT_MAX) continue;
        pid_t pid=(pid_t)value;
#endif
        if(pid<=0) continue;
        pid_t session=getsid(pid); if(session<0) continue;
        if(*count==capacity) {
            if(capacity>SIZE_MAX/2/sizeof(*samples)) goto no_memory;
            capacity*=2; void *next=realloc(samples,capacity*sizeof(*samples));
            if(!next) goto no_memory;
            samples=next;
        }
        struct mlf_ps_process_sample sample={pid,session,0};
        if(memory) {
#ifdef __APPLE__
            struct proc_taskinfo info;
            if(proc_pidinfo(pid,PROC_PIDTASKINFO,0,&info,sizeof(info))==sizeof(info)) sample.rss=info.pti_resident_size;
#else
            char path[80]; snprintf(path,sizeof(path),"/proc/%ld/statm",(long)pid); FILE *file=fopen(path,"r");
            unsigned long ignored,resident;
            if(file) { if(fscanf(file,"%lu %lu",&ignored,&resident)==2) sample.rss=(uint64_t)resident*(uint64_t)sysconf(_SC_PAGESIZE); fclose(file); }
#endif
        }
        samples[(*count)++]=sample;
    }
#ifdef __APPLE__
    free(ids);
#else
    closedir(directory);
#endif
    return samples;
no_memory:
#ifdef __APPLE__
    free(ids);
#else
    closedir(directory);
#endif
    free(samples); errno=ENOMEM; return NULL;
}
struct mlf_ps_session_slot { pid_t session; size_t index; };
static int mlf_ps_compare_session_slot(const void *a,const void *b) {
    pid_t sa=((const struct mlf_ps_session_slot *)a)->session;
    pid_t sb=((const struct mlf_ps_session_slot *)b)->session;
    return sa<sb ? -1 : sa>sb ? 1 : 0;
}
static int mlf_ps_find_session(const pid_t *sessions,size_t count,const struct mlf_ps_session_slot *sorted,pid_t target,size_t *index_out) {
    if(sorted) {
        size_t lo=0,hi=count;
        while(lo<hi) {
            size_t mid=lo+(hi-lo)/2;
            if(sorted[mid].session<target) lo=mid+1;
            else hi=mid;
        }
        if(lo<count && sorted[lo].session==target) { *index_out=sorted[lo].index; return 1; }
        return 0;
    }
    for(size_t i=0;i<count;++i) if(sessions[i]==target) { *index_out=i; return 1; }
    return 0;
}
/* Telemetry-only simultaneous RSS snapshot across active session IDs.
 * Enumerates the process table once, filters by getsid(pid) BEFORE querying
 * per-process memory, verifies session identity after reading, and discards
 * vanished/reused/inaccessible processes. Never feed sampled PIDs to kill(). */
static int mlf_ps_sample_sessions_rss(const pid_t *sessions,size_t session_count,uint64_t *rss_out) {
    for(size_t i=0;i<session_count;++i) rss_out[i]=0;
    if(!session_count) return 1;
    struct mlf_ps_session_slot *sorted=NULL;
    if(session_count>16) {
        sorted=mlf_ps_checked_alloc(session_count,sizeof(*sorted));
        if(sorted) {
            for(size_t i=0;i<session_count;++i) { sorted[i].session=sessions[i]; sorted[i].index=i; }
            qsort(sorted,session_count,sizeof(*sorted),mlf_ps_compare_session_slot);
        }
    }
#ifdef __APPLE__
    int needed=proc_listallpids(NULL,0);
    if(needed<1) { free(sorted); return 0; }
    size_t available=(size_t)needed+256;
    if(available>(size_t)INT_MAX/sizeof(pid_t)) { free(sorted); return 0; }
    pid_t *ids=mlf_ps_checked_alloc(available,sizeof(pid_t));
    if(!ids) { free(sorted); return 0; }
    int found=proc_listallpids(ids,(int)(available*sizeof(pid_t)));
    if(found<0 || (size_t)found>=available) { free(ids); free(sorted); return 0; }
    for(int i=0;i<found;++i) {
        pid_t pid=ids[i];
#else
    long page_size=sysconf(_SC_PAGESIZE);
    if(page_size<=0) { free(sorted); return 0; }
    DIR *directory=opendir("/proc");
    if(!directory) { free(sorted); return 0; }
    struct dirent *entry;
    while((entry=readdir(directory))) {
        char *end; long value=strtol(entry->d_name,&end,10);
        if(!*entry->d_name || *end || value<=0 || value>INT_MAX) continue;
        pid_t pid=(pid_t)value;
#endif
        if(pid<=0) continue;
        pid_t session=getsid(pid);
        if(session<=0) continue;
        size_t idx=0;
        if(!mlf_ps_find_session(sessions,session_count,sorted,session,&idx)) continue;
        uint64_t rss=0;
        int sampled=0;
#ifdef __APPLE__
        struct proc_taskinfo info;
        if(proc_pidinfo(pid,PROC_PIDTASKINFO,0,&info,sizeof(info))==sizeof(info)) {
            rss=(uint64_t)info.pti_resident_size;
            sampled=1;
        }
#else
        char path[80]; snprintf(path,sizeof(path),"/proc/%ld/statm",(long)pid);
        FILE *file=fopen(path,"r");
        if(file) {
            unsigned long ignored=0,resident=0;
            if(fscanf(file,"%lu %lu",&ignored,&resident)==2) {
                uint64_t ps=(uint64_t)page_size;
                rss=(uint64_t)resident>(UINT64_MAX/ps) ? UINT64_MAX : (uint64_t)resident*ps;
                sampled=1;
            }
            fclose(file);
        }
#endif
        if(!sampled) continue;
        if(getsid(pid)!=session) continue;
        if(rss>UINT64_MAX-rss_out[idx]) rss_out[idx]=UINT64_MAX;
        else rss_out[idx]+=rss;
    }
#ifdef __APPLE__
    free(ids);
#else
    closedir(directory);
#endif
    free(sorted);
    return 1;
}
/* Returns 1 ONLY if pid currently exists, belongs to session, and is NOT a
 * zombie/dead process. Missing /proc entries, vanished PIDs, zombies, or
 * changed sessions all return 0 so they are immediately evicted and NEVER
 * receive a signal. */
static int mlf_ps_pid_live_in_session(pid_t pid,pid_t session) {
    if(pid<=0 || session<=0) return 0;
    if(getsid(pid)!=session) return 0;
#ifdef __APPLE__
    struct proc_bsdinfo bsd;
    if(proc_pidinfo(pid,PROC_PIDTBSDINFO,0,&bsd,sizeof(bsd))!=sizeof(bsd)) return 0;
    if(bsd.pbi_status==SZOMB) return 0;
    return getsid(pid)==session;
#else
    char path[80],buf[512];
    snprintf(path,sizeof(path),"/proc/%ld/stat",(long)pid);
    FILE *file=fopen(path,"r");
    if(!file) return 0;
    size_t n=fread(buf,1,sizeof(buf)-1,file);
    fclose(file);
    buf[n]='\0';
    const char *rp=strrchr(buf,')');
    if(!rp || rp[1]!=' ') return 0;
    char state=0; long ppid=0,pgrp=0,stat_sid=0;
    if(sscanf(rp+2,"%c %ld %ld %ld",&state,&ppid,&pgrp,&stat_sid)!=4) return 0;
    if(state=='Z' || state=='X' || state=='x') return 0;
    return (pid_t)stat_sid==session && getsid(pid)==session;
#endif
}
static int mlf_ps_send_signal(pid_t pid,int sig) {
#ifdef MLF_PROCESS_SUPERVISOR_TEST_HOOKS
    if(mlf_ps_test_kill_hook) return mlf_ps_test_kill_hook(pid,sig);
#endif
    return kill(pid,sig);
}
static int mlf_ps_stop_session_except(pid_t session,pid_t exclude_pid) {
    /* Freeze every verified live non-leader member before killing. Never call
     * waitpid() inside or between signal passes: on Linux subreapers, leaving
     * zombie descendants unreaped until after this function returns keeps
     * their numeric PIDs pinned and guarantees zero signals to reaped PIDs. */
    int ok=1,saved=0;
    pid_t self_pid=getpid();
    for(unsigned pass=0;pass<100;++pass) {
        size_t count; struct mlf_ps_process_sample *samples=mlf_ps_process_samples(&count,0);
        if(!samples) return 0;
        size_t live=0;
        for(size_t i=0;i<count;++i) {
            pid_t pid=samples[i].pid;
            if(pid<=0 || samples[i].session!=session || pid==exclude_pid || pid==self_pid ||
               !mlf_ps_pid_live_in_session(pid,session)) {
                samples[i].pid=0;
                continue;
            }
            if(mlf_ps_send_signal(pid,SIGSTOP)) {
                if(errno==ESRCH) { samples[i].pid=0; continue; }
                ok=0; saved=errno;
            }
            ++live;
        }
        for(size_t i=0;i<count;++i) {
            pid_t pid=samples[i].pid;
            if(pid<=0) continue;
            if(!mlf_ps_pid_live_in_session(pid,session)) {
                samples[i].pid=0;
                continue;
            }
            if(mlf_ps_send_signal(pid,SIGKILL) && errno!=ESRCH) { ok=0; saved=errno; }
        }
        free(samples);
        if(!live) break;
        if(pass>=1) {
            struct timespec brief={0,2000000};
            nanosleep(&brief,NULL);
        }
    }
    if(!ok) errno=saved;
    return ok;
}
static int mlf_ps_stop_session(pid_t session) {
    return mlf_ps_stop_session_except(session,0);
}
#endif
