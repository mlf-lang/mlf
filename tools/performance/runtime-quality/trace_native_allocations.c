/* Count external allocation calls from the exact generated ELF objects during an isolated Linux replay. */
#include "mlf_runtime.h"
#include <gc/gc.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

enum { bins = 34 };
static _Thread_local uint64_t env_width[bins], thunk_width[bins], constructor_width[bins], batch_size[66];
static _Thread_local uint64_t closures, suspensions, applications;
static _Thread_local int timer_started;

MlfEnv *__real_mlf_env_new(uint64_t);
MlfValue *__real_mlf_thunk_new(MlfCode,uint64_t);
MlfValue *__real_mlf_thunk(MlfCode,MlfEnv *);
MlfValue *__real_mlf_closure(MlfCode,MlfEnv *);
MlfValue *__real_mlf_application(MlfValue *,MlfValue *);
void *__real_mlf_constructor_allocate(int64_t,uint64_t);
void *__real_GC_malloc_many(size_t);

MlfEnv *__wrap_mlf_env_new(uint64_t n) {
    ++env_width[n < bins-1 ? n : bins-1];
    return __real_mlf_env_new(n);
}
MlfValue *__wrap_mlf_thunk_new(MlfCode code,uint64_t n) {
    ++thunk_width[n < bins-1 ? n : bins-1];
    return __real_mlf_thunk_new(code,n);
}
MlfValue *__wrap_mlf_thunk(MlfCode code,MlfEnv *env) {
    ++suspensions;
    return __real_mlf_thunk(code,env);
}
MlfValue *__wrap_mlf_closure(MlfCode code,MlfEnv *env) {
    ++closures;
    return __real_mlf_closure(code,env);
}
MlfValue *__wrap_mlf_application(MlfValue *function,MlfValue *argument) {
    ++applications;
    return __real_mlf_application(function,argument);
}
void *__wrap_mlf_constructor_allocate(int64_t identity,uint64_t n) {
    ++constructor_width[n < bins-1 ? n : bins-1];
    return __real_mlf_constructor_allocate(identity,n);
}
void *__wrap_GC_malloc_many(size_t size) {
    size_t bucket=size/16;
    ++batch_size[bucket<65 ? bucket : 65];
    void *result=__real_GC_malloc_many(size);
    if (!timer_started) {
        timer_started=1;
        GC_start_performance_measurement();
    }
    return result;
}

static void histogram(FILE *f,const char *key,const uint64_t *arr,size_t n) {
    fprintf(f,",\"%s\":[",key);
    for (size_t i=0;i<n;i++) fprintf(f,"%s%" PRIu64,i ? "," : "",arr[i]);
    fputc(']',f);
}

__attribute__((destructor)) static void write_census(void) {
    const char *file=getenv("MLF67_GC_CENSUS");
    if (!file) return;
    FILE *f=fopen(file,"wx");
    if (!f) abort();
    GC_word heap,free_bytes,unmapped,since,total;
    GC_get_heap_usage_safe(&heap,&free_bytes,&unmapped,&since,&total);
    fprintf(f,"{\"gc_total_allocated_bytes\":%" PRIuPTR ",\"heap_bytes_at_exit\":%" PRIuPTR
        ",\"free_bytes_at_exit\":%" PRIuPTR ",\"unmapped_bytes_at_exit\":%" PRIuPTR
        ",\"allocated_since_collection_bytes\":%" PRIuPTR ",\"gc_number_at_exit\":%" PRIuPTR
        ",\"full_gc_elapsed_ms\":%lu,\"time_measurement_started\":%d"
        ",\"closures\":%" PRIu64 ",\"suspensions\":%" PRIu64 ",\"applications\":%" PRIu64,
        (uintptr_t)total,(uintptr_t)heap,(uintptr_t)free_bytes,(uintptr_t)unmapped,
        (uintptr_t)since,(uintptr_t)GC_get_gc_no(),GC_get_full_gc_total_time(),timer_started,
        closures,suspensions,applications);
    histogram(f,"env_width",env_width,bins);
    histogram(f,"thunk_new_width",thunk_width,bins);
    histogram(f,"constructor_allocate_width",constructor_width,bins);
    histogram(f,"malloc_many_size_div_16",batch_size,66);
    fputs("}\n",f);
    if (fclose(f)) abort();
}
