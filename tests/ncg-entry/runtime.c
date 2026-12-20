#include <assert.h>
#include <stdint.h>
#include <signal.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#include <windows.h>
#endif

typedef uintptr_t Value;
static int phase;
#ifndef FUSED
static const char *mode;
extern Value provider_init(Value *);
extern Value consumer_init(Value *);
extern Value provider_get(uint64_t);
extern Value consumer_get(uint64_t);
extern Value provider_w_0(Value, Value);
extern Value fallback(Value, Value, Value, Value, Value, Value);
static Value *slots[3];
static void native_trap(int sig) {
#if defined(__x86_64__) || defined(_M_X64)
    _Exit(sig == SIGILL ? 77 : 78);
#else
    _Exit(sig == SIGTRAP ? 77 : 78);
#endif
}
#ifdef _WIN32
static LONG WINAPI windows_trap(EXCEPTION_POINTERS *info) {
    if (info && info->ExceptionRecord &&
        info->ExceptionRecord->ExceptionCode == EXCEPTION_ILLEGAL_INSTRUCTION) {
        _Exit(77);
    }
    return EXCEPTION_CONTINUE_SEARCH;
}
#endif
#endif

void mlf_set_args(int32_t argc, char **argv) {
#ifdef _WIN32
    _setmode(_fileno(stdout), _O_BINARY);
#endif
    assert(argc == 2 && argv && argv[1] && !phase);
    phase = 1;
#ifndef FUSED
    mode = argv[1];
#if defined(__x86_64__) || defined(_M_X64)
    signal(SIGILL, native_trap);
#ifdef _WIN32
    AddVectoredExceptionHandler(1, windows_trap);
    SetUnhandledExceptionFilter(windows_trap);
#endif
#else
    signal(SIGTRAP, native_trap);
#endif
    if (!strcmp(mode, "unready")) (void)consumer_get(0);
    if (!strcmp(mode, "missing")) (void)consumer_init(NULL);
#endif
}

void mlf_require_runtime_v10_abi(void) {
    assert(phase == 1 || phase == 3 || phase == 5);
    ++phase;
}

#ifdef FUSED
int32_t mlf_run(Value root, int64_t io) {
    assert(phase == 2 && root == 13 && io == 1);
    puts("fused");
    return 0;
}
#else
void mlf_register_roots(Value *low, Value *high) {
    assert(phase == 2 || phase == 4 || phase == 6);
    assert((uintptr_t)low % (phase == 2 ? 8 : 16) == 0);
    assert(high - low == (phase == 2 ? 1 : phase == 4 ? 5 : 3));
    for (Value *p = low; p < high; p++) assert(!*p);
    slots[phase / 2 - 1] = low;
    if (phase == 4) {
        assert(slots[0][0] == 47);
        if (!strcmp(mode, "cycle")) (void)consumer_init(NULL);
    }
    ++phase;
}

Value mlf_field(Value pair, int64_t index) {
    assert(phase == 7 && slots[2][0] == 17);
    if (pair == 17) {
        assert(index == 1);
        return 19;
    }
    assert(pair == 19 && (index == 0 || index == 1));
    return index ? 31 : 29;
}

Value mlf_application(Value fn, Value arg) {
    if (phase == 7) {
        assert(fn == 47 && arg == 31);
        ++phase;
        return 53;
    }
    assert(phase == 8 && fn == 53 && arg == 29);
    ++phase;
    return 59;
}

Value mlf_force(Value value) {
    assert((phase == 9 && value == 59) || (phase == 10 && value == 73) || (phase == 11 && value == 71));
    ++phase;
    return value + 2;
}

Value mlf_apply4(Value fn, Value a, Value b, Value c, Value d) {
    assert(phase == 12 && fn == 47 && a == 1 && b == 2 && c == 3 && d == 4);
    ++phase;
    return 81;
}

Value mlf_apply2(Value fn, Value a, Value b) {
    assert(phase == 13 && fn == 81 && a == 5 && b == 6);
    ++phase;
    return 83;
}

int32_t mlf_run(Value root, int64_t io) {
    assert(phase == 10 && root == 61 && io == 0);
    assert(slots[1][0] == 47 && slots[1][1] == 37 && slots[1][2] == 0);
    assert(slots[1][3] == 47 && slots[1][4] == 47);
    assert(slots[2][1] == 29 && slots[2][2] == 31);
    assert(consumer_init(NULL) == 47 && consumer_get(0) == 47 && provider_init(NULL) == 17);
    if (!strcmp(mode, "negative")) (void)provider_get(UINT64_MAX);
    if (!strcmp(mode, "bounds")) (void)provider_get(2);
    assert(provider_w_0(71, 73) == 75);
    assert(fallback(1, 2, 3, 4, 5, 6) == 83 && phase == 14);
    puts("split");
    return 0;
}
#endif
