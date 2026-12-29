/* Private primitive-82 transport. Requests and replies are NUL-separated UTF-8
 * fields, never shell commands or pointers. Replies contain bounded metadata;
 * process stdout/stderr go directly to files/inherited streams, not memory. */
#ifndef MLF_PROCESS_BINDING_H
#define MLF_PROCESS_BINDING_H
/* Do not depend on the native runtime being this header's includer. */
#ifndef MLF_NOINLINE
#if defined(_MSC_VER)
#define MLF_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#define MLF_NOINLINE __attribute__((noinline))
#else
#define MLF_NOINLINE
#endif
#endif
#define MLF_PS_REQUEST_LIMIT (1024u * 1024u)
#define MLF_PS_FIELD_LIMIT 4096u
#define MLF_PS_RENAME_BATCH_LIMIT 64u

typedef struct { char bytes[4608]; size_t length; } MlfProcessReply;
/* Per-interpreter-entry checkpoints preserve outer native/interpreted scopes.
 * Only integer metadata is retained here; there are no MLF callbacks/values. */
typedef struct MlfProcessScopeRecord {
    mlf_process_scope scope;
    uint64_t serial;
    struct MlfProcessScopeRecord *next;
} MlfProcessScopeRecord;
static MlfProcessScopeRecord *mlf_ps_records;
static uint64_t mlf_ps_serial;
static void mlf_process_binding_clear(void) {
    while (mlf_ps_records) {
        MlfProcessScopeRecord *record=mlf_ps_records;
        mlf_ps_records=record->next; free(record);
    }
}
static void mlf_ps_forget_scope(mlf_process_scope scope) {
    MlfProcessScopeRecord **at=&mlf_ps_records;
    while (*at) {
        if ((*at)->scope==scope) { MlfProcessScopeRecord *record=*at; *at=record->next; free(record); return; }
        at=&(*at)->next;
    }
}
static void mlf_ps_reply_field(MlfProcessReply *reply, const char *field) {
    size_t n = strlen(field) + 1;
    if (n > sizeof(reply->bytes) - reply->length) fail("process supervisor reply overflow");
    memcpy(reply->bytes + reply->length, field, n); reply->length += n;
}
static void mlf_ps_reply_int(MlfProcessReply *reply, int64_t value) {
    char number[32]; snprintf(number, sizeof(number), "%" PRId64, value);
    mlf_ps_reply_field(reply, number);
}
static void mlf_ps_reply_uint(MlfProcessReply *reply, uint64_t value) {
    char number[32]; snprintf(number, sizeof(number), "%" PRIu64, value);
    mlf_ps_reply_field(reply, number);
}
static int mlf_ps_parse_uint(const char *text, uint64_t maximum, uint64_t *value) {
    if (!*text) return 0;
    uint64_t n = 0;
    for (const unsigned char *p = (const unsigned char *)text; *p; ++p) {
        if (*p < '0' || *p > '9') return 0;
        uint64_t digit = (uint64_t)(*p - '0');
        if (n > maximum / 10 || (n == maximum / 10 && digit > maximum % 10)) return 0;
        n = n * 10 + (*p - '0');
    }
    *value = n; return 1;
}
static int mlf_ps_parse_wait(const char *text, double *seconds) {
    uint64_t n;
    if (!strcmp(text,"-1")) { *seconds = -1; return 1; }
    if (!mlf_ps_parse_uint(text,UINT32_MAX,&n)) return 0;
    *seconds = (double)n / 1000.; return 1;
}
static int mlf_ps_parse_handle(char **fields, mlf_process_handle *handle) {
    uint64_t slot;
    return mlf_ps_parse_uint(fields[0],UINT64_MAX,&handle->scope) &&
        mlf_ps_parse_uint(fields[1],UINT64_MAX,&handle->generation) &&
        mlf_ps_parse_uint(fields[2],UINT32_MAX,&slot) && (handle->slot=(uint32_t)slot,1);
}
static void mlf_ps_reply_handle(MlfProcessReply *r, mlf_process_handle h) {
    mlf_ps_reply_uint(r,h.scope); mlf_ps_reply_uint(r,h.generation); mlf_ps_reply_uint(r,h.slot);
}
static void mlf_ps_reply_outcome(MlfProcessReply *r, const mlf_process_outcome *o) {
    mlf_ps_reply_int(r,o->kind); mlf_ps_reply_int(r,o->exit_code);
    mlf_ps_reply_int(r,o->launch_error); mlf_ps_reply_int(r,o->cleanup_error);
    mlf_ps_reply_int(r,o->cancel_reason);
}
static void mlf_ps_reply_outcome_stats(MlfProcessReply *r, const mlf_process_outcome *o) {
    mlf_ps_reply_outcome(r,o);
    mlf_ps_reply_uint(r,o->pid);
    mlf_ps_reply_uint(r,o->peak_rss_bytes);
    mlf_ps_reply_uint(r,o->aggregate_peak_rss_bytes);
    uint64_t cpu_us = 0;
    if (o->cpu_seconds > 0.0 && o->cpu_seconds < 1e12) {
        cpu_us = (uint64_t)(o->cpu_seconds * 1e6 + 0.5);
    }
    mlf_ps_reply_uint(r,cpu_us);
}
static int mlf_ps_is_abs(const char *path) {
#if defined(_WIN32)
    if (!path || !*path) return 0;
    if (path[0] == '/' || path[0] == '\\') return 1;
    return (((path[0] >= 'A' && path[0] <= 'Z') || (path[0] >= 'a' && path[0] <= 'z')) &&
            path[1] == ':' && (path[2] == '/' || path[2] == '\\'));
#else
    return path && path[0] == '/';
#endif
}
static const char *mlf_ps_join_path(const char *dir, const char *path, char **owned) {
    *owned = NULL;
    if (!dir || !*dir || mlf_ps_is_abs(path)) return path;
    size_t dn = strlen(dir), pn = strlen(path);
#if defined(_WIN32)
    int sep = dn > 0 && dir[dn - 1] != '/' && dir[dn - 1] != '\\';
#else
    int sep = dn > 0 && dir[dn - 1] != '/';
#endif
    char *buf = allocate(dn + (size_t)sep + pn + 1);
    memcpy(buf, dir, dn);
    if (sep) buf[dn] = '/';
    memcpy(buf + dn + (size_t)sep, path, pn + 1);
    *owned = buf;
    return buf;
}
static int mlf_ps_mkdir_p_one(const char *path) {
    if (!path || !*path) return -1;
#if defined(_WIN32)
    wchar_t *w = mlf_wide(path);
    if (!w) return -1;
    for (wchar_t *c = w; *c; ++c) if (*c == L'/') *c = L'\\';
    size_t n = wcslen(w);
    size_t min_len = 1;
    if (n >= 3 && ((w[0] >= L'A' && w[0] <= L'Z') || (w[0] >= L'a' && w[0] <= L'z')) &&
        w[1] == L':' && w[2] == L'\\') min_len = 3;
    else if (n >= 2 && w[0] == L'\\' && w[1] == L'\\') min_len = 2;
    while (n > min_len && w[n - 1] == L'\\') w[--n] = L'\0';
    DWORD attr = GetFileAttributesW(w);
    if (attr != INVALID_FILE_ATTRIBUTES) {
        free(w);
        return (attr & FILE_ATTRIBUTE_DIRECTORY) ? 0 : -1;
    }
    size_t start = 0;
    if (min_len == 3) start = 3;
    else if (min_len == 2) {
        size_t p = 2;
        while (p < n && w[p] != L'\\') ++p;
        while (p < n && w[p] == L'\\') ++p;
        while (p < n && w[p] != L'\\') ++p;
        while (p < n && w[p] == L'\\') ++p;
        start = p;
    } else if (w[0] == L'\\') start = 1;
    if (start >= n) { free(w); return -1; }
    for (size_t i = start + 1; i <= n; ++i) {
        if (w[i] != L'\\' && w[i] != L'\0') continue;
        if (w[i - 1] == L'\\') continue;
        wchar_t saved = w[i];
        w[i] = L'\0';
        if (!CreateDirectoryW(w, NULL)) {
            DWORD a = GetFileAttributesW(w);
            if (a == INVALID_FILE_ATTRIBUTES || !(a & FILE_ATTRIBUTE_DIRECTORY)) {
                free(w);
                return -1;
            }
        }
        w[i] = saved;
    }
    free(w);
    return 0;
#else
    struct stat st;
    if (!stat(path, &st)) return S_ISDIR(st.st_mode) ? 0 : -1;
    size_t n = strlen(path);
    char *buf = allocate(n + 1);
    memcpy(buf, path, n + 1);
    while (n > 1 && buf[n - 1] == '/') buf[--n] = '\0';
    for (size_t i = 1; i <= n; ++i) {
        if (buf[i] != '/' && buf[i] != '\0') continue;
        if (buf[i - 1] == '/') continue;
        char saved = buf[i];
        buf[i] = '\0';
        if (mkdir(buf, 0777) != 0) {
            if (stat(buf, &st) != 0 || !S_ISDIR(st.st_mode)) {
                free(buf);
                return -1;
            }
        }
        buf[i] = saved;
    }
    free(buf);
    return 0;
#endif
}
#if defined(_WIN32)
#ifdef MLF_WIN32_RETRY_OBSERVE
static unsigned long mlf_ps_obs_retries = 0;
static unsigned long mlf_ps_obs_ro_cleared = 0;
static unsigned long mlf_ps_obs_ro_restored = 0;
static unsigned long mlf_ps_obs_ro_skipped_replaced = 0;
#define MLF_PS_OBS_INC(counter) (++(counter))
#else
#define MLF_PS_OBS_INC(counter) ((void)0)
#endif
static int mlf_ps_transient_win32_error(DWORD err) {
    return err == ERROR_ACCESS_DENIED || err == ERROR_SHARING_VIOLATION;
}
static int mlf_ps_is_existing_directory_wide(const wchar_t *path) {
    DWORD attr = GetFileAttributesW(path);
    return attr != INVALID_FILE_ATTRIBUTES && (attr & FILE_ATTRIBUTE_DIRECTORY) != 0;
}
typedef struct {
    int active;
    DWORD volume_serial;
    DWORD index_high;
    DWORD index_low;
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
    int has_file_id_128;
    ULONGLONG volume_serial_64;
    BYTE file_id_128[16];
#endif
} MlfPsReadonlyGuard;
static int mlf_ps_is_existing_hidden_regular_wide(const wchar_t *path) {
    DWORD attr = GetFileAttributesW(path);
    return attr != INVALID_FILE_ATTRIBUTES &&
           !(attr & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) &&
           (attr & FILE_ATTRIBUTE_HIDDEN) != 0;
}
/* Open once without following reparse points and perform inspection, identity
 * capture, and FILE_ATTRIBUTE_READONLY clearing on the same verified handle. */
static int mlf_ps_clear_readonly_regular_wide(const wchar_t *path, MlfPsReadonlyGuard *guard) {
    HANDLE h = CreateFileW(path, FILE_READ_ATTRIBUTES | FILE_WRITE_ATTRIBUTES,
                           FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                           NULL, OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    if (h == INVALID_HANDLE_VALUE) return 0;
    BY_HANDLE_FILE_INFORMATION info;
    if (!GetFileInformationByHandle(h, &info)) { CloseHandle(h); return 0; }
    if ((info.dwFileAttributes & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) ||
        !(info.dwFileAttributes & FILE_ATTRIBUTE_READONLY)) {
        CloseHandle(h);
        return 0;
    }
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
    FILE_ID_INFO id128;
    int has_id128 = GetFileInformationByHandleEx(h, FileIdInfo, &id128, (DWORD)sizeof(id128)) != 0;
#endif
    FILE_BASIC_INFO basic;
    memset(&basic, 0, sizeof(basic));
    DWORD next_attr = info.dwFileAttributes & ~FILE_ATTRIBUTE_READONLY;
    if (next_attr == 0) next_attr = FILE_ATTRIBUTE_NORMAL;
    basic.FileAttributes = next_attr;
    BOOL set_ok = SetFileInformationByHandle(h, FileBasicInfo, &basic, (DWORD)sizeof(basic));
    CloseHandle(h);
    if (!set_ok) return 0;
    guard->active = 1;
    guard->volume_serial = info.dwVolumeSerialNumber;
    guard->index_high = info.nFileIndexHigh;
    guard->index_low = info.nFileIndexLow;
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
    guard->has_file_id_128 = has_id128;
    if (has_id128) {
        guard->volume_serial_64 = id128.VolumeSerialNumber;
        memcpy(guard->file_id_128, id128.FileId.Identifier, sizeof(guard->file_id_128));
    }
#endif
    MLF_PS_OBS_INC(mlf_ps_obs_ro_cleared);
    return 1;
}
/* Reopen without following reparse points and restore FILE_ATTRIBUTE_READONLY
 * on the same verified handle when identity still matches. Explicitly missing
 * or replaced entries are skipped; query or write failures emit diagnostics. */
static void mlf_ps_restore_readonly_regular_wide(const wchar_t *path, MlfPsReadonlyGuard *guard, DWORD op_err) {
    if (guard->active) {
        guard->active = 0;
        HANDLE h = CreateFileW(path, FILE_READ_ATTRIBUTES | FILE_WRITE_ATTRIBUTES,
                               FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                               NULL, OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT, NULL);
        if (h == INVALID_HANDLE_VALUE) {
            DWORD err = GetLastError();
            if (err == ERROR_FILE_NOT_FOUND || err == ERROR_PATH_NOT_FOUND) {
                MLF_PS_OBS_INC(mlf_ps_obs_ro_skipped_replaced);
            } else {
                fprintf(stderr, "mlf-process: failed to reopen file for readonly restore (Win32 %lu)\n", (unsigned long)err);
            }
            SetLastError(op_err);
            return;
        }
        BY_HANDLE_FILE_INFORMATION info;
        if (!GetFileInformationByHandle(h, &info)) {
            DWORD err = GetLastError();
            CloseHandle(h);
            fprintf(stderr, "mlf-process: failed to inspect file for readonly restore (Win32 %lu)\n", (unsigned long)err);
            SetLastError(op_err);
            return;
        }
        int same_file = !(info.dwFileAttributes & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) &&
                        info.dwVolumeSerialNumber == guard->volume_serial &&
                        info.nFileIndexHigh == guard->index_high &&
                        info.nFileIndexLow == guard->index_low;
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
        if (same_file && guard->has_file_id_128) {
            FILE_ID_INFO id128;
            if (!GetFileInformationByHandleEx(h, FileIdInfo, &id128, (DWORD)sizeof(id128))) {
                DWORD err = GetLastError();
                CloseHandle(h);
                fprintf(stderr, "mlf-process: failed to verify file identity for readonly restore (Win32 %lu)\n", (unsigned long)err);
                SetLastError(op_err);
                return;
            }
            same_file = id128.VolumeSerialNumber == guard->volume_serial_64 &&
                        memcmp(id128.FileId.Identifier, guard->file_id_128, sizeof(guard->file_id_128)) == 0;
        }
#endif
        if (!same_file) {
            MLF_PS_OBS_INC(mlf_ps_obs_ro_skipped_replaced);
        } else if (!(info.dwFileAttributes & FILE_ATTRIBUTE_READONLY)) {
            FILE_BASIC_INFO basic;
            memset(&basic, 0, sizeof(basic));
            basic.FileAttributes = (info.dwFileAttributes & ~FILE_ATTRIBUTE_NORMAL) | FILE_ATTRIBUTE_READONLY;
            if (!SetFileInformationByHandle(h, FileBasicInfo, &basic, (DWORD)sizeof(basic))) {
                DWORD err = GetLastError();
                fprintf(stderr, "mlf-process: failed to restore readonly attribute (Win32 %lu)\n", (unsigned long)err);
            } else {
                MLF_PS_OBS_INC(mlf_ps_obs_ro_restored);
            }
        }
        CloseHandle(h);
    }
    SetLastError(op_err);
}
static const DWORD mlf_ps_win_retry_delays_ms[] = {
    10, 20, 40, 80, 100, 150, 200, 200, 250, 250, 250, 250
};
static BOOL mlf_ps_move_file_retry_wide(const wchar_t *wsrc, const wchar_t *wdst, DWORD flags, DWORD *out_err) {
    const size_t retry_count = sizeof(mlf_ps_win_retry_delays_ms) / sizeof(mlf_ps_win_retry_delays_ms[0]);
    MlfPsReadonlyGuard ro;
    memset(&ro, 0, sizeof(ro));
    int attempted_clear = 0;
    size_t attempt = 0;
    for (;;) {
        if (MoveFileExW(wsrc, wdst, flags)) {
            if (out_err) *out_err = 0;
            return TRUE;
        }
        DWORD err = GetLastError();
        if (!mlf_ps_transient_win32_error(err) || mlf_ps_is_existing_directory_wide(wdst)) {
            if (out_err) *out_err = err;
            mlf_ps_restore_readonly_regular_wide(wdst, &ro, err);
            return FALSE;
        }
        if (!(flags & MOVEFILE_REPLACE_EXISTING) && GetFileAttributesW(wdst) != INVALID_FILE_ATTRIBUTES) {
            if (out_err) *out_err = err;
            mlf_ps_restore_readonly_regular_wide(wdst, &ro, err);
            return FALSE;
        }
        if (err == ERROR_ACCESS_DENIED && (flags & MOVEFILE_REPLACE_EXISTING) && !attempted_clear) {
            attempted_clear = 1;
            if (mlf_ps_clear_readonly_regular_wide(wdst, &ro)) continue;
        }
        if (attempt >= retry_count) {
            if (out_err) *out_err = err;
            mlf_ps_restore_readonly_regular_wide(wdst, &ro, err);
            return FALSE;
        }
        MLF_PS_OBS_INC(mlf_ps_obs_retries);
        Sleep(mlf_ps_win_retry_delays_ms[attempt++]);
    }
}
static BOOL mlf_ps_copy_file_retry_wide(const wchar_t *wsrc, const wchar_t *wdst) {
    const size_t retry_count = sizeof(mlf_ps_win_retry_delays_ms) / sizeof(mlf_ps_win_retry_delays_ms[0]);
    MlfPsReadonlyGuard ro;
    memset(&ro, 0, sizeof(ro));
    int attempted_clear = 0;
    size_t attempt = 0;
    for (;;) {
        if (CopyFileW(wsrc, wdst, FALSE)) return TRUE;
        DWORD err = GetLastError();
        if (!mlf_ps_transient_win32_error(err) || mlf_ps_is_existing_directory_wide(wdst) ||
            (err == ERROR_ACCESS_DENIED && mlf_ps_is_existing_hidden_regular_wide(wdst))) {
            mlf_ps_restore_readonly_regular_wide(wdst, &ro, err);
            return FALSE;
        }
        if (err == ERROR_ACCESS_DENIED && !attempted_clear) {
            attempted_clear = 1;
            if (mlf_ps_clear_readonly_regular_wide(wdst, &ro)) continue;
        }
        if (attempt >= retry_count) {
            mlf_ps_restore_readonly_regular_wide(wdst, &ro, err);
            return FALSE;
        }
        MLF_PS_OBS_INC(mlf_ps_obs_retries);
        Sleep(mlf_ps_win_retry_delays_ms[attempt++]);
    }
}
static int mlf_ps_delete_file_retry_wide(const wchar_t *path) {
    const size_t retry_count = sizeof(mlf_ps_win_retry_delays_ms) / sizeof(mlf_ps_win_retry_delays_ms[0]);
    MlfPsReadonlyGuard ro;
    memset(&ro, 0, sizeof(ro));
    int attempted_clear = 0;
    size_t attempt = 0;
    for (;;) {
        if (DeleteFileW(path)) return 0;
        DWORD err = GetLastError();
        if (err == ERROR_FILE_NOT_FOUND || err == ERROR_PATH_NOT_FOUND) return 0;
        if (!mlf_ps_transient_win32_error(err)) {
            mlf_ps_restore_readonly_regular_wide(path, &ro, err);
            return -1;
        }
        if (err == ERROR_ACCESS_DENIED && !attempted_clear) {
            attempted_clear = 1;
            if (mlf_ps_clear_readonly_regular_wide(path, &ro)) continue;
        }
        if (attempt >= retry_count) {
            mlf_ps_restore_readonly_regular_wide(path, &ro, err);
            return -1;
        }
        MLF_PS_OBS_INC(mlf_ps_obs_retries);
        Sleep(mlf_ps_win_retry_delays_ms[attempt++]);
    }
}
static int mlf_ps_remove_directory_retry_wide(const wchar_t *path) {
    const size_t retry_count = sizeof(mlf_ps_win_retry_delays_ms) / sizeof(mlf_ps_win_retry_delays_ms[0]);
    size_t attempt = 0;
    for (;;) {
        if (RemoveDirectoryW(path)) return 0;
        DWORD err = GetLastError();
        if (err == ERROR_FILE_NOT_FOUND || err == ERROR_PATH_NOT_FOUND) return 0;
        if (!mlf_ps_transient_win32_error(err)) {
            SetLastError(err);
            return -1;
        }
        if (attempt >= retry_count) {
            SetLastError(err);
            return -1;
        }
        MLF_PS_OBS_INC(mlf_ps_obs_retries);
        Sleep(mlf_ps_win_retry_delays_ms[attempt++]);
    }
}
#endif
static int mlf_ps_rename_one(const char *src, const char *dst, int *out_exdev) {
    if (out_exdev) *out_exdev = 0;
    if (!src || !*src || !dst || !*dst) return -1;
#if defined(_WIN32)
    wchar_t *wsrc = mlf_wide(src), *wdst = wsrc ? mlf_wide(dst) : NULL;
    if (!wsrc || !wdst) {
        DWORD err = GetLastError();
        free(wsrc); free(wdst);
        SetLastError(err ? err : ERROR_OUTOFMEMORY);
        return -1;
    }
    DWORD src_attr = GetFileAttributesW(wsrc);
    if (src_attr == INVALID_FILE_ATTRIBUTES) {
        DWORD err = GetLastError();
        free(wsrc); free(wdst);
        SetLastError(err);
        return -1;
    }
    DWORD dst_attr = GetFileAttributesW(wdst);
    if (dst_attr != INVALID_FILE_ATTRIBUTES && (dst_attr & FILE_ATTRIBUTE_DIRECTORY)) {
        free(wsrc); free(wdst);
        SetLastError(ERROR_ACCESS_DENIED);
        return -1;
    }
    DWORD flags = (src_attr & FILE_ATTRIBUTE_DIRECTORY) ? 0 : MOVEFILE_REPLACE_EXISTING;
    DWORD err = 0;
    BOOL ok = mlf_ps_move_file_retry_wide(wsrc, wdst, flags, &err);
    free(wsrc); free(wdst);
    if (ok) return 0;
    if (out_exdev && err == ERROR_NOT_SAME_DEVICE) *out_exdev = 1;
    SetLastError(err);
    return -1;
#else
    struct stat dst_st;
    if (lstat(dst, &dst_st) == 0 && S_ISDIR(dst_st.st_mode)) return -1;
    if (rename(src, dst) == 0) return 0;
    if (out_exdev && errno == EXDEV) *out_exdev = 1;
    return -1;
#endif
}
static uint64_t mlf_ps_tmp_seq = 0;
static uint64_t mlf_ps_mix64(uint64_t x) {
    x += 0x9e3779b97f4a7c15ULL;
    x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
    x = (x ^ (x >> 27)) * 0x94d049bb133111ebULL;
    return x ^ (x >> 31);
}
static int mlf_ps_mkdtemp_one(const char *prefix, char *out, size_t out_cap) {
    if (!prefix || !*prefix) return -1;
    size_t plen = strlen(prefix);
    if (plen + 24 >= out_cap) return -1;
    uint64_t pid_v =
#if defined(_WIN32)
        (uint64_t)GetCurrentProcessId();
#else
        (uint64_t)getpid();
#endif
    uint64_t now_v = (uint64_t)(mlf_process_monotonic_seconds() * 1e9);
    for (unsigned attempt = 0; attempt < 256; ++attempt) {
        uint64_t seq = ++mlf_ps_tmp_seq;
        uint64_t token = mlf_ps_mix64(now_v ^ (pid_v << 32) ^ (seq * 0x100000001b3ULL) ^ (uint64_t)attempt);
        int written = snprintf(out, out_cap, "%s%012llx", prefix, (unsigned long long)(token & 0xffffffffffffULL));
        if (written < 0 || (size_t)written >= out_cap) return -1;
#if defined(_WIN32)
        wchar_t *w = mlf_wide(out);
        if (!w) return -1;
        BOOL ok = CreateDirectoryW(w, NULL);
        DWORD err = ok ? 0 : GetLastError();
        free(w);
        if (ok) return 0;
        if (err != ERROR_ALREADY_EXISTS) return -1;
#else
        if (mkdir(out, 0700) == 0) return 0;
        if (errno != EEXIST) return -1;
#endif
    }
    return -1;
}
#if defined(_WIN32)
static int mlf_ps_safe_remove_wide(const wchar_t *path) {
    wchar_t volume[32768];
    size_t n = wcslen(path);
    if (n < 5 || !wcsncmp(path, L"\\\\.\\", 4) || !GetVolumePathNameW(path, volume, 32768)) return 0;
    size_t root = wcslen(volume);
    while (n && path[n - 1] == L'\\') --n;
    while (root && volume[root - 1] == L'\\') --root;
    if (!_wcsnicmp(path, L"\\\\?\\UNC\\", 8)) n -= 6;
    else if (!wcsncmp(path, L"\\\\?\\", 4)) n -= 4;
    if (!_wcsnicmp(volume, L"\\\\?\\UNC\\", 8)) root -= 6;
    else if (!wcsncmp(volume, L"\\\\?\\", 4)) root -= 4;
    return n > root;
}
static int mlf_ps_remove_tree_wide(const wchar_t *path, int depth) {
    if (depth > 256) { SetLastError(ERROR_FILENAME_EXCED_RANGE); return -1; }
    DWORD attr = GetFileAttributesW(path);
    if (attr == INVALID_FILE_ATTRIBUTES) {
        DWORD err = GetLastError();
        if (err == ERROR_FILE_NOT_FOUND || err == ERROR_PATH_NOT_FOUND) return 0;
        SetLastError(err);
        return -1;
    }
    if (!(attr & FILE_ATTRIBUTE_DIRECTORY)) return mlf_ps_delete_file_retry_wide(path);
    if (!(attr & FILE_ATTRIBUTE_REPARSE_POINT)) {
        size_t len = wcslen(path);
        wchar_t *pattern = malloc((len + 3) * sizeof(wchar_t));
        if (!pattern) { SetLastError(ERROR_OUTOFMEMORY); return -1; }
        memcpy(pattern, path, len * sizeof(wchar_t));
        pattern[len] = L'\\'; pattern[len + 1] = L'*'; pattern[len + 2] = L'\0';
        WIN32_FIND_DATAW entry;
        HANDLE search = FindFirstFileW(pattern, &entry);
        DWORD find_err = search == INVALID_HANDLE_VALUE ? GetLastError() : 0;
        free(pattern);
        if (search == INVALID_HANDLE_VALUE) {
            if (find_err != ERROR_FILE_NOT_FOUND && find_err != ERROR_PATH_NOT_FOUND) {
                SetLastError(find_err);
                return -1;
            }
        } else {
            do {
                if (!wcscmp(entry.cFileName, L".") || !wcscmp(entry.cFileName, L"..")) continue;
                size_t clen = wcslen(entry.cFileName);
                wchar_t *child = malloc((len + clen + 2) * sizeof(wchar_t));
                if (!child) { FindClose(search); SetLastError(ERROR_OUTOFMEMORY); return -1; }
                memcpy(child, path, len * sizeof(wchar_t));
                child[len] = L'\\';
                memcpy(child + len + 1, entry.cFileName, (clen + 1) * sizeof(wchar_t));
                int rc = mlf_ps_remove_tree_wide(child, depth + 1);
                DWORD child_err = rc == 0 ? 0 : GetLastError();
                free(child);
                if (rc != 0) { FindClose(search); SetLastError(child_err); return -1; }
            } while (FindNextFileW(search, &entry));
            DWORD err = GetLastError();
            FindClose(search);
            if (err != ERROR_NO_MORE_FILES) { SetLastError(err); return -1; }
        }
    }
    return mlf_ps_remove_directory_retry_wide(path);
}
#else
static int mlf_ps_remove_tree_posix(const char *path, int depth) {
    if (depth > 256) return -1;
    struct stat st;
    if (lstat(path, &st) != 0) return errno == ENOENT ? 0 : -1;
    if (!S_ISDIR(st.st_mode)) {
        if (unlink(path) == 0 || errno == ENOENT) return 0;
        return -1;
    }
    DIR *dir = opendir(path);
    if (!dir) return errno == ENOENT ? 0 : -1;
    size_t plen = strlen(path);
    struct dirent *entry;
    int rc = 0;
    while ((entry = readdir(dir)) != NULL) {
        if (!strcmp(entry->d_name, ".") || !strcmp(entry->d_name, "..")) continue;
        size_t nlen = strlen(entry->d_name);
        char *child = malloc(plen + nlen + 2);
        if (!child) { rc = -1; break; }
        memcpy(child, path, plen);
        child[plen] = '/';
        memcpy(child + plen + 1, entry->d_name, nlen + 1);
        rc = mlf_ps_remove_tree_posix(child, depth + 1);
        free(child);
        if (rc != 0) break;
    }
    if (closedir(dir) != 0 && rc == 0) rc = -1;
    if (rc != 0) return -1;
    if (rmdir(path) == 0 || errno == ENOENT) return 0;
    return -1;
}
#endif
static int mlf_ps_remove_tree_one(const char *path) {
    if (!path || !mlf_ps_is_abs(path)) return -1;
    size_t len = strlen(path);
    while (len > 1 && (path[len - 1] == '/' || path[len - 1] == '\\')) --len;
    if (len <= 5) return -1;
    if (len == 4 && !strncmp(path, "/tmp", 4)) return -1;
#if defined(_WIN32)
    wchar_t *w = mlf_wide(path);
    if (!w) {
        DWORD err = GetLastError();
        SetLastError(err ? err : ERROR_OUTOFMEMORY);
        return -1;
    }
    for (wchar_t *c = w; *c; ++c) if (*c == L'/') *c = L'\\';
    DWORD n = GetFullPathNameW(w, 0, NULL, NULL);
    DWORD err = n ? 0 : GetLastError();
    wchar_t *full = n ? malloc(((size_t)n + 1) * sizeof(wchar_t)) : NULL;
    if (n && !full) err = ERROR_OUTOFMEMORY;
    int ok = full && GetFullPathNameW(w, n + 1, full, NULL) != 0;
    if (full && !ok) err = GetLastError();
    free(w);
    if (!ok) {
        free(full);
        SetLastError(err ? err : ERROR_INVALID_NAME);
        return -1;
    }
    for (wchar_t *c = full; *c; ++c) if (*c == L'/') *c = L'\\';
    int rc = -1;
    if (!mlf_ps_safe_remove_wide(full)) {
        err = ERROR_ACCESS_DENIED;
    } else {
        rc = mlf_ps_remove_tree_wide(full, 0);
        err = rc == 0 ? 0 : GetLastError();
    }
    free(full);
    if (rc != 0) SetLastError(err);
    return rc;
#else
    return mlf_ps_remove_tree_posix(path, 0);
#endif
}
static int mlf_ps_copy_file_one(const char *src, const char *dst) {
    if (!src || !*src || !dst || !*dst) return -1;
#if defined(_WIN32)
    wchar_t *wsrc = mlf_wide(src), *wdst = wsrc ? mlf_wide(dst) : NULL;
    if (!wsrc || !wdst) {
        DWORD err = GetLastError();
        free(wsrc); free(wdst);
        SetLastError(err ? err : ERROR_OUTOFMEMORY);
        return -1;
    }
    DWORD attr = GetFileAttributesW(wsrc);
    if (attr == INVALID_FILE_ATTRIBUTES) {
        DWORD err = GetLastError();
        free(wsrc); free(wdst);
        SetLastError(err);
        return -1;
    }
    if (attr & FILE_ATTRIBUTE_DIRECTORY) {
        free(wsrc); free(wdst);
        SetLastError(ERROR_ACCESS_DENIED);
        return -1;
    }
    BOOL ok = mlf_ps_copy_file_retry_wide(wsrc, wdst);
    DWORD err = ok ? 0 : GetLastError();
    free(wsrc); free(wdst);
    if (!ok) SetLastError(err);
    return ok ? 0 : -1;
#else
    int in_fd = open(src, O_RDONLY);
    if (in_fd < 0) return -1;
    struct stat st;
    if (fstat(in_fd, &st) != 0 || !S_ISREG(st.st_mode)) { close(in_fd); return -1; }
    mode_t mode = st.st_mode & 0777;
    int out_fd = open(dst, O_WRONLY | O_CREAT | O_TRUNC, mode ? mode : 0644);
    if (out_fd < 0 && errno == EACCES) {
        (void)unlink(dst);
        out_fd = open(dst, O_WRONLY | O_CREAT | O_TRUNC, mode ? mode : 0644);
    }
    if (out_fd < 0) { close(in_fd); return -1; }
    size_t buf_size = 65536;
    char *buf = malloc(buf_size);
    if (!buf) { close(out_fd); close(in_fd); (void)unlink(dst); return -1; }
    int rc = 0;
    for (;;) {
        ssize_t got;
        do { got = read(in_fd, buf, buf_size); } while (got < 0 && errno == EINTR);
        if (got < 0) { rc = -1; break; }
        if (got == 0) break;
        size_t off = 0;
        while (off < (size_t)got) {
            ssize_t put;
            do { put = write(out_fd, buf + off, (size_t)got - off); } while (put < 0 && errno == EINTR);
            if (put <= 0) { rc = -1; break; }
            off += (size_t)put;
        }
        if (rc != 0) break;
    }
    free(buf);
    if (rc == 0 && fchmod(out_fd, mode) != 0) rc = -1;
    if (close(out_fd) != 0) rc = -1;
    (void)close(in_fd);
    if (rc != 0) (void)unlink(dst);
    return rc;
#endif
}
static MLF_NOINLINE MlfValue *mlf_process_request(MlfValue *request) {
    MlfObj *text = expect(request,STRING);
    MlfProcessReply reply = {{0},0};
    mlf_process_status status = MLF_PROCESS_INVALID_ARGUMENT;
    char **fields = NULL, *copy = NULL;
    size_t count = 0, n = text->as.string.length;
    if (!n || n > MLF_PS_REQUEST_LIMIT || text->as.string.bytes[n-1]) goto finished;
    copy = allocate(n);
    memcpy(copy,text->as.string.bytes,n);
    fields = allocate((MLF_PS_FIELD_LIMIT + 1) * sizeof(*fields));
    for (size_t at=0; at<n;) {
        if (count == MLF_PS_FIELD_LIMIT) goto finished;
        fields[count++] = copy+at; at += strlen(copy+at)+1;
    }
    if (count < 2 || strcmp(fields[0],"MLF-PROCESS-1")) {
        status=MLF_PROCESS_UNSUPPORTED; goto finished;
    }
    const char *op = fields[1];
    if (!strcmp(op,"version") && count==2) {
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_int(&reply,1);
    } else if (!strcmp(op,"capabilities") && count==2) {
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status);
        mlf_ps_reply_field(&reply,"try-file-lock stats-v1 sample-memory-v1 submit-if-clean submit-if-clean-until native-fs-v1");
    } else if (!strcmp(op,"mkdtemp") && count==3) {
        if (!*fields[2]) goto finished;
        char created[4096];
        if (mlf_ps_mkdtemp_one(fields[2], created, sizeof(created)) == 0) {
            status = MLF_PROCESS_OK;
            mlf_ps_reply_int(&reply, status);
            mlf_ps_reply_field(&reply, created);
        } else {
            status = MLF_PROCESS_SYSTEM_ERROR;
        }
    } else if (!strcmp(op,"remove-tree") && count==3) {
        if (!*fields[2]) goto finished;
        status = mlf_ps_remove_tree_one(fields[2]) == 0 ? MLF_PROCESS_OK : MLF_PROCESS_SYSTEM_ERROR;
    } else if (!strcmp(op,"copy-file") && count==4) {
        if (!*fields[2] || !*fields[3]) goto finished;
        status = mlf_ps_copy_file_one(fields[2], fields[3]) == 0 ? MLF_PROCESS_OK : MLF_PROCESS_SYSTEM_ERROR;
    } else if (!strcmp(op,"path-kind")) {
        if (count!=3 || !*fields[2]) goto finished;
        const char *kind="missing";
        status=MLF_PROCESS_SYSTEM_ERROR;
#if defined(_WIN32)
        wchar_t *w=mlf_wide(fields[2]);
        if (!w) goto finished;
        DWORD attr=GetFileAttributesW(w), error=GetLastError();
        free(w);
        if (attr!=INVALID_FILE_ATTRIBUTES)
            kind=(attr & FILE_ATTRIBUTE_REPARSE_POINT) ? "other" :
                 (attr & FILE_ATTRIBUTE_DIRECTORY) ? "directory" : "regular";
        else if (error!=ERROR_FILE_NOT_FOUND && error!=ERROR_PATH_NOT_FOUND) goto finished;
#else
        struct stat st;
        if (lstat(fields[2],&st)==0)
            kind=S_ISREG(st.st_mode) ? "regular" : S_ISDIR(st.st_mode) ? "directory" : "other";
        else if (errno!=ENOENT && errno!=ENOTDIR) goto finished;
#endif
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_field(&reply,kind);
    } else if (!strcmp(op,"same-file")) {
        if (count!=4 || !*fields[2] || !*fields[3]) goto finished;
        /* A missing operand must never hide an error on its peer. */
        int missing=0, failed=0;
        status=MLF_PROCESS_SYSTEM_ERROR;
#if defined(_WIN32)
        BY_HANDLE_FILE_INFORMATION info[2];
        for (int i=0; i<2; ++i) {
            wchar_t *w=mlf_wide(fields[2+i]);
            if (!w) { failed=1; continue; }
            HANDLE h=CreateFileW(w,0,FILE_SHARE_READ|FILE_SHARE_WRITE|FILE_SHARE_DELETE,
                                 NULL,OPEN_EXISTING,FILE_FLAG_BACKUP_SEMANTICS,NULL);
            DWORD error=GetLastError();
            free(w);
            if (h==INVALID_HANDLE_VALUE) {
                if (error==ERROR_FILE_NOT_FOUND || error==ERROR_PATH_NOT_FOUND) missing=1;
                else failed=1;
                continue;
            }
            BOOL ok=GetFileInformationByHandle(h,&info[i]);
            if (!CloseHandle(h) || !ok) failed=1;
        }
        if (failed) goto finished;
        int same=!missing && info[0].dwVolumeSerialNumber==info[1].dwVolumeSerialNumber &&
                 info[0].nFileIndexHigh==info[1].nFileIndexHigh && info[0].nFileIndexLow==info[1].nFileIndexLow;
#else
        /* Closing any descriptor on a locked inode drops POSIX process locks. */
        struct stat info[2];
        for (int i=0; i<2; ++i) {
            if (stat(fields[2+i],&info[i])==0) continue;
            if (errno==ENOENT || errno==ENOTDIR) missing=1;
            else failed=1;
        }
        if (failed) goto finished;
        int same=!missing && info[0].st_dev==info[1].st_dev && info[0].st_ino==info[1].st_ino;
#endif
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_int(&reply,same);
    } else if (!strcmp(op,"acquire-file-lock") && count==3) {
        intptr_t handle=os_file_lock(fields[2]);
        status=handle < 0 ? MLF_PROCESS_SYSTEM_ERROR : MLF_PROCESS_OK;
        if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_int(&reply,handle); }
    } else if (!strcmp(op,"try-acquire-file-lock") && count==3) {
        intptr_t handle=os_try_file_lock(fields[2]);
        if (handle >= 0) {
            status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_int(&reply,handle);
        } else {
            status=handle == -2 ? MLF_PROCESS_WOULD_BLOCK : MLF_PROCESS_SYSTEM_ERROR;
        }
    } else if (!strcmp(op,"mkdir-p") && count>=3) {
        for (size_t i = 2; i < count; ++i) {
            if (!*fields[i]) goto finished;
        }
        status = MLF_PROCESS_OK;
        for (size_t i = 2; i < count; ++i) {
            if (mlf_ps_mkdir_p_one(fields[i]) != 0) {
                status = MLF_PROCESS_SYSTEM_ERROR;
                break;
            }
        }
    } else if (!strcmp(op,"rename") && count==4) {
        if (!*fields[2] || !*fields[3]) goto finished;
        int exdev = 0;
        if (mlf_ps_rename_one(fields[2], fields[3], &exdev) == 0) {
            status = MLF_PROCESS_OK;
        } else {
            status = MLF_PROCESS_SYSTEM_ERROR;
            if (exdev) {
                mlf_ps_reply_int(&reply, status);
                mlf_ps_reply_field(&reply, "exdev");
            }
        }
    } else if (!strcmp(op,"rename-batch") && count>=5 && ((count - 3) % 2) == 0) {
        if ((count - 3) / 2 > MLF_PS_RENAME_BATCH_LIMIT) goto finished;
        for (size_t i = 3; i < count; ++i) {
            if (!*fields[i]) goto finished;
        }
        status = MLF_PROCESS_OK;
        for (size_t i = 3; i < count; i += 2) {
            char *owned_src = NULL, *owned_dst = NULL;
            const char *src = mlf_ps_join_path(fields[2], fields[i], &owned_src);
            const char *dst = mlf_ps_join_path(fields[2], fields[i + 1], &owned_dst);
            int rc = mlf_ps_rename_one(src, dst, NULL);
            free(owned_src);
            free(owned_dst);
            if (rc != 0) {
                status = MLF_PROCESS_SYSTEM_ERROR;
                break;
            }
        }
    } else if (!strcmp(op,"clock") && count==2) {
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_uint(&reply,async_clock_ms());
    } else if (!strcmp(op,"pause") && count==3) {
        uint64_t milliseconds;
        if (!mlf_ps_parse_uint(fields[2],1000,&milliseconds)) goto finished;
        async_pause_ms((uint32_t)milliseconds); status=MLF_PROCESS_OK;
    } else if (!strcmp(op,"checkpoint") && count==2) {
        status=MLF_PROCESS_OK; mlf_ps_reply_int(&reply,status); mlf_ps_reply_uint(&reply,mlf_ps_serial);
    } else if (!strcmp(op,"finish") && count==4) {
        uint64_t checkpoint,mode;
        if (!mlf_ps_parse_uint(fields[2],mlf_ps_serial,&checkpoint) ||
            !mlf_ps_parse_uint(fields[3],1,&mode)) goto finished;
        status=MLF_PROCESS_OK;
        while (mlf_ps_records && mlf_ps_records->serial>checkpoint) {
            mlf_process_scope scope=mlf_ps_records->scope;
            mlf_process_status closed=mlf_process_scope_close(scope,(mlf_process_close_mode)mode);
            mlf_ps_forget_scope(scope);
            if (closed) status=closed;
        }
    } else if (!strcmp(op,"shutdown") && count==2) {
        mlf_process_shutdown(); mlf_process_binding_clear(); status=MLF_PROCESS_OK;
    } else if (!strcmp(op,"create") && count==5) {
        uint64_t jobs,pending,retained; mlf_process_scope scope;
        if (!mlf_ps_parse_uint(fields[2],UINT32_MAX,&jobs) ||
            !mlf_ps_parse_uint(fields[3],UINT32_MAX,&pending) ||
            !mlf_ps_parse_uint(fields[4],UINT32_MAX,&retained)) goto finished;
        mlf_process_options options={(uint32_t)jobs,(uint32_t)pending,(uint32_t)retained};
        if (mlf_ps_serial==UINT64_MAX) goto finished;
        status=mlf_process_scope_create(&options,&scope);
        if (!status) {
            MlfProcessScopeRecord *record=allocate(sizeof(*record));
            record->scope=scope; record->serial=++mlf_ps_serial;
            record->next=mlf_ps_records; mlf_ps_records=record;
            mlf_ps_reply_int(&reply,status); mlf_ps_reply_uint(&reply,scope);
        }
    } else {
        uint64_t scope;
        if (count<3 || !mlf_ps_parse_uint(fields[2],UINT64_MAX,&scope)) goto finished;
        if (!strcmp(op,"close") && count==4) {
            uint64_t mode;
            if (!mlf_ps_parse_uint(fields[3],1,&mode)) goto finished;
            status=mlf_process_scope_close(scope,(mlf_process_close_mode)mode);
            if (status==MLF_PROCESS_OK || status==MLF_PROCESS_SYSTEM_ERROR) mlf_ps_forget_scope(scope);
        } else if (!strcmp(op,"cancelScope") && count==4) {
            uint64_t reason;
            if (!mlf_ps_parse_uint(fields[3],INT_MAX,&reason)) goto finished;
            status=mlf_process_cancel_scope(scope,(int)reason);
        } else if ((!strcmp(op,"poll") && count==3) || (!strcmp(op,"wait") && count==4)) {
            double wait=0; mlf_process_event event;
            if (count==4 && !mlf_ps_parse_wait(fields[3],&wait)) goto finished;
            status=mlf_process_wait_next(scope,wait,&event);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_handle(&reply,event.handle); mlf_ps_reply_outcome(&reply,&event.outcome); }
        } else if ((!strcmp(op,"poll-stats") && count==3) || (!strcmp(op,"wait-stats") && count==4)) {
            double wait=0; mlf_process_event event;
            if (count==4 && !mlf_ps_parse_wait(fields[3],&wait)) goto finished;
            status=mlf_process_wait_next(scope,wait,&event);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_handle(&reply,event.handle); mlf_ps_reply_outcome_stats(&reply,&event.outcome); }
        } else if (!strcmp(op,"sample-memory") && count==3) {
            uint64_t current_total=0, scope_peak=0;
            status=mlf_process_scope_sample_memory(scope,&current_total,&scope_peak);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_uint(&reply,current_total); mlf_ps_reply_uint(&reply,scope_peak); }
        } else if (!strcmp(op,"scope-memory-peak") && count==3) {
            uint64_t scope_peak=0;
            status=mlf_process_scope_memory_peak(scope,&scope_peak);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_uint(&reply,scope_peak); }
        } else if ((!strcmp(op,"await") || !strcmp(op,"await-stats") || !strcmp(op,"cancel") || !strcmp(op,"request-cancel")) && count==7) {
            mlf_process_handle handle;
            if (!mlf_ps_parse_handle(fields+3,&handle)) goto finished;
            if (!strcmp(op,"await") || !strcmp(op,"await-stats")) {
                double wait; mlf_process_outcome outcome;
                if (!mlf_ps_parse_wait(fields[6],&wait)) goto finished;
                status=mlf_process_await(scope,handle,wait,&outcome);
                if (!status) {
                    mlf_ps_reply_int(&reply,status);
                    if (!strcmp(op,"await-stats")) mlf_ps_reply_outcome_stats(&reply,&outcome);
                    else mlf_ps_reply_outcome(&reply,&outcome);
                }
            } else {
                uint64_t reason;
                if (!mlf_ps_parse_uint(fields[6],INT_MAX,&reason)) goto finished;
                status=!strcmp(op,"request-cancel") ? mlf_process_request_cancel(scope,handle,(int)reason) : mlf_process_cancel(scope,handle,(int)reason);
            }
        } else if ((!strcmp(op,"submit") || !strcmp(op,"submit-if-clean")) && count>=14) {
            uint64_t environment,running,total,argc,envc;
            if (!mlf_ps_parse_uint(fields[8],1,&environment) ||
                !mlf_ps_parse_uint(fields[9],UINT32_MAX,&running) ||
                !mlf_ps_parse_uint(fields[10],UINT32_MAX,&total) ||
                !mlf_ps_parse_uint(fields[11],MLF_PS_FIELD_LIMIT,&argc) || !argc ||
                12+argc>=count || !mlf_ps_parse_uint(fields[12+argc],MLF_PS_FIELD_LIMIT,&envc) ||
                13+argc+envc!=count || (!environment && envc)) goto finished;
            char **argv=allocate((argc+1)*sizeof(*argv)), **env=allocate((envc+1)*sizeof(*env));
            for (size_t i=0;i<argc;++i) argv[i]=fields[12+i];
            for (size_t i=0;i<envc;++i) env[i]=fields[13+argc+i];
            mlf_process_spec spec={fields[3],(const char *const *)argv,fields[4],fields[5],fields[6],fields[7],
                (mlf_process_environment)environment,environment ? (const char *const *)env : NULL,(double)running/1000.,(double)total/1000.};
            mlf_process_handle handle;
            status=!strcmp(op,"submit-if-clean") ? mlf_process_submit_if_clean(scope,&spec,&handle) : mlf_process_submit(scope,&spec,&handle);
            free(argv); free(env);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_handle(&reply,handle); }
        } else if (!strcmp(op,"submit-if-clean-until") && count>=13) {
            uint64_t environment,deadline_ms,argc,envc;
            if (!mlf_ps_parse_uint(fields[8],1,&environment) ||
                !mlf_ps_parse_uint(fields[9],UINT64_MAX,&deadline_ms) || !deadline_ms ||
                !mlf_ps_parse_uint(fields[10],MLF_PS_FIELD_LIMIT,&argc) || !argc ||
                11+argc>=count || !mlf_ps_parse_uint(fields[11+argc],MLF_PS_FIELD_LIMIT,&envc) ||
                12+argc+envc!=count || (!environment && envc)) goto finished;
            char **argv=allocate((argc+1)*sizeof(*argv)), **env=allocate((envc+1)*sizeof(*env));
            for (size_t i=0;i<argc;++i) argv[i]=fields[11+i];
            for (size_t i=0;i<envc;++i) env[i]=fields[12+argc+i];
            mlf_process_spec spec={fields[3],(const char *const *)argv,fields[4],fields[5],fields[6],fields[7],
                (mlf_process_environment)environment,environment ? (const char *const *)env : NULL,0.0,0.0};
            mlf_process_handle handle;
            status=mlf_process_submit_if_clean_until(scope,&spec,(double)deadline_ms/1000.0,&handle);
            free(argv); free(env);
            if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_handle(&reply,handle); }
        }
    }
finished:
    if (!reply.length) { mlf_ps_reply_int(&reply,status); if (status) mlf_ps_reply_field(&reply,mlf_process_status_string(status)); }
    free(fields); free(copy);
    return mlf_string(reply.bytes,reply.length);
}
#endif
