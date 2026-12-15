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

typedef struct { char bytes[512]; size_t length; } MlfProcessReply;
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
static int mlf_ps_rename_one(const char *src, const char *dst, int *out_exdev) {
    if (out_exdev) *out_exdev = 0;
    if (!src || !*src || !dst || !*dst) return -1;
#if defined(_WIN32)
    wchar_t *wsrc = mlf_wide(src), *wdst = wsrc ? mlf_wide(dst) : NULL;
    if (!wsrc || !wdst) { free(wsrc); free(wdst); return -1; }
    DWORD src_attr = GetFileAttributesW(wsrc);
    if (src_attr == INVALID_FILE_ATTRIBUTES) { free(wsrc); free(wdst); return -1; }
    DWORD dst_attr = GetFileAttributesW(wdst);
    if (dst_attr != INVALID_FILE_ATTRIBUTES && (dst_attr & FILE_ATTRIBUTE_DIRECTORY)) {
        free(wsrc); free(wdst); return -1;
    }
    DWORD flags = (src_attr & FILE_ATTRIBUTE_DIRECTORY) ? 0 : MOVEFILE_REPLACE_EXISTING;
    BOOL ok = MoveFileExW(wsrc, wdst, flags);
    DWORD err = ok ? 0 : GetLastError();
    free(wsrc); free(wdst);
    if (ok) return 0;
    if (out_exdev && err == ERROR_NOT_SAME_DEVICE) *out_exdev = 1;
    return -1;
#else
    struct stat dst_st;
    if (lstat(dst, &dst_st) == 0 && S_ISDIR(dst_st.st_mode)) return -1;
    if (rename(src, dst) == 0) return 0;
    if (out_exdev && errno == EXDEV) *out_exdev = 1;
    return -1;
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
    } else if (!strcmp(op,"acquire-file-lock") && count==3) {
        intptr_t handle=os_file_lock(fields[2]);
        status=handle < 0 ? MLF_PROCESS_SYSTEM_ERROR : MLF_PROCESS_OK;
        if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_int(&reply,handle); }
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
        } else if ((!strcmp(op,"await") || !strcmp(op,"cancel") || !strcmp(op,"request-cancel")) && count==7) {
            mlf_process_handle handle;
            if (!mlf_ps_parse_handle(fields+3,&handle)) goto finished;
            if (!strcmp(op,"await")) {
                double wait; mlf_process_outcome outcome;
                if (!mlf_ps_parse_wait(fields[6],&wait)) goto finished;
                status=mlf_process_await(scope,handle,wait,&outcome);
                if (!status) { mlf_ps_reply_int(&reply,status); mlf_ps_reply_outcome(&reply,&outcome); }
            } else {
                uint64_t reason;
                if (!mlf_ps_parse_uint(fields[6],INT_MAX,&reason)) goto finished;
                status=!strcmp(op,"request-cancel") ? mlf_process_request_cancel(scope,handle,(int)reason) : mlf_process_cancel(scope,handle,(int)reason);
            }
        } else if (!strcmp(op,"submit") && count>=14) {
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
            status=mlf_process_submit(scope,&spec,&handle);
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
