/* Native Windows regressions: integer widths, UTF-8 files, process argv,
 * redirects, deadlines, descendant cleanup, and OS-enforced file locking. */
#define MLF_WIN32_RETRY_OBSERVE 1
#include "../../runtime/mlf_runtime.c"

static void require(int ok, const char *message) {
    if (!ok) { fprintf(stderr,"windows runtime: %s\n",message); exit(90); }
}
static MlfValue *text(const char *s) { return mlf_string(s,strlen(s)); }
static int eq(MlfValue *s, const char *expected) {
    const MlfObj *o = mlf_untag_const(s);
    return o->as.string.length==strlen(expected) && !memcmp(o->as.string.bytes,expected,strlen(expected));
}
#include "numeric_width_contract.h"
static MlfValue *packed(const char **fields) {
    char data[32768]; size_t n=0;
    for (;*fields;++fields) {
        size_t size=strlen(*fields)+1;
        require(n+size<=sizeof(data),"process test buffer");
        memcpy(data+n,*fields,size); n+=size;
    }
    return mlf_string(data,n);
}
static void check_file_query(const char *op, const char *a, const char *b, const char *expected) {
    const char *fields[]={"MLF-PROCESS-1",op,a,b,NULL};
    const MlfObj *o=mlf_untag_const(mlf_process_request(packed(fields)));
    if (!strcmp(expected, "invalid") || !strcmp(expected, "error")) {
        const char *code = !strcmp(expected, "invalid") ? "1" : "12";
        require(o->as.string.length >= strlen(code) + 1 && !memcmp(o->as.string.bytes, code, strlen(code) + 1),
                "file query status");
    } else {
        require(o->as.string.length == strlen(expected) + 3 && !memcmp(o->as.string.bytes, "0\0", 2) &&
                !memcmp(o->as.string.bytes + 2, expected, strlen(expected) + 1), "file query result");
    }
}

static void check_kind(const char *path, const char *expected) {
    check_file_query("path-kind", path, NULL, expected);
}

static void check_same_file(const char *left, const char *right, const char *expected) {
    check_file_query("same-file", left, right, expected);
}
static void host_command(const char *operation, const char *a, const char *b) {
    const char *helper=getenv("MLF_WINDOWS_HOST");
    require(helper && *helper,"native filesystem helper required");
    const char *fields[]={"10","","","",helper,operation,a,b,NULL};
    require(small_value(os_runProcess(text(""),packed(fields)))==0,operation);
}
static void long_paths(MlfValue *self) {
    char directory[1024]="windows-long-paths";
    for (int i=0;i<6;++i)
        strcat(directory,"/cache \xce\xbb-0123456789abcdef0123456789abcdef0123456789abcdef");
    require(strlen(directory)>300,"long path regression must exceed MAX_PATH");
    host_command("mkdir",directory,NULL);
    require(mlf_truth(os_directoryExists(text(directory))),"long directory exists");
    char file[1100], next[1100], copied[1100], output[1100], errors[1100], lockpath[1100], alias[1100];
    snprintf(file,sizeof(file),"%s/data \xce\xbb.mlfq",directory);
    snprintf(next,sizeof(next),"%s/./data \xce\xbb.mlfq.new",directory);
    snprintf(copied,sizeof(copied),"%s/copy.txt",directory);
    snprintf(output,sizeof(output),"%s/output.txt",directory);
    snprintf(errors,sizeof(errors),"%s/errors.txt",directory);
    snprintf(lockpath,sizeof(lockpath),"%s/query.lock",directory);
    snprintf(alias,sizeof(alias),"%s/alias",directory);
    write_file(text(next),text("abc"));
    write_file(text(file),text("old"));
    host_command("move",next,file);
    require(!mlf_truth(file_exists(text(next))) && mlf_truth(file_exists(text(file))),"long atomic rename");
    require(eq(read_file(text(file)),"abc"),"long UTF-8 file roundtrip");
    require(eq(os_fileDigest(text(file)),"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),"long file digest");
    host_command("copy",file,copied);
    require(eq(read_file(text(copied)),"abc"),"long file copy");
    MlfObj *items=mlf_untag(os_listDirectory(text(directory)));
    int found=0;
    for (size_t i=0;i<items->as.string.length;i+=strlen(items->as.string.bytes+i)+1)
        if (!strcmp(items->as.string.bytes+i,"data \xce\xbb.mlfq")) found=1;
    require(found,"long directory enumeration");
    MlfValue *canonical=canonical_path(text(file));
    const MlfObj *canonical_obj=mlf_untag_const(canonical);
    require(strncmp(canonical_obj->as.string.bytes,"//?/",4)!=0,"canonical path leaks extended namespace");
    require(eq(read_file(canonical),"abc"),"long canonical path roundtrip");
    /* A relative directory link must keep its target identity, and deleting
     * the link must never traverse the referenced directory. */
    check_kind(directory, "directory");
    check_kind(file, "regular");
    check_kind(alias, "missing");
    check_kind(NULL, "invalid");
    check_kind("", "invalid");
    check_file_query("path-kind", file, copied, "invalid");
    check_kind("bad*name", "error");
    check_same_file(alias, "bad*name", "error");
    check_same_file("bad*name", alias, "error");
    host_command("link",".",alias);
    check_kind(alias, "other");
    require(eq(canonical_path(text(alias)),mlf_untag_const(canonical_path(text(directory)))->as.string.bytes),"long junction identity");
    host_command("remove",alias,NULL);
    require(mlf_truth(file_exists(text(file))),"junction removal traversed target");
    host_command("link","data \xce\xbb.mlfq",alias);
    require(eq(canonical_path(text(alias)),canonical_obj->as.string.bytes),"long file symlink identity");
    check_kind(alias, "other");
    check_same_file(file,alias, "1");
    check_same_file(file,copied, "0");
    host_command("remove",alias,NULL);
    check_same_file(alias,file, "0");
    const char *fields[]={"10","",output,errors,mlf_untag_const(self)->as.string.bytes,"--echo","long path \xce\xbb",NULL};
    require(small_value(os_runProcess(text(""),packed(fields)))==0,"long process redirects");
    require(eq(read_file(text(output)),"long path \xce\xbb\n") && eq(read_file(text(errors)),"error\n"),"long redirect contents");
    MlfValue *lock=os_acquireFileLock(text(lockpath));
    os_releaseFileLock(lock);
    require(mlf_truth(file_exists(text(lockpath))),"long file lock");
    host_command("remove","windows-long-paths",NULL);
    require(!mlf_truth(os_directoryExists(text(directory))),"long recursive removal");
}
static int ps_ok(MlfValue *reply) {
    const MlfObj *o = mlf_untag_const(reply);
    return o->as.string.length == 2 && o->as.string.bytes[0] == '0' && o->as.string.bytes[1] == '\0';
}
static void native_fs_ops(void) {
    const char *mk[] = {"MLF-PROCESS-1","mkdir-p","win-native-fs/a/b","win-native-fs/c","win-native-fs/dsrc","win-native-fs/ddst",NULL};
    require(ps_ok(mlf_process_request(packed(mk))),"win mkdir-p create");
    require(ps_ok(mlf_process_request(packed(mk))),"win mkdir-p idempotent");
    require(mlf_truth(os_directoryExists(text("win-native-fs/a/b"))),"win mkdir-p nested exists");
    write_file(text("win-native-fs/a/b/src.tmp"),text("v2"));
    write_file(text("win-native-fs/a/b/dst.txt"),text("v1"));
    const char *rn[] = {"MLF-PROCESS-1","rename","win-native-fs/a/b/src.tmp","win-native-fs/a/b/dst.txt",NULL};
    require(ps_ok(mlf_process_request(packed(rn))),"win rename replace");
    require(eq(read_file(text("win-native-fs/a/b/dst.txt")),"v2"),"win rename contents");
    write_file(text("win-native-fs/dsrc/keep.txt"),text("dir-keep"));
    const char *rn_dir[] = {"MLF-PROCESS-1","rename","win-native-fs/dsrc","win-native-fs/ddst",NULL};
    require(!ps_ok(mlf_process_request(packed(rn_dir))),"win rename rejects existing empty dir");
    require(mlf_truth(file_exists(text("win-native-fs/dsrc/keep.txt"))),"win failed dir rename keeps source");
    const char *rn_new[] = {"MLF-PROCESS-1","rename","win-native-fs/dsrc","win-native-fs/dnew",NULL};
    require(ps_ok(mlf_process_request(packed(rn_new))),"win rename dir -> new dst");
    require(eq(read_file(text("win-native-fs/dnew/keep.txt")),"dir-keep"),"win dir rename moved marker");
    write_file(text("win-native-fs/a/b/one.tmp"),text("111"));
    const char *rb[] = {"MLF-PROCESS-1","rename-batch","win-native-fs","a/b/one.tmp","c/one.out",NULL};
    require(ps_ok(mlf_process_request(packed(rb))),"win rename-batch relative");
    require(eq(read_file(text("win-native-fs/c/one.out")),"111"),"win rename-batch contents");
    host_command("remove","win-native-fs",NULL);
}
typedef struct {
    HANDLE file;
    DWORD delay_ms;
    BOOL closed_ok;
} DelayedClose;
static DWORD WINAPI delayed_close_thread(LPVOID param) {
    DelayedClose *ctx = (DelayedClose *)param;
    Sleep(ctx->delay_ms);
    if (ctx->file != INVALID_HANDLE_VALUE) {
        ctx->closed_ok = CloseHandle(ctx->file);
        ctx->file = INVALID_HANDLE_VALUE;
    }
    return ctx->closed_ok ? 0 : 1;
}
static HANDLE start_transient_lock(const wchar_t *path, DelayedClose *ctx, DWORD delay_ms) {
    HANDLE h = CreateFileW(path, GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    require(h != INVALID_HANDLE_VALUE, "open transient lock handle");
    ctx->file = h;
    ctx->delay_ms = delay_ms;
    ctx->closed_ok = FALSE;
    HANDLE th = CreateThread(NULL, 0, delayed_close_thread, ctx, 0, NULL);
    require(th != NULL, "spawn transient lock closer thread");
    return th;
}
static void finish_transient_lock(HANDLE th, const DelayedClose *ctx) {
    DWORD code = 1;
    require(WaitForSingleObject(th, 5000) == WAIT_OBJECT_0, "transient lock closer thread exited");
    require(GetExitCodeThread(th, &code) && code == 0 && ctx->closed_ok, "transient lock closer closed handle cleanly");
    require(CloseHandle(th), "close transient lock thread handle");
}
static void set_file_attr_bits(const wchar_t *path, DWORD bits) {
    DWORD attr = GetFileAttributesW(path);
    require(attr != INVALID_FILE_ATTRIBUTES, "read attributes before updating");
    require(SetFileAttributesW(path, attr | bits), "set requested file attributes");
}
static void clear_file_attr_bits(const wchar_t *path, DWORD bits) {
    DWORD attr = GetFileAttributesW(path);
    if (attr != INVALID_FILE_ATTRIBUTES && (attr & bits))
        require(SetFileAttributesW(path, attr & ~bits), "clear requested file attributes");
}
static void reset_win32_retry_obs(void) {
    mlf_ps_obs_retries = 0;
    mlf_ps_obs_ro_cleared = 0;
    mlf_ps_obs_ro_restored = 0;
    mlf_ps_obs_ro_skipped_replaced = 0;
}
static void transient_lock_and_readonly_retries(void) {
    const char *helper = getenv("MLF_WINDOWS_HOST");
    require(helper && *helper, "native filesystem helper required for retry/readonly checks");
    host_command("mkdir", "win-retry", NULL);
    /* 0. Direct handle-bound readonly guard checks: pure READONLY (normal
     * fallback), restore + GetLastError preservation, replaced-file skip. */
    write_file(text("win-retry/guard-only-ro.txt"), text("guard-orig"));
    require(SetFileAttributesW(L"win-retry\\guard-only-ro.txt", FILE_ATTRIBUTE_READONLY),
            "set pure FILE_ATTRIBUTE_READONLY without archive bit");
    MlfPsReadonlyGuard g1;
    memset(&g1, 0, sizeof(g1));
    reset_win32_retry_obs();
    require(mlf_ps_clear_readonly_regular_wide(L"win-retry\\guard-only-ro.txt", &g1) == 1 &&
            g1.active == 1 && mlf_ps_obs_ro_cleared == 1,
            "handle-bound guard failed to clear pure FILE_ATTRIBUTE_READONLY");
    DWORD g1_cleared = GetFileAttributesW(L"win-retry\\guard-only-ro.txt");
    require(g1_cleared != INVALID_FILE_ATTRIBUTES && (g1_cleared & FILE_ATTRIBUTE_READONLY) == 0,
            "pure FILE_ATTRIBUTE_READONLY remained set after FileBasicInfo clear");
    mlf_ps_restore_readonly_regular_wide(L"win-retry\\guard-only-ro.txt", &g1, ERROR_ACCESS_DENIED);
    require(GetLastError() == ERROR_ACCESS_DENIED && g1.active == 0 && mlf_ps_obs_ro_restored == 1,
            "handle-bound guard failed to restore readonly or preserve Win32 error");
    DWORD g1_restored = GetFileAttributesW(L"win-retry\\guard-only-ro.txt");
    require(g1_restored != INVALID_FILE_ATTRIBUTES && (g1_restored & FILE_ATTRIBUTE_READONLY) != 0 &&
            eq(read_file(text("win-retry/guard-only-ro.txt")), "guard-orig"),
            "restored pure FILE_ATTRIBUTE_READONLY bit or contents mismatch");
    clear_file_attr_bits(L"win-retry\\guard-only-ro.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/guard-swap.txt"), text("swap-v1"));
    set_file_attr_bits(L"win-retry\\guard-swap.txt", FILE_ATTRIBUTE_READONLY);
    MlfPsReadonlyGuard g2;
    memset(&g2, 0, sizeof(g2));
    reset_win32_retry_obs();
    require(mlf_ps_clear_readonly_regular_wide(L"win-retry\\guard-swap.txt", &g2) == 1 && g2.active == 1,
            "guard failed to clear readonly before file swap test");
    require(DeleteFileW(L"win-retry\\guard-swap.txt"), "delete cleared file for identity mismatch test");
    write_file(text("win-retry/guard-swap.txt"), text("swap-v2"));
    mlf_ps_restore_readonly_regular_wide(L"win-retry\\guard-swap.txt", &g2, ERROR_SHARING_VIOLATION);
    DWORD g2_after = GetFileAttributesW(L"win-retry\\guard-swap.txt");
    require(GetLastError() == ERROR_SHARING_VIOLATION && g2.active == 0 &&
            mlf_ps_obs_ro_skipped_replaced == 1 && mlf_ps_obs_ro_restored == 0 &&
            g2_after != INVALID_FILE_ATTRIBUTES && (g2_after & FILE_ATTRIBUTE_READONLY) == 0 &&
            eq(read_file(text("win-retry/guard-swap.txt")), "swap-v2"),
            "guard restored readonly onto a replaced file with a different identity");
    /* 1. mlf-host move and copy over FILE_ATTRIBUTE_READONLY plain files. */
    write_file(text("win-retry/ro-dst.txt"), text("old-ro"));
    set_file_attr_bits(L"win-retry\\ro-dst.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/ro-src.txt"), text("new-ro"));
    host_command("move", "win-retry/ro-src.txt", "win-retry/ro-dst.txt");
    require(eq(read_file(text("win-retry/ro-dst.txt")), "new-ro") && !mlf_truth(file_exists(text("win-retry/ro-src.txt"))),
            "mlf-host move over readonly regular file");
    set_file_attr_bits(L"win-retry\\ro-dst.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/ro-copy-src.txt"), text("copied-ro"));
    host_command("copy", "win-retry/ro-copy-src.txt", "win-retry/ro-dst.txt");
    require(eq(read_file(text("win-retry/ro-dst.txt")), "copied-ro"), "mlf-host copy over readonly regular file");
    /* 2. mlf-host move under transient Win32 lock on destination (Win32 5) and source (Win32 32). */
    write_file(text("win-retry/lock-dst.txt"), text("old-lock-dst"));
    write_file(text("win-retry/lock-src.txt"), text("new-lock-dst"));
    DelayedClose dc1;
    HANDLE th1 = start_transient_lock(L"win-retry\\lock-dst.txt", &dc1, 600);
    ULONGLONG t1 = GetTickCount64();
    host_command("move", "win-retry/lock-src.txt", "win-retry/lock-dst.txt");
    ULONGLONG elapsed1 = GetTickCount64() - t1;
    finish_transient_lock(th1, &dc1);
    require(elapsed1 >= 450 && eq(read_file(text("win-retry/lock-dst.txt")), "new-lock-dst") && !mlf_truth(file_exists(text("win-retry/lock-src.txt"))),
            "mlf-host move retry on transient destination lock");
    write_file(text("win-retry/lock-src2.txt"), text("new-lock-src"));
    DelayedClose dc2;
    HANDLE th2 = start_transient_lock(L"win-retry\\lock-src2.txt", &dc2, 600);
    ULONGLONG t2 = GetTickCount64();
    host_command("move", "win-retry/lock-src2.txt", "win-retry/lock-dst.txt");
    ULONGLONG elapsed2 = GetTickCount64() - t2;
    finish_transient_lock(th2, &dc2);
    require(elapsed2 >= 450 && eq(read_file(text("win-retry/lock-dst.txt")), "new-lock-src") && !mlf_truth(file_exists(text("win-retry/lock-src2.txt"))),
            "mlf-host move retry on transient source lock");
    /* 3. mlf-host copy and remove under transient Win32 lock. */
    write_file(text("win-retry/lock-copy-src.txt"), text("copied-after-lock"));
    DelayedClose dc3;
    HANDLE th3 = start_transient_lock(L"win-retry\\lock-dst.txt", &dc3, 600);
    ULONGLONG t3 = GetTickCount64();
    host_command("copy", "win-retry/lock-copy-src.txt", "win-retry/lock-dst.txt");
    ULONGLONG elapsed3 = GetTickCount64() - t3;
    finish_transient_lock(th3, &dc3);
    require(elapsed3 >= 450 && eq(read_file(text("win-retry/lock-dst.txt")), "copied-after-lock"), "mlf-host copy retry on transient destination lock");
    DelayedClose dc4;
    HANDLE th4 = start_transient_lock(L"win-retry\\lock-dst.txt", &dc4, 600);
    ULONGLONG t4 = GetTickCount64();
    host_command("remove", "win-retry/lock-dst.txt", NULL);
    ULONGLONG elapsed4 = GetTickCount64() - t4;
    finish_transient_lock(th4, &dc4);
    require(elapsed4 >= 450 && !mlf_truth(file_exists(text("win-retry/lock-dst.txt"))), "mlf-host remove retry on transient file lock");
    /* 4. In-process MLF-PROCESS-1 rename, copy-file, and remove-tree over READONLY and transient locks. */
    write_file(text("win-retry/ps-dst.txt"), text("ps-old"));
    set_file_attr_bits(L"win-retry\\ps-dst.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/ps-src.txt"), text("ps-new-ro"));
    reset_win32_retry_obs();
    const char *ps_rn_ro[] = {"MLF-PROCESS-1", "rename", "win-retry/ps-src.txt", "win-retry/ps-dst.txt", NULL};
    require(ps_ok(mlf_process_request(packed(ps_rn_ro))), "process rename over readonly regular file");
    require(mlf_ps_obs_ro_cleared == 1 && mlf_ps_obs_retries == 0 && eq(read_file(text("win-retry/ps-dst.txt")), "ps-new-ro"),
            "process rename over readonly did not clear readonly on immediate retry");
    write_file(text("win-retry/ps-src2.txt"), text("ps-new-lock"));
    DelayedClose dc5;
    reset_win32_retry_obs();
    HANDLE th5 = start_transient_lock(L"win-retry\\ps-dst.txt", &dc5, 180);
    const char *ps_rn_lock[] = {"MLF-PROCESS-1", "rename", "win-retry/ps-src2.txt", "win-retry/ps-dst.txt", NULL};
    require(ps_ok(mlf_process_request(packed(ps_rn_lock))), "process rename retry on transient lock");
    finish_transient_lock(th5, &dc5);
    require(mlf_ps_obs_retries >= 1 && eq(read_file(text("win-retry/ps-dst.txt")), "ps-new-lock"),
            "process rename transient lock did not exercise retry backoff");
    set_file_attr_bits(L"win-retry\\ps-dst.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/ps-copy-src.txt"), text("ps-copied-ro"));
    reset_win32_retry_obs();
    const char *ps_cp_ro[] = {"MLF-PROCESS-1", "copy-file", "win-retry/ps-copy-src.txt", "win-retry/ps-dst.txt", NULL};
    require(ps_ok(mlf_process_request(packed(ps_cp_ro))), "process copy-file over readonly regular file");
    require(mlf_ps_obs_ro_cleared == 1 && mlf_ps_obs_retries == 0 && eq(read_file(text("win-retry/ps-dst.txt")), "ps-copied-ro"),
            "process copy-file over readonly did not clear readonly on immediate retry");
    write_file(text("win-retry/ps-copy-src2.txt"), text("ps-copied-lock"));
    DelayedClose dc6;
    reset_win32_retry_obs();
    HANDLE th6 = start_transient_lock(L"win-retry\\ps-dst.txt", &dc6, 180);
    const char *ps_cp_lock[] = {"MLF-PROCESS-1", "copy-file", "win-retry/ps-copy-src2.txt", "win-retry/ps-dst.txt", NULL};
    require(ps_ok(mlf_process_request(packed(ps_cp_lock))), "process copy-file retry on transient lock");
    finish_transient_lock(th6, &dc6);
    require(mlf_ps_obs_retries >= 1 && eq(read_file(text("win-retry/ps-dst.txt")), "ps-copied-lock"),
            "process copy-file transient lock did not exercise retry backoff");
    MlfValue *retry_abs = canonical_path(text("win-retry"));
    char ps_rm_path[2048];
    snprintf(ps_rm_path, sizeof(ps_rm_path), "%s/ps-dst.txt", mlf_untag_const(retry_abs)->as.string.bytes);
    DelayedClose dc7;
    reset_win32_retry_obs();
    HANDLE th7 = start_transient_lock(L"win-retry\\ps-dst.txt", &dc7, 180);
    const char *ps_rm_lock[] = {"MLF-PROCESS-1", "remove-tree", ps_rm_path, NULL};
    require(ps_ok(mlf_process_request(packed(ps_rm_lock))), "process remove-tree retry on transient lock");
    finish_transient_lock(th7, &dc7);
    require(mlf_ps_obs_retries >= 1 && !mlf_truth(file_exists(text("win-retry/ps-dst.txt"))),
            "process remove-tree did not exercise retry backoff before deleting locked file");
    /* 5. Failed copy onto HIDDEN+READONLY fast-fails without clearing READONLY;
     * failed move onto locked READONLY proves actual clear, backoff, and restore. */
    write_file(text("win-retry/hidden-ro.txt"), text("hidden-orig"));
    set_file_attr_bits(L"win-retry\\hidden-ro.txt", FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/hidden-src.txt"), text("hidden-new"));
    ULONGLONG ht0 = GetTickCount64();
    const char *hidden_cp_fail[] = {"10", "", "", "win-retry/hidden-copy-fail.err", helper, "copy", "win-retry/hidden-src.txt", "win-retry/hidden-ro.txt", NULL};
    require(small_value(os_runProcess(text(""), packed(hidden_cp_fail))) == 1, "mlf-host copy onto hidden+readonly must fail");
    require(GetTickCount64() - ht0 < 1500, "mlf-host copy onto hidden+readonly stalled on retry");
    MlfObj *hidden_err = mlf_untag(read_file(text("win-retry/hidden-copy-fail.err")));
    require(strstr(hidden_err->as.string.bytes, "mlf-host: operation failed (Win32 5)") != NULL,
            "mlf-host hidden+readonly copy preserved Win32 5");
    DWORD hidden_attr = GetFileAttributesW(L"win-retry\\hidden-ro.txt");
    require(hidden_attr != INVALID_FILE_ATTRIBUTES &&
            (hidden_attr & (FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY)) == (FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY) &&
            eq(read_file(text("win-retry/hidden-src.txt")), "hidden-new") &&
            eq(read_file(text("win-retry/hidden-ro.txt")), "hidden-orig"),
            "mlf-host failed copy mutated hidden+readonly file or source");
    reset_win32_retry_obs();
    ULONGLONG pht0 = GetTickCount64();
    const char *ps_hidden_cp[] = {"MLF-PROCESS-1", "copy-file", "win-retry/hidden-src.txt", "win-retry/hidden-ro.txt", NULL};
    require(!ps_ok(mlf_process_request(packed(ps_hidden_cp))), "process copy-file onto hidden+readonly must fail");
    require(GetTickCount64() - pht0 < 1000 && mlf_ps_obs_retries == 0 && mlf_ps_obs_ro_cleared == 0,
            "process copy-file onto hidden+readonly retried or cleared readonly");
    hidden_attr = GetFileAttributesW(L"win-retry\\hidden-ro.txt");
    require(hidden_attr != INVALID_FILE_ATTRIBUTES &&
            (hidden_attr & (FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY)) == (FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY) &&
            eq(read_file(text("win-retry/hidden-src.txt")), "hidden-new") &&
            eq(read_file(text("win-retry/hidden-ro.txt")), "hidden-orig"),
            "process failed copy-file mutated hidden+readonly file or source");
    clear_file_attr_bits(L"win-retry\\hidden-ro.txt", FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/perm-ro.txt"), text("perm-orig"));
    set_file_attr_bits(L"win-retry\\perm-ro.txt", FILE_ATTRIBUTE_READONLY);
    write_file(text("win-retry/perm-src.txt"), text("perm-new"));
    HANDLE perm_lock = CreateFileW(L"win-retry\\perm-ro.txt", GENERIC_READ, FILE_SHARE_READ, NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    require(perm_lock != INVALID_HANDLE_VALUE, "open permanent lock handle for readonly restore check");
    require(!MoveFileExW(L"win-retry\\perm-src.txt", L"win-retry\\perm-ro.txt", MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH),
            "baseline MoveFileExW onto locked readonly destination unexpectedly succeeded");
    DWORD expected_perm_err = GetLastError();
    require(expected_perm_err == ERROR_ACCESS_DENIED,
            "locked readonly destination baseline did not return ERROR_ACCESS_DENIED");
    const char *perm_mv_fail[] = {"10", "", "", "win-retry/perm-move-fail.err", helper, "move", "win-retry/perm-src.txt", "win-retry/perm-ro.txt", NULL};
    require(small_value(os_runProcess(text(""), packed(perm_mv_fail))) == 1, "mlf-host move onto permanently locked readonly file must fail");
    MlfObj *perm_err = mlf_untag(read_file(text("win-retry/perm-move-fail.err")));
    require(strstr(perm_err->as.string.bytes, "mlf-host: operation failed (Win32 5)") != NULL,
            "mlf-host permanently locked readonly move preserved Win32 5");
    DWORD perm_attr = GetFileAttributesW(L"win-retry\\perm-ro.txt");
    require(perm_attr != INVALID_FILE_ATTRIBUTES && (perm_attr & FILE_ATTRIBUTE_READONLY) != 0 &&
            eq(read_file(text("win-retry/perm-src.txt")), "perm-new") &&
            eq(read_file(text("win-retry/perm-ro.txt")), "perm-orig"),
            "mlf-host failed move did not restore readonly attribute or preserve contents");
    reset_win32_retry_obs();
    const char *ps_perm_rn[] = {"MLF-PROCESS-1", "rename", "win-retry/perm-src.txt", "win-retry/perm-ro.txt", NULL};
    require(!ps_ok(mlf_process_request(packed(ps_perm_rn))), "process rename onto permanently locked readonly file must fail");
    perm_attr = GetFileAttributesW(L"win-retry\\perm-ro.txt");
    require(mlf_ps_obs_ro_cleared == 1 && mlf_ps_obs_ro_restored == 1 && mlf_ps_obs_retries >= 1 &&
            perm_attr != INVALID_FILE_ATTRIBUTES && (perm_attr & FILE_ATTRIBUTE_READONLY) != 0 &&
            eq(read_file(text("win-retry/perm-src.txt")), "perm-new") &&
            eq(read_file(text("win-retry/perm-ro.txt")), "perm-orig"),
            "process failed rename did not prove clear, backoff, readonly restore, and content preservation");
    require(CloseHandle(perm_lock), "close permanent lock handle");
    clear_file_attr_bits(L"win-retry\\perm-ro.txt", FILE_ATTRIBUTE_READONLY);
    /* 6. Never strip FILE_ATTRIBUTE_READONLY from symlink targets when replacing or removing links. */
    write_file(text("win-retry/sym-target.txt"), text("protected"));
    set_file_attr_bits(L"win-retry\\sym-target.txt", FILE_ATTRIBUTE_READONLY);
    host_command("link", "sym-target.txt", "win-retry/sym-move.txt");
    MlfPsReadonlyGuard g_sym;
    memset(&g_sym, 0, sizeof(g_sym));
    reset_win32_retry_obs();
    require(mlf_ps_clear_readonly_regular_wide(L"win-retry\\sym-move.txt", &g_sym) == 0 &&
            g_sym.active == 0 && mlf_ps_obs_ro_cleared == 0,
            "handle-bound guard cleared readonly through a symlink");
    write_file(text("win-retry/sym-repl.txt"), text("replaced-link"));
    host_command("move", "win-retry/sym-repl.txt", "win-retry/sym-move.txt");
    check_kind("win-retry/sym-move.txt", "regular");
    require(eq(read_file(text("win-retry/sym-move.txt")), "replaced-link"), "symlink replacement contents");
    DWORD target_attr = GetFileAttributesW(L"win-retry\\sym-target.txt");
    require(target_attr != INVALID_FILE_ATTRIBUTES && (target_attr & FILE_ATTRIBUTE_READONLY) != 0,
            "move over symlink cleared readonly on target");
    host_command("link", "sym-target.txt", "win-retry/sym-rm.txt");
    host_command("remove", "win-retry/sym-rm.txt", NULL);
    target_attr = GetFileAttributesW(L"win-retry\\sym-target.txt");
    require(target_attr != INVALID_FILE_ATTRIBUTES && (target_attr & FILE_ATTRIBUTE_READONLY) != 0,
            "remove of symlink cleared readonly on target");
    /* Copying onto a symlink pointing to a READONLY target must not clear READONLY on the target. */
    host_command("link", "sym-target.txt", "win-retry/sym-copy.txt");
    const char *sym_cp_fail[] = {"10", "", "", "win-retry/sym-copy-fail.err", helper, "copy", "win-retry/sym-repl.txt", "win-retry/sym-copy.txt", NULL};
    write_file(text("win-retry/sym-repl.txt"), text("must-not-overwrite-target"));
    require(small_value(os_runProcess(text(""), packed(sym_cp_fail))) == 1, "mlf-host copy over symlink to readonly target must fail");
    target_attr = GetFileAttributesW(L"win-retry\\sym-target.txt");
    require(target_attr != INVALID_FILE_ATTRIBUTES && (target_attr & FILE_ATTRIBUTE_READONLY) != 0 &&
            eq(read_file(text("win-retry/sym-target.txt")), "protected"),
            "copy over symlink mutated readonly target");
    host_command("remove", "win-retry/sym-copy.txt", NULL);
    /* 7. Replacing an existing directory fails fast and matches platform MoveFileExW error reporting. */
    host_command("mkdir", "win-retry/existing-dir", NULL);
    write_file(text("win-retry/dir-src.txt"), text("cannot-replace-dir"));
    require(!MoveFileExW(L"win-retry\\dir-src.txt", L"win-retry\\existing-dir", MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH),
            "baseline MoveFileExW onto existing directory unexpectedly succeeded");
    DWORD expected_dir_err = GetLastError();
    char expected_dir_msg[128];
    snprintf(expected_dir_msg, sizeof(expected_dir_msg), "mlf-host: operation failed (Win32 %lu)", (unsigned long)expected_dir_err);
    reset_win32_retry_obs();
    ULONGLONG ps_t0 = GetTickCount64();
    const char *ps_rn_dir[] = {"MLF-PROCESS-1", "rename", "win-retry/dir-src.txt", "win-retry/existing-dir", NULL};
    require(!ps_ok(mlf_process_request(packed(ps_rn_dir))), "process rename onto directory must fail");
    require(GetTickCount64() - ps_t0 < 1000 && mlf_ps_obs_retries == 0 &&
            eq(read_file(text("win-retry/dir-src.txt")), "cannot-replace-dir"),
            "process rename onto directory retried or altered source");
    ULONGLONG host_dir_t0 = GetTickCount64();
    const char *dir_fail[] = {"10", "", "", "win-retry/dir-fail.err", helper, "move", "win-retry/dir-src.txt", "win-retry/existing-dir", NULL};
    require(small_value(os_runProcess(text(""), packed(dir_fail))) == 1, "mlf-host move onto directory must fail");
    require(GetTickCount64() - host_dir_t0 < 1500 &&
            eq(read_file(text("win-retry/dir-src.txt")), "cannot-replace-dir"),
            "mlf-host move onto directory stalled on retry or altered source");
    MlfObj *err_obj = mlf_untag(read_file(text("win-retry/dir-fail.err")));
    require(strstr(err_obj->as.string.bytes, expected_dir_msg) != NULL,
            "mlf-host move onto directory did not match platform MoveFileExW Win32 error");
    clear_file_attr_bits(L"win-retry\\sym-target.txt", FILE_ATTRIBUTE_READONLY);
    host_command("remove", "win-retry", NULL);
}
int main(int argc, char **argv) {
    mlf_set_args(argc,argv);
    if (argument_count && !strcmp(argument_values[0],"--echo")) {
        for (int i=1;i<argument_count;++i) { fwrite(argument_values[i],1,strlen(argument_values[i]),stdout); fputc('\n',stdout); }
        fputs("error\n",stderr); return 0;
    }
    if (argument_count && !strcmp(argument_values[0],"--sleep")) { Sleep(30000); return 0; }
    if (argument_count && !strcmp(argument_values[0],"--marker")) {
        Sleep(2000); write_file(text(argument_values[1]),text("survived")); return 0;
    }
    if (argument_count && !strcmp(argument_values[0],"--lock")) {
        MlfValue *lock=os_acquireFileLock(text(argument_values[1]));
        write_file(text(argument_values[2]),text("acquired")); os_releaseFileLock(lock); return 0;
    }
    if (argument_count && !strcmp(argument_values[0],"--tree")) {
        char *args[]={argv[0],"--marker",argument_values[1],NULL};
        wchar_t *line=mlf_windows_command(args);
        STARTUPINFOW startup={0}; startup.cb=sizeof(startup); PROCESS_INFORMATION child={0};
        require(CreateProcessW(NULL,line,NULL,NULL,FALSE,CREATE_NO_WINDOW,NULL,NULL,&startup,&child),"spawn descendant");
        free(line); CloseHandle(child.hThread); CloseHandle(child.hProcess); Sleep(30000); return 0;
    }
    check_numeric_widths();
    const char *unicode="windows-runtime-\xce\xbb data.txt";
    write_file(text(unicode),text("abc"));
    require(eq(read_file(text(unicode)),"abc"),"UTF-8 file roundtrip");
    require(eq(os_fileDigest(text(unicode)),"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),"SHA-256");
    require(eq(os_getEnv(text("MLF_MISSING_WINDOWS_TEST")),""),"missing environment");
    os_setEnv(text("MLF_WINDOWS_TEST"),text("\xce\xbb"));
    require(eq(os_getEnv(text("MLF_WINDOWS_TEST")),"\xce\xbb"),"UTF-8 environment");
    os_unsetEnv(text("MLF_WINDOWS_TEST"));
    require(eq(os_getEnv(text("MLF_WINDOWS_TEST")),""),"unset environment");
    MlfValue *self=executable_path();
    const char *self_bytes=mlf_untag_const(self)->as.string.bytes;
    const char *fields[]={"10","","windows-argv.out","windows-argv.err",self_bytes,"--echo","a b","a\"b","tail\\","","\xce\xbb",NULL};
    require(small_value(os_runProcess(text(""),packed(fields)))==0,"process success");
    require(eq(read_file(text("windows-argv.out")),"a b\na\"b\ntail\\\n\n\xce\xbb\n"),"argument quoting and UTF-8");
    require(eq(read_file(text("windows-argv.err")),"error\n"),"stderr redirect");
    fields[2]="windows-merged.out"; fields[3]=fields[2];
    require(small_value(os_runProcess(text(""),packed(fields)))==0,"merged redirects");
    MlfObj *merged=mlf_untag(read_file(text(fields[2])));
    require(strstr(merged->as.string.bytes,"error\n")!=NULL && strstr(merged->as.string.bytes,"a b\n")!=NULL,"shared output descriptor");
    const char *missing[]={"5","","","","mlf-nonexistent-test-command-75c9",NULL};
    require(small_value(os_runProcess(text(""),packed(missing)))==127,"missing executable status");
    const char *sleeping[]={"1","","","",self_bytes,"--sleep",NULL};
    require(small_value(os_runProcess(text(""),packed(sleeping)))==124,"process timeout");
    const char *tree[]={"1","","","",self_bytes,"--tree","windows-descendant.txt",NULL};
    require(small_value(os_runProcess(text(""),packed(tree)))==124,"process tree timeout");
    Sleep(2300);
    require(!mlf_truth(file_exists(text("windows-descendant.txt"))),"timed-out descendant survived");
    MlfValue *lock=os_acquireFileLock(text("windows-test.lock"));
    check_same_file("windows-test.lock","windows-test.lock", "1");
    check_same_file("windows-test.lock",NULL, "invalid");
    check_same_file("windows-test.lock","", "invalid");
    check_same_file("","windows-test.lock", "invalid");
    require(CreateHardLinkW(L"windows-hard.lock",L"windows-test.lock",NULL),"create hard link");
    check_same_file("windows-hard.lock","windows-test.lock", "1");
    char *lockargs[]={(char *)self_bytes,"--lock","windows-test.lock","windows-lock.out",NULL};
    wchar_t *line=mlf_windows_command(lockargs); STARTUPINFOW startup={0}; startup.cb=sizeof(startup); PROCESS_INFORMATION child={0};
    require(CreateProcessW(NULL,line,NULL,NULL,FALSE,CREATE_NO_WINDOW,NULL,NULL,&startup,&child),"spawn lock contender"); free(line);
    require(WaitForSingleObject(child.hProcess,300)==WAIT_TIMEOUT,"lock contender did not block");
    os_releaseFileLock(lock);
    require(WaitForSingleObject(child.hProcess,5000)==WAIT_OBJECT_0,"lock contender remained blocked");
    DWORD status; require(GetExitCodeProcess(child.hProcess,&status) && !status,"lock contender failed");
    CloseHandle(child.hThread); CloseHandle(child.hProcess);
    require(DeleteFileW(L"windows-hard.lock"),"remove hard link");
    require(eq(read_file(text("windows-lock.out")),"acquired"),"file lock handoff");
    long_paths(self);
    native_fs_ops();
    transient_lock_and_readonly_retries();
    puts("Windows runtime regressions passed"); return 0;
}
