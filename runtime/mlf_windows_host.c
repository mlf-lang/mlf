/* Native filesystem transport for the MLF package manager. Package policy,
 * dependency resolution and cache decisions remain in MLF. */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <winioctl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include "mlf_windows_path.h"

static wchar_t *absolute(const wchar_t *path) {
    DWORD n=GetFullPathNameW(path,0,NULL,NULL);
    wchar_t *full=n ? malloc(((size_t)n+1)*sizeof(wchar_t)) : NULL;
    if (!full || !GetFullPathNameW(path,n+1,full,NULL)) { free(full); return NULL; }
    for (wchar_t *c=full; *c; ++c) if (*c==L'/') *c=L'\\';
    return full;
}
static wchar_t *join(const wchar_t *a, const wchar_t *b) {
    size_t n=wcslen(a), m=wcslen(b);
    wchar_t *out=malloc((n+m+2)*sizeof(wchar_t));
    if (!out) return NULL;
    memcpy(out,a,n*sizeof(wchar_t)); out[n]=L'\\';
    memcpy(out+n+1,b,(m+1)*sizeof(wchar_t)); return out;
}
static int missing(DWORD error) { return error==ERROR_FILE_NOT_FOUND || error==ERROR_PATH_NOT_FOUND; }
static int transient_win32_error(DWORD error) {
    return error==ERROR_ACCESS_DENIED || error==ERROR_SHARING_VIOLATION;
}
static int is_existing_directory(const wchar_t *path) {
    DWORD attr=GetFileAttributesW(path);
    return attr!=INVALID_FILE_ATTRIBUTES && (attr & FILE_ATTRIBUTE_DIRECTORY)!=0;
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
} MlfHostReadonlyGuard;
static int is_existing_hidden_regular(const wchar_t *path) {
    DWORD attr=GetFileAttributesW(path);
    return attr!=INVALID_FILE_ATTRIBUTES &&
           !(attr & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) &&
           (attr & FILE_ATTRIBUTE_HIDDEN)!=0;
}
/* Open once without following reparse points and perform inspection, identity
 * capture, and FILE_ATTRIBUTE_READONLY clearing on the same verified handle. */
static int clear_readonly_regular(const wchar_t *path, MlfHostReadonlyGuard *guard) {
    HANDLE h=CreateFileW(path,FILE_READ_ATTRIBUTES | FILE_WRITE_ATTRIBUTES,
                         FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                         NULL,OPEN_EXISTING,FILE_FLAG_OPEN_REPARSE_POINT,NULL);
    if (h==INVALID_HANDLE_VALUE) return 0;
    BY_HANDLE_FILE_INFORMATION info;
    if (!GetFileInformationByHandle(h,&info)) { CloseHandle(h); return 0; }
    if ((info.dwFileAttributes & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) ||
        !(info.dwFileAttributes & FILE_ATTRIBUTE_READONLY)) {
        CloseHandle(h);
        return 0;
    }
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
    FILE_ID_INFO id128;
    int has_id128=GetFileInformationByHandleEx(h,FileIdInfo,&id128,(DWORD)sizeof(id128))!=0;
#endif
    FILE_BASIC_INFO basic;
    memset(&basic,0,sizeof(basic));
    DWORD next_attr=info.dwFileAttributes & ~FILE_ATTRIBUTE_READONLY;
    if (next_attr==0) next_attr=FILE_ATTRIBUTE_NORMAL;
    basic.FileAttributes=next_attr;
    BOOL set_ok=SetFileInformationByHandle(h,FileBasicInfo,&basic,(DWORD)sizeof(basic));
    CloseHandle(h);
    if (!set_ok) return 0;
    guard->active=1;
    guard->volume_serial=info.dwVolumeSerialNumber;
    guard->index_high=info.nFileIndexHigh;
    guard->index_low=info.nFileIndexLow;
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
    guard->has_file_id_128=has_id128;
    if (has_id128) {
        guard->volume_serial_64=id128.VolumeSerialNumber;
        memcpy(guard->file_id_128,id128.FileId.Identifier,sizeof(guard->file_id_128));
    }
#endif
    return 1;
}
/* Reopen without following reparse points and restore FILE_ATTRIBUTE_READONLY
 * on the same verified handle when identity still matches. Explicitly missing
 * or replaced entries are skipped; query or write failures emit diagnostics. */
static void restore_readonly_regular(const wchar_t *path, MlfHostReadonlyGuard *guard, DWORD op_error) {
    if (guard->active) {
        guard->active=0;
        HANDLE h=CreateFileW(path,FILE_READ_ATTRIBUTES | FILE_WRITE_ATTRIBUTES,
                             FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                             NULL,OPEN_EXISTING,FILE_FLAG_OPEN_REPARSE_POINT,NULL);
        if (h==INVALID_HANDLE_VALUE) {
            DWORD err=GetLastError();
            if (!missing(err)) {
                fprintf(stderr,"mlf-host: failed to reopen file for readonly restore (Win32 %lu)\n",(unsigned long)err);
            }
            SetLastError(op_error);
            return;
        }
        BY_HANDLE_FILE_INFORMATION info;
        if (!GetFileInformationByHandle(h,&info)) {
            DWORD err=GetLastError();
            CloseHandle(h);
            fprintf(stderr,"mlf-host: failed to inspect file for readonly restore (Win32 %lu)\n",(unsigned long)err);
            SetLastError(op_error);
            return;
        }
        int same_file=!(info.dwFileAttributes & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) &&
                      info.dwVolumeSerialNumber==guard->volume_serial &&
                      info.nFileIndexHigh==guard->index_high &&
                      info.nFileIndexLow==guard->index_low;
#if defined(_WIN32_WINNT) && (_WIN32_WINNT >= 0x0602)
        if (same_file && guard->has_file_id_128) {
            FILE_ID_INFO id128;
            if (!GetFileInformationByHandleEx(h,FileIdInfo,&id128,(DWORD)sizeof(id128))) {
                DWORD err=GetLastError();
                CloseHandle(h);
                fprintf(stderr,"mlf-host: failed to verify file identity for readonly restore (Win32 %lu)\n",(unsigned long)err);
                SetLastError(op_error);
                return;
            }
            same_file=id128.VolumeSerialNumber==guard->volume_serial_64 &&
                      memcmp(id128.FileId.Identifier,guard->file_id_128,sizeof(guard->file_id_128))==0;
        }
#endif
        if (same_file && !(info.dwFileAttributes & FILE_ATTRIBUTE_READONLY)) {
            FILE_BASIC_INFO basic;
            memset(&basic,0,sizeof(basic));
            basic.FileAttributes=(info.dwFileAttributes & ~FILE_ATTRIBUTE_NORMAL) | FILE_ATTRIBUTE_READONLY;
            if (!SetFileInformationByHandle(h,FileBasicInfo,&basic,(DWORD)sizeof(basic))) {
                DWORD err=GetLastError();
                fprintf(stderr,"mlf-host: failed to restore readonly attribute (Win32 %lu)\n",(unsigned long)err);
            }
        }
        CloseHandle(h);
    }
    SetLastError(op_error);
}
static const DWORD mlf_host_retry_delays_ms[]={
    10, 20, 40, 80, 100, 150, 200, 200, 250, 250, 250, 250
};
static int move_file_retry(const wchar_t *from, const wchar_t *to, DWORD flags) {
    const size_t retry_count=sizeof(mlf_host_retry_delays_ms)/sizeof(mlf_host_retry_delays_ms[0]);
    MlfHostReadonlyGuard ro;
    memset(&ro,0,sizeof(ro));
    int attempted_clear=0;
    size_t attempt=0;
    for (;;) {
        if (MoveFileExW(from,to,flags)) return 1;
        DWORD error=GetLastError();
        if (!transient_win32_error(error) || is_existing_directory(to)) {
            restore_readonly_regular(to,&ro,error);
            return 0;
        }
        if (is_existing_directory(from) && GetFileAttributesW(to)!=INVALID_FILE_ATTRIBUTES) {
            restore_readonly_regular(to,&ro,error);
            return 0;
        }
        if (error==ERROR_ACCESS_DENIED && !attempted_clear) {
            attempted_clear=1;
            if (clear_readonly_regular(to,&ro)) continue;
        }
        if (attempt>=retry_count) {
            restore_readonly_regular(to,&ro,error);
            return 0;
        }
        Sleep(mlf_host_retry_delays_ms[attempt++]);
    }
}
static int copy_file_retry(const wchar_t *from, const wchar_t *to) {
    const size_t retry_count=sizeof(mlf_host_retry_delays_ms)/sizeof(mlf_host_retry_delays_ms[0]);
    MlfHostReadonlyGuard ro;
    memset(&ro,0,sizeof(ro));
    int attempted_clear=0;
    size_t attempt=0;
    for (;;) {
        if (CopyFileW(from,to,FALSE)) return 1;
        DWORD error=GetLastError();
        if (!transient_win32_error(error) || is_existing_directory(from) || is_existing_directory(to) ||
            (error==ERROR_ACCESS_DENIED && is_existing_hidden_regular(to))) {
            restore_readonly_regular(to,&ro,error);
            return 0;
        }
        if (error==ERROR_ACCESS_DENIED && !attempted_clear) {
            attempted_clear=1;
            if (clear_readonly_regular(to,&ro)) continue;
        }
        if (attempt>=retry_count) {
            restore_readonly_regular(to,&ro,error);
            return 0;
        }
        Sleep(mlf_host_retry_delays_ms[attempt++]);
    }
}
static int delete_file_retry(const wchar_t *path) {
    const size_t retry_count=sizeof(mlf_host_retry_delays_ms)/sizeof(mlf_host_retry_delays_ms[0]);
    MlfHostReadonlyGuard ro;
    memset(&ro,0,sizeof(ro));
    int attempted_clear=0;
    size_t attempt=0;
    for (;;) {
        if (DeleteFileW(path)) return 1;
        DWORD error=GetLastError();
        if (missing(error)) return 1;
        if (!transient_win32_error(error)) {
            restore_readonly_regular(path,&ro,error);
            return 0;
        }
        if (error==ERROR_ACCESS_DENIED && !attempted_clear) {
            attempted_clear=1;
            if (clear_readonly_regular(path,&ro)) continue;
        }
        if (attempt>=retry_count) {
            restore_readonly_regular(path,&ro,error);
            return 0;
        }
        Sleep(mlf_host_retry_delays_ms[attempt++]);
    }
}
static int remove_directory_retry(const wchar_t *path) {
    const size_t retry_count=sizeof(mlf_host_retry_delays_ms)/sizeof(mlf_host_retry_delays_ms[0]);
    size_t attempt=0;
    for (;;) {
        if (RemoveDirectoryW(path)) return 1;
        DWORD error=GetLastError();
        if (missing(error)) return 1;
        if (!transient_win32_error(error)) { SetLastError(error); return 0; }
        if (attempt>=retry_count) { SetLastError(error); return 0; }
        Sleep(mlf_host_retry_delays_ms[attempt++]);
    }
}
static int mkdirs(const wchar_t *path) {
    DWORD attr=GetFileAttributesW(path);
    if (attr!=INVALID_FILE_ATTRIBUTES) {
        if (attr & FILE_ATTRIBUTE_DIRECTORY) return 1;
        SetLastError(ERROR_ALREADY_EXISTS);
        return 0;
    }
    wchar_t *parent=_wcsdup(path);
    if (!parent) { SetLastError(ERROR_OUTOFMEMORY); return 0; }
    wchar_t *slash=wcsrchr(parent,L'\\');
    if (slash && slash>parent+2) { *slash=0; if (!mkdirs(parent)) { DWORD e=GetLastError(); free(parent); SetLastError(e); return 0; } }
    free(parent);
    return CreateDirectoryW(path,NULL) || GetLastError()==ERROR_ALREADY_EXISTS;
}
static int remove_tree(const wchar_t *path) {
    DWORD attr=GetFileAttributesW(path);
    if (attr==INVALID_FILE_ATTRIBUTES) return missing(GetLastError());
    if (!(attr & FILE_ATTRIBUTE_DIRECTORY)) return delete_file_retry(path);
    /* Never traverse junctions or directory symlinks during recursive removal. */
    if (!(attr & FILE_ATTRIBUTE_REPARSE_POINT)) {
        wchar_t *pattern=join(path,L"*"); WIN32_FIND_DATAW entry;
        HANDLE search=pattern ? FindFirstFileW(pattern,&entry) : INVALID_HANDLE_VALUE;
        DWORD find_err=search==INVALID_HANDLE_VALUE ? (pattern ? GetLastError() : ERROR_OUTOFMEMORY) : 0;
        free(pattern);
        if (search==INVALID_HANDLE_VALUE && find_err!=ERROR_FILE_NOT_FOUND) { SetLastError(find_err); return 0; }
        if (search!=INVALID_HANDLE_VALUE) {
            do {
                if (!wcscmp(entry.cFileName,L".") || !wcscmp(entry.cFileName,L"..")) continue;
                wchar_t *child=join(path,entry.cFileName);
                int ok=child && remove_tree(child);
                DWORD child_err=ok ? 0 : (child ? GetLastError() : ERROR_OUTOFMEMORY);
                free(child);
                if (!ok) { FindClose(search); SetLastError(child_err); return 0; }
            } while (FindNextFileW(search,&entry));
            DWORD error=GetLastError(); FindClose(search);
            if (error!=ERROR_NO_MORE_FILES) { SetLastError(error); return 0; }
        }
    }
    return remove_directory_retry(path);
}
static int copy_tree(const wchar_t *from, const wchar_t *to) {
    DWORD attr=GetFileAttributesW(from);
    if (attr==INVALID_FILE_ATTRIBUTES) return 0;
    if (!(attr & FILE_ATTRIBUTE_DIRECTORY)) return copy_file_retry(from,to);
    if (attr & FILE_ATTRIBUTE_REPARSE_POINT) { SetLastError(ERROR_NOT_SUPPORTED); return 0; }
    if (!mkdirs(to)) return 0;
    wchar_t *pattern=join(from,L"*"); WIN32_FIND_DATAW entry;
    HANDLE search=pattern ? FindFirstFileW(pattern,&entry) : INVALID_HANDLE_VALUE;
    DWORD find_err=search==INVALID_HANDLE_VALUE ? (pattern ? GetLastError() : ERROR_OUTOFMEMORY) : 0;
    free(pattern);
    if (search==INVALID_HANDLE_VALUE) {
        if (find_err==ERROR_FILE_NOT_FOUND) return 1;
        SetLastError(find_err);
        return 0;
    }
    do {
        if (!wcscmp(entry.cFileName,L".") || !wcscmp(entry.cFileName,L"..")) continue;
        wchar_t *source=join(from,entry.cFileName), *destination=join(to,entry.cFileName);
        int ok=source && destination && copy_tree(source,destination);
        DWORD child_err=ok ? 0 : ((source && destination) ? GetLastError() : ERROR_OUTOFMEMORY);
        free(source); free(destination);
        if (!ok) { FindClose(search); SetLastError(child_err); return 0; }
    } while (FindNextFileW(search,&entry));
    DWORD error=GetLastError(); FindClose(search);
    if (error!=ERROR_NO_MORE_FILES) { SetLastError(error); return 0; }
    return 1;
}
static int safe_remove(const wchar_t *path) {
    wchar_t volume[32768];
    size_t n=wcslen(path);
    if (n<5 || !wcsncmp(path,L"\\\\.\\",4) || !GetVolumePathNameW(path,volume,32768)) return 0;
    size_t root=wcslen(volume);
    while (n && path[n-1]==L'\\') --n;
    while (root && volume[root-1]==L'\\') --root;
    /* GetVolumePathNameW may return the extended spelling. Compare lengths
     * in the logical namespace so an explicit extended drive/share root is
     * still refused, and deep paths retain the same removal guard. */
    if (!_wcsnicmp(path,L"\\\\?\\UNC\\",8)) n-=6;
    else if (!wcsncmp(path,L"\\\\?\\",4)) n-=4;
    if (!_wcsnicmp(volume,L"\\\\?\\UNC\\",8)) root-=6;
    else if (!wcsncmp(volume,L"\\\\?\\",4)) root-=4;
    return n>root;
}
static int junction(const wchar_t *source, const wchar_t *destination) {
    size_t n=wcslen(source), substitute=n+4;
    if (n>7000 || source[1]!=L':') { SetLastError(ERROR_NOT_SUPPORTED); return 0; }
    struct MountPoint {
        DWORD tag; WORD size, reserved;
        WORD substituteOffset, substituteLength, printOffset, printLength;
        wchar_t paths[1];
    };
    size_t total=16+(substitute+1+n+1)*sizeof(wchar_t);
    struct MountPoint *data=calloc(1,total);
    if (!data) return 0;
    data->tag=IO_REPARSE_TAG_MOUNT_POINT;
    data->size=(WORD)(total-8);
    data->substituteLength=(WORD)(substitute*sizeof(wchar_t));
    data->printOffset=(WORD)((substitute+1)*sizeof(wchar_t));
    data->printLength=(WORD)(n*sizeof(wchar_t));
    memcpy(data->paths,L"\\??\\",4*sizeof(wchar_t));
    memcpy(data->paths+4,source,(n+1)*sizeof(wchar_t));
    memcpy(data->paths+substitute+1,source,(n+1)*sizeof(wchar_t));
    if (!CreateDirectoryW(destination,NULL)) { free(data); return 0; }
    HANDLE dir=CreateFileW(destination,GENERIC_WRITE,FILE_SHARE_READ|FILE_SHARE_WRITE|FILE_SHARE_DELETE,NULL,OPEN_EXISTING,FILE_FLAG_OPEN_REPARSE_POINT|FILE_FLAG_BACKUP_SEMANTICS,NULL);
    DWORD written=0;
    int ok=dir!=INVALID_HANDLE_VALUE && DeviceIoControl(dir,FSCTL_SET_REPARSE_POINT,data,(DWORD)total,NULL,0,&written,NULL);
    DWORD error=GetLastError();
    if (dir!=INVALID_HANDLE_VALUE) CloseHandle(dir);
    if (!ok) RemoveDirectoryW(destination);
    free(data); SetLastError(error); return ok;
}
static int temporary_directory(const wchar_t *pattern) {
    wchar_t *path=absolute(pattern);
    if (!path) return 1;
    size_t n=wcslen(path);
    while (n && path[n-1]==L'X') --n;
    wchar_t *candidate=malloc((n+40)*sizeof(wchar_t));
    if (!candidate) { free(path); return 1; }
    LARGE_INTEGER clock; QueryPerformanceCounter(&clock);
    int ok=0;
    for (unsigned attempt=0;attempt<100;++attempt) {
        memcpy(candidate,path,n*sizeof(wchar_t));
        swprintf(candidate+n,40,L"%lx-%llx",(unsigned long)GetCurrentProcessId(),(unsigned long long)clock.QuadPart+attempt);
        if (CreateDirectoryW(candidate,NULL)) { ok=1; break; }
        if (GetLastError()!=ERROR_ALREADY_EXISTS) break;
    }
    if (ok) {
        int length=WideCharToMultiByte(CP_UTF8,0,candidate,-1,NULL,0,NULL,NULL);
        char *utf8=length ? malloc((size_t)length) : NULL;
        if (utf8 && WideCharToMultiByte(CP_UTF8,0,candidate,-1,utf8,length,NULL,NULL)) puts(utf8); else ok=0;
        free(utf8);
    }
    free(path); free(candidate); return ok ? 0 : 1;
}
int wmain(int argc, wchar_t **argv) {
    if (argc==4 && !wcscmp(argv[1],L"mktemp") && !wcscmp(argv[2],L"-d")) return temporary_directory(argv[3]);
    if (argc==3 && !wcscmp(argv[1],L"uname")) {
        if (!wcscmp(argv[2],L"-s")) { puts("Windows"); return 0; }
        if (!wcscmp(argv[2],L"-m")) { puts("x86_64"); return 0; }
        return 2;
    }
    if (argc<3) { fputs("usage: mlf-host mkdir|copy|move|remove|test|link PATH [PATH]\n",stderr); return 2; }
    const wchar_t *operation=argv[1]; int index=2;
    int recursive=0;
    while (index<argc && argv[index][0]==L'-') {
        if (!wcscmp(argv[index],L"-R")) recursive=1;
        ++index;
    }
    if (index>=argc) return 2;
    if (!wcscmp(operation,L"mkdir")) {
        for (; index<argc; ++index) {
            wchar_t *path=absolute(argv[index]);
            int ok=path && mkdirs(path);
            DWORD error=ok ? ERROR_SUCCESS : GetLastError();
            free(path);
            if (!ok) {
                fprintf(stderr,"mlf-host: operation failed (Win32 %lu)\n",(unsigned long)error);
                return 1;
            }
        }
        return 0;
    }
    wchar_t *a=absolute(argv[index]), *b=index+1<argc ? absolute(argv[index+1]) : NULL;
    if (!a || (index+1<argc && !b)) { free(a); free(b); return 1; }
    int ok=0;
    if (!wcscmp(operation,L"copy") && b && index+2==argc) ok=recursive ? copy_tree(a,b) : copy_file_retry(a,b);
    else if (!wcscmp(operation,L"move") && b && index+2==argc) ok=move_file_retry(a,b,MOVEFILE_REPLACE_EXISTING|MOVEFILE_WRITE_THROUGH);
    else if (!wcscmp(operation,L"remove") && index+1==argc) {
        if (!safe_remove(a)) { free(a); free(b); fputs("mlf-host: refusing unsafe removal path\n",stderr); return 2; }
        ok=remove_tree(a);
    } else if (!wcscmp(operation,L"test") && index+1==argc) {
        DWORD type; ok=GetBinaryTypeW(a,&type)!=0;
        free(a); free(b); return ok ? 0 : 1;
    } else if (!wcscmp(operation,L"link") && b && index+2==argc) {
        /* POSIX link targets are relative to the destination directory. */
        wchar_t *parent=_wcsdup(b), *slash=parent ? wcsrchr(parent,L'\\') : NULL;
        if (slash) *slash=0;
        int full=argv[index][0]==L'\\' || (wcslen(argv[index])>=2 && argv[index][1]==L':');
        wchar_t *relative=parent && !full ? join(parent,argv[index]) : NULL;
        wchar_t *source=full ? _wcsdup(a) : relative ? absolute(relative) : NULL;
        if (source) {
            DWORD attributes=GetFileAttributesW(source);
            if (attributes!=INVALID_FILE_ATTRIBUTES && (attributes & FILE_ATTRIBUTE_DIRECTORY)) ok=junction(source,b);
            else {
                /* ln -s must preserve target identity: a hard link or copy
                 * hides source escapes from canonical-path validation. */
                DeleteFileW(b);
                ok=CreateSymbolicLinkW(b,source,SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE) ||
                   CreateSymbolicLinkW(b,source,0);
            }
        }
        free(parent); free(relative); free(source);
    } else { free(a); free(b); fputs("mlf-host: invalid operation or arguments\n",stderr); return 2; }
    DWORD error=ok ? ERROR_SUCCESS : GetLastError();
    free(a); free(b);
    if (!ok) fprintf(stderr,"mlf-host: operation failed (Win32 %lu)\n",(unsigned long)error);
    return ok ? 0 : 1;
}
