# Win64 stack map regression

Run the focused Windows release case from the repository root with the
LLVM-MinGW UCRT toolchain and native prefix used by Windows CI.

```powershell
python tools/testing/run.py windows-runtime --exact windows-runtime/stackmap -- -NativePrefix $prefix -Clang $clang -Output $out
```

On x86-64 Windows, the default `-O2` runtime walks C frames using SEH
unwind metadata. It requires no frame-pointer flag. `run.ps1` also builds
the runtime with `-DMLF_WIN64_STACKMAP_SEH=0` to check the conservative
path. The driver uses `-fomit-frame-pointer` so an ordinary C caller can
keep a root in RBP.

Two independently assembled COFF objects provide the actual frames and
MSM1 units. The collector discovers them through the normal section
sentinels. Every case passes three live values to a variadic C callee.
It reads them after GC from a register home and stack arguments five and
six. The first exact slot begins at SP+48, beyond those arguments.

| Mode | Call path and check |
| --- | --- |
| 0 | Interleaved C and MLF with eight nonvolatile C roots in distinct nursery blocks. The nursery scan ends inside main. Its final word keeps a separate root alive with zero fallbacks |
| 1 | The same path with unwind tables omitted for `sm_gap` only. The outer tail must be scanned conservatively |
| 2 | Adjacent MLF frames. Argument five is copied to the callee before GC. Its stale outgoing copy must not prevent evacuation. The saved RBX slot must be updated |
| 3 | Interleaved frames with an MSM1 transient override, exercising the wire format independently of the compiler's prologue policy |

For each mode, run Minor and Major collection with `MLF_STACKMAP` unset
and set to `0` on the default build. On the disabled build both `0` and
`1` must keep the walker inactive. The 32 fresh processes check post-GC
values and collector counters under `MLF_GC_VERIFY=2`. The release receipt
records a hash for each log and executable. The cross-platform decoder
checks live in `../runtime_stackmap.c`.
