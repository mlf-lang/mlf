#!/usr/bin/env python3
"""Core compilation, interleaved timing, two-point slope, and diagnostic replay engine
for tools/performance/runtime-quality (Issue #114 Deliverable #1).

Design invariants (auditor-verified):
  1. Explicit compile routes (never pooled):
       - single-crate-checked
       - multi-crate-fused-ir
       - multi-crate-per-crate-native
       - whole-program-module-emit-llvm-gc
     Provider IR fallback in per-crate-native is rejected as `multi-crate-per-crate-native-fallback`.
  2. Exact BDWGC SONAME matching (`libgc.so` via regex, never substring `"libgc"`) with
     distinct `dynamic_libgc`, `static_libgc_verified`, `no_dynamic_libgc_unverified_static`,
     `ldd_failed`, and `missing` states, plus unified producer/runtime/builtin/adapter identity.
  3. Real CPU affinity (`os.sched_getaffinity`) and sysfs SMT topology (`thread_siblings_list`),
     with explicit `smt_siblings`, `no_smt_sibling`, `topology_unavailable`, and `stat_unavailable`
     states (no hardcoded `cpu+16` or default CPU 8).
  4. Verified effective `RLIMIT_STACK` enforcement (`&&` + pre-check against hard limit; failures
     recorded as `env_error:stack_limit_unavailable`, never masked as `status=ok`).
  5. Per-(lane, scale) independent status recording: one failing input never aborts remaining
     scales/lanes; `default_8m` is NEVER overwritten by `diagnostic_512m`; stack threshold search
     runs for every actual failing `(lane, scale)` cell.
  6. Strict startup-subtracted two-point slopes (`ns/iter`): computed ONLY when non-`n` workload
     parameters are fixed, a verified `n=0` zero-point exists, `0 < n1 < n2`, both slopes are
     positive, and the `N2` denominator meets `min_slope_wall_s` (default 30 ms).
  7. Fingerprinted helper artifact reuse, lossless raw stdout hashing/base64 fallback, and
     explicit `diagnostics_status` + `gc_survival_evidence`.
"""

import base64
import contextlib
import hashlib
import json
import os
import re
import resource
import shutil
import statistics
import subprocess
import sys
import threading
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'shared'))
import manifest_toml

SCHEMA_VERSION = "mlf-114-runtime-quality-v2"

COMPILE_ROUTES = (
    "single-crate-checked",
    "multi-crate-fused-ir",
    "multi-crate-per-crate-native",
    "whole-program-module-emit-llvm-gc",
)

WRAP_FLAGS = [
    "-Wl,--wrap=mlf_env_new",
    "-Wl,--wrap=mlf_thunk_new",
    "-Wl,--wrap=mlf_thunk",
    "-Wl,--wrap=mlf_closure",
    "-Wl,--wrap=mlf_application",
    "-Wl,--wrap=mlf_constructor_allocate",
    "-Wl,--wrap=GC_malloc_many",
]

DEFAULT_STACK_BYTES = 8 * 1024 * 1024
DIAGNOSTIC_STACK_BYTES = 512 * 1024 * 1024
DEFAULT_MIN_SLOPE_WALL_S = 0.030

_LIBGC_SONAME_RE = re.compile(r"^libgc\.so(?:\.\d+)*$")
_LIBGMP_SONAME_RE = re.compile(r"^libgmp\.so(?:\.\d+)*$")
_BDWGC_ELF_SYMBOLS = frozenset({
    "GC_malloc",
    "GC_malloc_many",
    "GC_init",
    "GC_gcollect",
    "GC_get_gc_no",
    "GC_get_total_bytes",
})
_ENV_ERR_PREFIX = "MLF_RQ_ENV_ERROR:"


def s64(x: int) -> int:
    """Wrap integer to signed 64-bit two's complement (Haskell Int64 / MLF Int)."""
    return ((x + (1 << 63)) & ((1 << 64) - 1)) - (1 << 63)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with Path(path).open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def pack(values) -> str:
    return "".join(f"{len(str(x))}:{x}" for x in values)


# =============================================================================
# Real CPU Affinity & Sysfs SMT Topology (Blocker 5)
# =============================================================================

_DRIVER_BASE_ALLOWED_CPUS = None


def get_allowed_cpus() -> list:
    """Return sorted list of CPU IDs allowed for measurement/scheduling.

    When the Python driver is temporarily pinned to a single `parent_cpu` via
    `pin_driver_cpu`, returns the pre-pinning process affinity mask so pinned
    child binaries can still target their validated `pin_cpu`.
    """
    if _DRIVER_BASE_ALLOWED_CPUS is not None:
        return list(_DRIVER_BASE_ALLOWED_CPUS)
    try:
        return sorted(os.sched_getaffinity(0))
    except OSError:
        cnt = os.cpu_count() or 1
        return list(range(cnt))


@contextlib.contextmanager
def pin_driver_cpu(parent_cpu):
    """Temporarily pin the Python driver to `parent_cpu` while preserving base allowed CPUs."""
    global _DRIVER_BASE_ALLOWED_CPUS
    if parent_cpu is None:
        yield
        return
    prev_override = _DRIVER_BASE_ALLOWED_CPUS
    prev_affinity = None
    try:
        prev_affinity = set(os.sched_getaffinity(0))
    except OSError:
        prev_affinity = None
    base_allowed = list(prev_override) if prev_override is not None else (
        sorted(prev_affinity) if prev_affinity is not None else get_allowed_cpus()
    )
    if parent_cpu not in base_allowed:
        raise ValueError(f"parent_cpu={parent_cpu} is not in allowed CPU affinity {base_allowed}")
    _DRIVER_BASE_ALLOWED_CPUS = base_allowed
    try:
        try:
            os.sched_setaffinity(0, {parent_cpu})
        except OSError:
            pass
        yield
    finally:
        _DRIVER_BASE_ALLOWED_CPUS = prev_override
        if prev_affinity is not None:
            try:
                os.sched_setaffinity(0, prev_affinity)
            except OSError:
                pass


def parse_cpu_list(spec: str) -> list:
    """Parse Linux sysfs cpulist syntax (e.g. '0', '0,16', '0-3,8-11') into sorted ints."""
    out = set()
    for part in spec.strip().split(","):
        part = part.strip()
        if not part:
            continue
        if "-" in part:
            lo_s, hi_s = part.split("-", 1)
            out.update(range(int(lo_s), int(hi_s) + 1))
        else:
            out.add(int(part))
    return sorted(out)


def read_smt_siblings(cpu_id: int, sysfs_root: Path = Path("/sys/devices/system/cpu")) -> dict:
    """Inspect real sysfs SMT topology for `cpu_id` (no hardcoded cpu+16 assumptions)."""
    topo_path = Path(sysfs_root) / f"cpu{cpu_id}/topology/thread_siblings_list"
    try:
        raw = topo_path.read_text(encoding="utf-8").strip()
        group = parse_cpu_list(raw)
    except (OSError, ValueError):
        return {"status": "topology_unavailable", "siblings": [], "group": [cpu_id]}
    siblings = [c for c in group if c != cpu_id]
    return {
        "status": "smt_siblings" if siblings else "no_smt_sibling",
        "siblings": siblings,
        "group": group,
    }


def read_proc_stat_cpu(cpu_id: int) -> dict:
    key = f"cpu{cpu_id} "
    try:
        with open("/proc/stat", "r", encoding="utf-8") as f:
            for line in f:
                if line.startswith(key):
                    parts = [int(x) for x in line.split()[1:]]
                    return {
                        "user": parts[0],
                        "nice": parts[1],
                        "system": parts[2],
                        "idle": parts[3],
                        "iowait": parts[4] if len(parts) > 4 else 0,
                        "irq": parts[5] if len(parts) > 5 else 0,
                        "softirq": parts[6] if len(parts) > 6 else 0,
                        "steal": parts[7] if len(parts) > 7 else 0,
                        "total": sum(parts),
                    }
    except OSError:
        return {}
    return {}


def diff_proc_stat(before: dict, after: dict) -> dict:
    if not before or not after:
        return {"status": "stat_unavailable"}
    dt = after["total"] - before["total"]
    if dt <= 0:
        return {"status": "zero_ticks", "total_ticks": 0, "usr_sys_pct": None, "nice_pct": None, "idle_pct": None}
    return {
        "status": "ok",
        "total_ticks": dt,
        "usr_sys_pct": round(100.0 * ((after["user"] - before["user"]) + (after["system"] - before["system"])) / dt, 2),
        "nice_pct": round(100.0 * (after["nice"] - before["nice"]) / dt, 2),
        "idle_pct": round(100.0 * (after["idle"] - before["idle"]) / dt, 2),
    }


def read_cpu_freq_khz(cpu_id: int):
    p = Path(f"/sys/devices/system/cpu/cpu{cpu_id}/cpufreq/scaling_cur_freq")
    try:
        return int(p.read_text().strip())
    except OSError:
        return None


def _physical_representatives(cpus: list, sysfs_root: Path = Path("/sys/devices/system/cpu")) -> list:
    """Return one representative CPU per SMT core group (lowest allowed CPU in each sibling group)."""
    seen_groups = set()
    reps = []
    allowed_set = set(cpus)
    for c in sorted(cpus):
        topo = read_smt_siblings(c, sysfs_root=sysfs_root)
        grp_key = tuple(x for x in topo["group"] if x in allowed_set) or (c,)
        if grp_key not in seen_groups:
            seen_groups.add(grp_key)
            reps.append(grp_key[0])
    return reps


def pick_quiet_cpu(
    policy: str = "auto",
    allowed_cpus: list = None,
    exclude: tuple = (),
    sample_seconds: float = 0.25,
    sysfs_root: Path = Path("/sys/devices/system/cpu"),
) -> dict:
    """Select the quietest allowed physical CPU using real affinity and sysfs SMT topology.

    Policies:
      - `auto`: choose from all allowed physical cores (`os.sched_getaffinity(0)` minus `exclude`).
      - `ccd1`: explicit dual-CCD profile restricting candidates to physical cores 8..15
                intersected with allowed CPUs (raises ValueError if none are available).
    """
    allowed = sorted(allowed_cpus) if allowed_cpus is not None else get_allowed_cpus()
    allowed_minus_excl = [c for c in allowed if c not in set(exclude)]
    if policy == "ccd1":
        pool = [c for c in allowed_minus_excl if 8 <= c <= 15]
        if not pool:
            raise ValueError(
                f"CPU policy 'ccd1' requires at least one allowed CPU in 8..15; allowed={allowed}, exclude={list(exclude)}"
            )
    elif policy == "auto":
        pool = _physical_representatives(allowed_minus_excl, sysfs_root=sysfs_root)
        if not pool:
            raise ValueError(f"No allowed CPUs available after exclusions: allowed={allowed}, exclude={list(exclude)}")
    else:
        raise ValueError(f"Unknown cpu policy: {policy!r}")

    topos = {c: read_smt_siblings(c, sysfs_root=sysfs_root) for c in pool}
    watch_cpus = sorted(set(pool) | {s for t in topos.values() for s in t["siblings"]})
    before = {c: read_proc_stat_cpu(c) for c in watch_cpus}
    time.sleep(sample_seconds)
    after = {c: read_proc_stat_cpu(c) for c in watch_cpus}

    scored = []
    for c in pool:
        dc = diff_proc_stat(before[c], after[c])
        sib_stats = [diff_proc_stat(before[s], after[s]) for s in topos[c]["siblings"]]
        stat_ok = dc.get("status") == "ok" and all(st.get("status") == "ok" for st in sib_stats)
        if stat_ok:
            busy_self = dc["nice_pct"] + dc["usr_sys_pct"]
            busy_sib = sum(st["nice_pct"] + st["usr_sys_pct"] for st in sib_stats)
            score = (0, busy_self + 2.0 * busy_sib, c)
        else:
            # Penalize missing/unreadable telemetry rather than treating empty stats as 0% load!
            score = (1, 1e9, c)
        scored.append((score, c, stat_ok))
    scored.sort()
    _, chosen, stat_ok = scored[0]
    return {
        "cpu": chosen,
        "policy": policy,
        "allowed_cpus": allowed,
        "candidates": pool,
        "topology": topos[chosen],
        "selection_status": "ok" if stat_ok else "stat_unavailable_fallback",
    }


def pick_quiet_ccd1_core(ccd1_physical=range(8, 15), sample_seconds: float = 0.25) -> int:
    """Backward-compatible wrapper for explicit CCD1 selection (respects real affinity)."""
    allowed = [c for c in get_allowed_cpus() if c in set(ccd1_physical)]
    if not allowed:
        raise ValueError(f"No requested CCD1 cores {list(ccd1_physical)} are in allowed affinity {get_allowed_cpus()}")
    return pick_quiet_cpu(policy="ccd1", allowed_cpus=allowed, sample_seconds=sample_seconds)["cpu"]


# =============================================================================
# Schedule, Slopes, and Exact GC Linkage (Blockers 2 & 3)
# =============================================================================

def build_interleaved_schedule(lanes: list, scale_labels: list, blocks: int = 2) -> list:
    """Build `blocks` independent forward+reverse counterbalanced blocks interleaving all (lane, scale) cells."""
    if blocks < 1:
        raise ValueError("blocks must be >= 1")
    forward = [(lane, label) for label in scale_labels for lane in lanes]
    reverse = list(reversed(forward))
    schedule = []
    for block_idx in range(blocks):
        for step_in_block, (lane, label) in enumerate(forward + reverse):
            schedule.append({
                "block": block_idx,
                "half": "forward" if step_in_block < len(forward) else "reverse",
                "lane": lane,
                "scale": label,
            })
    return schedule


def compute_two_point_slope(n1: int, t1_s: float, n2: int, t2_s: float):
    """Return startup-subtracted slope in ns/iter between two positive iteration counts N1 < N2."""
    if n2 <= n1 or t1_s is None or t2_s is None:
        return None
    return round(1e9 * (t2_s - t1_s) / (n2 - n1), 4)


def _extract_static_libgc_evidence(link_cmd: list) -> list:
    """Inspect a link argv for explicit static libgc.a archive evidence and verify disk existence."""
    if not link_cmd:
        return []
    found = []
    for tok in link_cmd:
        s = str(tok)
        if Path(s).name == "libgc.a" or s.endswith("/libgc.a"):
            p = Path(s)
            exists = p.is_file()
            sha = None
            if exists:
                try:
                    sha = sha256_file(p)
                except OSError:
                    exists = False
            found.append({
                "path": str(p),
                "exists": exists,
                "sha256": sha,
            })
    if not found:
        # Check for -Wl,-Bstatic ... -lgc pattern (cannot confirm archive path on disk alone)
        in_static = False
        for tok in link_cmd:
            s = str(tok)
            if "-Bstatic" in s:
                in_static = True
            elif "-Bdynamic" in s:
                in_static = False
            elif in_static and s == "-lgc":
                found.append({"flag": "-Wl,-Bstatic -lgc", "exists": None, "sha256": None})
    return found


def _inspect_elf_gc_symbols(binary: Path) -> dict:
    """Check whether `binary` defines actual BDWGC runtime symbols (distinguishing unused link archives)."""
    try:
        proc = subprocess.run(["nm", "--defined-only", "-g", str(binary)], capture_output=True, text=True)
        if proc.returncode == 0:
            found = set()
            for ln in proc.stdout.splitlines():
                parts = ln.split()
                if len(parts) >= 3 and parts[-1] in _BDWGC_ELF_SYMBOLS:
                    found.add(parts[-1])
            return {"method": "nm", "symbols_found": sorted(found), "has_gc_symbols": bool(found)}
    except OSError:
        pass
    try:
        proc = subprocess.run(["readelf", "-sW", str(binary)], capture_output=True, text=True)
        if proc.returncode == 0:
            found = set()
            for ln in proc.stdout.splitlines():
                parts = ln.split()
                if len(parts) >= 8 and parts[6] != "UND":
                    sym = parts[-1].split("@", 1)[0]
                    if sym in _BDWGC_ELF_SYMBOLS:
                        found.add(sym)
            return {"method": "readelf", "symbols_found": sorted(found), "has_gc_symbols": bool(found)}
    except OSError:
        pass
    return {"method": "unavailable", "symbols_found": [], "has_gc_symbols": False}


def _parse_ldd_soname(line: str) -> tuple:
    """Extract (soname_basename, resolved_bool) from one `ldd` output line."""
    tok = line.split()[0]
    soname = Path(tok).name
    resolved = "=> not found" not in line
    return soname, resolved


def check_gc_linkage(binary: Path, env: dict, link_cmd: list = None) -> dict:
    """Inspect dynamic shared libraries via `ldd` using exact BDWGC SONAME matching (`^libgc\\.so(?:\\.\\d+)*$`).

    Explicitly distinguishes:
      - `missing`
      - `ldd_failed` (non-zero `ldd` exit — NEVER reported as static!)
      - `dynamic_libgc` (exact `libgc.so*` SONAME resolved by loader; never matches `libgcc_s.so.1` or `libgc.so.profile`)
      - `dynamic_libgc_not_found` (exact `libgc.so*` SONAME present in DT_NEEDED but unresolved)
      - `static_libgc_verified` (no dynamic `libgc.so`, readable `libgc.a` on disk in `link_cmd`, AND BDWGC symbols defined in ELF)
      - `static_libgc_archive_in_link_cmd_unconfirmed_in_elf` (`libgc.a` exists in `link_cmd`, but ELF defines no BDWGC symbols)
      - `static_libgc_missing_archive` (`libgc.a` referenced in `link_cmd` does not exist on disk)
      - `no_dynamic_libgc_unverified_static` (no dynamic `libgc.so` and no verified static archive proof)
    """
    if not binary or not Path(binary).is_file():
        return {"mode": "missing", "libgc_lines": [], "libgmp_lines": [], "static_libgc_archives": []}
    proc = subprocess.run(["ldd", str(binary)], env=env, capture_output=True, text=True)
    if proc.returncode != 0:
        return {
            "mode": "ldd_failed",
            "ldd_exit": proc.returncode,
            "ldd_stderr": proc.stderr[-500:],
            "libgc_lines": [],
            "libgmp_lines": [],
            "static_libgc_archives": [],
        }
    lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]
    libgc_lines = []
    libgc_resolved = []
    libgmp_lines = []
    for ln in lines:
        soname, resolved = _parse_ldd_soname(ln)
        if _LIBGC_SONAME_RE.match(soname):
            libgc_lines.append(ln)
            libgc_resolved.append(resolved)
        if _LIBGMP_SONAME_RE.match(soname):
            libgmp_lines.append(ln)
    if libgc_lines:
        all_resolved = all(libgc_resolved)
        return {
            "mode": "dynamic_libgc" if all_resolved else "dynamic_libgc_not_found",
            "ldd_exit": 0,
            "dynamic_resolved": all_resolved,
            "libgc_lines": libgc_lines,
            "libgmp_lines": libgmp_lines,
            "static_libgc_archives": [],
        }
    static_archives = _extract_static_libgc_evidence(link_cmd)
    existing_archives = [a for a in static_archives if a.get("exists") is True and a.get("sha256")]
    missing_archives = [a for a in static_archives if a.get("exists") is False]
    elf_gc = _inspect_elf_gc_symbols(Path(binary))
    if missing_archives and not existing_archives:
        mode = "static_libgc_missing_archive"
    elif existing_archives:
        mode = "static_libgc_verified" if elf_gc["has_gc_symbols"] else "static_libgc_archive_in_link_cmd_unconfirmed_in_elf"
    else:
        mode = "no_dynamic_libgc_unverified_static"
    return {
        "mode": mode,
        "ldd_exit": 0,
        "libgc_lines": [],
        "libgmp_lines": libgmp_lines,
        "static_libgc_archives": static_archives,
        "elf_gc_symbols": elf_gc,
    }


def parse_ghc_rts_stats(stderr_text: str) -> dict:
    """Parse GHC `+RTS -s` output into structured metrics."""
    out = {"raw_tail": "\n".join(stderr_text.splitlines()[-28:])}

    def grab_int(pattern):
        m = re.search(pattern, stderr_text)
        return int(m.group(1).replace(",", "")) if m else None

    def grab_float(pattern):
        m = re.search(pattern, stderr_text)
        return float(m.group(1)) if m else None

    out["alloc_bytes"] = grab_int(r"([\d,]+)\s+bytes allocated in the heap")
    out["copied_bytes"] = grab_int(r"([\d,]+)\s+bytes copied during GC")
    out["max_residency_bytes"] = grab_int(r"([\d,]+)\s+bytes maximum residency")
    out["max_slop_bytes"] = grab_int(r"([\d,]+)\s+bytes maximum slop")
    out["total_mem_mib"] = grab_int(r"(\d+)\s+MiB total memory in use")
    out["gen0_collections"] = grab_int(r"Gen\s+0\s+(\d+)\s+colls")
    out["gen1_collections"] = grab_int(r"Gen\s+1\s+(\d+)\s+colls")
    m_mut = re.search(r"MUT\s+time\s+([\d.]+)s\s+\(\s*([\d.]+)s elapsed\)", stderr_text)
    if m_mut:
        out["mut_cpu_s"] = float(m_mut.group(1))
        out["mut_wall_s"] = float(m_mut.group(2))
    m_gc = re.search(r"GC\s+time\s+([\d.]+)s\s+\(\s*([\d.]+)s elapsed\)", stderr_text)
    if m_gc:
        out["gc_cpu_s"] = float(m_gc.group(1))
        out["gc_wall_s"] = float(m_gc.group(2))
    m_tot = re.search(r"Total\s+time\s+([\d.]+)s\s+\(\s*([\d.]+)s elapsed\)", stderr_text)
    if m_tot:
        out["total_cpu_s"] = float(m_tot.group(1))
        out["total_wall_s"] = float(m_tot.group(2))
    out["gc_pct"] = grab_float(r"%GC\s+time\s+([\d.]+)%")
    return out


def build_runtime_env(setup_prod: dict) -> dict:
    env = dict(os.environ)
    libdir = subprocess.check_output(["pkg-config", "--variable=libdir", "bdw-gc"], text=True).strip()
    cur = env.get("LD_LIBRARY_PATH", "")
    env["LD_LIBRARY_PATH"] = f"{libdir}:{cur}" if cur else libdir
    env["LANG"] = "C.UTF-8"
    env["LC_ALL"] = "C.UTF-8"
    env["TZ"] = "UTC"
    return env


def get_native_target_flags(setup_prod: dict) -> list:
    clang = setup_prod["clang"]
    emlf = Path(setup_prod["producer"]) / "bin/emlf"
    triple = subprocess.check_output([clang, "-dumpmachine"], text=True).strip()
    raw = subprocess.check_output([str(emlf), "--native-target-flags", triple], text=True).strip()
    return json.loads(raw)


# =============================================================================
# Unified Toolchain Identity & Fingerprinted Helper Compilation (Blocker 2 + W2)
# =============================================================================

def _collect_ghc_adapter_hashes(package_db_str) -> dict:
    """Hash GHC package-db conf files and referenced adapter archive files (.a/.o/.so/.hi)."""
    files = {}
    if not package_db_str:
        return {"package_db": None, "files_sha256": {}, "fingerprint_sha256": None}
    pdb = Path(package_db_str)
    if not pdb.exists():
        return {"package_db": str(pdb), "files_sha256": {}, "fingerprint_sha256": None}

    lib_dirs = []
    if pdb.is_dir():
        for conf in sorted(pdb.glob("*.conf")):
            if conf.is_file():
                files[str(conf.resolve())] = sha256_file(conf)
                try:
                    txt = conf.read_text(errors="replace")
                except OSError:
                    continue
                in_lib_dirs = False
                for line in txt.splitlines():
                    stripped = line.strip()
                    if stripped.startswith("library-dirs:"):
                        in_lib_dirs = True
                        rest = stripped.split(":", 1)[1].strip()
                        if rest:
                            lib_dirs.extend(rest.split())
                    elif in_lib_dirs:
                        if line.startswith((" ", "\t")) and stripped:
                            lib_dirs.extend(stripped.split())
                        else:
                            in_lib_dirs = False
        for p in sorted(pdb.rglob("*")):
            if p.is_file() and p.suffix in (".a", ".o", ".so", ".hi", ".conf"):
                files[str(p.resolve())] = sha256_file(p)
    elif pdb.is_file():
        files[str(pdb.resolve())] = sha256_file(pdb)

    for d_str in lib_dirs:
        dp = Path(d_str.strip('"').strip("'"))
        if not dp.is_dir():
            continue
        if str(dp.resolve()) in ("/usr/lib", "/usr/lib64", "/lib", "/lib64", "/usr/lib/x86_64-linux-gnu"):
            continue
        for p in sorted(dp.rglob("*")):
            if p.is_file() and p.suffix in (".a", ".o", ".so", ".hi"):
                files[str(p.resolve())] = sha256_file(p)

    h = hashlib.sha256()
    for k in sorted(files):
        h.update(f"{k}:{files[k]}\n".encode("utf-8"))
    return {
        "package_db": str(pdb.resolve()),
        "files_sha256": files,
        "fingerprint_sha256": h.hexdigest() if files else None,
    }


def resolve_setup_identity(setup_prod: dict, mlf_root: Path = None) -> dict:
    """Resolve and cross-verify unified producer, runtime, builtin, and adapter identity."""
    producer = Path(setup_prod["producer"]).resolve()
    emlf = producer / "bin/emlf"
    mlfpkg = producer / "bin/mlfpkg"
    producer_receipt = producer / "receipt.json"
    builtin_prelude = producer / "bin/builtin-prelude"
    runtime_o = Path(setup_prod["runtime"]).resolve()
    builtin_prefix = Path(setup_prod["builtin"]).resolve()
    builtin_ci = Path(str(builtin_prefix) + ".mlfci")
    builtin_co = Path(str(builtin_prefix) + ".mlfco")

    setup_source = Path(setup_prod["source"]).resolve() if setup_prod.get("source") else None
    effective_source = setup_source or (Path(mlf_root).resolve() if mlf_root else None)
    runtime_c = (effective_source / "runtime/mlf_runtime.c") if effective_source else None
    runtime_h = (effective_source / "runtime/mlf_runtime.h") if effective_source else None

    emlf_sha = sha256_file(emlf) if emlf.is_file() else None
    mlfpkg_sha = sha256_file(mlfpkg) if mlfpkg.is_file() else None
    producer_receipt_sha = sha256_file(producer_receipt) if producer_receipt.is_file() else None
    builtin_prelude_sha = sha256_file(builtin_prelude) if builtin_prelude.is_file() else None
    rt_o_sha = sha256_file(runtime_o) if runtime_o.is_file() else None
    rt_c_sha = sha256_file(runtime_c) if (runtime_c and runtime_c.is_file()) else None
    rt_h_sha = sha256_file(runtime_h) if (runtime_h and runtime_h.is_file()) else None
    ci_sha = sha256_file(builtin_ci) if builtin_ci.is_file() else None
    co_sha = sha256_file(builtin_co) if builtin_co.is_file() else None

    prep_doc = None
    prep_pins = setup_prod.get("runtime_pins")
    prep_cand = runtime_o.parents[1] / "preparation.json" if len(runtime_o.parents) >= 2 else None
    if prep_cand and prep_cand.is_file():
        try:
            prep_doc = json.loads(prep_cand.read_text())
            if prep_pins is None:
                prep_pins = prep_doc.get("runtime_pins")
        except Exception:
            prep_doc = None

    identity_warnings = []
    identity_conflicts = []

    if setup_source and mlf_root:
        mlf_rt_c = Path(mlf_root).resolve() / "runtime/mlf_runtime.c"
        if runtime_c and runtime_c.is_file() and mlf_rt_c.is_file():
            if rt_c_sha != sha256_file(mlf_rt_c):
                identity_warnings.append(
                    f"mlf_root runtime/mlf_runtime.c differs from setup_prod['source']; using setup_prod['source']={setup_source}"
                )

    # Verify official compiler-shapes/prepare.py setup.identity pins (producer ELF, receipt, builtin-prelude)
    setup_ident = setup_prod.get("identity")
    if isinstance(setup_ident, dict):
        for pin_key, actual_sha, label in (
            ("producer_emlf_sha256", emlf_sha, str(emlf)),
            ("producer_mlfpkg_sha256", mlfpkg_sha, str(mlfpkg)),
            ("producer_receipt_sha256", producer_receipt_sha, str(producer_receipt)),
            ("builtin_prelude_sha256", builtin_prelude_sha, str(builtin_prelude)),
        ):
            pinned_val = setup_ident.get(pin_key)
            if isinstance(pinned_val, str) and pinned_val:
                if actual_sha is None or actual_sha != pinned_val:
                    identity_conflicts.append(
                        f"setup.identity.{pin_key} mismatch for {label}: pin={pinned_val} disk={actual_sha}"
                    )

    # Verify preparation.json top-level pins (official prepare.py format: producer_receipt_sha256, source_pins, runtime_pins)
    if isinstance(prep_doc, dict):
        prep_receipt_pin = prep_doc.get("producer_receipt_sha256")
        if isinstance(prep_receipt_pin, str) and prep_receipt_pin:
            if producer_receipt_sha is None or producer_receipt_sha != prep_receipt_pin:
                identity_conflicts.append(
                    f"preparation.producer_receipt_sha256 mismatch for {producer_receipt}: pin={prep_receipt_pin} disk={producer_receipt_sha}"
                )
        prep_source_pins = prep_doc.get("source_pins")
        if isinstance(prep_source_pins, dict):
            for sp_path_str, sp_sha in prep_source_pins.items():
                if not isinstance(sp_sha, str) or not sp_sha:
                    continue
                spp = Path(sp_path_str)
                if spp.is_file():
                    actual_sp = sha256_file(spp)
                    if actual_sp != sp_sha:
                        identity_conflicts.append(
                            f"preparation.source_pins mismatch for {spp}: pin={sp_sha} disk={actual_sp}"
                        )
        # Backward-compatible check for custom producer_pins/producer dicts if supplied
        prod_pins = prep_doc.get("producer_pins") or prep_doc.get("producer") or {}
        if isinstance(prod_pins, dict):
            for key_name, actual_sha in (("emlf_sha256", emlf_sha), ("mlfpkg_sha256", mlfpkg_sha)):
                if key_name in prod_pins and isinstance(prod_pins[key_name], str) and prod_pins[key_name]:
                    if actual_sha is None or prod_pins[key_name] != actual_sha:
                        identity_conflicts.append(
                            f"preparation producer pin mismatch for {key_name}: pin={prod_pins[key_name]} disk={actual_sha}"
                        )

    # Verify preparation runtime_pins against actual on-disk runtime sources (Blocker 2)
    if isinstance(prep_pins, dict):
        for pinned_path_str, pinned_sha in prep_pins.items():
            if not isinstance(pinned_sha, str) or not pinned_sha:
                continue
            pp = Path(pinned_path_str)
            if pp.is_file():
                actual = sha256_file(pp)
                if actual != pinned_sha:
                    identity_conflicts.append(
                        f"runtime_pin mismatch for {pp}: pin={pinned_sha} disk={actual}"
                    )
            if effective_source is not None:
                cand_rt = effective_source / "runtime" / pp.name
                if cand_rt.is_file():
                    actual_rt = sha256_file(cand_rt)
                    if actual_rt != pinned_sha:
                        identity_conflicts.append(
                            f"runtime_pin conflict vs effective runtime {cand_rt}: pin={pinned_sha} disk={actual_rt}"
                        )

    # Verify builtin_record pins in setup_prod if present
    builtin_rec = setup_prod.get("builtin_record")
    if isinstance(builtin_rec, dict):
        for bp, actual_bsha in ((builtin_ci, ci_sha), (builtin_co, co_sha)):
            for key_cand in (str(bp), str(bp.resolve())):
                if key_cand in builtin_rec and isinstance(builtin_rec[key_cand], str):
                    if actual_bsha is None or builtin_rec[key_cand] != actual_bsha:
                        identity_conflicts.append(
                            f"builtin_record pin mismatch for {bp}: pin={builtin_rec[key_cand]} disk={actual_bsha}"
                        )
                    break

    adapter_info = _collect_ghc_adapter_hashes(setup_prod.get("package_db"))

    return {
        "producer_dir": str(producer),
        "producer_emlf_sha256": emlf_sha,
        "producer_mlfpkg_sha256": mlfpkg_sha,
        "producer_receipt_sha256": producer_receipt_sha,
        "builtin_prelude_sha256": builtin_prelude_sha,
        "source_dir": str(effective_source) if effective_source else None,
        "runtime_o": str(runtime_o),
        "runtime_o_sha256": rt_o_sha,
        "runtime_c": str(runtime_c) if runtime_c else None,
        "runtime_c_sha256": rt_c_sha,
        "runtime_h_sha256": rt_h_sha,
        "preparation_runtime_pins": prep_pins,
        "builtin_prefix": str(builtin_prefix),
        "builtin_mlfci_sha256": ci_sha,
        "builtin_mlfco_sha256": co_sha,
        "adapter_package_db": setup_prod.get("package_db"),
        "adapter_files_sha256": adapter_info["files_sha256"],
        "adapter_fingerprint_sha256": adapter_info["fingerprint_sha256"],
        "identity_ok": len(identity_conflicts) == 0,
        "identity_conflicts": identity_conflicts,
        "identity_warnings": identity_warnings,
    }


def _effective_runtime_source(setup_prod: dict, mlf_root: Path) -> Path:
    """Always prefer setup_prod['source'] so all compile routes share identical runtime sources."""
    if setup_prod.get("source"):
        cand = Path(setup_prod["source"]).resolve()
        if (cand / "runtime/mlf_runtime.c").is_file():
            return cand
    return Path(mlf_root).resolve()


def _runtime_headers_fingerprint(rt_root: Path) -> dict:
    """Hash all local headers under runtime/ so header edits invalidate cached helper artifacts."""
    rt_dir = Path(rt_root) / "runtime"
    if not rt_dir.is_dir():
        return {}
    return {p.name: sha256_file(p) for p in sorted(rt_dir.glob("*.h")) if p.is_file()}


def compile_trace_object(setup_prod: dict, mlf_root: Path, trace_c: Path, out_obj: Path) -> Path:
    """Compile trace_native_allocations.c with input + header fingerprint verification before reusing cached object."""
    rt_root = _effective_runtime_source(setup_prod, mlf_root)
    fp = {
        "clang": str(setup_prod["clang"]),
        "runtime_cflags": list(setup_prod["runtime_cflags"]),
        "trace_c_sha256": sha256_file(trace_c),
        "runtime_headers_sha256": _runtime_headers_fingerprint(rt_root),
    }
    fp_path = Path(str(out_obj) + ".fingerprint.json")
    if out_obj.is_file() and fp_path.is_file():
        try:
            if json.loads(fp_path.read_text()) == fp:
                return out_obj
        except Exception:
            pass
    out_obj.parent.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [
            setup_prod["clang"], "-O2", "-std=c11",
            *setup_prod["runtime_cflags"],
            f"-I{rt_root / 'runtime'}",
            "-c", str(trace_c), "-o", str(out_obj),
        ],
        check=True,
    )
    fp_path.write_text(json.dumps(fp, indent=2) + "\n")
    return out_obj


def ensure_build_runner(setup_prod: dict, mlf_root: Path, out_bin: Path) -> Path:
    """Compile mlf_build_runner.c with source + local header fingerprint verification before reusing cached binary."""
    rt_root = _effective_runtime_source(setup_prod, mlf_root)
    src = rt_root / "runtime/mlf_build_runner.c"
    fp = {
        "clang": str(setup_prod["clang"]),
        "runner_c_sha256": sha256_file(src),
        "runtime_headers_sha256": _runtime_headers_fingerprint(rt_root),
    }
    fp_path = Path(str(out_bin) + ".fingerprint.json")
    if out_bin.is_file() and fp_path.is_file():
        try:
            if json.loads(fp_path.read_text()) == fp:
                return out_bin
        except Exception:
            pass
    out_bin.parent.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [
            setup_prod["clang"], "-O2", "-std=c11",
            str(src), "-o", str(out_bin),
        ],
        check=True,
    )
    fp_path.write_text(json.dumps(fp, indent=2) + "\n")
    return out_bin


def _suite_files_provenance() -> tuple:
    """Hash all runtime-quality suite source files so reports always identify exact suite contents."""
    suite_dir = Path(__file__).resolve().parent
    files = {}
    for p in sorted(suite_dir.iterdir()):
        if p.is_file() and p.suffix in (".py", ".c", ".md"):
            files[p.name] = sha256_file(p)
    h = hashlib.sha256()
    for name in sorted(files):
        h.update(f"{name}:{files[name]}\n".encode("utf-8"))
    return files, h.hexdigest()


def collect_provenance(
    setup_prod: dict,
    target_flags: list,
    pin_cpu: int,
    parent_cpu: int = None,
    mlf_root: Path = None,
    cpu_selection: dict = None,
) -> dict:
    def cmd_out(argv):
        try:
            return subprocess.check_output(argv, text=True, stderr=subprocess.STDOUT).strip()
        except Exception as exc:
            return f"ERROR: {exc}"

    cpu_model = ""
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                cpu_model = line.split(":", 1)[1].strip()
                break
    except OSError:
        pass

    governor = None
    try:
        governor = Path(f"/sys/devices/system/cpu/cpu{pin_cpu}/cpufreq/scaling_governor").read_text().strip()
    except OSError:
        pass

    git_commit = None
    for cand_dir in [mlf_root, Path(__file__).resolve().parent]:
        if not cand_dir:
            continue
        try:
            git_commit = subprocess.check_output(
                ["git", "-C", str(cand_dir), "rev-parse", "HEAD"],
                text=True,
                stderr=subprocess.DEVNULL,
            ).strip()
            if git_commit:
                break
        except Exception:
            continue
    if not git_commit:
        git_commit = setup_prod.get("identity", {}).get("git_commit")

    suite_files_sha, suite_tree_sha = _suite_files_provenance()
    topo = read_smt_siblings(pin_cpu)
    identity = resolve_setup_identity(setup_prod, mlf_root=mlf_root)
    return {
        "schema": SCHEMA_VERSION,
        "git_commit": git_commit,
        "suite_tree_sha256": suite_tree_sha,
        "suite_files_sha256": suite_files_sha,
        "os": cmd_out(["uname", "-a"]),
        "cpu_model": cpu_model,
        "allowed_cpus": get_allowed_cpus(),
        "pin_cpu": pin_cpu,
        "smt_topology_status": topo["status"],
        "sibling_cpus": topo["siblings"],
        "parent_runner_cpu": parent_cpu,
        "cpu_selection": cpu_selection,
        "governor": governor,
        "cur_freq_khz": read_cpu_freq_khz(pin_cpu),
        "ghc_path": setup_prod["ghc"],
        "ghc_version": (setup_prod.get("identity") or {}).get("ghc_version"),
        "clang_path": setup_prod["clang"],
        "clang_version": (setup_prod.get("identity") or {}).get("clang_version"),
        "toolchain_identity": identity,
        "producer_dir": identity["producer_dir"],
        "producer_emlf_sha256": identity["producer_emlf_sha256"],
        "producer_mlfpkg_sha256": identity["producer_mlfpkg_sha256"],
        "runtime_o_sha256": identity["runtime_o_sha256"],
        "mlf_native_target_flags": target_flags,
        "bdw_gc_version": cmd_out(["pkg-config", "--modversion", "bdw-gc"]),
        "gmp_version": cmd_out(["pkg-config", "--modversion", "gmp"]),
        "bdw_gc_libdir": cmd_out(["pkg-config", "--variable=libdir", "bdw-gc"]),
        "timestamp_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
    }


# =============================================================================
# Compilation Routes (Single/Fused/Whole-Program + Per-Crate-Native)
# =============================================================================

def compile_single_or_fused(
    case_id: str,
    main_source: Path,
    dependencies: list,
    setup_prod: dict,
    target_flags: list,
    trace_obj: Path,
    out_dir: Path,
    extra_include_dirs: list = None,
    whole_program_module_mode: bool = False,
    compile_timeout: int = 180,
) -> dict:
    """Compile identical shared-Haskell source with GHC -O2 and MLF production LLVM/Clang -O2."""
    if whole_program_module_mode:
        route = "whole-program-module-emit-llvm-gc"
    elif dependencies:
        route = "multi-crate-fused-ir"
    else:
        route = "single-crate-checked"
    assert route in COMPILE_ROUTES

    out_dir = Path(out_dir).resolve()
    ghc_dir = out_dir / "ghc"
    mlf_dir = out_dir / "mlf"
    ghc_dir.mkdir(parents=True, exist_ok=True)
    mlf_dir.mkdir(parents=True, exist_ok=True)
    env = build_runtime_env(setup_prod)

    extra_includes = [str(Path(d).resolve()) for d in (extra_include_dirs or [])]
    dep_parents = sorted({str(Path(d["source"]).resolve().parent) for d in dependencies})
    all_includes = sorted(set(dep_parents + extra_includes))
    identity = resolve_setup_identity(setup_prod)

    result = {
        "case_id": case_id,
        "compile_route": route,
        "toolchain_identity": identity,
        "main_source": str(Path(main_source).resolve()),
        "main_source_sha256": sha256_file(main_source),
        "dependencies": [
            {"module": d["module"], "source": str(Path(d["source"]).resolve()), "sha256": sha256_file(d["source"])}
            for d in dependencies
        ],
        "ghc": {"ok": False},
        "mlf": {"ok": False},
    }
    if not identity.get("identity_ok", True):
        err_msg = "; ".join(identity.get("identity_conflicts", []))
        result["ghc"] = {"ok": False, "status": "toolchain_identity_conflict", "error": err_msg}
        result["mlf"] = {"ok": False, "compile_route": route, "status": "toolchain_identity_conflict", "error": err_msg}
        return result

    # --- GHC -O2 ---
    ghc_bin = ghc_dir / "program"
    ghc_cmd = [
        setup_prod["ghc"], "--make", "-j1", "-O2", "-fforce-recomp", "-rtsopts",
        "-package-env", "-", "-clear-package-db", "-global-package-db",
        "-package-db", setup_prod["package_db"],
        "-no-user-package-db", "-hide-all-packages",
        "-package", "base", "-package", "mlf-shape-primitives",
        "-i", *[f"-i{d}" for d in all_includes],
        "-odir", str(ghc_dir), "-hidir", str(ghc_dir),
        str(Path(main_source).resolve()), "-o", str(ghc_bin),
    ]
    t0 = time.perf_counter()
    try:
        p = subprocess.run(ghc_cmd, cwd=ghc_dir, env=env, capture_output=True, text=True, timeout=compile_timeout)
        elapsed = time.perf_counter() - t0
        result["ghc"] = {
            "ok": p.returncode == 0,
            "exit_code": p.returncode,
            "compile_seconds": round(elapsed, 4),
            "cmd": ghc_cmd,
            "binary": str(ghc_bin) if p.returncode == 0 else None,
            "binary_sha256": sha256_file(ghc_bin) if p.returncode == 0 else None,
            "binary_bytes": ghc_bin.stat().st_size if p.returncode == 0 else None,
            "stderr_tail": p.stderr[-1000:] if p.returncode != 0 else "",
        }
    except subprocess.TimeoutExpired:
        result["ghc"] = {"ok": False, "status": "compile_timeout", "cmd": ghc_cmd}

    # --- MLF production LLVM/Clang -O2 ---
    emlf = Path(setup_prod["producer"]) / "bin/emlf"
    unit_ll = mlf_dir / "unit.ll"
    unit_o = mlf_dir / "unit.o"
    mlf_bin = mlf_dir / "program"
    mlf_traced = mlf_dir / "program.traced"
    mlf_stages = []
    mlf_ok = True
    mlf_err = ""

    def run_stage(name, cmd, stdout_file=None):
        nonlocal mlf_ok, mlf_err
        ts = time.perf_counter()
        try:
            if stdout_file is not None:
                with Path(stdout_file).open("wb") as out_f:
                    proc = subprocess.run(cmd, cwd=mlf_dir, env=env, stdout=out_f, stderr=subprocess.PIPE, timeout=compile_timeout)
                stderr_txt = proc.stderr.decode("utf-8", errors="replace")
            else:
                proc = subprocess.run(cmd, cwd=mlf_dir, env=env, capture_output=True, text=True, timeout=compile_timeout)
                stderr_txt = proc.stderr
            dt = time.perf_counter() - ts
            mlf_stages.append({"name": name, "cmd": [str(x) for x in cmd], "exit_code": proc.returncode, "seconds": round(dt, 4)})
            if proc.returncode != 0:
                mlf_ok = False
                mlf_err = f"{name} exited {proc.returncode}: {stderr_txt[-1200:]}"
        except subprocess.TimeoutExpired:
            mlf_ok = False
            mlf_err = f"{name} timed out after {compile_timeout}s"
            mlf_stages.append({"name": name, "cmd": [str(x) for x in cmd], "status": "compile_timeout"})

    if route == "whole-program-module-emit-llvm-gc":
        emit_cmd = [str(emlf), "--no-prelude"]
        for d in all_includes:
            emit_cmd += ["-i", d]
        emit_cmd += ["--emit-llvm-gc", str(Path(main_source).resolve())]
        run_stage("module-to-llvm", emit_cmd, stdout_file=unit_ll)
    elif route == "multi-crate-fused-ir":
        imports = [setup_prod["builtin"] + ".mlfci"]
        entries = []
        compiled = {}
        for idx, dep in enumerate(dependencies):
            if "imports" in dep:
                dep_imports = [compiled[name] for name in dep["imports"]] or [setup_prod["builtin"] + ".mlfci"]
            else:
                dep_imports = list(imports)
            dep_dir = mlf_dir / ("dependency" if len(dependencies) == 1 else f"dependency-{idx}")
            dep_q = dep_dir / "queries"
            dep_q.mkdir(parents=True, exist_ok=True)
            dep_spec = dep_dir / "crate.spec"
            dep_spec.write_text(pack([
                "MLF-CRATE-1", f"runtime114/{case_id}/{dep_dir.name}", "", "false",
                pack([pack([dep["module"], str(Path(dep["source"]).resolve())])]),
                pack(dep_imports), str(dep_q), setup_prod["builtin"],
            ]))
            compiled[dep["module"]] = str(dep_dir / "unit.mlfci")
            imports = [compiled[dep["module"]]]
            entries.append(pack([str(dep_spec), str(dep_dir / "unit")]))
        main_imports = list(compiled.values())
        plan_file = mlf_dir / "build.plan"
        plan_file.write_text(pack(["MLF-CRATE-PLAN-1", pack(entries)]))
        q_dir = mlf_dir / "queries"
        q_dir.mkdir(exist_ok=True)
        spec_file = mlf_dir / "crate.spec"
        spec_file.write_text(pack([
            "MLF-CRATE-1", f"runtime114/{case_id}", "Main", "false",
            pack([pack(["Main", str(Path(main_source).resolve())])]),
            pack(main_imports), str(q_dir), setup_prod["builtin"],
        ]))
        run_stage(
            "plan-to-llvm",
            [str(emlf), "build", "--emit", "llvm", "--steps", str(plan_file), str(spec_file), "-o", str(mlf_dir / "unit")],
            stdout_file=unit_ll,
        )
    else:
        q_dir = mlf_dir / "queries"
        q_dir.mkdir(exist_ok=True)
        spec_file = mlf_dir / "crate.spec"
        spec_file.write_text(pack([
            "MLF-CRATE-1", f"runtime114/{case_id}", "Main", "false",
            pack([pack(["Main", str(Path(main_source).resolve())])]),
            pack([setup_prod["builtin"] + ".mlfci"]), str(q_dir), setup_prod["builtin"],
        ]))
        run_stage("source-to-checked", [str(emlf), "build", "--emit", "checked", str(spec_file), "-o", str(mlf_dir / "unit")])
        if mlf_ok:
            run_stage("checked-to-llvm", [str(emlf), "build", "--emit", "llvm", "--interface", str(mlf_dir / "unit.mlfci")], stdout_file=unit_ll)

    clang_flags = ["-O2", "-Wno-override-module", *target_flags]
    prod_link_cmd = [
        setup_prod["clang"], "-O2", str(unit_o), setup_prod["runtime"],
        *setup_prod["libs"], "-lm", "-lpthread", "-ldl", "-o", str(mlf_bin),
    ]
    traced_link_cmd = [
        setup_prod["clang"], "-O2", str(unit_o), setup_prod["runtime"], str(trace_obj),
        *WRAP_FLAGS, *setup_prod["libs"], "-lm", "-lpthread", "-ldl", "-o", str(mlf_traced),
    ]
    if mlf_ok:
        run_stage("llvm-to-obj", [setup_prod["clang"], *clang_flags, "-c", str(unit_ll), "-o", str(unit_o)])
    if mlf_ok:
        run_stage("link-prod", prod_link_cmd)
    if mlf_ok:
        run_stage("link-traced", traced_link_cmd)

    result["mlf"] = {
        "ok": mlf_ok,
        "compile_route": route,
        "stages": mlf_stages,
        "compile_seconds": round(sum(s.get("seconds", 0.0) for s in mlf_stages if s["name"] != "link-traced"), 4),
        "clang_flags": clang_flags,
        "link_cmd": prod_link_cmd if mlf_ok else None,
        "traced_link_cmd": traced_link_cmd if mlf_ok else None,
        "llvm_ir": str(unit_ll) if unit_ll.is_file() else None,
        "llvm_ir_sha256": sha256_file(unit_ll) if unit_ll.is_file() else None,
        "llvm_ir_bytes": unit_ll.stat().st_size if unit_ll.is_file() else None,
        "binary": str(mlf_bin) if mlf_ok else None,
        "binary_sha256": sha256_file(mlf_bin) if mlf_ok else None,
        "binary_bytes": mlf_bin.stat().st_size if mlf_ok else None,
        "gc_linkage": check_gc_linkage(mlf_bin, env, link_cmd=prod_link_cmd) if mlf_ok else None,
        "traced_binary": str(mlf_traced) if mlf_ok else None,
        "traced_gc_linkage": check_gc_linkage(mlf_traced, env, link_cmd=traced_link_cmd) if mlf_ok else None,
        "error": mlf_err,
    }
    return result


def _pkg_name(mod_name: str) -> str:
    return "dep-" + mod_name.lower().replace(".", "-").replace("_", "-")


def verify_native_providers(
    expected_provider_pkgs: list,
    dep_modes: list,
    crate_artifacts: list,
    link_cmd: list,
) -> dict:
    """Verify every declared provider crate actually compiled and linked as native `.o` (Blocker 2).

    Compiler-owned builtin entries (`mlf:builtin-*`) are legitimately kept as `builtin_modes`
    and never cause false failure; declared provider crates that fall back to IR, have zero
    native objects, or are absent from the final link command are strictly rejected.
    """
    builtin_modes = []
    provider_modes = []
    for row in dep_modes:
        dep_name = str(row.get("dependency", ""))
        if dep_name.startswith("mlf:builtin"):
            builtin_modes.append(row)
        else:
            provider_modes.append(row)

    reasons = []
    verified_providers = []
    link_obj_by_resolved = {}
    for tok in (link_cmd or []):
        s = str(tok)
        if s.endswith(".o"):
            p = Path(s)
            link_obj_by_resolved[str(p.resolve())] = p

    for pkg in expected_provider_pkgs:
        matching_modes = [r for r in provider_modes if str(r.get("dependency", "")).startswith(f"{pkg}/") or str(r.get("dependency", "")) == pkg]
        if not matching_modes:
            reasons.append(f"provider {pkg} missing from dependency_modes")
            continue
        non_native = [r for r in matching_modes if r.get("mode") != "native"]
        if non_native:
            reasons.append(f"provider {pkg} fell back to non-native mode: {non_native}")
            continue

        matching_arts = [
            a for a in crate_artifacts
            if str(a.get("dependency", "")).startswith(f"{pkg}/") or str(a.get("dependency", "")) == pkg
        ]
        if not matching_arts:
            reasons.append(f"provider {pkg} has zero native .o artifacts")
            continue
        for art in matching_arts:
            opath = Path(art["object_path"])
            if not opath.is_file():
                reasons.append(f"provider {pkg} object missing on disk: {opath}")
                continue
            resolved_str = str(opath.resolve())
            if resolved_str not in link_obj_by_resolved:
                reasons.append(f"provider {pkg} object not linked in final link_cmd: {opath}")
                continue
            linked_path = link_obj_by_resolved[resolved_str]
            if not linked_path.is_file():
                reasons.append(f"provider {pkg} linked object missing on disk: {linked_path}")
                continue
            actual_sha = sha256_file(linked_path)
            declared_sha = art.get("declared_sha256")
            if not declared_sha:
                reasons.append(
                    f"provider {pkg} missing declared_sha256 in native-dependencies receipt ({linked_path}); disk_sha256={actual_sha}"
                )
                continue
            if declared_sha != actual_sha:
                reasons.append(
                    f"provider {pkg} object sha256 mismatch: receipt={declared_sha} disk={actual_sha} ({linked_path})"
                )
                continue
            verified_providers.append({
                "package": pkg,
                "dependency": art["dependency"],
                "object_path": str(linked_path),
                "declared_sha256": declared_sha,
                "actual_link_object_sha256": actual_sha,
                "object_sha256": actual_sha,
            })

    if not expected_provider_pkgs:
        reasons.append("no provider dependencies declared for per-crate-native")

    return {
        "ok": len(reasons) == 0,
        "expected_providers": list(expected_provider_pkgs),
        "verified_providers": verified_providers,
        "provider_modes": provider_modes,
        "builtin_modes": builtin_modes,
        "reasons": reasons,
    }


def _is_valid_gc_prefix(prefix_dir: Path) -> bool:
    return (
        prefix_dir.is_dir()
        and (prefix_dir / "include/gc.h").is_file()
        and (prefix_dir / "include/gc").is_dir()
        and (prefix_dir / "lib/libgc.a").is_file()
    )


def resolve_gc_prefix(env: dict, out_dir: Path) -> str:
    """Resolve a valid BDWGC prefix (with include/gc.h, include/gc/, lib/libgc.a) for `mlfpkg --gc-prefix`.

    Resolution order:
      1. Explicit valid `MLF_GC_PREFIX` in `env` / `os.environ` (never overwritten!).
      2. `pkg-config --variable=prefix bdw-gc` when it already exposes `include/gc.h` + `lib/libgc.a`.
      3. Multiarch staging (same layout as `tools/release/native-environment.sh`): stage
         `include/gc`, `include/gc.h`, and symlink `lib/libgc.a` from `pkg-config` `includedir`/`libdir`
         into `<out_dir>/gc-prefix`.
    """
    explicit = (env or {}).get("MLF_GC_PREFIX") or os.environ.get("MLF_GC_PREFIX")
    if explicit:
        ep = Path(explicit).resolve()
        if _is_valid_gc_prefix(ep):
            return str(ep)

    pc_prefix = subprocess.check_output(["pkg-config", "--variable=prefix", "bdw-gc"], text=True).strip()
    if pc_prefix:
        pp = Path(pc_prefix).resolve()
        if _is_valid_gc_prefix(pp):
            return str(pp)

    gc_inc = Path(subprocess.check_output(["pkg-config", "--variable=includedir", "bdw-gc"], text=True).strip()).resolve()
    gc_lib = Path(subprocess.check_output(["pkg-config", "--variable=libdir", "bdw-gc"], text=True).strip()).resolve() / "libgc.a"
    if not ((gc_inc / "gc").is_dir() and (gc_inc / "gc.h").is_file() and gc_lib.is_file()):
        raise RuntimeError(
            f"Unable to locate valid BDWGC prefix/archive: explicit={explicit!r} pkg-config prefix={pc_prefix!r} "
            f"includedir={gc_inc} libgc.a={gc_lib}"
        )

    staged = Path(out_dir).resolve() / "gc-prefix"
    inc_dst = staged / "include"
    lib_dst = staged / "lib"
    inc_dst.mkdir(parents=True, exist_ok=True)
    lib_dst.mkdir(parents=True, exist_ok=True)
    gc_dir_dst = inc_dst / "gc"
    if gc_dir_dst.exists() or gc_dir_dst.is_symlink():
        if gc_dir_dst.is_symlink() or gc_dir_dst.is_file():
            gc_dir_dst.unlink()
        else:
            shutil.rmtree(gc_dir_dst)
    shutil.copytree(gc_inc / "gc", gc_dir_dst)
    shutil.copy2(gc_inc / "gc.h", inc_dst / "gc.h")
    lib_link = lib_dst / "libgc.a"
    if lib_link.exists() or lib_link.is_symlink():
        lib_link.unlink()
    lib_link.symlink_to(gc_lib)
    return str(staged)


def _extract_link_output_path(argv_list: list, base_dir: Path):
    for i, tok in enumerate(argv_list):
        s = str(tok)
        if s == "-o" and i + 1 < len(argv_list):
            p = Path(argv_list[i + 1])
            return (p if p.is_absolute() else (base_dir / p)).resolve()
        if s.startswith("-o") and len(s) > 2:
            p = Path(s[2:])
            return (p if p.is_absolute() else (base_dir / p)).resolve()
    return None


def _resolve_native_link_command(brep: dict, exe: Path, out_dir: Path, cache_dir: Path) -> dict:
    """Resolve and cryptographically bind the final Clang link command to the published `bin/program` ELF.

    Handles production `mlfpkg` two-stage publication (`link-e-program` -> `assemble-e-program` ->
    `pending-publications` -> `bin/program`) by verifying SHA-256 identity across published ELF,
    `pending-publications[].files.program`, assemble cache binary, and `link-e-program` cache binary,
    then uniquely matching `commands[]` for `job_id == 'link-e-program'` outputting to
    `<cache_root>/<link_key>.work-*/program`.

    Falls back to direct resolved `-o == exe.resolve()` matching ONLY when `brep` carries neither
    `pending-publications` nor `builds` (lightweight direct-link fixtures), still rejecting any
    unrelated target such as `extra/program`.
    """
    reasons = []
    if not exe.is_file():
        return {"ok": False, "mode": "missing_exe", "link_cmd": None, "reasons": [f"published executable missing: {exe}"]}

    exe_sha = sha256_file(exe)
    exe_resolved = exe.resolve()
    pubs = brep.get("pending-publications") or []
    builds = brep.get("builds") or []
    # Only reports with NO production stage metadata (neither builds nor pending-publications) may use direct_output_path
    has_two_stage = bool(pubs) or bool(builds)

    if has_two_stage:
        cache_root = Path(brep.get("cache_directory") or cache_dir).resolve()
        prog_pubs = [r for r in pubs if r.get("name") == "program"]
        if len(prog_pubs) != 1:
            reasons.append(f"expected exactly 1 pending-publications entry for 'program', got {len(prog_pubs)}")
            return {"ok": False, "mode": "two_stage_publication", "link_cmd": None, "published_sha256": exe_sha, "reasons": reasons}
        pub = prog_pubs[0]
        pub_key = pub.get("key")
        if not isinstance(pub_key, str) or not pub_key:
            reasons.append("pending-publications entry for 'program' missing key")

        pub_prog_sha = (pub.get("files") or {}).get("program")
        if not isinstance(pub_prog_sha, str) or not pub_prog_sha or pub_prog_sha != exe_sha:
            reasons.append(f"pending-publications files.program sha256 mismatch: receipt={pub_prog_sha} published={exe_sha}")

        asm_builds = [b for b in builds if b.get("job_id") == "assemble-e-program"]
        asm_key = None
        canonical_asm_dir = None
        canonical_asm_bin = None
        if len(asm_builds) != 1:
            reasons.append(f"expected exactly 1 assemble-e-program build entry, got {len(asm_builds)}")
        else:
            asm_key = asm_builds[0].get("key")
            if not isinstance(asm_key, str) or not asm_key or "/" in asm_key or "\\" in asm_key or asm_key in (".", ".."):
                reasons.append("assemble-e-program build entry missing or invalid cache key")
            else:
                if pub_key != asm_key:
                    reasons.append(f"assemble-e-program key mismatch: build={asm_key} publication={pub_key}")
                canonical_asm_dir = (cache_root / asm_key).resolve()
                canonical_asm_bin = (canonical_asm_dir / "program").resolve()
                if canonical_asm_dir.parent != cache_root:
                    reasons.append(f"assemble canonical cache dir escapes cache_root: {canonical_asm_dir}")
                elif not canonical_asm_bin.is_file():
                    reasons.append(f"assemble canonical cached binary missing: {canonical_asm_bin}")
                else:
                    asm_sha = sha256_file(canonical_asm_bin)
                    if asm_sha != exe_sha:
                        reasons.append(f"assemble canonical cached binary sha256 mismatch: cache={asm_sha} published={exe_sha}")

        # Verify publication.artifact and publication.binary point to canonical assemble cache (never missing or exe itself)
        pub_art_str = pub.get("artifact")
        if not isinstance(pub_art_str, str) or not pub_art_str:
            reasons.append("pending-publications entry for 'program' missing artifact path")
        elif canonical_asm_dir is not None and Path(pub_art_str).resolve() != canonical_asm_dir:
            reasons.append(f"pending-publications artifact path mismatch: pub={Path(pub_art_str).resolve()} canonical={canonical_asm_dir}")

        pub_bin_str = pub.get("binary")
        if not isinstance(pub_bin_str, str) or not pub_bin_str:
            reasons.append("pending-publications entry for 'program' missing binary path")
        else:
            pub_bin_resolved = Path(pub_bin_str).resolve()
            if pub_bin_resolved == exe_resolved:
                reasons.append(f"pending-publications binary points to published executable itself instead of assemble cache: {pub_bin_resolved}")
            elif canonical_asm_bin is not None and pub_bin_resolved != canonical_asm_bin:
                reasons.append(f"pending-publications binary path mismatch: pub={pub_bin_resolved} canonical={canonical_asm_bin}")
            elif not pub_bin_resolved.is_file():
                reasons.append(f"assemble cached binary missing: {pub_bin_resolved}")
            elif sha256_file(pub_bin_resolved) != exe_sha:
                reasons.append(f"assemble cached binary sha256 mismatch: cache={sha256_file(pub_bin_resolved)} published={exe_sha}")

        link_builds = [b for b in builds if b.get("job_id") == "link-e-program"]
        if len(link_builds) != 1:
            reasons.append(f"expected exactly 1 link-e-program build entry, got {len(link_builds)}")
            return {"ok": False, "mode": "two_stage_publication", "link_cmd": None, "published_sha256": exe_sha, "reasons": reasons}
        link_key = link_builds[0].get("key")
        if not isinstance(link_key, str) or not link_key or "/" in link_key or "\\" in link_key or link_key in (".", ".."):
            reasons.append("link-e-program build entry missing or invalid cache key")
            return {"ok": False, "mode": "two_stage_publication", "link_cmd": None, "published_sha256": exe_sha, "reasons": reasons}

        link_cached_bin = (cache_root / link_key / "program").resolve()
        if link_cached_bin.parent.parent != cache_root:
            reasons.append(f"link-e-program cached binary escapes cache_root: {link_cached_bin}")
        elif not link_cached_bin.is_file():
            reasons.append(f"link-e-program cached binary missing: {link_cached_bin}")
        elif sha256_file(link_cached_bin) != exe_sha:
            reasons.append(f"link-e-program cached binary sha256 mismatch: link_cache={sha256_file(link_cached_bin)} published={exe_sha}")

        matched = []
        for c_row in brep.get("commands", []):
            if c_row.get("job_id") != "link-e-program":
                continue
            ec = c_row.get("exit_code")
            if isinstance(ec, bool) or not isinstance(ec, int) or ec != 0:
                continue
            argv = c_row.get("argv", [])
            if "-c" in argv:
                continue
            if not any(Path(a).name == "runtime.o" or str(a).endswith("/runtime.o") for a in argv):
                continue
            cmd_cwd = Path(c_row["cwd"]) if c_row.get("cwd") else out_dir
            out_p = _extract_link_output_path(argv, cmd_cwd)
            if (
                out_p is not None
                and out_p.name == "program"
                and out_p.parent.parent.resolve() == cache_root
                and out_p.parent.name.startswith(f"{link_key}.work-")
            ):
                matched.append(argv)

        if len(matched) != 1:
            reasons.append(
                f"expected exactly 1 link-e-program command outputting to {cache_root}/{link_key}.work-*/program, got {len(matched)}"
            )
            return {
                "ok": False,
                "mode": "two_stage_publication",
                "link_cmd": None,
                "link_key": link_key,
                "assemble_key": asm_key or pub_key,
                "published_sha256": exe_sha,
                "reasons": reasons,
            }

        return {
            "ok": len(reasons) == 0,
            "mode": "two_stage_publication",
            "link_cmd": matched[0],
            "link_key": link_key,
            "assemble_key": asm_key or pub_key,
            "published_sha256": exe_sha,
            "reasons": reasons,
        }

    # Direct single-step link fixture fallback (ONLY when neither builds nor pending-publications exist)
    matched_direct = []
    for c_row in brep.get("commands", []):
        ec = c_row.get("exit_code")
        if isinstance(ec, bool) or not isinstance(ec, int) or ec != 0:
            continue
        argv = c_row.get("argv", [])
        if "-c" in argv:
            continue
        cmd_cwd = Path(c_row["cwd"]) if c_row.get("cwd") else out_dir
        out_p = _extract_link_output_path(argv, cmd_cwd)
        if out_p == exe_resolved and any(Path(a).name == "runtime.o" or str(a).endswith("/runtime.o") for a in argv):
            matched_direct.append(argv)
    if len(matched_direct) != 1:
        reasons.append(f"expected exactly 1 successful (exit_code=0) direct link command targeting {exe_resolved}, got {len(matched_direct)}")
        return {"ok": False, "mode": "direct_output_path", "link_cmd": None, "published_sha256": exe_sha, "reasons": reasons}
    return {"ok": True, "mode": "direct_output_path", "link_cmd": matched_direct[0], "published_sha256": exe_sha, "reasons": []}


def compile_per_crate_native(
    case_id: str,
    main_source: Path,
    dependencies: list,
    setup_prod: dict,
    mlf_root: Path,
    runner_bin: Path,
    trace_obj: Path,
    out_dir: Path,
    timeout: int = 300,
) -> dict:
    """Compile a multi-crate project via production `mlfpkg build --crate-layout multi --schedule split --link-mode native`.

    Uses `setup_prod['source']`'s `runtime/mlf_runtime.c` (unified with single-crate & fused-IR)
    and verifies every declared provider compiled to native `.o` and was linked into `program`.
    """
    route = "multi-crate-per-crate-native"
    out_dir = Path(out_dir).resolve()
    ws = out_dir / "pkg-ws"
    build_dir = out_dir / "pkg-build"
    cache_dir = out_dir / "pkg-cache"
    for d in (ws, build_dir, cache_dir):
        if d.exists():
            shutil.rmtree(d)
    ws.mkdir(parents=True)

    identity = resolve_setup_identity(setup_prod, mlf_root=mlf_root)
    if not identity.get("identity_ok", True):
        err_msg = "; ".join(identity.get("identity_conflicts", []))
        return {
            "ok": False,
            "status": "toolchain_identity_conflict",
            "compile_route": route,
            "toolchain_identity": identity,
            "error": err_msg,
            "native_provider_verified": False,
        }
    rt_root = _effective_runtime_source(setup_prod, mlf_root)
    emlf = Path(setup_prod["producer"]) / "bin/emlf"
    mlfpkg = Path(setup_prod["producer"]) / "bin/mlfpkg"
    clang = setup_prod["clang"]
    runtime_c = rt_root / "runtime/mlf_runtime.c"
    env = build_runtime_env(setup_prod)
    gc_prefix = resolve_gc_prefix(env, out_dir)
    env["MLF_GC_PREFIX"] = gc_prefix

    mod_to_pkg = {}
    prev_pkg = None
    for dep in dependencies:
        mod = dep["module"]
        pkg = _pkg_name(mod)
        mod_to_pkg[mod] = pkg
        pdir = ws / pkg
        pdir.mkdir(parents=True)
        shutil.copy2(Path(dep["source"]).resolve(), pdir / f"{mod}.hs")
        if "imports" in dep:
            dep_pkgs = [mod_to_pkg[im] for im in dep["imports"] if im in mod_to_pkg]
        elif prev_pkg is not None:
            dep_pkgs = [prev_pkg]
        else:
            dep_pkgs = []
        manifest = {
            "format": 1,
            "name": pkg,
            "version": "0.1.0",
            "source-syntax": "shared-haskell-v1",
            "library": {"modules": {mod: f"{mod}.hs"}},
        }
        if dep_pkgs:
            manifest["dependencies"] = {dp: {"path": f"../{dp}"} for dp in dep_pkgs}
        manifest_toml.write(pdir / "mlf.toml", manifest)
        prev_pkg = pkg

    app_dir = ws / "app"
    app_dir.mkdir(parents=True)
    shutil.copy2(Path(main_source).resolve(), app_dir / "Main.hs")
    all_dep_pkgs = list(mod_to_pkg.values())
    app_manifest = {
        "format": 1,
        "name": "app",
        "version": "0.1.0",
        "source-syntax": "shared-haskell-v1",
        "dependencies": {dp: {"path": f"../{dp}"} for dp in all_dep_pkgs},
        "executables": {
            "program": {
                "main": "Main.hs",
                "source-syntax": "shared-haskell-v1",
                "dependencies": all_dep_pkgs,
            }
        },
    }
    app_manifest_path = app_dir / "mlf.toml"
    manifest_toml.write(app_manifest_path, app_manifest)

    env["MLF_BUILD_RUNNER"] = str(runner_bin.resolve())
    cmd = [
        str(mlfpkg),
        "--manifest", str(app_manifest_path),
        "--compiler", str(emlf),
        "--clang", str(clang),
        "--gc-prefix", gc_prefix,
        "--runtime", str(runtime_c),
        "--build-dir", str(build_dir),
        "--cache-dir", str(cache_dir),
        "--jobs", "1",
        "build",
        "--crate-layout", "multi",
        "--schedule", "split",
        "--link-mode", "native",
    ]
    t0 = time.perf_counter()
    try:
        proc = subprocess.run(cmd, cwd=out_dir, env=env, capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        elapsed = time.perf_counter() - t0
        return {
            "ok": False,
            "status": "compile_timeout",
            "compile_route": route,
            "toolchain_identity": identity,
            "runtime_c_used": str(runtime_c),
            "runtime_c_sha256": sha256_file(runtime_c) if runtime_c.is_file() else None,
            "exit_code": None,
            "compile_seconds": round(elapsed, 4),
            "cmd": cmd,
            "error": f"mlfpkg timed out after {timeout}s",
            "stderr_tail": (exc.stderr.decode("utf-8", errors="replace") if isinstance(exc.stderr, bytes) else (exc.stderr or ""))[-1500:],
            "native_provider_verified": False,
        }
    elapsed = time.perf_counter() - t0
    res = {
        "ok": proc.returncode == 0,
        "status": "ok" if proc.returncode == 0 else f"compile_exit_{proc.returncode}",
        "compile_route": route,
        "toolchain_identity": identity,
        "runtime_c_used": str(runtime_c),
        "runtime_c_sha256": sha256_file(runtime_c) if runtime_c.is_file() else None,
        "exit_code": proc.returncode,
        "compile_seconds": round(elapsed, 4),
        "cmd": cmd,
        "stderr_tail": proc.stderr[-1500:],
    }
    if proc.returncode != 0:
        return res

    exe = build_dir / "bin/program"
    report_path = build_dir / "build-report.json"
    brep = json.loads(report_path.read_text())
    cg = brep.get("codegen", [{}])[0]
    if cg.get("native_report"):
        nd_path = Path(cg["native_report"])
    elif "query_report" in cg:
        nd_path = Path(cg["query_report"]).parent / "native-dependencies.json"
    else:
        nd_path = build_dir / "native-dependencies.json"
    dep_modes = []
    linked_objs = []
    if nd_path.is_file():
        nd = json.loads(nd_path.read_text())
        dep_modes = nd.get("dependency_modes", [])
        linked_objs = nd.get("objects", [])
    elif "dependency_modes" in brep:
        dep_modes = brep["dependency_modes"]

    main_ll = next((str(p) for p in sorted(build_dir.rglob("program.ll")) + sorted(cache_dir.rglob("program.ll"))), None)
    main_o = next((str(p) for p in sorted(build_dir.rglob("program.o")) + sorted(cache_dir.rglob("program.o"))), None)
    crate_artifacts = []
    for obj_row in linked_objs:
        opath = Path(obj_row["path"])
        ll_cand = opath.with_name("library.ll")
        disk_sha = sha256_file(opath) if opath.is_file() else None
        crate_artifacts.append({
            "dependency": obj_row["dependency"],
            "object_path": str(opath),
            "declared_sha256": obj_row.get("sha256"),
            "disk_sha256": disk_sha,
            "object_sha256": disk_sha,
            "llvm_ir_path": str(ll_cand) if ll_cand.is_file() else None,
            "llvm_ir_sha256": sha256_file(ll_cand) if ll_cand.is_file() else None,
        })

    pub_check = _resolve_native_link_command(brep, exe, out_dir, cache_dir)
    link_cmd = pub_check["link_cmd"]

    provider_check = verify_native_providers(all_dep_pkgs, dep_modes, crate_artifacts, link_cmd)
    if not pub_check["ok"]:
        provider_check["ok"] = False
        provider_check["reasons"].extend(pub_check["reasons"])

    traced_bin = out_dir / "program.traced"
    traced_ok = False
    traced_err = ""
    traced_cmd = None
    if link_cmd is not None:
        o_idx = link_cmd.index("-o")
        traced_cmd = [*link_cmd[:o_idx], str(trace_obj), *WRAP_FLAGS, "-o", str(traced_bin)]
        try:
            tp = subprocess.run(traced_cmd, cwd=out_dir, env=env, capture_output=True, text=True, timeout=60)
            traced_ok = tp.returncode == 0
            if not traced_ok:
                traced_err = tp.stderr[-800:]
        except subprocess.TimeoutExpired:
            traced_ok = False
            traced_err = "traced link timed out after 60s"
    else:
        traced_err = "link command not found in build-report.json"

    res.update({
        "build_report": str(report_path),
        "binary": str(exe) if exe.is_file() else None,
        "binary_sha256": sha256_file(exe) if exe.is_file() else None,
        "binary_bytes": exe.stat().st_size if exe.is_file() else None,
        "gc_linkage": check_gc_linkage(exe, env, link_cmd=link_cmd) if exe.is_file() else None,
        "traced_binary": str(traced_bin) if traced_ok else None,
        "traced_gc_linkage": check_gc_linkage(traced_bin, env, link_cmd=traced_cmd) if traced_ok else None,
        "traced_link_cmd": traced_cmd,
        "traced_error": traced_err,
        "dependency_modes": dep_modes,
        "builtin_modes": provider_check["builtin_modes"],
        "provider_verification": provider_check,
        "publication_verification": pub_check,
        "gc_prefix_used": gc_prefix,
        "native_provider_verified": provider_check["ok"],
        "crate_artifacts": crate_artifacts,
        "main_llvm_ir": main_ll,
        "main_llvm_ir_sha256": sha256_file(Path(main_ll)) if main_ll else None,
        "main_object": main_o,
        "main_object_sha256": sha256_file(Path(main_o)) if main_o else None,
        "link_cmd": link_cmd,
    })

    if not provider_check["ok"]:
        res["ok"] = False
        res["compile_route"] = "multi-crate-per-crate-native-fallback"
        res["fallback_reason"] = "; ".join(provider_check["reasons"])
    return res


# =============================================================================
# Pinned Execution with Verified Effective Stack Limit & Real Topology (B1, B5, W2)
# =============================================================================

def _make_env_error_record(
    status: str,
    reason: str,
    requested_stack_kib: int,
    effective_stack_kib=None,
    hard_stack_kib=None,
    pin_cpu: int = None,
) -> dict:
    return {
        "status": status,
        "env_error": reason,
        "exit_code": None,
        "requested_stack_kib": requested_stack_kib,
        "effective_stack_kib": effective_stack_kib,
        "hard_stack_kib": hard_stack_kib,
        "stack_kib": effective_stack_kib,
        "stack_limit_verified": False,
        "pin_cpu": pin_cpu,
        "wall_s": 0.0,
        "cpu_total_s": 0.0,
        "user_s": 0.0,
        "sys_s": 0.0,
        "max_rss_kib": 0,
        "stdout_raw": "",
        "stdout_len": 0,
        "stdout_sha256": hashlib.sha256(b"").hexdigest(),
        "stdout_utf8_valid": True,
        "stderr_tail": reason,
        "freq_khz": None,
        "proc_stat": {},
    }


def run_pinned_once(
    binary: Path,
    argv: list,
    env: dict,
    pin_cpu: int,
    stack_bytes: int = DEFAULT_STACK_BYTES,
    timeout: float = 60.0,
    sample_vmstk: bool = False,
) -> dict:
    """Execute one binary pinned to `pin_cpu` with verified effective RLIMIT_STACK and real SMT telemetry."""
    req_kib = stack_bytes // 1024
    allowed = get_allowed_cpus()
    if pin_cpu not in allowed:
        return _make_env_error_record(
            "env_error:invalid_pin_cpu",
            f"pin_cpu={pin_cpu} is not in allowed affinity {allowed}",
            req_kib,
            pin_cpu=pin_cpu,
        )

    # Pre-check against process hard RLIMIT_STACK so an impossible stack request never silently runs under lower limit
    soft_lim, hard_lim = resource.getrlimit(resource.RLIMIT_STACK)
    soft_kib = None if soft_lim == resource.RLIM_INFINITY else (soft_lim // 1024)
    hard_kib = None if hard_lim == resource.RLIM_INFINITY else (hard_lim // 1024)
    if hard_lim != resource.RLIM_INFINITY and stack_bytes > hard_lim:
        return _make_env_error_record(
            "env_error:stack_limit_unavailable",
            f"requested stack {req_kib} KiB exceeds hard RLIMIT_STACK {hard_kib} KiB (effective {soft_kib} KiB)",
            req_kib,
            effective_stack_kib=soft_kib,
            hard_stack_kib=hard_kib,
            pin_cpu=pin_cpu,
        )

    # Strict `&&` stack & affinity enforcement inside child shell before exec (no `;` silent fallback!)
    shell_script = (
        'req="$1"; shift; '
        'if ! ulimit -s "$req" 2>/dev/null; then '
        f'  echo "{_ENV_ERR_PREFIX}stack_limit:requested=$req:effective=$(ulimit -s):hard=$(ulimit -Hs)" >&2; '
        '  exit 125; '
        'fi; '
        'eff="$(ulimit -s)"; '
        'if [ "$eff" != "$req" ]; then '
        f'  echo "{_ENV_ERR_PREFIX}stack_limit:requested=$req:effective=$eff:hard=$(ulimit -Hs)" >&2; '
        '  exit 125; '
        'fi; '
        f'if ! taskset -c {pin_cpu} true 2>/dev/null; then '
        f'  echo "{_ENV_ERR_PREFIX}invalid_pin_cpu:pin={pin_cpu}" >&2; '
        '  exit 125; '
        'fi; '
        f'exec taskset -c {pin_cpu} "$@"'
    )
    cmd = ["bash", "-c", shell_script, "_", str(req_kib), str(binary), *[str(a) for a in argv]]

    topo = read_smt_siblings(pin_cpu)
    siblings = topo["siblings"]
    sc0 = read_proc_stat_cpu(pin_cpu)
    ss0 = {s: read_proc_stat_cpu(s) for s in siblings}
    freq0 = read_cpu_freq_khz(pin_cpu)

    t0 = time.perf_counter_ns()
    proc = subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, env=env)
    timed_out = False
    max_vmstk_kib = None

    def killer():
        nonlocal timed_out
        timed_out = True
        try:
            proc.kill()
        except OSError:
            pass

    stop_sample = threading.Event()

    def sampler():
        nonlocal max_vmstk_kib
        p_status = Path(f"/proc/{proc.pid}/status")
        while not stop_sample.is_set():
            try:
                txt = p_status.read_text()
                m = re.search(r"^VmStk:\s+(\d+)\s+kB", txt, re.M)
                if m:
                    v = int(m.group(1))
                    if max_vmstk_kib is None or v > max_vmstk_kib:
                        max_vmstk_kib = v
            except OSError:
                break
            time.sleep(0.005)

    timer = threading.Timer(timeout, killer)
    timer.start()
    ts = None
    if sample_vmstk:
        ts = threading.Thread(target=sampler)
        ts.start()
    try:
        out_buf, err_buf = [], []
        t1 = threading.Thread(target=lambda: out_buf.append(proc.stdout.read()))
        t2 = threading.Thread(target=lambda: err_buf.append(proc.stderr.read()))
        t1.start(); t2.start()
        _, status, ru = os.wait4(proc.pid, 0)
        stop_sample.set()
        if ts:
            ts.join()
        t1.join(); t2.join()
    finally:
        timer.cancel()

    wall_s = (time.perf_counter_ns() - t0) / 1e9
    proc.stdout.close(); proc.stderr.close()
    sc1 = read_proc_stat_cpu(pin_cpu)
    ss1 = {s: read_proc_stat_cpu(s) for s in siblings}

    terminated_by_signal = os.WIFSIGNALED(status)
    signal_num = os.WTERMSIG(status) if terminated_by_signal else None
    exit_code = os.waitstatus_to_exitcode(status)
    proc.returncode = exit_code
    stdout_bytes = out_buf[0] if out_buf else b""
    stderr_bytes = err_buf[0] if err_buf else b""
    stderr_txt = stderr_bytes.decode("utf-8", errors="replace")

    # Lossless stdout accounting (W2)
    stdout_sha = hashlib.sha256(stdout_bytes).hexdigest()
    try:
        stdout_txt = stdout_bytes.decode("utf-8")
        stdout_utf8_valid = True
        stdout_b64 = None
    except UnicodeDecodeError:
        stdout_txt = stdout_bytes.decode("utf-8", errors="replace")
        stdout_utf8_valid = False
        stdout_b64 = base64.b64encode(stdout_bytes).decode("ascii")

    # Detect child-reported env errors before classifying normal exits
    if not terminated_by_signal and exit_code == 125 and _ENV_ERR_PREFIX in stderr_txt:
        if f"{_ENV_ERR_PREFIX}invalid_pin_cpu" in stderr_txt:
            return _make_env_error_record(
                "env_error:invalid_pin_cpu",
                stderr_txt.strip()[-400:],
                req_kib,
                effective_stack_kib=soft_kib,
                hard_stack_kib=hard_kib,
                pin_cpu=pin_cpu,
            )
        m = re.search(r"effective=(\S+):hard=(\S+)", stderr_txt)
        eff_val = int(m.group(1)) if (m and m.group(1).isdigit()) else soft_kib
        hard_val = int(m.group(2)) if (m and m.group(2).isdigit()) else hard_kib
        return _make_env_error_record(
            "env_error:stack_limit_unavailable",
            stderr_txt.strip()[-400:],
            req_kib,
            effective_stack_kib=eff_val,
            hard_stack_kib=hard_val,
            pin_cpu=pin_cpu,
        )

    st = "ok"
    if timed_out:
        st = "timeout"
    elif terminated_by_signal and signal_num == 11:
        st = "sigsegv_or_stack_overflow"
    elif terminated_by_signal and signal_num == 9:
        st = "oom_or_sigkill"
    elif terminated_by_signal:
        st = f"signal_{signal_num}"
    elif exit_code != 0:
        st = f"exit_{exit_code}"

    measured_stat = diff_proc_stat(sc0, sc1)
    measured_stat["cpu"] = pin_cpu
    sib_records = []
    for s in siblings:
        sd = diff_proc_stat(ss0[s], ss1[s])
        sd["cpu"] = s
        sib_records.append(sd)

    # `ulimit -s <req>` in bash sets both soft and hard limits of the child to <req>
    rec = {
        "status": st,
        "exit_code": exit_code,
        "terminated_by_signal": terminated_by_signal,
        "signal_num": signal_num,
        "pin_cpu": pin_cpu,
        "requested_stack_kib": req_kib,
        "effective_stack_kib": req_kib,
        "child_soft_stack_kib": req_kib,
        "child_hard_stack_kib": req_kib,
        "parent_hard_stack_kib": hard_kib,
        "hard_stack_kib": req_kib,
        "stack_kib": req_kib,
        "stack_limit_verified": True,
        "wall_s": round(wall_s, 6),
        "cpu_total_s": round(ru.ru_utime + ru.ru_stime, 6),
        "user_s": round(ru.ru_utime, 6),
        "sys_s": round(ru.ru_stime, 6),
        "max_rss_kib": ru.ru_maxrss,
        "stdout_raw": stdout_txt,
        "stdout_len": len(stdout_bytes),
        "stdout_sha256": stdout_sha,
        "stdout_utf8_valid": stdout_utf8_valid,
        "stderr_tail": stderr_txt[-4096:],
        "freq_khz": freq0,
        "proc_stat": {
            "measured_cpu": measured_stat,
            "sibling_topology_status": topo["status"],
            "siblings": sib_records,
        },
    }
    if not stdout_utf8_valid:
        rec["stdout_base64"] = stdout_b64
    if sample_vmstk:
        rec["sampled_max_vmstk_kib"] = max_vmstk_kib
    return rec


# =============================================================================
# Diagnostics, Strict Slopes, and Per-(Lane, Scale) Interleaved Measurement
# =============================================================================

def run_diagnostics(
    ghc_bin: Path,
    mlf_traced: Path,
    run_args: list,
    expected_stdout: str,
    env: dict,
    pin_cpu: int,
    stack_bytes: int,
    diag_dir: Path,
    expected_exit: int = 0,
    mlf_args: list = None,
    mlf_expected_stdout: str = None,
) -> dict:
    """Run separate untimed GHC `+RTS -s` and MLF `trace_native_allocations.c` replays, verifying exact stdout."""
    diag = {"complete": False}
    ghc_ok = False
    g = run_pinned_once(ghc_bin, [*run_args, "+RTS", "-s"], env, pin_cpu, stack_bytes, timeout=90.0)
    if g["exit_code"] == expected_exit and g["stdout_raw"] == expected_stdout and g.get("stack_limit_verified"):
        diag["ghc_rts"] = parse_ghc_rts_stats(g["stderr_tail"])
        diag["ghc_rts"]["stdout_verified"] = True
        ghc_ok = True
    else:
        diag["ghc_rts"] = {"error": g["status"], "exit_code": g["exit_code"], "stdout_verified": g["stdout_raw"] == expected_stdout}

    m_argv = mlf_args if mlf_args is not None else run_args
    m_exp = mlf_expected_stdout if mlf_expected_stdout is not None else expected_stdout
    mlf_ok = False
    if mlf_traced and mlf_traced.is_file():
        diag_dir.mkdir(parents=True, exist_ok=True)
        cfile = diag_dir / f"census-{time.time_ns()}.json"
        tenv = dict(env, MLF67_GC_CENSUS=str(cfile))
        m = run_pinned_once(mlf_traced, m_argv, tenv, pin_cpu, stack_bytes, timeout=180.0)
        if m["exit_code"] == expected_exit and m["stdout_raw"] == m_exp and m.get("stack_limit_verified") and cfile.is_file():
            c = json.loads(cfile.read_text())
            c["traced_wall_s"] = m["wall_s"]
            c["stdout_verified"] = True
            c["env_new_total"] = sum(c.get("env_width", []))
            c["env_new_w1"] = c.get("env_width", [0, 0])[1]
            c["thunk_new_total"] = sum(c.get("thunk_new_width", []))
            c["ctor_alloc_total"] = sum(c.get("constructor_allocate_width", []))
            diag["mlf_trace"] = c
            cfile.unlink(missing_ok=True)
            mlf_ok = True
        else:
            diag["mlf_trace"] = {"error": m["status"], "exit_code": m["exit_code"], "stdout_verified": m["stdout_raw"] == m_exp}
    else:
        diag["mlf_trace"] = {"error": "traced_binary_missing", "stdout_verified": False}
    diag["complete"] = ghc_ok and mlf_ok
    return diag


def _lane_spec(sp: dict, lane: str) -> tuple:
    args = sp.get(f"{lane}_args", sp["args"])
    exp = sp.get(f"{lane}_expected", sp["expected"])
    n_val = sp.get(f"{lane}_n", sp.get("n"))
    exp_exit = sp.get("expected_exit", 0)
    return args, exp, n_val, exp_exit


def _argv_varies_only_in_n(points: list, lane: str) -> tuple:
    """Verify across (n0, n1, n2) points that all argv tokens except a single N slot stay identical."""
    argv_list = []
    n_list = []
    for sp in points:
        args, _, n_val, _ = _lane_spec(sp, lane)
        argv_list.append([str(a) for a in args])
        n_list.append(str(n_val))
    lengths = {len(a) for a in argv_list}
    if len(lengths) != 1:
        return False, f"argv lengths differ across {lane} slope points: {argv_list}"
    argc = next(iter(lengths))
    if argc == 0:
        return True, None
    varying_positions = []
    for pos in range(argc):
        vals = [a[pos] for a in argv_list]
        if len(set(vals)) > 1:
            varying_positions.append((pos, vals))
    if not varying_positions:
        return False, f"no argv slot varies with N across {lane} slope points"
    if len(varying_positions) != 1:
        return False, f"multiple argv slots vary across {lane} slope points: {varying_positions}"
    _, vals = varying_positions[0]
    if vals != n_list:
        return False, f"varying argv slot {vals} does not match declared N values {n_list}"
    return True, None


def _evaluate_slopes(scale_specs: list, per_scale: dict, min_slope_wall_s: float = DEFAULT_MIN_SLOPE_WALL_S) -> dict:
    """Compute startup-subtracted two-point slopes ONLY when strict preconditions hold (Blocker 3)."""
    if any(sp.get("slope_eligible") is False for sp in scale_specs):
        return {"status": "ineligible_varying_workload", "reason": "scale_specs explicitly marked slope_eligible=False"}

    fixed_sets = [sp.get("slope_fixed_params") for sp in scale_specs if "slope_fixed_params" in sp]
    if fixed_sets:
        first = fixed_sets[0]
        if any(fp != first for fp in fixed_sets[1:]):
            return {
                "status": "ineligible_varying_workload",
                "reason": f"non-n workload parameters vary across scales: {fixed_sets}",
            }

    g_zero = [sp for sp in scale_specs if _lane_spec(sp, "ghc")[2] == 0 and per_scale[sp["scale"]]["ghc_status"] == "ok"]
    m_zero = [sp for sp in scale_specs if _lane_spec(sp, "mlf")[2] == 0 and per_scale[sp["scale"]]["mlf_status"] == "ok"]
    if not g_zero or not m_zero:
        return {
            "status": "ineligible_no_zero_point",
            "reason": "net slope requires a verified N=0 zero-point baseline for both lanes",
        }

    g_pos = [
        sp for sp in scale_specs
        if isinstance(_lane_spec(sp, "ghc")[2], int) and _lane_spec(sp, "ghc")[2] > 0
        and per_scale[sp["scale"]]["ghc_status"] == "ok"
        and "summary" in per_scale[sp["scale"]]
        and per_scale[sp["scale"]]["summary"].get("ghc_wall_median_s") is not None
    ]
    m_pos = [
        sp for sp in scale_specs
        if isinstance(_lane_spec(sp, "mlf")[2], int) and _lane_spec(sp, "mlf")[2] > 0
        and per_scale[sp["scale"]]["mlf_status"] == "ok"
        and "summary" in per_scale[sp["scale"]]
        and per_scale[sp["scale"]]["summary"].get("mlf_wall_median_s") is not None
    ]
    if len(g_pos) < 2 or len(m_pos) < 2:
        return {
            "status": "ineligible_insufficient_points",
            "reason": f"need >=2 passing positive points per lane (got ghc={len(g_pos)}, mlf={len(m_pos)})",
        }

    gs0, gs1, gs2 = g_zero[0], g_pos[-2], g_pos[-1]
    ms0, ms1, ms2 = m_zero[0], m_pos[-2], m_pos[-1]
    for lane_name, pts in (("ghc", [gs0, gs1, gs2]), ("mlf", [ms0, ms1, ms2])):
        ok_argv, why_argv = _argv_varies_only_in_n(pts, lane_name)
        if not ok_argv:
            return {"status": "ineligible_varying_workload", "reason": why_argv}
    gn1, gn2 = _lane_spec(gs1, "ghc")[2], _lane_spec(gs2, "ghc")[2]
    mn1, mn2 = _lane_spec(ms1, "mlf")[2], _lane_spec(ms2, "mlf")[2]
    if gn2 <= gn1 or mn2 <= mn1:
        return {"status": "ineligible_non_increasing_n", "reason": f"non-increasing N: ghc=({gn1},{gn2}) mlf=({mn1},{mn2})"}

    gm1, gm2 = per_scale[gs1["scale"]]["summary"], per_scale[gs2["scale"]]["summary"]
    mm1, mm2 = per_scale[ms1["scale"]]["summary"], per_scale[ms2["scale"]]["summary"]
    g_t2 = gm2["ghc_wall_median_s"]
    m_t2 = mm2["mlf_wall_median_s"]
    g_w_sl = compute_two_point_slope(gn1, gm1["ghc_wall_median_s"], gn2, g_t2)
    m_w_sl = compute_two_point_slope(mn1, mm1["mlf_wall_median_s"], mn2, m_t2)
    g_c_sl = compute_two_point_slope(gn1, gm1["ghc_cpu_median_s"], gn2, gm2["ghc_cpu_median_s"])
    m_c_sl = compute_two_point_slope(mn1, mm1["mlf_cpu_median_s"], mn2, mm2["mlf_cpu_median_s"])

    raw_wall_ratio = round(m_w_sl / g_w_sl, 4) if (g_w_sl and g_w_sl > 0 and m_w_sl is not None and m_w_sl > 0) else None
    raw_cpu_ratio = round(m_c_sl / g_c_sl, 4) if (g_c_sl and g_c_sl > 0 and m_c_sl is not None and m_c_sl > 0) else None

    if g_w_sl is None or m_w_sl is None or g_w_sl <= 0 or m_w_sl <= 0:
        slope_status = "non_positive_slope"
        wall_ratio = None
        cpu_ratio = None
    elif g_t2 < min_slope_wall_s or m_t2 < min_slope_wall_s:
        slope_status = "under_resolved_denominator"
        wall_ratio = None
        cpu_ratio = None
    else:
        slope_status = "ok"
        wall_ratio = raw_wall_ratio
        cpu_ratio = raw_cpu_ratio

    return {
        "status": slope_status,
        "min_slope_wall_s": min_slope_wall_s,
        "ghc_n1": gn1,
        "ghc_n2": gn2,
        "mlf_n1": mn1,
        "mlf_n2": mn2,
        "ghc_t2_wall_s": g_t2,
        "mlf_t2_wall_s": m_t2,
        "ghc_wall_ns_per_iter": g_w_sl,
        "mlf_wall_ns_per_iter": m_w_sl,
        "wall_slope_ratio_mlf_over_ghc": wall_ratio,
        "wall_slope_ratio_unvalidated": raw_wall_ratio,
        "ghc_cpu_ns_per_iter": g_c_sl,
        "mlf_cpu_ns_per_iter": m_c_sl,
        "cpu_slope_ratio_mlf_over_ghc": cpu_ratio,
        "cpu_slope_ratio_unvalidated": raw_cpu_ratio,
    }


def _execute_interleaved_cohort(
    ghc_bin: Path,
    mlf_bin: Path,
    scale_specs: list,
    env: dict,
    pin_cpu: int,
    stack_bytes: int,
    blocks: int,
    timeout: float,
    sample_vmstk: bool = False,
    min_slope_wall_s: float = DEFAULT_MIN_SLOPE_WALL_S,
) -> dict:
    """Run independent per-(lane, scale) warmups + jointly interleaved counterbalanced blocks (Blocker 1).

    A failure in one `(lane, scale)` cell NEVER aborts other scales or the other lane.
    """
    spec_by_label = {sp["scale"]: sp for sp in scale_specs}
    warmups = {}
    cells = {(lane, sp["scale"]): [] for sp in scale_specs for lane in ("ghc", "mlf")}
    cell_status = {}
    cell_reason = {}
    cell_meta = {}

    def _record_failure(lane: str, lbl: str, phase: str, rec: dict, status_str: str, reason: str, kind: str):
        cell_status[(lane, lbl)] = status_str
        cell_reason[(lane, lbl)] = reason
        cell_meta[(lane, lbl)] = {
            "phase": phase,
            "failure_kind": kind,
            "exit_code": rec.get("exit_code"),
            "terminated_by_signal": bool(rec.get("terminated_by_signal")),
            "signal_num": rec.get("signal_num"),
        }

    # 1. Independent warmup + exact oracle check for EVERY (lane, scale)
    for sp in scale_specs:
        lbl = sp["scale"]
        for lane, bpath in (("ghc", ghc_bin), ("mlf", mlf_bin)):
            l_args, l_exp, _, exp_exit = _lane_spec(sp, lane)
            w = run_pinned_once(bpath, l_args, env, pin_cpu, stack_bytes, timeout, sample_vmstk=(sample_vmstk and lane == "mlf"))
            warmups[f"{lane}:{lbl}"] = w
            if not w.get("stack_limit_verified"):
                _record_failure(lane, lbl, "warmup", w, w["status"], w.get("env_error") or f"stack limit not verified ({w['status']})", "env_error")
            elif w["exit_code"] != exp_exit:
                fkind = "sigsegv_signal" if (w.get("terminated_by_signal") and w.get("signal_num") == 11) else ("signal" if w.get("terminated_by_signal") else "exit_code")
                _record_failure(lane, lbl, "warmup", w, f"{lane}_failed_warmup:{w['status']}", f"{lane} warmup exit={w['exit_code']} expected={exp_exit} ({w['status']})", fkind)
            elif w["stdout_raw"] != l_exp:
                _record_failure(lane, lbl, "warmup", w, f"{lane}_failed_warmup:stdout_mismatch", f"{lane} warmup stdout mismatch on {lbl}", "stdout_mismatch")
            else:
                cell_status[(lane, lbl)] = "ok"

    # 2. Jointly interleaved schedule over all cells that passed warmup
    passing_cells = {k for k, st in cell_status.items() if st == "ok"}
    full_schedule = build_interleaved_schedule(["ghc", "mlf"], [sp["scale"] for sp in scale_specs], blocks=blocks)
    active_schedule = [item for item in full_schedule if (item["lane"], item["scale"]) in passing_cells]

    for order_idx, item in enumerate(active_schedule):
        lane = item["lane"]
        lbl = item["scale"]
        if cell_status[(lane, lbl)] != "ok":
            continue
        sp = spec_by_label[lbl]
        l_args, l_exp, _, exp_exit = _lane_spec(sp, lane)
        bpath = ghc_bin if lane == "ghc" else mlf_bin
        r = run_pinned_once(bpath, l_args, env, pin_cpu, stack_bytes, timeout, sample_vmstk=(sample_vmstk and lane == "mlf"))
        r["order"] = order_idx
        r["block"] = item["block"]
        r["half"] = item["half"]
        cells[(lane, lbl)].append(r)
        if not r.get("stack_limit_verified"):
            _record_failure(lane, lbl, "timed", r, r["status"], r.get("env_error") or f"stack limit not verified ({r['status']})", "env_error")
        elif r["exit_code"] != exp_exit:
            fkind = "sigsegv_signal" if (r.get("terminated_by_signal") and r.get("signal_num") == 11) else ("signal" if r.get("terminated_by_signal") else "exit_code")
            _record_failure(lane, lbl, "timed", r, f"{lane}_failed_timed:{r['status']}", f"{lane} timed exit={r['exit_code']} expected={exp_exit} ({r['status']})", fkind)
        elif r["stdout_raw"] != l_exp:
            _record_failure(lane, lbl, "timed", r, f"{lane}_failed_timed:stdout_mismatch", f"{lane} timed stdout mismatch on {lbl}", "stdout_mismatch")

    # 3. Summarize each scale independently
    per_scale = {}
    failed_cells = []
    effective_stack_kibs = set()
    for w in warmups.values():
        if w.get("effective_stack_kib") is not None:
            effective_stack_kibs.add(w["effective_stack_kib"])

    for sp in scale_specs:
        lbl = sp["scale"]
        g_args, g_exp, g_n, exp_exit = _lane_spec(sp, "ghc")
        m_args, m_exp, m_n, _ = _lane_spec(sp, "mlf")
        g_st = cell_status[("ghc", lbl)]
        m_st = cell_status[("mlf", lbl)]
        g_runs = cells[("ghc", lbl)]
        m_runs = cells[("mlf", lbl)]
        same_inputs = (list(map(str, g_args)) == list(map(str, m_args)) and g_exp == m_exp)

        if g_st != "ok":
            failed_cells.append({"lane": "ghc", "scale": lbl, "status": g_st, "reason": cell_reason.get(("ghc", lbl)), **cell_meta.get(("ghc", lbl), {})})
        if m_st != "ok":
            failed_cells.append({"lane": "mlf", "scale": lbl, "status": m_st, "reason": cell_reason.get(("mlf", lbl)), **cell_meta.get(("mlf", lbl), {})})

        scale_st = "ok" if (g_st == "ok" and m_st == "ok") else (m_st if m_st != "ok" else g_st)
        row = {
            "scale": lbl,
            "n": g_n if g_n == m_n else {"ghc": g_n, "mlf": m_n},
            "args": [str(a) for a in g_args] if same_inputs else {"ghc": [str(a) for a in g_args], "mlf": [str(a) for a in m_args]},
            "expected_stdout": g_exp if same_inputs else {"ghc": g_exp, "mlf": m_exp},
            "expected_exit": exp_exit,
            "status": scale_st,
            "ghc_status": g_st,
            "mlf_status": m_st,
            "ghc_warmup": warmups[f"ghc:{lbl}"],
            "mlf_warmup": warmups[f"mlf:{lbl}"],
            "ghc_runs": g_runs,
            "mlf_runs": m_runs,
        }
        summary = {}
        if g_st == "ok" and g_runs:
            gw = statistics.median([x["wall_s"] for x in g_runs])
            gc = statistics.median([x["cpu_total_s"] for x in g_runs])
            summary["ghc_wall_median_s"] = round(gw, 6)
            summary["ghc_cpu_median_s"] = round(gc, 6)
            summary["ghc_max_rss_kib_median"] = int(statistics.median([x["max_rss_kib"] for x in g_runs]))
        if m_st == "ok" and m_runs:
            mw = statistics.median([x["wall_s"] for x in m_runs])
            mc = statistics.median([x["cpu_total_s"] for x in m_runs])
            summary["mlf_wall_median_s"] = round(mw, 6)
            summary["mlf_cpu_median_s"] = round(mc, 6)
            summary["mlf_max_rss_kib_median"] = int(statistics.median([x["max_rss_kib"] for x in m_runs]))
            stk_vals = [x.get("sampled_max_vmstk_kib") for x in m_runs if x.get("sampled_max_vmstk_kib") is not None]
            if stk_vals:
                summary["mlf_sampled_max_vmstk_kib"] = max(stk_vals)
        if g_st == "ok" and m_st == "ok" and g_runs and m_runs and same_inputs:
            gw = summary["ghc_wall_median_s"]
            gc = summary["ghc_cpu_median_s"]
            summary["wall_ratio_mlf_over_ghc"] = round(summary["mlf_wall_median_s"] / gw, 4) if gw > 0 else None
            summary["cpu_ratio_mlf_over_ghc"] = round(summary["mlf_cpu_median_s"] / gc, 4) if gc > 0 else None
        else:
            if summary:
                summary["wall_ratio_mlf_over_ghc"] = None
                summary["cpu_ratio_mlf_over_ghc"] = None
        if summary:
            row["summary"] = summary
        per_scale[lbl] = row

    if not failed_cells:
        cohort_status = "ok"
    else:
        # Never allow an expected SIGSEGV on one input to mask a non-SIGSEGV or GHC failure on another!
        non_sigsegv = [
            fc for fc in failed_cells
            if not (fc.get("lane") == "mlf" and fc.get("failure_kind") == "sigsegv_signal")
        ]
        cohort_status = non_sigsegv[0]["status"] if non_sigsegv else failed_cells[0]["status"]
    failure_reason = None if not failed_cells else "; ".join(f"{fc['lane']}:{fc['scale']}={fc['status']}" for fc in failed_cells)
    slopes = _evaluate_slopes(scale_specs, per_scale, min_slope_wall_s=min_slope_wall_s) if cohort_status == "ok" else None
    eff_kib = next(iter(effective_stack_kibs)) if len(effective_stack_kibs) == 1 else sorted(effective_stack_kibs)

    return {
        "requested_stack_kib": stack_bytes // 1024,
        "effective_stack_kib": eff_kib,
        "stack_kib": eff_kib,
        "status": cohort_status,
        "failure_reason": failure_reason,
        "failed_cells": failed_cells,
        "scales": per_scale,
        "slopes": slopes,
        "warmups": warmups,
        "schedule_len": len(active_schedule),
    }


def _summarize_gc_survival(diagnostics: dict, run_diag: bool, scale_specs: list = None) -> dict:
    """Explicitly compare non-zero/long scales against the zero/first baseline scale for GC growth."""
    if not run_diag:
        return {"status": "not_collected_diagnostics_skipped", "verified": False, "observed_gc": False, "gc_numbers_by_scale": {}}
    if not diagnostics:
        return {"status": "not_collected_no_diagnostics", "verified": False, "observed_gc": False, "gc_numbers_by_scale": {}}
    gc_by_scale = {}
    any_missing = False
    for sc, d in diagnostics.items():
        tr = d.get("mlf_trace") or {}
        if tr.get("stdout_verified") and tr.get("gc_number_at_exit") is not None:
            gc_by_scale[sc] = {
                "gc_number_at_exit": tr["gc_number_at_exit"],
                "gc_total_allocated_bytes": tr.get("gc_total_allocated_bytes"),
                "closures": tr.get("closures"),
            }
        else:
            any_missing = True
    if any_missing or not gc_by_scale:
        return {"status": "not_collected_trace_failed", "verified": False, "observed_gc": False, "gc_numbers_by_scale": gc_by_scale}

    ordered_scales = list(gc_by_scale.keys())
    baseline_scale = ordered_scales[0]
    nonzero_scales = ordered_scales[1:]
    if scale_specs:
        zero_cands = [sp["scale"] for sp in scale_specs if _lane_spec(sp, "mlf")[2] == 0 and sp["scale"] in gc_by_scale]
        pos_cands = [
            sp["scale"] for sp in scale_specs
            if isinstance(_lane_spec(sp, "mlf")[2], int) and _lane_spec(sp, "mlf")[2] > 0 and sp["scale"] in gc_by_scale
        ]
        if zero_cands:
            baseline_scale = zero_cands[0]
            nonzero_scales = pos_cands if pos_cands else [s for s in ordered_scales if s != baseline_scale]

    baseline_gc = gc_by_scale[baseline_scale]["gc_number_at_exit"]
    nonzero_gcs = [gc_by_scale[s]["gc_number_at_exit"] for s in nonzero_scales]
    all_gcs = [v["gc_number_at_exit"] for v in gc_by_scale.values()]
    min_gc, max_gc = min(all_gcs), max(all_gcs)
    max_nonzero_gc = max(nonzero_gcs) if nonzero_gcs else baseline_gc
    final_scale = ordered_scales[-1]
    final_gc = gc_by_scale[final_scale]["gc_number_at_exit"]

    observed_gc = max_gc >= 1
    growth_over_baseline = bool(nonzero_gcs) and (max_nonzero_gc > baseline_gc)
    if growth_over_baseline:
        status = "observed_gc_growth_over_baseline"
    elif max_gc > min_gc:
        status = "observed_gc_variation_without_growth"
    elif observed_gc:
        status = "observed_gc_activity_constant"
    else:
        status = "no_gc_observed"
    return {
        "status": status,
        "verified": growth_over_baseline,
        "observed_gc": observed_gc,
        "baseline_scale": baseline_scale,
        "baseline_gc_number": baseline_gc,
        "final_scale": final_scale,
        "final_gc_number": final_gc,
        "max_nonzero_gc_number": max_nonzero_gc,
        "gc_numbers_by_scale": gc_by_scale,
        "min_gc_number": min_gc,
        "max_gc_number": max_gc,
    }


def measure_probe_interleaved(
    case_id: str,
    compile_route: str,
    ghc_bin: Path,
    mlf_bin: Path,
    mlf_traced: Path,
    scale_specs: list,
    setup_prod: dict,
    pin_cpu: int,
    blocks: int = 2,
    timeout: float = 60.0,
    run_diag: bool = True,
    diag_dir: Path = None,
    allow_large_stack_diagnostic: bool = True,
    link_cmd: list = None,
    traced_link_cmd: list = None,
    min_slope_wall_s: float = DEFAULT_MIN_SLOPE_WALL_S,
) -> dict:
    """Measure all scales of one probe using jointly interleaved counterbalanced blocks.

    Invariants:
      - `default_8m` runs EVERY `(lane, scale)` independently and is NEVER overwritten by `diagnostic_512m`.
      - Top-level `status` strictly mirrors `default_8m['status']`.
      - Stack threshold search runs for every actual failing `(lane, scale)` cell that passes under 512 MiB.
    """
    assert compile_route in COMPILE_ROUTES
    env = build_runtime_env(setup_prod)

    default_8m = _execute_interleaved_cohort(
        ghc_bin, mlf_bin, scale_specs, env, pin_cpu, DEFAULT_STACK_BYTES, blocks, timeout,
        sample_vmstk=False, min_slope_wall_s=min_slope_wall_s,
    )

    sigsegv_cells = [
        fc for fc in default_8m.get("failed_cells", [])
        if fc.get("failure_kind") == "sigsegv_signal"
        or (fc.get("terminated_by_signal") is True and fc.get("signal_num") == 11)
    ]
    diagnostic_512m = None
    stack_search_traces = {}
    stack_search_trace = None
    diag_stack = DEFAULT_STACK_BYTES

    if sigsegv_cells and allow_large_stack_diagnostic:
        diagnostic_512m = _execute_interleaved_cohort(
            ghc_bin, mlf_bin, scale_specs, env, pin_cpu, DIAGNOSTIC_STACK_BYTES, blocks, timeout,
            sample_vmstk=True, min_slope_wall_s=min_slope_wall_s,
        )
        if diagnostic_512m["status"] == "ok":
            diag_stack = DIAGNOSTIC_STACK_BYTES
        spec_by_label = {sp["scale"]: sp for sp in scale_specs}
        for fc in sigsegv_cells:
            lane = fc["lane"]
            lbl = fc["scale"]
            if diagnostic_512m["scales"][lbl].get(f"{lane}_status") != "ok":
                continue
            sp = spec_by_label[lbl]
            bpath = ghc_bin if lane == "ghc" else mlf_bin
            l_args, l_exp, _, exp_exit = _lane_spec(sp, lane)
            lo, hi = 8, 512
            probes = []
            while hi - lo > 4:
                mid = (lo + hi) // 2
                rp = run_pinned_once(bpath, l_args, env, pin_cpu, mid * 1024 * 1024, timeout=timeout)
                passed = (rp.get("stack_limit_verified") and rp["exit_code"] == exp_exit and rp["stdout_raw"] == l_exp)
                probes.append({
                    "stack_mib": mid,
                    "effective_stack_kib": rp.get("effective_stack_kib"),
                    "exit_code": rp["exit_code"],
                    "status": rp["status"],
                    "stdout_ok": passed,
                })
                if passed:
                    hi = mid
                else:
                    lo = mid
            tr_obj = {"lane": lane, "scale": lbl, "min_passing_mib_upper_bound": hi, "probes": probes}
            stack_search_traces[f"{lane}:{lbl}"] = tr_obj
            stack_search_trace = tr_obj

    diagnostics = {}
    if not run_diag:
        diag_status = "skipped_by_flag"
    elif default_8m["status"] == "ok" or (diagnostic_512m and diagnostic_512m["status"] == "ok"):
        for sp in scale_specs:
            g_args, g_exp, _, exp_exit = _lane_spec(sp, "ghc")
            m_args, m_exp, _, _ = _lane_spec(sp, "mlf")
            diagnostics[sp["scale"]] = run_diagnostics(
                ghc_bin, mlf_traced, g_args, g_exp, env, pin_cpu, diag_stack,
                (diag_dir or Path(mlf_bin).parent / "diag") / sp["scale"],
                expected_exit=exp_exit,
                mlf_args=m_args,
                mlf_expected_stdout=m_exp,
            )
        diag_status = "complete" if (diagnostics and all(d.get("complete") for d in diagnostics.values())) else "incomplete_missing_trace"
    else:
        diag_status = "not_run_due_to_failure"

    gc_survival = _summarize_gc_survival(diagnostics, run_diag=run_diag, scale_specs=scale_specs)

    return {
        "case_id": case_id,
        "compile_route": compile_route,
        "status": default_8m["status"],  # Strictly mirrors default_8m; NEVER overwritten by diagnostic_512m!
        "ghc_binary": str(ghc_bin),
        "ghc_binary_sha256": sha256_file(ghc_bin),
        "mlf_binary": str(mlf_bin),
        "mlf_binary_sha256": sha256_file(mlf_bin),
        "gc_linkage": check_gc_linkage(mlf_bin, env, link_cmd=link_cmd),
        "link_cmd": link_cmd,
        "traced_gc_linkage": check_gc_linkage(mlf_traced, env, link_cmd=traced_link_cmd) if mlf_traced else None,
        "traced_link_cmd": traced_link_cmd,
        "default_8m": default_8m,
        "diagnostic_512m": diagnostic_512m,
        "stack_search_trace": stack_search_trace,
        "stack_search_traces": stack_search_traces,
        "diagnostics_status": diag_status,
        "gc_survival_evidence": gc_survival,
        "diagnostics": diagnostics,
    }
