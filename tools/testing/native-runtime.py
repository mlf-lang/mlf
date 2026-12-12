#!/usr/bin/env python3
"""Compile and run standalone C runtime ABI, GC_DEBUG, and ASan/UBSan suites."""

from concurrent.futures import ThreadPoolExecutor
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import platform
import shlex
import shutil
import subprocess
import sys
import threading

ROOT = Path(__file__).resolve().parents[2]
RUNTIME_C = ROOT / "runtime/mlf_runtime.c"

PROFILES = {
    "compact": ["-O2"],
    "o0": ["-O0"],
    "debug": ["-O2", "-DGC_DEBUG"],
    "debug-replacement": ["-O2", "-DGC_DEBUG_REPLACEMENT"],
    "audit": ["-O2", "-DMLF_ALLOCATION_AUDIT"],
    "asan-ubsan": [
        "-O1",
        "-g",
        "-fno-omit-frame-pointer",
        "-fsanitize=address,undefined",
        "-fno-sanitize-recover=undefined",
    ],
}

BASE_CFLAGS = ["-std=c11", "-Wall", "-Wextra", "-Werror", "-Iruntime"]

ST_ERRORS = [
    ("negative-size", "invalid array length"),
    ("huge-size", "invalid array length"),
    ("zero-read", "array index out of bounds"),
    ("negative-read", "array index out of bounds"),
    ("past-read", "array index out of bounds"),
    ("huge-read", "array index out of bounds"),
    ("negative-write", "array index out of bounds"),
    ("past-write", "array index out of bounds"),
    ("huge-write", "array index out of bounds"),
    ("ignored-invalid-read", "array index out of bounds"),
    ("io-as-st", "invalid value for runtime operation"),
    ("nested-io-as-st", "invalid value for runtime operation"),
    ("st-as-io", "invalid value for runtime operation"),
    ("int-array-as-st", "invalid value for runtime operation"),
    ("st-array-as-io", "invalid value for runtime operation"),
    ("null-return", "invalid environment write"),
    ("wrong-arity", "unary primitive arity mismatch"),
    ("demand-poison", "runtime ST: forced a lazy element"),
    ("cycle", "cyclic evaluation of a recursive binding"),
    ("direct-wrong-length", "invalid value for runtime operation"),
    ("direct-null-initial", "missing runtime value"),
    ("direct-null-stored", "missing runtime value"),
    ("direct-negative-size", "invalid array length"),
    ("direct-huge-size", "invalid array length"),
    ("direct-zero-read", "array index out of bounds"),
    ("direct-negative-read", "array index out of bounds"),
    ("direct-past-read", "array index out of bounds"),
    ("direct-huge-read", "array index out of bounds"),
    ("direct-negative-write", "array index out of bounds"),
    ("direct-past-write", "array index out of bounds"),
    ("direct-huge-write", "array index out of bounds"),
    ("direct-io-as-st", "invalid value for runtime operation"),
    ("direct-nested-io-as-st", "invalid value for runtime operation"),
    ("direct-int-array-as-st", "invalid value for runtime operation"),
]

VALUE_ERRORS = [
    *[(m, "string index out of bounds") for m in (
        "string-ascii-negative-index", "string-ascii-past-index", "string-ascii-huge-index",
        "string-empty-index", "string-mixed-negative-index", "string-mixed-past-index",
        "string-mixed-huge-index", "string-sparse-negative-index", "string-sparse-past-index",
        "string-sparse-huge-index",
    )],
    *[(m, "string slice out of bounds") for m in (
        "string-ascii-negative-offset", "string-ascii-past-offset", "string-ascii-negative-count",
        "string-ascii-past-count", "string-ascii-huge-count", "string-empty-past-count",
        "string-mixed-negative-offset", "string-mixed-past-offset", "string-mixed-negative-count",
        "string-mixed-past-count", "string-mixed-huge-count", "string-sparse-past-offset",
        "string-sparse-past-count",
    )],
    *[(m, "invalid Unicode scalar") for m in (
        "string-invalid-prefix", "string-invalid-surrogate-index", "string-invalid-surrogate-slice",
        "string-invalid-overlong", "string-invalid-truncated", "string-invalid-stray",
        "string-invalid-range", "string-invalid-after-nul",
    )],
    ("capture-null-code", "missing native code"),
    ("capture-overflow", "environment too large"),
    ("negative-tag", "invalid constructor descriptor"),
    ("null-fields", "invalid constructor descriptor"),
    ("overapplication", "constructor overapplication"),
    ("field-bounds", "invalid environment read"),
    ("cycle-hole", "cyclic evaluation of a recursive binding"),
    ("cycle-pair", "cyclic evaluation of a recursive binding"),
    ("cycle-thunk", "cyclic evaluation of a recursive binding"),
]

MULTI_APPLY_ERRORS = [
    ("null-desc", "missing native multi-argument code"),
    ("bad-arity-1", "missing native multi-argument code"),
    ("bad-arity-5", "missing native multi-argument code"),
    ("null-enter", "missing native multi-argument code"),
    ("non-function", "application of a non-function"),
    ("null-fn", "missing runtime value"),
]

DIRECT_PRIM_CTOR_ERRORS = [
    ("over-prim-1", "application of a non-function"),
    ("over-prim-2", "application of a non-function"),
    ("over-prim-2-left-err", "missing runtime value"),
    ("over-ctor-1", "application of a non-function"),
    ("over-ctor-2", "application of a non-function"),
    ("over-ctor-3", "constructor overapplication"),
    ("over-ctor-3-from-pap", "constructor overapplication"),
    ("seq-first-poison", "missing runtime value"),
]

BYTE_ARRAY_EQUAL_ERRORS = [
    ("left", "left-demand"),
    ("right", "right-demand"),
    ("wrong-left", "invalid value for runtime operation"),
    ("wrong-right", "invalid value for runtime operation"),
]

UTF8_LENGTH_ERRORS = [
    ("bottom", "text-first"),
    ("wrong-type", "invalid value for runtime operation"),
    ("invalid-utf8", "invalid Unicode scalar"),
    ("overflow", "string too large"),
]

STRING_CONCAT_ERRORS = [
    ("list-bottom", "list-first"),
    ("head-before-tail", "head-first"),
    ("later-head-before-tail", "second-head"),
    ("tail-bottom", "tail-second"),
    ("wrong-list", "expected canonical string list"),
    ("improper-tail", "expected canonical string list"),
    ("wrong-head", "invalid value for runtime operation"),
    ("overflow-total", "string too large"),
    ("overflow-wrap", "string too large"),
    ("overflow-before-tail", "string too large"),
]

STRING_FIELDS_ERRORS = [
    ("list-bottom", "list-first"),
    ("head-before-tail", "head-first"),
    ("later-head-before-tail", "second-head"),
    ("tail-bottom", "tail-second"),
    ("wrong-list", "expected canonical string list"),
    ("improper-tail", "expected canonical string list"),
    ("wrong-head", "invalid value for runtime operation"),
    ("overflow-total", "string too large"),
    ("overflow-wrap", "string too large"),
    ("overflow-scalars", "string too large"),
    ("overflow-before-tail", "string too large"),
]

ALLOCATION_ERRORS = [
    ("negative-tag", "invalid constructor descriptor"),
    ("short", "invalid constructor descriptor"),
    ("overflow", "invalid constructor descriptor"),
    ("unset-slot", "invalid environment read"),
]

EVENT_LOCK = threading.Lock()


def emit_event(payload):
    events_path = os.environ.get("MLF_TEST_EVENTS")
    if not events_path:
        return
    line = json.dumps(payload, ensure_ascii=True, separators=(",", ":")) + "\n"
    with EVENT_LOCK:
        with open(events_path, "a", encoding="utf-8") as handle:
            handle.write(line)


def sha256_file(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def resolve_native_flags():
    cflags = []
    libs = []
    gc_prefix = os.environ.get("MLF_GC_PREFIX", "").strip()
    pkg_config = shutil.which("pkg-config")
    pkgs = ["gmp"] if gc_prefix else ["bdw-gc", "gmp"]

    def pkg_query(flag, names):
        if not pkg_config:
            return None
        res = subprocess.run([pkg_config, flag, *names], capture_output=True, text=True)
        if res.returncode == 0:
            return shlex.split(res.stdout)
        return None

    pc_cflags = pkg_query("--cflags", pkgs)
    pc_libs = pkg_query("--libs", pkgs)
    if pc_cflags is not None and pc_libs is not None:
        cflags.extend(pc_cflags)
        libs.extend(pc_libs)
    elif platform.system() == "Darwin":
        for formula, libname in ([("gmp", "gmp")] if gc_prefix else [("bdw-gc", "gc"), ("gmp", "gmp")]):
            prefix = subprocess.check_output(["brew", "--prefix", formula], text=True).strip()
            cflags.append(f"-I{prefix}/include")
            libs.extend([f"-L{prefix}/lib", f"-l{libname}"])
    else:
        raise RuntimeError("pkg-config could not resolve bdw-gc and gmp flags")

    if gc_prefix:
        cflags.append(f"-I{gc_prefix}/include")
        libs.append(f"{gc_prefix}/lib/libgc.a")
        if platform.system() == "Linux":
            libs.append("-ldl")
    libs.append("-lm")
    return cflags, libs


def sanitize_env(profile, overrides=None, strip_gc=False):
    env = os.environ.copy()
    if strip_gc:
        for key in list(env):
            if key.startswith("GC_"):
                env.pop(key, None)
    if profile == "asan-ubsan":
        # Conservative BDWGC stack scanning is incompatible with ASan fake stacks
        # and LSan; keep ASan heap/stack/global bounds + full UBSan active.
        env["ASAN_OPTIONS"] = "detect_leaks=0:detect_stack_use_after_return=0:allow_user_segv_handler=1"
        env["UBSAN_OPTIONS"] = "print_stacktrace=1:halt_on_error=1"
    if overrides:
        for key, value in overrides.items():
            if value is None:
                env.pop(key, None)
            else:
                env[key] = value
    return env


def run_probe(binary, args, profile, *, expected_code=0, expected_out="", expected_err="", overrides=None, strip_gc=False):
    cmd = [str(binary), *args]
    res = subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        env=sanitize_env(profile, overrides=overrides, strip_gc=strip_gc),
        timeout=120,
    )
    if res.returncode != expected_code or res.stdout != expected_out or res.stderr != expected_err:
        raise AssertionError(
            f"{binary.name} {args} [{profile}] mismatch: "
            f"exit={res.returncode} (want {expected_code})\n"
            f"stdout={res.stdout!r} (want {expected_out!r})\n"
            f"stderr={res.stderr!r} (want {expected_err!r})"
        )
    return res


def compile_runtime_objects(clang, out_dir, dep_cflags, needed_profiles):
    obj_dir = out_dir / "runtime-objects"
    obj_dir.mkdir(parents=True, exist_ok=True)
    objects = {}

    def build_one(profile):
        obj = obj_dir / f"mlf_runtime_{profile}.o"
        cmd = [
            clang,
            *BASE_CFLAGS,
            *PROFILES[profile],
            *dep_cflags,
            "-c",
            str(RUNTIME_C),
            "-o",
            str(obj),
        ]
        res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=120)
        if res.returncode != 0:
            raise RuntimeError(f"failed to compile mlf_runtime.c ({profile}):\n{res.stderr}")
        return profile, obj

    with ThreadPoolExecutor(max_workers=min(4, len(needed_profiles))) as pool:
        for profile, obj in pool.map(build_one, sorted(needed_profiles)):
            objects[profile] = obj
    return objects


def link_test(clang, source_rel, profile, runtime_obj, out_dir, dep_cflags, dep_libs, *, prefix=""):
    name = Path(source_rel).stem
    binary = out_dir / "bin" / f"{prefix}{name}_{profile}"
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        clang,
        *BASE_CFLAGS,
        *PROFILES[profile],
        *dep_cflags,
        str(ROOT / source_rel),
        str(runtime_obj),
        *dep_libs,
        "-o",
        str(binary),
    ]
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=120)
    if res.returncode != 0:
        raise RuntimeError(f"failed to compile {source_rel} ({profile}):\n{res.stderr}")
    return binary


def run_standard_modes(clang, out_dir, dep_cflags, dep_libs, runtime_objs, source_rel, profiles, success_modes, success_out, error_modes):
    checks = 0
    for profile in profiles:
        binary = link_test(clang, source_rel, profile, runtime_objs[profile], out_dir, dep_cflags, dep_libs)
        for mode in success_modes:
            args = [mode] if mode else []
            run_probe(binary, args, profile, expected_code=0, expected_out=success_out, expected_err="")
            checks += 1
        for mode, reason in error_modes:
            if mode == "demand-poison":
                code, err = 91, reason + "\n"
            else:
                code, err = 1, f"Runtime: {reason}\n"
            run_probe(binary, [mode], profile, expected_code=code, expected_out="", expected_err=err)
            checks += 1
    return checks


def run_allocation_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs):
    checks = 0
    # 1. compact: full NativeABI allocation matrix (gc-defaults, gc-api-cap, gc-spine, retention, error modes)
    compact_bin = link_test(clang, "tests/native/runtime_allocation.c", "compact", runtime_objs["compact"], out_dir, dep_cflags, dep_libs)
    default_checks = [
        ("gc-defaults", {}, 536870912, 0, 1),
        ("gc-defaults", {"GC_INITIAL_HEAP_SIZE": "8388608"}, 8388608, 8388608, 1),
        ("gc-defaults", {"GC_FREE_SPACE_DIVISOR": "5"}, 536870912, 0, 5),
        ("gc-defaults", {"GC_INITIAL_HEAP_SIZE": "8388608", "GC_FREE_SPACE_DIVISOR": "5"}, 8388608, 8388608, 5),
        ("gc-defaults", {"GC_MAXIMUM_HEAP_SIZE": "33554432"}, 1, 33554432, 1),
        ("gc-api-cap", {}, 1, 8388608, 1),
    ]
    for mode, overrides, min_heap, max_heap, divisor in default_checks:
        res = subprocess.run(
            [str(compact_bin), mode],
            capture_output=True,
            text=True,
            env=sanitize_env("compact", overrides=overrides, strip_gc=True),
            timeout=120,
        )
        if res.returncode != 0 or res.stderr:
            raise AssertionError(f"runtime_allocation {mode} {overrides} failed: {res.returncode} {res.stdout} {res.stderr}")
        data = json.loads(res.stdout)
        heap = int(data["heap_bytes"])
        observed_div = int(data["divisor"])
        if not (heap >= min_heap and (max_heap == 0 or heap <= max_heap) and observed_div == divisor):
            raise AssertionError(f"runtime_allocation {mode} {overrides} bounds mismatch: {data}")
        checks += 1

    for profile, retention_modes in [("compact", ("success", "no-interior", "incremental")), ("debug", ("success", "no-interior"))]:
        binary = compact_bin if profile == "compact" else link_test(
            clang, "tests/native/runtime_allocation.c", profile, runtime_objs[profile], out_dir, dep_cflags, dep_libs
        )
        run_probe(
            binary,
            ["gc-spine"],
            profile,
            expected_code=0,
            expected_out="GC spine: captures, result and recursive cycle passed\n",
            expected_err="",
            overrides={"GC_INITIAL_HEAP_SIZE": "8388608"},
            strip_gc=True,
        )
        checks += 1
        for mode in retention_modes:
            res = subprocess.run(
                [str(binary), mode],
                capture_output=True,
                text=True,
                env=sanitize_env(profile),
                timeout=120,
            )
            if res.returncode != 0 or res.stderr:
                raise AssertionError(f"runtime_allocation {mode} [{profile}] failed: {res.returncode} {res.stdout} {res.stderr}")
            data = json.loads(res.stdout)
            if not (
                data["constructor_arities"] == 7
                and data["field_evaluations"] == 8
                and data["zero_environments"] == 4100
                and 0 <= data["retained_bytes"] < 4194304
            ):
                raise AssertionError(f"runtime_allocation {mode} [{profile}] accounting mismatch: {data}")
            checks += 1
        for mode, reason in ALLOCATION_ERRORS:
            run_probe(binary, [mode], profile, expected_code=1, expected_out="", expected_err=f"Runtime: {reason}\n")
            checks += 1

    # 2. Also verify nursery-disabled (MLF_NURSERY=0) retention & gc-spine on compact
    run_probe(
        compact_bin,
        ["gc-spine"],
        "compact",
        expected_code=0,
        expected_out="GC spine: captures, result and recursive cycle passed\n",
        expected_err="",
        overrides={"GC_INITIAL_HEAP_SIZE": "8388608", "MLF_NURSERY": "0"},
        strip_gc=True,
    )
    checks += 1
    res = subprocess.run(
        [str(compact_bin), "success"],
        capture_output=True,
        text=True,
        env=sanitize_env("compact", overrides={"MLF_NURSERY": "0"}),
        timeout=120,
    )
    if res.returncode != 0 or res.stderr:
        raise AssertionError(f"runtime_allocation success [compact MLF_NURSERY=0] failed: {res.returncode} {res.stdout} {res.stderr}")
    data = json.loads(res.stdout)
    if not (
        data["constructor_arities"] == 7
        and data["field_evaluations"] == 8
        and data["zero_environments"] == 4100
        and 0 <= data["retained_bytes"] < 4194304
    ):
        raise AssertionError(f"runtime_allocation success [compact MLF_NURSERY=0] accounting mismatch: {data}")
    checks += 1

    # 3. asan-ubsan: exercise gc-spine + all 4 error paths under ASan+UBSan
    # (retention modes enforce an 8 MiB hard BDWGC heap cap that ASan frame padding exceeds).
    asan_bin = link_test(clang, "tests/native/runtime_allocation.c", "asan-ubsan", runtime_objs["asan-ubsan"], out_dir, dep_cflags, dep_libs)
    run_probe(
        asan_bin,
        ["gc-spine"],
        "asan-ubsan",
        expected_code=0,
        expected_out="GC spine: captures, result and recursive cycle passed\n",
        expected_err="",
        overrides={"GC_INITIAL_HEAP_SIZE": "8388608"},
        strip_gc=True,
    )
    checks += 1
    for mode, reason in ALLOCATION_ERRORS:
        run_probe(asan_bin, [mode], "asan-ubsan", expected_code=1, expected_out="", expected_err=f"Runtime: {reason}\n")
        checks += 1
    return checks


def link_standalone_test(clang, source_rel, profile, out_dir, dep_cflags=(), dep_libs=()):
    name = Path(source_rel).stem
    binary = out_dir / "bin" / f"{name}_{profile}"
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        clang,
        *BASE_CFLAGS,
        *PROFILES[profile],
        *dep_cflags,
        str(ROOT / source_rel),
        *dep_libs,
        "-o",
        str(binary),
    ]
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=120)
    if res.returncode != 0:
        raise RuntimeError(f"failed to compile standalone {source_rel} ({profile}):\n{res.stderr}")
    return binary


def load_parse_gc_stats():
    mod_path = ROOT / "tools/performance/frozen-build/native.py"
    spec = importlib.util.spec_from_file_location("mlf_frozen_build_native", mod_path)
    mod = importlib.util.module_from_spec(spec)
    assert spec and spec.loader
    spec.loader.exec_module(mod)
    return mod.parse_gc_stats


def run_oldgen_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs):
    checks = 0
    parse_gc_stats = load_parse_gc_stats()
    # 1. Standalone <gc/gc.h>-free engine unit tests across compact, o0, and asan-ubsan
    for profile in ("compact", "o0", "asan-ubsan"):
        standalone = link_standalone_test(clang, "tests/native/runtime_oldgen.c", profile, out_dir)
        res = subprocess.run(
            [str(standalone)],
            capture_output=True,
            text=True,
            env=sanitize_env(profile, strip_gc=True),
            timeout=120,
        )
        if res.returncode != 0 or "ALL runtime_oldgen TESTS PASSED!" not in res.stdout:
            raise AssertionError(
                f"runtime_oldgen [{profile}] failed: rc={res.returncode}\n"
                f"stdout={res.stdout!r}\nstderr={res.stderr!r}"
            )
        checks += 1
        if profile == "compact":
            vres = subprocess.run(
                [str(standalone)],
                capture_output=True,
                text=True,
                env=sanitize_env(profile, overrides={"MLF_GC_VERIFY": "2"}, strip_gc=True),
                timeout=120,
            )
            if vres.returncode != 0 or "ALL runtime_oldgen TESTS PASSED!" not in vres.stdout:
                raise AssertionError(
                    f"runtime_oldgen [{profile} MLF_GC_VERIFY=2] failed: rc={vres.returncode}\n"
                    f"stdout={vres.stdout!r}\nstderr={vres.stderr!r}"
                )
            checks += 1
            for flag, min_count in (("--stats-multi", 2), ("--stats-zero-gc", 1)):
                sres = subprocess.run(
                    [str(standalone), flag],
                    capture_output=True,
                    text=True,
                    env=sanitize_env(profile, overrides={"GC_PRINT_STATS": "1"}, strip_gc=True),
                    timeout=120,
                )
                if sres.returncode != 0:
                    raise AssertionError(f"runtime_oldgen {flag} failed: {sres.returncode} {sres.stderr!r}")
                parsed = parse_gc_stats(sres.stderr)
                if not parsed or parsed["collection_count"] < min_count:
                    raise AssertionError(f"runtime_oldgen {flag} GC_PRINT_STATS parse failed: {parsed} {sres.stderr!r}")
                checks += 1

    # 2. Full runtime_nursery under MLF_OLDGEN=0 rollback & GC_PRINT_STATS=1 contract
    nursery_bin = link_test(clang, "tests/native/runtime_nursery.c", "compact", runtime_objs["compact"], out_dir, dep_cflags, dep_libs, prefix="oldgen_")
    expected_out = "runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed\n"
    for overrides in (
        {"MLF_OLDGEN": "0", "MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2"},
        {"MLF_OLDGEN": "0", "MLF_NURSERY": "0"},
    ):
        run_probe(nursery_bin, [], "compact", expected_code=0, expected_out=expected_out, expected_err="", overrides=overrides)
        checks += 1

    stats_res = subprocess.run(
        [str(nursery_bin)],
        capture_output=True,
        text=True,
        env=sanitize_env("compact", overrides={"MLF_OLDGEN": "1", "GC_PRINT_STATS": "1"}, strip_gc=True),
        timeout=120,
    )
    if stats_res.returncode != 0 or stats_res.stdout != expected_out:
        raise AssertionError(f"runtime_nursery GC_PRINT_STATS failed: {stats_res.returncode} {stats_res.stdout!r} {stats_res.stderr!r}")
    parsed = parse_gc_stats(stats_res.stderr)
    if not parsed or parsed["collection_count"] < 1:
        raise AssertionError(f"runtime_nursery GC_PRINT_STATS parse failed: {parsed} {stats_res.stderr!r}")
    if "Initiating full world-stop collection" in stats_res.stderr:
        raise AssertionError(f"unexpected BDWGC output under MLF_OLDGEN=1: {stats_res.stderr!r}")
    checks += 1

    # 3. 100k BIG_INTEGER + 2k SMALL_INT_TABLE->INT_TABLE finalizer LSan 0-leak stress
    asan_nursery = link_test(clang, "tests/native/runtime_nursery.c", "asan-ubsan", runtime_objs["asan-ubsan"], out_dir, dep_cflags, dep_libs, prefix="oldgen_")
    leak_env = sanitize_env("asan-ubsan", overrides={
        "MLF_OLDGEN": "1",
        "MLF_NURSERY": "0",
        "MLF_OLDGEN_LEAK_TEST": "1",
    }, strip_gc=True)
    if platform.system() == "Linux":
        leak_env["ASAN_OPTIONS"] = "detect_leaks=1:detect_stack_use_after_return=0:allow_user_segv_handler=1"
    leak_res = subprocess.run(
        [str(asan_nursery)],
        capture_output=True,
        text=True,
        env=leak_env,
        timeout=120,
    )
    if leak_res.returncode != 0 or "runtime oldgen leak stress:" not in leak_res.stdout or leak_res.stderr:
        raise AssertionError(
            f"runtime_nursery oldgen LSan 0-leak stress failed: rc={leak_res.returncode}\n"
            f"stdout={leak_res.stdout!r}\nstderr={leak_res.stderr!r}"
        )
    checks += 1
    return checks


def run_nursery_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs):
    checks = 0
    growth_bin = link_standalone_test(
        clang, "tests/native/runtime_nursery_growth.c", "compact", out_dir, dep_cflags, dep_libs
    )
    for sizes, overrides in (
        (["64", "128"], {}),
        (["64", "128"], {"MLF_GC_VERIFY": "2"}),
        (["4", "4"], {"MLF_NURSERY_MB": "4"}),
        (["16", "16"], {"GC_MAXIMUM_HEAP_SIZE": "128M"}),
        (["0", "0"], {"MLF_NURSERY": "0"}),
    ):
        run_probe(growth_bin, sizes, "compact",
                  expected_out="adaptive nursery bounds and pinned roots passed\n", overrides=overrides)
        checks += 1
    expected_out = "runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed\n"
    compact_bin = link_test(clang, "tests/native/runtime_nursery.c", "compact", runtime_objs["compact"], out_dir, dep_cflags, dep_libs)
    for overrides in (
        {"MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "1", "MLF_GC_VERIFY": "2"},
        {"MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2"},
        {"MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "4", "MLF_GC_VERIFY": "2"},
        {"MLF_NURSERY": "0"},
        {"MLF_NURSERY_MB": "1", "MLF_OLD_GC_CAP_MB": "16", "GC_FREE_SPACE_DIVISOR": "1", "MLF_GC_VERIFY": "2"},
        {"MLF_NURSERY_MB": "1", "MLF_OLD_GC_CAP_MB": "64", "MLF_GC_VERIFY": "2"},
    ):
        run_probe(compact_bin, [], "compact", expected_code=0, expected_out=expected_out, expected_err="", overrides=overrides)
        checks += 1

    for profile in ("o0", "debug", "debug-replacement", "audit"):
        binary = link_test(clang, "tests/native/runtime_nursery.c", profile, runtime_objs[profile], out_dir, dep_cflags, dep_libs)
        run_probe(
            binary,
            [],
            profile,
            expected_code=0,
            expected_out=expected_out,
            expected_err="",
            overrides={"MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2"},
        )
        checks += 1
        if profile == "o0":
            # Regression guard: exercise the default nursery under -O0 without
            # MLF_NURSERY_MB/MLF_NURSERY_BLOCK_KB overrides (catches uninitialized
            # jmp_buf tail words phantom-pinning nursery blocks on x86_64 glibc).
            run_probe(
                binary,
                [],
                profile,
                expected_code=0,
                expected_out=expected_out,
                expected_err="",
                overrides={
                    "MLF_NURSERY": None,
                    "MLF_NURSERY_MB": None,
                    "MLF_NURSERY_BLOCK_KB": None,
                    "MLF_GC_VERIFY": "1",
                },
            )
            checks += 1

    asan_bin = link_test(clang, "tests/native/runtime_nursery.c", "asan-ubsan", runtime_objs["asan-ubsan"], out_dir, dep_cflags, dep_libs)
    # Default under ASan: nursery auto-disabled (safe fallback); forced mode tests MLF_NO_ASAN + UBSan + PROT_NONE.
    run_probe(asan_bin, [], "asan-ubsan", expected_code=0, expected_out=expected_out, expected_err="")
    checks += 1
    run_probe(
        asan_bin,
        [],
        "asan-ubsan",
        expected_code=0,
        expected_out=expected_out,
        expected_err="",
        overrides={"MLF_NURSERY_FORCE_ASAN": "1", "MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2"},
    )
    checks += 1
    return checks


CASES = [
    (
        "native-runtime/static-roots",
        "tests/native/runtime_static_roots.c",
        ("compact", "o0", "debug", "debug-replacement", "audit", "asan-ubsan"),
        ("",),
        "runtime static roots: mlf_register_roots and env==NULL closures passed\n",
        [],
    ),
    (
        "native-runtime/multi-apply",
        "tests/native/runtime_multi_apply.c",
        ("compact", "o0", "debug", "audit", "asan-ubsan"),
        ("success",),
        "runtime multi-apply: CLOSURE_MULTI and register mlf_apply1..4 passed\n",
        MULTI_APPLY_ERRORS,
    ),
    (
        "native-runtime/direct-prim-ctor",
        "tests/native/runtime_s1_direct_prim_ctor.c",
        ("compact", "o0", "debug", "audit", "asan-ubsan"),
        ("success",),
        "runtime s1 direct prim/ctor: all checks passed\n",
        DIRECT_PRIM_CTOR_ERRORS,
    ),
    (
        "native-runtime/values",
        "tests/native/runtime_values.c",
        ("compact", "debug", "audit", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime values: sharing, lazy fields, recursive data, and spill boundaries passed\n",
        VALUE_ERRORS,
    ),
    (
        "native-runtime/st",
        "tests/native/runtime_st.c",
        ("compact", "debug", "asan-ubsan"),
        ("success",),
        "runtime ST: laziness, snapshots, repetition, nesting, WHNF, and GC passed\n",
        ST_ERRORS,
    ),
    (
        "native-runtime/allocation",
        "tests/native/runtime_allocation.c",
        ("compact", "debug", "asan-ubsan"),
        None,
        None,
        None,
    ),
    (
        "native-runtime/nursery",
        "tests/native/runtime_nursery.c",
        ("compact", "o0", "debug", "debug-replacement", "audit", "asan-ubsan"),
        None,
        None,
        None,
    ),
    (
        "native-runtime/oldgen",
        "tests/native/runtime_oldgen.c",
        ("compact", "o0", "asan-ubsan"),
        None,
        None,
        None,
    ),
    (
        "native-runtime/byte-array-equal",
        "tests/native/runtime_byte_array_equal.c",
        ("compact", "debug", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime byte-array equality: 36 dynamic/saturated ABI, IO demand, exact-byte and GC cases passed\n",
        BYTE_ARRAY_EQUAL_ERRORS,
    ),
    (
        "native-runtime/utf8-length",
        "tests/native/runtime_utf8_length.c",
        ("compact", "debug", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime UTF-8 length: values, validation cache, ABI, demand and GC passed\n",
        UTF8_LENGTH_ERRORS,
    ),
    (
        "native-runtime/string-concat",
        "tests/native/runtime_string_concat.c",
        ("compact", "debug", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime concat: bytes, scalar indices, sharing, order, ABI, and GC passed\n",
        STRING_CONCAT_ERRORS,
    ),
    (
        "native-runtime/string-fields",
        "tests/native/runtime_string_fields.c",
        ("compact", "debug", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime fields: bytes, scalar indices, sharing, order, ABI, and GC passed\n",
        STRING_FIELDS_ERRORS,
    ),
]


def main():
    if len(sys.argv) != 2:
        print("Usage: native-runtime.py OUTPUT_DIR", file=sys.stderr)
        return 2
    out_dir = Path(sys.argv[1]).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    exact = os.environ.get("MLF_TEST_EXACT")
    selected = [case for case in CASES if not exact or case[0] == exact]
    if not selected:
        print(f"Unknown native runtime case: {exact}", file=sys.stderr)
        return 2

    clang = shutil.which(os.environ.get("CC", "clang"))
    if not clang:
        print("clang compiler not found", file=sys.stderr)
        return 2
    dep_cflags, dep_libs = resolve_native_flags()
    needed_profiles = set()
    for _, _, profiles, _, _, _ in selected:
        needed_profiles.update(profiles)

    runtime_objs = compile_runtime_objects(clang, out_dir, dep_cflags, needed_profiles)
    results = {}
    errors = []

    def execute(case):
        case_id, source_rel, profiles, success_modes, success_out, error_modes = case
        emit_event({"start": case_id})
        try:
            if case_id == "native-runtime/allocation":
                checks = run_allocation_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs)
            elif case_id == "native-runtime/nursery":
                checks = run_nursery_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs)
            elif case_id == "native-runtime/oldgen":
                checks = run_oldgen_case(clang, out_dir, dep_cflags, dep_libs, runtime_objs)
            else:
                checks = run_standard_modes(
                    clang, out_dir, dep_cflags, dep_libs, runtime_objs,
                    source_rel, profiles, success_modes, success_out, error_modes,
                )
            emit_event({"id": case_id, "status": "pass", "checks": checks, "profiles": list(profiles)})
            return case_id, {"status": "pass", "checks": checks, "profiles": list(profiles)}
        except Exception as exc:
            emit_event({"id": case_id, "status": "fail", "detail": str(exc)})
            return case_id, {"status": "fail", "detail": str(exc)}

    workers = min(4, len(selected), os.cpu_count() or 1)
    with ThreadPoolExecutor(max_workers=workers) as pool:
        for case_id, outcome in pool.map(execute, selected):
            results[case_id] = outcome
            if outcome["status"] != "pass":
                errors.append(f"{case_id}: {outcome['detail']}")

    receipt = {
        "complete": not errors and exact is None,
        "clang": clang,
        "clang_sha256": sha256_file(clang),
        "runtime_c_sha256": sha256_file(RUNTIME_C),
        "profiles": sorted(needed_profiles),
        "cases": results,
    }
    (out_dir / "receipt.json").write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n", encoding="utf-8")

    total_checks = sum(item.get("checks", 0) for item in results.values())
    if errors:
        for err in errors:
            print(f"FAIL {err}", file=sys.stderr)
        return 1
    print(f"Native C runtime ABI & sanitizers: {len(results)} suites, {total_checks} checks passed.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
