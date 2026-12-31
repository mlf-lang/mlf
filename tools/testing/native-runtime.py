#!/usr/bin/env python3
"""Compile and run standalone C runtime ABI, MLF_GC_VERIFY=2, and ASan/UBSan suites."""

from concurrent.futures import ThreadPoolExecutor
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import subprocess
import sys
import threading

ROOT = Path(__file__).resolve().parents[2]
RUNTIME_C = ROOT / "runtime/mlf_runtime.c"
RUNTIME_SPLIT_FILES = (
    "runtime/mlf_runtime_internal.h",
    "runtime/mlf_reactor.h",
    "runtime/mlf_runtime_core.c",
    "runtime/mlf_runtime_sys.c",
    "runtime/mlf_runtime_sys_stub.c",
    "runtime/mlf_process_supervisor.c",
)

PROFILES = {
    "compact": ["-O2"],
    "o0": ["-O0"],
    "verify": ["-O2"],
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
    ("invalid-char-tail", "invalid Unicode scalar"),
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
    pkg_config = shutil.which("pkg-config")

    def pkg_query(flag, names):
        if not pkg_config:
            return None
        res = subprocess.run([pkg_config, flag, *names], capture_output=True, text=True)
        if res.returncode == 0:
            return shlex.split(res.stdout)
        return None

    pc_cflags = pkg_query("--cflags", ["gmp"])
    pc_libs = pkg_query("--libs", ["gmp"])
    if pc_cflags is not None and pc_libs is not None:
        cflags.extend(pc_cflags)
        libs.extend(pc_libs)
    elif platform.system() == "Darwin":
        prefix = subprocess.check_output(["brew", "--prefix", "gmp"], text=True).strip()
        cflags.append(f"-I{prefix}/include")
        libs.extend([f"-L{prefix}/lib", "-lgmp"])
    else:
        raise RuntimeError("pkg-config could not resolve gmp flags")

    libs.append("-lm")
    return cflags, libs


def sanitize_env(profile, overrides=None, strip_gc=False):
    env = os.environ.copy()
    for key in ("MLF_TEST_EVENTS", "MLF_TEST_EXACT", "MLF_TEST_SUITE", "MLF_TEST_RUN_ID"):
        env.pop(key, None)
    if strip_gc:
        for key in list(env):
            if key.startswith("GC_"):
                env.pop(key, None)
    if profile == "verify":
        env["MLF_GC_VERIFY"] = "2"
    if profile == "asan-ubsan":
        # Keep ASan heap/stack/global bounds + full UBSan active; LSan is
        # exercised explicitly in run_oldgen_case.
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


def compile_runtime_object(args, output):
    res = subprocess.run([*args, "-o", str(output)], cwd=ROOT, capture_output=True, text=True, timeout=120)
    if res.returncode != 0:
        raise RuntimeError(f"failed to compile {args[-1]} for {output}:\n{res.stderr}")


def compile_runtime_objects(clang, out_dir, dep_cflags, needed_profiles):
    obj_dir = out_dir / "runtime-objects"
    obj_dir.mkdir(parents=True, exist_ok=True)
    objects = {}
    builds = {}
    for profile in sorted(needed_profiles):
        obj = obj_dir / f"mlf_runtime_{profile}.o"
        objects[profile] = obj
        args = (clang, *BASE_CFLAGS, *PROFILES[profile], *dep_cflags, "-c", str(RUNTIME_C))
        builds.setdefault(args, []).append(obj)

    def build_one(item):
        args, outputs = item
        compile_runtime_object(args, outputs[0])
        for alias in outputs[1:]:
            shutil.copyfile(outputs[0], alias)

    # Profile names select execution environments; identical compile argv do
    # not require a second compiler. Never consult pre-existing output files.
    if builds:
        with ThreadPoolExecutor(max_workers=min(4, len(builds))) as pool:
            list(pool.map(build_one, builds.items()))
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

    for profile, retention_modes in [("compact", ("success", "no-interior", "incremental")), ("verify", ("success", "no-interior"))]:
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

    # Keep the private inline mark hook and the exact-size old slot in one TU.
    unary = link_standalone_test(clang, "tests/native/runtime_oldgen_unary.c",
                                 "asan-ubsan", out_dir, dep_cflags, dep_libs)
    run_probe(unary, [], "asan-ubsan", overrides={"MLF_NURSERY": "0"}, strip_gc=True)
    checks += 1

    # 1b. #495 Phase 2 Tier-1 MSM1 stack-map parser, C<->MLF unwinder, reg_loc
    # flush, stale-slot guard, and MLF_GC_VERIFY=2 hardware PROT_NONE oracle.
    sm_expected = (
        "runtime stackmap: MSM1 parser, Tier-1 C<->MLF unwind, "
        "Phase 1A+2 composition and VERIFY=2 oracle passed\n"
    )
    for profile in ("compact", "o0", "asan-ubsan"):
        sm_bin = out_dir / "bin" / f"runtime_stackmap_{profile}"
        sm_bin.parent.mkdir(parents=True, exist_ok=True)
        sm_cmd = [
            clang,
            *BASE_CFLAGS,
            *PROFILES[profile],
            "-fno-omit-frame-pointer",
            "-DMLF_STACKMAP_TEST_HOOKS",
            *dep_cflags,
            str(ROOT / "tests/native/runtime_stackmap.c"),
            str(RUNTIME_C),
            *dep_libs,
            "-o",
            str(sm_bin),
        ]
        sm_res = subprocess.run(sm_cmd, cwd=ROOT, capture_output=True, text=True, timeout=120)
        if sm_res.returncode != 0:
            raise RuntimeError(f"failed to compile runtime_stackmap ({profile}):\n{sm_res.stderr}")
        sm_overrides = {"MLF_GC_VERIFY": "2", "MLF_STACKMAP": "1"}
        if profile == "asan-ubsan":
            sm_overrides["MLF_NURSERY_FORCE_ASAN"] = "1"
        res = subprocess.run(
            [str(sm_bin)],
            capture_output=True,
            text=True,
            env=sanitize_env(profile, overrides=sm_overrides, strip_gc=True),
            timeout=120,
        )
        if res.returncode != 0 or res.stdout != sm_expected:
            raise AssertionError(
                f"runtime_stackmap [{profile} VERIFY=2] failed: rc={res.returncode}\n"
                f"stdout={res.stdout!r}\nstderr={res.stderr!r}"
            )
        checks += 1
        if profile == "compact":
            for first, disable_nursery, stackmap in (
                ("minor", "0", None), ("major", "0", None), ("major", "1", None),
                ("direct", "0", None), ("clear", "0", None), ("major", "1", "0"),
            ):
                run_probe(sm_bin, [first], profile, strip_gc=True, overrides={
                    "MLF_GC_VERIFY": "2", "MLF_STACKMAP": stackmap,
                    "MLF_NURSERY": "1", "MLF_NURSERY_DISABLE": disable_nursery,
                })
                checks += 1
            # Also verify explicit non-VERIFY production compact (MLF_STACKMAP=1)
            # and MLF_STACKMAP=0 kill-switch.
            for ov in ({"MLF_STACKMAP": "1"}, {"MLF_STACKMAP": "0"}):
                run_probe(sm_bin, [], "compact", expected_code=0, expected_out=sm_expected,
                          expected_err="", overrides=ov, strip_gc=True)
                checks += 1

    # 2. Full runtime_nursery under self-hosted oldgen & GC_PRINT_STATS=1 contract
    nursery_bin = link_test(clang, "tests/native/runtime_nursery.c", "compact", runtime_objs["compact"], out_dir, dep_cflags, dep_libs, prefix="oldgen_")
    expected_out = "runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed\n"
    for overrides in (
        {"MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2"},
        {"MLF_NURSERY": "0", "MLF_GC_VERIFY": "2"},
    ):
        run_probe(nursery_bin, [], "compact", expected_code=0, expected_out=expected_out, expected_err="", overrides=overrides)
        checks += 1

    stats_res = subprocess.run(
        [str(nursery_bin)],
        capture_output=True,
        text=True,
        env=sanitize_env("compact", overrides={"GC_PRINT_STATS": "1"}, strip_gc=True),
        timeout=120,
    )
    if stats_res.returncode != 0 or stats_res.stdout != expected_out:
        raise AssertionError(f"runtime_nursery GC_PRINT_STATS failed: {stats_res.returncode} {stats_res.stdout!r} {stats_res.stderr!r}")
    parsed = parse_gc_stats(stats_res.stderr)
    if not parsed or parsed["collection_count"] < 1:
        raise AssertionError(f"runtime_nursery GC_PRINT_STATS parse failed: {parsed} {stats_res.stderr!r}")
    if "Initiating full world-stop collection" in stats_res.stderr:
        raise AssertionError(f"unexpected BDWGC output: {stats_res.stderr!r}")
    checks += 1

    # 3. 100k BIG_INTEGER + 2k SMALL_INT_TABLE->INT_TABLE finalizer LSan 0-leak stress
    asan_nursery = link_test(clang, "tests/native/runtime_nursery.c", "asan-ubsan", runtime_objs["asan-ubsan"], out_dir, dep_cflags, dep_libs, prefix="oldgen_")
    leak_env = sanitize_env("asan-ubsan", overrides={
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
    parse_gc_stats = load_parse_gc_stats()
    expected_out = "runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed\n"
    compact_bin = link_test(clang, "tests/native/runtime_nursery.c", "compact", runtime_objs["compact"], out_dir, dep_cflags, dep_libs)
    # Hold a thunk and constructor across 18 collections, then force the
    # thunk and verify both values after dropping the stack references.
    for age, cap, expect_tenure in (
        (None, None, False),
        (None, "1", True),
        ("2", None, True),
        ("2", "0", False),
    ):
        env = sanitize_env("verify", overrides={
            "MLF_NURSERY": "1", "MLF_NURSERY_DISABLE": None,
            "MLF_NURSERY_MB": "1", "MLF_GC_STATS": "1", "GC_PRINT_STATS": "1",
            "MLF_NURSERY_TENURE_AGE": age, "MLF_NURSERY_TENURE_MAX_MB": cap,
        }, strip_gc=True)
        result = subprocess.run([str(compact_bin), "tenure"], capture_output=True,
                                text=True, env=env, timeout=120)
        blocks = re.search(r"\btenured_blocks=(\d+)\b", result.stderr)
        if result.returncode or not blocks or (int(blocks[1]) > 0) != expect_tenure:
            raise AssertionError(f"nursery tenure age={age} cap={cap} failed: {result.stderr!r}")
        # This mode makes two explicit major collections. Their times must
        # be included even when no nursery-triggered majors run. The summary
        # rounds to hundredths of a millisecond, the detailed log to ns.
        parsed = parse_gc_stats(result.stderr)
        summary = re.search(r"^MLF_GC_STATS .*\bmajor_gcs=(\d+) major_gc_ms=([\d.]+)\b",
                            result.stderr, re.M)
        if (not parsed or not summary or int(summary[1]) != parsed["collection_count"] or
                abs(float(summary[2]) - parsed["complete_collection_seconds"] * 1000) > 0.005001):
            raise AssertionError(f"major GC summary disagrees with per-collection totals: {result.stderr!r}")
        checks += 1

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

    for profile in ("o0", "verify", "audit"):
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

    # The queue test includes the runtime to exercise duplicate registrations.
    # Keep its binaries separate from the ordinary nursery probes above.
    for profile in ("compact", "o0", "asan-ubsan"):
        binary = link_standalone_test(
            clang, "tests/native/runtime_nursery.c", profile, out_dir / "selector-queue",
            (*dep_cflags, "-DMLF_SELECTOR_QUEUE_TEST=1"), dep_libs,
        )
        overrides = {
            "MLF_NURSERY": "1", "MLF_NURSERY_DISABLE": None,
            "MLF_NURSERY_MB": "1", "MLF_NURSERY_BLOCK_KB": "2", "MLF_GC_VERIFY": "2",
        }
        if profile == "asan-ubsan":
            overrides["MLF_NURSERY_FORCE_ASAN"] = "1"
        run_probe(binary, ["selector-queue"], profile, expected_code=0, expected_out="",
                  expected_err="", overrides=overrides, strip_gc=True)
        checks += 1
    return checks


def resolve_archiver(clang):
    clang_dir = Path(clang).resolve().parent
    for candidate in (clang_dir / "llvm-ar", shutil.which("llvm-ar"), shutil.which("ar")):
        if candidate and Path(candidate).is_file():
            return str(candidate)
    raise RuntimeError("archiver (llvm-ar or ar) not found")


def verify_runtime_umbrella_digest():
    """Verify Package/RuntimeLibs.hs standardUmbrellaSha256 matches runtime/mlf_runtime.c (LF)."""
    rt_libs_hs = ROOT / "libraries/mlf-package-core/Package/RuntimeLibs.hs"
    hs_text = rt_libs_hs.read_text(encoding="utf-8")
    m = re.search(r'standardUmbrellaSha256\s*=\s*"([0-9a-f]{64})"', hs_text)
    if not m:
        raise RuntimeError(f"standardUmbrellaSha256 literal not found in {rt_libs_hs}")
    pinned = m.group(1)
    raw = RUNTIME_C.read_text(encoding="utf-8").replace("\r\n", "\n")
    actual = hashlib.sha256(raw.encode("utf-8")).hexdigest()
    if pinned != actual:
        raise RuntimeError(
            f"Package/RuntimeLibs.hs standardUmbrellaSha256 drift: pinned={pinned} actual={actual}"
        )
    # Negative drift control: mutating the umbrella ABI entry must fail the pinned check.
    mutated = raw.replace("mlf_require_runtime_v10_abi", "mlf_require_runtime_v9_abi")
    if mutated == raw:
        raise RuntimeError("expected mlf_require_runtime_v10_abi in runtime/mlf_runtime.c")
    mutated_sha = hashlib.sha256(mutated.encode("utf-8")).hexdigest()
    if mutated_sha == pinned:
        raise RuntimeError("negative drift control failed: mutated umbrella matched pinned digest")
    return 2


def run_split_archives_case(clang, out_dir, dep_cflags, dep_libs):
    checks = verify_runtime_umbrella_digest()
    archiver = resolve_archiver(clang)
    split_dir = out_dir / "split-archives"
    split_dir.mkdir(parents=True, exist_ok=True)
    is_darwin = platform.system() == "Darwin"

    # Only this invocation, for its fixed checkout, compiler and environment.
    compiled = {}

    def compile_obj(source_rel, obj_path, profile, extra_flags=()):
        args = (
            clang,
            *BASE_CFLAGS,
            *PROFILES[profile],
            *dep_cflags,
            *extra_flags,
            "-c",
            str(ROOT / source_rel),
        )
        if args in compiled:
            shutil.copyfile(compiled[args], obj_path)
        else:
            compile_runtime_object(args, obj_path)
            compiled[args] = obj_path
        return obj_path

    def make_archive(archive_path, members):
        if archive_path.exists():
            archive_path.unlink()
        cmd = [archiver, "rcs", str(archive_path), *[str(m) for m in members]]
        res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=60)
        if res.returncode != 0:
            raise RuntimeError(f"failed to archive {archive_path.name}:\n{res.stderr}")
        return archive_path

    def link_with(source_rel, profile, inputs, bin_path):
        cmd = [
            clang,
            *BASE_CFLAGS,
            *PROFILES[profile],
            *dep_cflags,
            str(ROOT / source_rel),
            *[str(p) for p in inputs],
            *dep_libs,
            "-o",
            str(bin_path),
        ]
        res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=120)
        if res.returncode != 0:
            raise RuntimeError(f"failed to link {bin_path.name} ({profile}):\n{res.stderr}")
        return bin_path

    nm_bin = shutil.which("llvm-nm") or shutil.which("nm")

    def assert_no_bdwgc_symbols(obj_path):
        if not nm_bin:
            return
        res = subprocess.run([nm_bin, "-u", str(obj_path)], capture_output=True, text=True, timeout=60)
        if res.returncode != 0:
            raise RuntimeError(f"nm -u failed on {obj_path}: {res.stderr}")
        bad = []
        for raw_line in res.stdout.splitlines():
            parts = raw_line.strip().split()
            if not parts:
                continue
            sym = parts[-1]
            if sym.startswith(("GC_", "_GC_")):
                bad.append(sym)
        if bad:
            raise AssertionError(f"unexpected BDWGC symbol(s) in {obj_path.name}: {bad}")

    for profile in ("compact", "verify", "asan-ubsan"):
        pdir = split_dir / profile
        pdir.mkdir(parents=True, exist_ok=True)
        core_o = compile_obj("runtime/mlf_runtime_core.c", pdir / "core.o", profile)
        sys_o = compile_obj(
            "runtime/mlf_runtime_sys.c",
            pdir / "sys.o",
            profile,
            extra_flags=("-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1",),
        )
        sup_o = compile_obj("runtime/mlf_process_supervisor.c", pdir / "supervisor.o", profile)
        stub_o = compile_obj("runtime/mlf_runtime_sys_stub.c", pdir / "sys_stub.o", profile)
        if profile == "compact":
            for obj in (core_o, sys_o, sup_o, stub_o):
                assert_no_bdwgc_symbols(obj)
            checks += 1

        core_a = make_archive(pdir / "libmlf_runtime_core.a", [core_o])
        sys_a = make_archive(pdir / "libmlf_runtime_sys.a", [sys_o, sup_o])
        stub_a = make_archive(pdir / "libmlf_runtime_sys_stub.a", [stub_o])

        full_libs = [core_a, sys_a] if is_darwin else [core_a, sys_a, core_a]
        stub_libs = [core_a, stub_a] if is_darwin else [core_a, stub_a, core_a]

        full_bin = link_with("tests/native/runtime_split_archives.c", profile, full_libs, pdir / "split_full")
        work = pdir / "work"
        work.mkdir(parents=True, exist_ok=True)
        run_probe(
            full_bin,
            ["full-sys", str(work)],
            profile,
            expected_code=0,
            expected_out=(
                "runtime split archives: core-only checks passed\n"
                "runtime split archives: full-sys checks passed\n"
            ),
            expected_err="",
        )
        checks += 1

        async_bin = link_with(
            "tests/native/async_completion_primitives.c",
            profile,
            full_libs,
            pdir / "async_split",
        )
        res = run_probe(
            async_bin,
            [],
            profile,
            expected_code=0,
            expected_out="Native completion primitives: 20 checks, 5 callbacks passed.\n",
            expected_err="",
        )
        assert res.returncode == 0
        checks += 1

        stub_bin = link_with("tests/native/runtime_split_archives.c", profile, stub_libs, pdir / "split_stub")
        run_probe(
            stub_bin,
            ["core-only"],
            profile,
            expected_code=0,
            expected_out="runtime split archives: core-only checks passed\n",
            expected_err="",
        )
        checks += 1

        for mode in ("stub-env", "stub-async", "stub-crc32", "stub-digest"):
            run_probe(
                stub_bin,
                [mode],
                profile,
                expected_code=1,
                expected_out="",
                expected_err="Runtime: system runtime not linked\n",
            )
            checks += 1

        run_probe(
            stub_bin,
            ["stub-invalid-action"],
            profile,
            expected_code=1,
            expected_out="",
            expected_err="Runtime: invalid IO action\n",
        )
        checks += 1

        if profile == "compact":
            ext_sys_o = compile_obj(
                "runtime/mlf_runtime.c",
                pdir / "umbrella_ext_sys.o",
                profile,
                extra_flags=("-DMLF_RUNTIME_EXTERNAL_SYS=1",),
            )
            ext_sys_bin = link_with(
                "tests/native/runtime_split_archives.c",
                profile,
                [ext_sys_o, sys_a],
                pdir / "umbrella_ext_sys",
            )
            work_ext = pdir / "work-ext-sys"
            work_ext.mkdir(parents=True, exist_ok=True)
            run_probe(
                ext_sys_bin,
                ["full-sys", str(work_ext)],
                profile,
                expected_code=0,
                expected_out=(
                    "runtime split archives: core-only checks passed\n"
                    "runtime split archives: full-sys checks passed\n"
                ),
                expected_err="",
            )
            checks += 1

            ext_sup_o = compile_obj(
                "runtime/mlf_runtime.c",
                pdir / "umbrella_ext_sup.o",
                profile,
                extra_flags=("-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1",),
            )
            ext_sup_bin = link_with(
                "tests/native/runtime_split_archives.c",
                profile,
                [ext_sup_o, sup_o],
                pdir / "umbrella_ext_sup",
            )
            work_sup = pdir / "work-ext-sup"
            work_sup.mkdir(parents=True, exist_ok=True)
            run_probe(
                ext_sup_bin,
                ["full-sys", str(work_sup)],
                profile,
                expected_code=0,
                expected_out=(
                    "runtime split archives: core-only checks passed\n"
                    "runtime split archives: full-sys checks passed\n"
                ),
                expected_err="",
            )
            checks += 1

    return checks


CASES = [
    (
        "native-runtime/static-roots",
        "tests/native/runtime_static_roots.c",
        ("compact", "o0", "verify", "audit", "asan-ubsan"),
        ("",),
        "runtime static roots: mlf_register_roots and env==NULL closures passed\n",
        [],
    ),
    (
        "native-runtime/multi-apply",
        "tests/native/runtime_multi_apply.c",
        ("compact", "o0", "verify", "audit", "asan-ubsan"),
        ("success",),
        "runtime multi-apply: CLOSURE_MULTI and register mlf_apply1..4 passed\n",
        MULTI_APPLY_ERRORS,
    ),
    (
        "native-runtime/direct-prim-ctor",
        "tests/native/runtime_s1_direct_prim_ctor.c",
        ("compact", "o0", "verify", "audit", "asan-ubsan"),
        ("success",),
        "runtime s1 direct prim/ctor: all checks passed\n",
        DIRECT_PRIM_CTOR_ERRORS,
    ),
    (
        "native-runtime/values",
        "tests/native/runtime_values.c",
        ("compact", "verify", "audit", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime values: sharing, lazy fields, recursive data, and spill boundaries passed\n",
        VALUE_ERRORS,
    ),
    (
        "native-runtime/st",
        "tests/native/runtime_st.c",
        ("compact", "verify", "asan-ubsan"),
        ("success",),
        "runtime ST: laziness, snapshots, repetition, nesting, WHNF, and GC passed\n",
        ST_ERRORS,
    ),
    (
        "native-runtime/allocation",
        "tests/native/runtime_allocation.c",
        ("compact", "verify", "asan-ubsan"),
        None,
        None,
        None,
    ),
    (
        "native-runtime/nursery",
        "tests/native/runtime_nursery.c",
        ("compact", "o0", "verify", "audit", "asan-ubsan"),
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
        ("compact", "verify", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime byte-array equality: 36 dynamic/saturated ABI, IO demand, exact-byte and GC cases passed\n",
        BYTE_ARRAY_EQUAL_ERRORS,
    ),
    (
        "native-runtime/utf8-length",
        "tests/native/runtime_utf8_length.c",
        ("compact", "verify", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime UTF-8 length: values, validation cache, ABI, demand and GC passed\n",
        UTF8_LENGTH_ERRORS,
    ),
    (
        "native-runtime/string-concat",
        "tests/native/runtime_string_concat.c",
        ("compact", "verify", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime concat: bytes, scalar indices, sharing, order, ABI, and GC passed\n",
        STRING_CONCAT_ERRORS,
    ),
    (
        "native-runtime/string-fields",
        "tests/native/runtime_string_fields.c",
        ("compact", "verify", "asan-ubsan"),
        ("success", "no-interior"),
        "runtime fields: bytes, scalar indices, sharing, order, ABI, and GC passed\n",
        STRING_FIELDS_ERRORS,
    ),
    (
        "native-runtime/split-archives",
        "tests/native/runtime_split_archives.c",
        ("compact", "verify", "asan-ubsan"),
        None,
        None,
        None,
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
    needed_profiles = {profile for _, _, profiles, _, _, _ in selected for profile in profiles}
    # The split-archive case builds its own providers, including its own
    # macro-specific umbrellas. It never consumes an ordinary runtime object.
    umbrella_profiles = {profile for case_id, _, profiles, _, _, _ in selected
                         if case_id != "native-runtime/split-archives" for profile in profiles}
    runtime_objs = compile_runtime_objects(clang, out_dir, dep_cflags, umbrella_profiles)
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
            elif case_id == "native-runtime/split-archives":
                checks = run_split_archives_case(clang, out_dir, dep_cflags, dep_libs)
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
        "runtime_split_sha256": {rel: sha256_file(ROOT / rel) for rel in RUNTIME_SPLIT_FILES},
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
