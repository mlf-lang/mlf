#!/usr/bin/env python3
"""End-to-end verification of MLF-RUNTIME-LIBS-2 precompiled runtime archives.

Covers:
1. `mlfpkg runtime-libs` manifest & SHA-256 fingerprint construction, plus
   preservation of pre-existing `.probe` / `.work` user files on both failure and success.
2. Standalone `emlf FILE -o OUT` verified archive reuse (zero runtime C compile)
   and output-protection refusal against overwriting archives, manifest, or runtime sources.
3. Fail-closed automatic fallback on:
   - tampered archive bytes (`libmlf_runtime_core.a`),
   - mutated runtime header (`mlf_runtime_internal.h`),
   - mismatched compiler flags (`inputs.cflags`),
   - malformed-type valid JSON manifests (`[]`, numeric `format`, null `core.sha256`)
     across both standalone `emlf` and `mlfpkg` (no panic),
   - external `CPATH` header mutation, `CPATH` shadowing by an earlier directory,
     and deleted `header_dependencies` entry (with `runtime/` untouched),
   - non-standard `--runtime custom_runtime.c` entry in the same directory.
4. `mlfpkg --runtime-libs` package build reuse, tampered-archive fallback,
   cross-archive cache-key binding (rebuilt B must not hit cached A on external
   header change), and resistance to stray unregistered `.a` in a `runtime.o` cache entry.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def canonical_json(obj) -> str:
    return json.dumps(obj, sort_keys=True, separators=(",", ":"), ensure_ascii=False)


def run_cmd(argv, *, cwd=None, env=None, stdin_bytes=None):
    return subprocess.run(
        [str(x) for x in argv],
        cwd=str(cwd) if cwd else None,
        env=env,
        input=stdin_bytes,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )


def run_checked(argv, *, cwd=None, env=None, stdin_bytes=None):
    proc = run_cmd(argv, cwd=cwd, env=env, stdin_bytes=stdin_bytes)
    if proc.returncode != 0:
        raise RuntimeError(
            f"command failed ({proc.returncode}): {argv}\n"
            f"stdout:\n{proc.stdout.decode('utf-8', 'replace')}\n"
            f"stderr:\n{proc.stderr.decode('utf-8', 'replace')}"
        )
    return proc


def require(cond: bool, msg: str):
    if not cond:
        raise AssertionError(msg)


def verify_manifest(libs_dir: Path, runtime_dir: Path) -> dict:
    manifest_path = libs_dir / "runtime-libs.json"
    core_path = libs_dir / "libmlf_runtime_core.a"
    sys_path = libs_dir / "libmlf_runtime_sys.a"
    require(manifest_path.is_file(), f"missing {manifest_path}")
    require(core_path.is_file(), f"missing {core_path}")
    require(sys_path.is_file(), f"missing {sys_path}")

    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    require(manifest["format"] == "MLF-RUNTIME-LIBS-2", f"unexpected format: {manifest.get('format')}")
    require("gc" not in manifest["inputs"], f"unexpected legacy gc input in manifest: {manifest['inputs'].keys()}")
    require(manifest["runtime_abi"] == "mlf_require_runtime_v10_abi", f"unexpected abi: {manifest.get('runtime_abi')}")

    expected_fp = hashlib.sha256(canonical_json(manifest["inputs"]).encode("utf-8")).hexdigest()
    require(manifest["input_fingerprint"] == expected_fp, "input_fingerprint does not match canonical inputs")

    expected_sources = {
        str(p.resolve()): sha256_file(p)
        for p in sorted(runtime_dir.iterdir())
        if p.is_file() and p.suffix in (".c", ".h")
    }
    require(
        manifest["inputs"]["runtime_sources"] == expected_sources,
        "runtime_sources mismatch",
    )
    entry_path = (runtime_dir / "mlf_runtime.c").resolve()
    require(
        manifest["inputs"]["runtime_entry"] == {"path": str(entry_path), "sha256": sha256_file(entry_path)},
        "runtime_entry mismatch",
    )
    require(
        isinstance(manifest["header_dependencies"], dict) and len(manifest["header_dependencies"]) > 0,
        "empty header_dependencies",
    )
    for hpath, hsha in manifest["header_dependencies"].items():
        require(sha256_file(Path(hpath)) == hsha, f"header dependency digest mismatch: {hpath}")

    require(Path(manifest["core"]["path"]).resolve() == core_path.resolve(), "core path mismatch")
    require(Path(manifest["sys"]["path"]).resolve() == sys_path.resolve(), "sys path mismatch")
    require(manifest["core"]["sha256"] == sha256_file(core_path), "core archive sha256 mismatch")
    require(manifest["sys"]["sha256"] == sha256_file(sys_path), "sys archive sha256 mismatch")
    return manifest


def check_hello_binary(binary: Path):
    proc = run_checked([binary], stdin_bytes=b"MLF\n")
    out = proc.stdout.decode("utf-8")
    require(out == "What is your name? Hello, MLF\n", f"unexpected output: {out!r}")


def collect_err(proc, build_dir: Path) -> str:
    worker_stderrs = [
        p.read_text(encoding="utf-8", errors="replace")
        for p in build_dir.rglob("*.stderr")
        if p.is_file()
    ]
    return proc.stderr.decode("utf-8", "replace") + "\n" + "\n".join(worker_stderrs)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", required=True, type=Path)
    parser.add_argument("--manager", required=True, type=Path)
    parser.add_argument("--clang", default="clang")
    parser.add_argument("--build-runner", type=Path, default=None)
    args = parser.parse_args()

    compiler = args.compiler.resolve()
    manager = args.manager.resolve()
    require(compiler.is_file(), f"compiler not found: {compiler}")
    require(manager.is_file(), f"manager not found: {manager}")

    base_env = os.environ.copy()
    base_env.pop("MLF_RUNTIME_LIBS_DIR", None)
    base_env.pop("MLF_RUNTIME", None)
    base_env.pop("MLF_GC_PREFIX", None)
    base_env.pop("CPATH", None)
    base_env["MLF_CLANG"] = args.clang
    base_env["CC"] = args.clang
    if args.build_runner:
        base_env["MLF_BUILD_RUNNER"] = str(args.build_runner.resolve())

    with tempfile.TemporaryDirectory(prefix="mlf-runtime-libs-test-") as tmp:
        work = Path(tmp).resolve()
        runtime_c = (ROOT / "runtime/mlf_runtime.c").resolve()
        hello_src = (ROOT / "examples/io-hello.emlf").resolve()

        # 1. Build MLF-RUNTIME-LIBS-2 & verify existing .probe/.work user files are never deleted
        libs_dir = work / "runtime-libs"
        (libs_dir / ".probe").mkdir(parents=True)
        (libs_dir / ".work").mkdir(parents=True)
        probe_keep = libs_dir / ".probe/keep.txt"
        work_keep = libs_dir / ".work/keep.txt"
        probe_keep.write_text("user-probe-data\n", encoding="utf-8")
        work_keep.write_text("user-work-data\n", encoding="utf-8")

        # 1a. Missing clang must fail BEFORE touching existing .probe/.work
        bad_clang = run_cmd(
            [manager, "--clang", "/nonexistent/mlf-no-such-clang", "--runtime", runtime_c, "runtime-libs", libs_dir],
            cwd=ROOT,
            env=base_env,
        )
        require(bad_clang.returncode != 0, "missing clang unexpectedly succeeded")
        require(probe_keep.read_text(encoding="utf-8") == "user-probe-data\n", ".probe/keep.txt deleted on error")
        require(work_keep.read_text(encoding="utf-8") == "user-work-data\n", ".work/keep.txt deleted on error")

        # 1b. Publication slot being an existing directory must be rejected without touching files inside
        dir_slot_out = work / "dir-slot-out"
        (dir_slot_out / "runtime-libs.json").mkdir(parents=True)
        nested_keep = dir_slot_out / "runtime-libs.json" / "runtime-libs.json"
        nested_keep.write_text("nested-user-data\n", encoding="utf-8")
        dir_slot_cmd = [manager, "--clang", args.clang, "--runtime", runtime_c, "runtime-libs", dir_slot_out]
        dir_slot_res = run_cmd(dir_slot_cmd, cwd=ROOT, env=base_env)
        require(dir_slot_res.returncode != 0, "runtime-libs unexpectedly succeeded when runtime-libs.json is a directory")
        require(nested_keep.read_text(encoding="utf-8") == "nested-user-data\n", "directory publication slot user file overwritten")

        # 1c. Retired --gc-prefix flag must be rejected by mlfpkg; concurrent builds succeed cleanly
        # while preserving .probe/.work and ignoring any stale MLF_GC_PREFIX environment variable.
        retired_gc = run_cmd(
            [manager, "--clang", args.clang, "--runtime", runtime_c, "--gc-prefix", work / "retired-gc", "runtime-libs", libs_dir],
            cwd=ROOT,
            env=base_env,
        )
        require(retired_gc.returncode != 0, "retired --gc-prefix flag unexpectedly succeeded")
        cmd = [manager, "--clang", args.clang, "--runtime", runtime_c, "runtime-libs", libs_dir]
        legacy_env = dict(base_env, MLF_GC_PREFIX=str(work / "nonexistent-legacy-bdwgc"))
        p1 = subprocess.Popen([str(x) for x in cmd], cwd=str(ROOT), env=legacy_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        p2 = subprocess.Popen([str(x) for x in cmd], cwd=str(ROOT), env=base_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        out1, err1 = p1.communicate()
        out2, err2 = p2.communicate()
        require(p1.returncode == 0, f"concurrent build 1 failed: {err1.decode('utf-8', 'replace')}")
        require(p2.returncode == 0, f"concurrent build 2 failed: {err2.decode('utf-8', 'replace')}")
        require(out1.decode("utf-8").strip() == str(libs_dir / "runtime-libs.json"), "unexpected manifest output 1")
        require(out2.decode("utf-8").strip() == str(libs_dir / "runtime-libs.json"), "unexpected manifest output 2")
        require(probe_keep.read_text(encoding="utf-8") == "user-probe-data\n", ".probe/keep.txt deleted on build")
        require(work_keep.read_text(encoding="utf-8") == "user-work-data\n", ".work/keep.txt deleted on build")
        manifest = verify_manifest(libs_dir, runtime_c.parent)
        print("[PASS] 1. mlfpkg runtime-libs concurrent builds, slot-dir guard, and .probe/.work preservation passed")

        # 2. Standalone emlf FILE -o OUT with verified archive hit + output protection
        hit_bin = work / "hello-hit"
        hit_build = work / "hello-hit-build"
        hit_env = dict(base_env, MLF_RUNTIME_LIBS_DIR=str(libs_dir))
        run_checked([compiler, hello_src, "-o", hit_bin, "--build-dir", hit_build], cwd=ROOT, env=hit_env)
        receipt = json.loads((hit_build / "receipt.json").read_text(encoding="utf-8"))
        require(receipt["format"] == "MLF-STANDALONE-PROGRAM-BUILD-1", f"bad receipt format: {receipt}")
        require(receipt["complete"] is True, "receipt incomplete")
        require(receipt["runtime_mode"] == "precompiled-archive", f"expected archive hit: {receipt}")
        require(receipt["runtime_reused"] is True, "expected runtime_reused=True")
        require(receipt["fallback_reason"] == "", f"unexpected fallback_reason: {receipt['fallback_reason']}")
        require(receipt["runtime_libs_fingerprint"] == manifest["input_fingerprint"], "fingerprint mismatch")
        phases = [c["phase"] for c in receipt["commands"]]
        require(phases == ["llvm", "link"], f"unexpected phases on archive hit: {phases}")
        link_cmd = receipt["commands"][1]["command"]
        require(str(libs_dir / "libmlf_runtime_core.a") in link_cmd, "core archive missing in link command")
        require(str(libs_dir / "libmlf_runtime_sys.a") in link_cmd, "sys archive missing in link command")
        check_hello_binary(hit_bin)

        # 2b. Standalone output protection refuses overwriting core.a, runtime-libs.json, runtime source,
        #     core.a during bad-JSON fallback, and imported user modules (examples/modules/Geometry/Point.emlf)
        for label, target_path in [
            ("core archive", libs_dir / "libmlf_runtime_core.a"),
            ("manifest", libs_dir / "runtime-libs.json"),
            ("runtime source", runtime_c),
        ]:
            before_sha = sha256_file(target_path)
            prot_build = work / f"prot-{label.replace(' ', '-')}"
            prot = run_cmd([compiler, hello_src, "-o", target_path, "--build-dir", prot_build], cwd=ROOT, env=hit_env)
            require(prot.returncode != 0, f"standalone -o allowed overwriting {label}")
            require(sha256_file(target_path) == before_sha, f"standalone -o mutated {label}")

        bad_prot_dir = work / "runtime-libs-bad-prot"
        shutil.copytree(libs_dir, bad_prot_dir)
        (bad_prot_dir / "runtime-libs.json").write_text("[]\n", encoding="utf-8")
        core_before = sha256_file(bad_prot_dir / "libmlf_runtime_core.a")
        prot_fb = run_cmd(
            [compiler, hello_src, "-o", bad_prot_dir / "libmlf_runtime_core.a", "--build-dir", work / "prot-bad-core"],
            cwd=ROOT,
            env=dict(base_env, MLF_RUNTIME_LIBS_DIR=str(bad_prot_dir)),
        )
        require(prot_fb.returncode != 0, "standalone -o allowed overwriting core.a during bad-JSON fallback")
        require(sha256_file(bad_prot_dir / "libmlf_runtime_core.a") == core_before, "core.a mutated on fallback")

        mod_copy = work / "modules-copy"
        shutil.copytree(ROOT / "examples/modules", mod_copy)
        point_file = mod_copy / "Geometry/Point.emlf"
        point_before = sha256_file(point_file)
        prot_mod = run_cmd(
            [compiler, "-i", mod_copy, mod_copy / "Main.emlf", "-o", point_file, "--build-dir", work / "prot-mod"],
            cwd=ROOT,
            env=hit_env,
        )
        require(prot_mod.returncode != 0, "standalone -o allowed overwriting imported user module Geometry/Point.emlf")
        require(sha256_file(point_file) == point_before, "imported user module mutated")

        # 2c. Standalone output protection refuses overwriting a linked GMP static archive
        gmp_checked = False
        pkg_gmp = run_cmd(["pkg-config", "--cflags", "--libs", "gmp"], env=base_env)
        if pkg_gmp.returncode == 0:
            gmp_tokens = pkg_gmp.stdout.decode("utf-8").split()
            gmp_static = next((Path(tok) for tok in gmp_tokens if tok.endswith("libgmp.a") and Path(tok).is_file()), None)
            gmp_inc_dir = next((Path(tok[2:]) for tok in gmp_tokens if tok.startswith("-I") and Path(tok[2:]).is_dir()), None)
            if gmp_static is None:
                pkg_gmp_prefix = run_cmd(["pkg-config", "--variable=prefix", "gmp"], env=base_env)
                if pkg_gmp_prefix.returncode == 0 and pkg_gmp_prefix.stdout.decode("utf-8").strip():
                    cand = Path(pkg_gmp_prefix.stdout.decode("utf-8").strip())
                    if (cand / "lib/libgmp.a").is_file() and (cand / "include/gmp.h").is_file():
                        gmp_static = cand / "lib/libgmp.a"
                        gmp_inc_dir = cand / "include"
            if gmp_static is not None and gmp_inc_dir is not None and (gmp_inc_dir / "gmp.h").is_file():
                gmp_copy = work / "gmp-prefix-copy"
                (gmp_copy / "lib/pkgconfig").mkdir(parents=True)
                (gmp_copy / "include").mkdir(parents=True)
                libgmp_copy = gmp_copy / "lib/libgmp.a"
                shutil.copy2(gmp_static, libgmp_copy)
                shutil.copy2(gmp_inc_dir / "gmp.h", gmp_copy / "include/gmp.h")
                (gmp_copy / "lib/pkgconfig/gmp.pc").write_text(
                    f"Name: gmp\nDescription: isolated test copy\nVersion: 6.3.0\n"
                    f"Cflags: -I{gmp_copy / 'include'}\nLibs: {libgmp_copy}\n",
                    encoding="utf-8",
                )
                libgmp_before = sha256_file(libgmp_copy)
                gmp_env = dict(base_env, PKG_CONFIG_PATH=str(gmp_copy / "lib/pkgconfig"))
                probe_gmp_override = run_cmd(["pkg-config", "--libs", "gmp"], env=gmp_env)
                if probe_gmp_override.returncode == 0 and str(libgmp_copy) in probe_gmp_override.stdout.decode("utf-8"):
                    prot_gmp = run_cmd(
                        [compiler, hello_src, "-o", libgmp_copy, "--build-dir", work / "prot-libgmp"],
                        cwd=ROOT,
                        env=gmp_env,
                    )
                    prot_gmp_err = prot_gmp.stderr.decode("utf-8", errors="replace")
                    require(prot_gmp.returncode != 0, "standalone -o allowed overwriting linked libgmp.a")
                    require(
                        "output would replace a compilation input" in prot_gmp_err,
                        f"unexpected libgmp.a protection stderr: {prot_gmp_err}",
                    )
                    require(sha256_file(libgmp_copy) == libgmp_before, "isolated libgmp.a mutated")
                    gmp_checked = True

        # 2d. Concurrent standalone compilations targeting the same non-existent explicit --build-dir
        # (including symlink + trailing-slash spelling) must serialize atomically: exactly one wins,
        # winner's output and receipt match its own source, loser fails before writing output.
        race_parent = work / "explicit-build-race"
        race_parent.mkdir()
        race_link = work / "explicit-build-race-link"
        race_link.symlink_to(race_parent)
        src_alpha = race_parent / "Alpha.emlf"
        src_beta = race_parent / "Beta.emlf"
        src_alpha.write_text('-- mlf:syntax mlf-haskell-v1\nputStrLn "alpha-build"\n', encoding="utf-8")
        src_beta.write_text('-- mlf:syntax mlf-haskell-v1\nputStrLn "beta-build"\n', encoding="utf-8")
        for round_idx in range(3):
            shared_dir = race_parent / f"shared-build-{round_idx}"
            # Second process uses symlink + trailing slash to verify canonical parent lock alignment.
            shared_dir_alias = f"{race_link}/shared-build-{round_idx}/"
            out_alpha = race_parent / f"alpha-{round_idx}"
            out_beta = race_parent / f"beta-{round_idx}"
            pa = subprocess.Popen(
                [str(compiler), str(src_alpha), "-o", str(out_alpha), "--build-dir", str(shared_dir)],
                cwd=str(ROOT),
                env=hit_env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            pb = subprocess.Popen(
                [str(compiler), str(src_beta), "-o", str(out_beta), "--build-dir", shared_dir_alias],
                cwd=str(ROOT),
                env=hit_env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            _, err_a = pa.communicate()
            _, err_b = pb.communicate()
            ok_count = int(pa.returncode == 0) + int(pb.returncode == 0)
            require(
                ok_count == 1,
                f"expected exactly 1 winner for concurrent --build-dir (round {round_idx}): "
                f"a={pa.returncode} ({err_a.decode(errors='replace')!r}), "
                f"b={pb.returncode} ({err_b.decode(errors='replace')!r})",
            )
            if pa.returncode == 0:
                winner_src, winner_out, winner_expect = src_alpha, out_alpha, "alpha-build"
                loser_err, loser_out = err_b.decode("utf-8", errors="replace"), out_beta
            else:
                winner_src, winner_out, winner_expect = src_beta, out_beta, "beta-build"
                loser_err, loser_out = err_a.decode("utf-8", errors="replace"), out_alpha
            require("build directory must be fresh" in loser_err, f"unexpected loser stderr: {loser_err}")
            require(not loser_out.exists(), f"losing concurrent build wrote output: {loser_out}")
            require(winner_out.is_file(), f"winning concurrent build missing output: {winner_out}")
            win_run = run_checked([winner_out], cwd=ROOT, env=base_env)
            require(win_run.stdout.decode("utf-8").strip() == winner_expect, f"cross-wired binary output: {win_run.stdout!r}")
            win_receipt = json.loads((shared_dir / "receipt.json").read_text(encoding="utf-8"))
            require(Path(win_receipt["source"]).resolve() == winner_src.resolve(), f"receipt source mismatch: {win_receipt}")
        # Also verify lock-file protection against -o pointing at .emlf-build.lock
        lock_target = race_parent / ".emlf-build.lock"
        prot_lock = run_cmd(
            [compiler, hello_src, "-o", lock_target, "--build-dir", race_parent / "fresh-for-lock"],
            cwd=ROOT,
            env=hit_env,
        )
        prot_lock_err = prot_lock.stderr.decode("utf-8", errors="replace")
        require(prot_lock.returncode != 0, "standalone -o allowed overwriting .emlf-build.lock")
        require(
            "output would replace a compilation input" in prot_lock_err,
            f"unexpected lock protection stderr: {prot_lock_err}",
        )
        gmp_note = "and libgmp.a" if gmp_checked else "(libgmp.a skipped: static archive unavailable)"
        print(f"[PASS] 2. standalone emlf -o reused archives, serialized concurrent --build-dir, and protected archives, fallback inputs, imported modules {gmp_note}")

        # 3. Negative control: tampered archive bytes -> automatic fallback
        tampered_dir = work / "runtime-libs-tampered"
        shutil.copytree(libs_dir, tampered_dir)
        core_bytes = bytearray((tampered_dir / "libmlf_runtime_core.a").read_bytes())
        core_bytes[-1] ^= 0xFF
        (tampered_dir / "libmlf_runtime_core.a").write_bytes(bytes(core_bytes))
        fb1_bin = work / "hello-fb1"
        fb1_build = work / "hello-fb1-build"
        fb1_env = dict(base_env, MLF_RUNTIME_LIBS_DIR=str(tampered_dir))
        run_checked([compiler, hello_src, "-o", fb1_bin, "--build-dir", fb1_build], cwd=ROOT, env=fb1_env)
        fb1_receipt = json.loads((fb1_build / "receipt.json").read_text(encoding="utf-8"))
        require(fb1_receipt["runtime_mode"] == "fresh-source-compile", f"expected fallback: {fb1_receipt}")
        require(fb1_receipt["runtime_reused"] is False, "expected runtime_reused=False")
        require("sha256 mismatch" in fb1_receipt["fallback_reason"], f"unexpected reason: {fb1_receipt['fallback_reason']}")
        require(
            [c["phase"] for c in fb1_receipt["commands"]] == ["llvm", "runtime-core", "runtime-sys", "runtime-supervisor", "link"],
            f"unexpected fallback phases: {[c['phase'] for c in fb1_receipt['commands']]}",
        )
        check_hello_binary(fb1_bin)
        print("[PASS] 3. tampered archive auto-fell back cleanly to fresh split compile")

        # 4. Negative control: wrong-type valid JSON & invalid-UTF-8 (0xff) manifests -> no panic/abort, clean fallback
        wrong_type_cases = [
            ("array", b"[]\n"),
            ("num-format", b'{"format":123}\n'),
            (
                "legacy-v1-format",
                (canonical_json({**manifest, "format": "MLF-RUNTIME-LIBS-1"}) + "\n").encode("utf-8"),
            ),
            (
                "null-core-sha",
                (canonical_json({
                    **manifest,
                    "core": {"path": str(libs_dir / "libmlf_runtime_core.a"), "sha256": None},
                }) + "\n").encode("utf-8"),
            ),
            ("invalid-utf8-ff", b"\xff"),
        ]
        bad_json_dirs = {}
        for tag, payload in wrong_type_cases:
            d = work / f"runtime-libs-badjson-{tag}"
            shutil.copytree(libs_dir, d)
            (d / "runtime-libs.json").write_bytes(payload)
            bad_json_dirs[tag] = d
            fb_bin = work / f"hello-badjson-{tag}"
            fb_build = work / f"hello-badjson-{tag}-build"
            fb_env = dict(base_env, MLF_RUNTIME_LIBS_DIR=str(d))
            run_checked([compiler, hello_src, "-o", fb_bin, "--build-dir", fb_build], cwd=ROOT, env=fb_env)
            r = json.loads((fb_build / "receipt.json").read_text(encoding="utf-8"))
            require(r["runtime_mode"] == "fresh-source-compile", f"expected fallback for {tag}: {r}")
            require(r["fallback_reason"] != "", f"empty fallback_reason for {tag}")
            check_hello_binary(fb_bin)
        print("[PASS] 4. wrong-type JSON and invalid-UTF-8 (0xff) manifests fell back cleanly without panic on standalone emlf")

        # 5. Negative control: mutated runtime header + custom --runtime entry in same directory
        rt_copy = work / "runtime-copy"
        shutil.copytree(runtime_c.parent, rt_copy)
        libs_copy = work / "runtime-libs-copy"
        cmd_copy = [manager, "--clang", args.clang, "--runtime", rt_copy / "mlf_runtime.c"]
        cmd_copy += ["runtime-libs", libs_copy]
        run_checked(cmd_copy, cwd=ROOT, env=base_env)
        verify_manifest(libs_copy, rt_copy)

        # 5a. Custom entry in SAME directory as mlf_runtime.c
        custom_rt = rt_copy / "custom_runtime.c"
        custom_rt.write_text('#include "mlf_runtime.c"\n', encoding="utf-8")
        custom_build_out = work / "runtime-libs-custom"
        cmd_custom = [manager, "--clang", args.clang, "--runtime", custom_rt]
        cmd_custom += ["runtime-libs", custom_build_out]
        custom_res = run_cmd(cmd_custom, cwd=ROOT, env=base_env)
        require(custom_res.returncode != 0, "runtime-libs unexpectedly accepted custom runtime entry")

        fb_custom_bin = work / "hello-custom-rt"
        fb_custom_build = work / "hello-custom-rt-build"
        fb_custom_env = dict(base_env, MLF_RUNTIME=str(custom_rt), MLF_RUNTIME_LIBS_DIR=str(libs_copy))
        run_checked([compiler, hello_src, "-o", fb_custom_bin, "--build-dir", fb_custom_build], cwd=ROOT, env=fb_custom_env)
        r_custom = json.loads((fb_custom_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_custom["runtime_mode"] == "fresh-source-compile", f"custom runtime hit std archives: {r_custom}")
        require("non-standard runtime entry" in r_custom["fallback_reason"], f"unexpected reason: {r_custom['fallback_reason']}")
        require(
            [c["phase"] for c in r_custom["commands"]] == ["llvm", "runtime", "link"],
            f"custom runtime did not compile selected entry: {[c['phase'] for c in r_custom['commands']]}",
        )
        check_hello_binary(fb_custom_bin)

        # 5b. Same-filename mlf_runtime.c with backslash line-splice or trailing unclosed /* must be rejected
        orig_umbrella = (rt_copy / "mlf_runtime.c").read_text(encoding="utf-8")
        for tag, mutated_text in [
            ("splice", orig_umbrella.replace('#include "mlf_runtime_core.c"', '// splice \\\n#include "mlf_runtime_core.c"')),
            ("unclosed-comment", orig_umbrella + "\n/* unclosed\n"),
        ]:
            (rt_copy / "mlf_runtime.c").write_text(mutated_text, encoding="utf-8")
            cmd_u = [manager, "--clang", args.clang, "--runtime", rt_copy / "mlf_runtime.c"]
            cmd_u += ["runtime-libs", work / f"runtime-libs-bad-umb-{tag}"]
            u_res = run_cmd(cmd_u, cwd=ROOT, env=base_env)
            require(u_res.returncode != 0, f"runtime-libs accepted mutated mlf_runtime.c ({tag})")
        (rt_copy / "mlf_runtime.c").write_text(orig_umbrella, encoding="utf-8")

        # 5c. Mutated internal runtime header
        with (rt_copy / "mlf_runtime_internal.h").open("a", encoding="utf-8") as fh:
            fh.write("\n/* mutation negative control */\n")
        fb2_bin = work / "hello-fb2"
        fb2_build = work / "hello-fb2-build"
        fb2_env = dict(base_env, MLF_RUNTIME=str(rt_copy / "mlf_runtime.c"), MLF_RUNTIME_LIBS_DIR=str(libs_copy))
        run_checked([compiler, hello_src, "-o", fb2_bin, "--build-dir", fb2_build], cwd=ROOT, env=fb2_env)
        fb2_receipt = json.loads((fb2_build / "receipt.json").read_text(encoding="utf-8"))
        require(fb2_receipt["runtime_mode"] == "fresh-source-compile", f"expected header mutation fallback: {fb2_receipt}")
        require(fb2_receipt["fallback_reason"] != "", "missing fallback_reason for header mutation")
        check_hello_binary(fb2_bin)
        print("[PASS] 5. custom --runtime entry, same-filename umbrella tampering, and mutated runtime header handled fail-closed")

        # 6. Negative controls: cflags mismatch + deleted header_dependencies entry + external CPATH mutation & shadowing
        bad_flags_dir = work / "runtime-libs-bad-flags"
        shutil.copytree(libs_dir, bad_flags_dir)
        m_bad = json.loads((bad_flags_dir / "runtime-libs.json").read_text(encoding="utf-8"))
        m_bad["inputs"]["cflags"] = list(m_bad["inputs"]["cflags"]) + ["-DMLF_TEST_FLAG_MISMATCH=1"]
        m_bad["input_fingerprint"] = hashlib.sha256(canonical_json(m_bad["inputs"]).encode("utf-8")).hexdigest()
        (bad_flags_dir / "runtime-libs.json").write_text(canonical_json(m_bad) + "\n", encoding="utf-8")
        fb3_bin = work / "hello-fb3"
        fb3_build = work / "hello-fb3-build"
        run_checked(
            [compiler, hello_src, "-o", fb3_bin, "--build-dir", fb3_build],
            cwd=ROOT,
            env=dict(base_env, MLF_RUNTIME_LIBS_DIR=str(bad_flags_dir)),
        )
        fb3_receipt = json.loads((fb3_build / "receipt.json").read_text(encoding="utf-8"))
        require(fb3_receipt["runtime_mode"] == "fresh-source-compile", f"expected flag mismatch fallback: {fb3_receipt}")
        require("input fingerprint mismatch" in fb3_receipt["fallback_reason"], f"unexpected reason: {fb3_receipt['fallback_reason']}")
        check_hello_binary(fb3_bin)

        # 6b. Deleted entry from header_dependencies -> caught by clang -M completeness check
        del_hdr_dir = work / "runtime-libs-del-hdr"
        shutil.copytree(libs_dir, del_hdr_dir)
        m_del = json.loads((del_hdr_dir / "runtime-libs.json").read_text(encoding="utf-8"))
        first_hdr = next(iter(m_del["header_dependencies"]))
        del m_del["header_dependencies"][first_hdr]
        (del_hdr_dir / "runtime-libs.json").write_text(canonical_json(m_del) + "\n", encoding="utf-8")
        fb_del_bin = work / "hello-del-hdr"
        fb_del_build = work / "hello-del-hdr-build"
        run_checked(
            [compiler, hello_src, "-o", fb_del_bin, "--build-dir", fb_del_build],
            cwd=ROOT,
            env=dict(base_env, MLF_RUNTIME_LIBS_DIR=str(del_hdr_dir)),
        )
        r_del = json.loads((fb_del_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_del["runtime_mode"] == "fresh-source-compile", f"deleted header_dependencies entry bypassed verify: {r_del}")
        require("header_dependencies mismatch" in r_del["fallback_reason"], f"unexpected reason: {r_del['fallback_reason']}")
        check_hello_binary(fb_del_bin)

        # 6c. External CPATH header mutation & earlier-dir shadowing (runtime/ completely untouched!)
        cpath1 = work / "cpath-1"
        cpath2 = work / "cpath-2"
        cpath1.mkdir()
        cpath2.mkdir()
        ext_hdr = cpath2 / "limits.h"
        ext_hdr.write_text("#include_next <limits.h>\n/* ext v1 */\n", encoding="utf-8")
        cpath_env = dict(base_env, CPATH=f"{cpath1}:{cpath2}")
        libs_cpath_a = work / "runtime-libs-cpath-a"
        cmd_cp_a = [manager, "--clang", args.clang, "--runtime", runtime_c]
        cmd_cp_a += ["runtime-libs", libs_cpath_a]
        run_checked(cmd_cp_a, cwd=ROOT, env=cpath_env)
        m_cp_a = verify_manifest(libs_cpath_a, runtime_c.parent)
        require(str(ext_hdr.resolve()) in m_cp_a["header_dependencies"], "external CPATH header missing from header_dependencies")

        # Mutate external header in cpath2 (runtime/ untouched, CPATH string unchanged)
        ext_hdr.write_text("#include_next <limits.h>\n/* ext v2 */\n", encoding="utf-8")
        fb_ext_bin = work / "hello-ext-mut"
        fb_ext_build = work / "hello-ext-mut-build"
        run_checked(
            [compiler, hello_src, "-o", fb_ext_bin, "--build-dir", fb_ext_build],
            cwd=ROOT,
            env=dict(cpath_env, MLF_RUNTIME_LIBS_DIR=str(libs_cpath_a)),
        )
        r_ext = json.loads((fb_ext_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_ext["runtime_mode"] == "fresh-source-compile", f"external CPATH mutation bypassed verify: {r_ext}")
        require("header_dependencies mismatch" in r_ext["fallback_reason"], f"unexpected reason: {r_ext['fallback_reason']}")
        check_hello_binary(fb_ext_bin)

        # Restore cpath2/limits.h to v1, then shadow with cpath1/limits.h (cpath2 untouched!)
        ext_hdr.write_text("#include_next <limits.h>\n/* ext v1 */\n", encoding="utf-8")
        shadow_hdr = cpath1 / "limits.h"
        shadow_hdr.write_text("#include_next <limits.h>\n/* ext shadow */\n", encoding="utf-8")
        fb_sh_bin = work / "hello-ext-shadow"
        fb_sh_build = work / "hello-ext-shadow-build"
        run_checked(
            [compiler, hello_src, "-o", fb_sh_bin, "--build-dir", fb_sh_build],
            cwd=ROOT,
            env=dict(cpath_env, MLF_RUNTIME_LIBS_DIR=str(libs_cpath_a)),
        )
        r_sh = json.loads((fb_sh_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_sh["runtime_mode"] == "fresh-source-compile", f"CPATH shadowing bypassed verify: {r_sh}")
        require("header_dependencies mismatch" in r_sh["fallback_reason"], f"unexpected reason: {r_sh['fallback_reason']}")
        check_hello_binary(fb_sh_bin)
        shadow_hdr.unlink()

        # 6d. Symlink-swap negative control: same canonical set {A.inc, B.inc} & hashes, swapped include order
        sym_dir = work / "cpath-sym"
        sym_dir.mkdir()
        inc_a = sym_dir / "A.inc"
        inc_b = sym_dir / "B.inc"
        inc_a.write_text("#undef MLF_SYM_PROBE\n#define MLF_SYM_PROBE 1\n", encoding="utf-8")
        inc_b.write_text("#undef MLF_SYM_PROBE\n#define MLF_SYM_PROBE 2\n", encoding="utf-8")
        link1 = sym_dir / "first.h"
        link2 = sym_dir / "second.h"
        link1.symlink_to(inc_a)
        link2.symlink_to(inc_b)
        (sym_dir / "limits.h").write_text('#include_next <limits.h>\n#include "first.h"\n#include "second.h"\n', encoding="utf-8")
        sym_env = dict(base_env, CPATH=str(sym_dir))
        libs_sym = work / "runtime-libs-sym"
        cmd_sym = [manager, "--clang", args.clang, "--runtime", runtime_c]
        cmd_sym += ["runtime-libs", libs_sym]
        run_checked(cmd_sym, cwd=ROOT, env=sym_env)
        # Swap link1 and link2 (canonical set {A.inc, B.inc} & digests unchanged!)
        link1.unlink()
        link2.unlink()
        link1.symlink_to(inc_b)
        link2.symlink_to(inc_a)
        fb_sym_bin = work / "hello-sym-swap"
        fb_sym_build = work / "hello-sym-swap-build"
        run_checked(
            [compiler, hello_src, "-o", fb_sym_bin, "--build-dir", fb_sym_build],
            cwd=ROOT,
            env=dict(sym_env, MLF_RUNTIME_LIBS_DIR=str(libs_sym)),
        )
        r_sym = json.loads((fb_sym_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_sym["runtime_mode"] == "fresh-source-compile", f"symlink swap bypassed verify: {r_sym}")
        require("header_dependencies mismatch" in r_sym["fallback_reason"], f"unexpected reason: {r_sym['fallback_reason']}")
        check_hello_binary(fb_sym_bin)

        # 6e. Relative CPATH (including empty segment `:/abs`) disables precompiled reuse
        for tag, rel_cpath in [("rel", "shim"), ("empty-seg", f":{cpath2}")]:
            fb_rel_bin = work / f"hello-rel-{tag}"
            fb_rel_build = work / f"hello-rel-{tag}-build"
            run_checked(
                [compiler, hello_src, "-o", fb_rel_bin, "--build-dir", fb_rel_build],
                cwd=ROOT,
                env=dict(base_env, CPATH=rel_cpath, MLF_RUNTIME_LIBS_DIR=str(libs_dir)),
            )
            r_rel = json.loads((fb_rel_build / "receipt.json").read_text(encoding="utf-8"))
            require(r_rel["runtime_mode"] == "fresh-source-compile", f"relative CPATH ({tag}) reused archives: {r_rel}")
            require("relative CPATH" in r_rel["fallback_reason"], f"unexpected reason for {tag}: {r_rel['fallback_reason']}")
            check_hello_binary(fb_rel_bin)

        # 6f. Symlink `alias/../x.inc` must resolve via OS canonicalPath to real `q/x.inc`, not lexical decoy `p/x.inc`
        p_dir = work / "alias-p"
        q_dir = work / "alias-q"
        (q_dir / "sub").mkdir(parents=True)
        p_dir.mkdir(parents=True)
        (p_dir / "alias").symlink_to(q_dir / "sub")
        (p_dir / "x.inc").write_text("#define MLF_DECOY_X 1\n", encoding="utf-8")
        real_x = q_dir / "x.inc"
        real_x.write_text("#define MLF_REAL_X 1\n", encoding="utf-8")
        (p_dir / "limits.h").write_text('#include_next <limits.h>\n#include "alias/../x.inc"\n', encoding="utf-8")
        alias_env = dict(base_env, CPATH=str(p_dir))
        libs_alias = work / "runtime-libs-alias"
        cmd_al = [manager, "--clang", args.clang, "--runtime", runtime_c]
        cmd_al += ["runtime-libs", libs_alias]
        run_checked(cmd_al, cwd=ROOT, env=alias_env)
        m_al = verify_manifest(libs_alias, runtime_c.parent)
        real_targets = [entry[1] for entry in m_al["header_dependency_bindings"]]
        require(str(real_x.resolve()) in real_targets, f"alias/../x.inc resolved to wrong target: {real_targets}")
        real_x.write_text("#define MLF_REAL_X 2\n", encoding="utf-8")
        fb_al_bin = work / "hello-alias"
        fb_al_build = work / "hello-alias-build"
        run_checked(
            [compiler, hello_src, "-o", fb_al_bin, "--build-dir", fb_al_build],
            cwd=ROOT,
            env=dict(alias_env, MLF_RUNTIME_LIBS_DIR=str(libs_alias)),
        )
        r_al = json.loads((fb_al_build / "receipt.json").read_text(encoding="utf-8"))
        require(r_al["runtime_mode"] == "fresh-source-compile", f"alias/../x.inc mutation bypassed verify: {r_al}")
        check_hello_binary(fb_al_bin)
        print("[PASS] 6. cflags, deleted header, CPATH mutation/shadow/relative, symlink swap, and alias/.. all passed")

        # 7. mlfpkg --runtime-libs reuse, bad-JSON fallback, cache-key isolation (A vs B), and stray .a resistance
        runner_bin = args.build_runner
        if runner_bin is None:
            candidate_runner = work / "mlf-build-runner"
            run_checked(
                [args.clang, "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror",
                 ROOT / "runtime/mlf_build_runner.c", "-o", candidate_runner],
                cwd=ROOT,
                env=base_env,
            )
            runner_bin = candidate_runner
        pkg_env = dict(base_env, MLF_BUILD_RUNNER=str(runner_bin))
        pkg_app = work / "pkg-app"
        shutil.copytree(ROOT / "examples/packages", pkg_app)
        if (pkg_app / ".mlf-build").exists():
            shutil.rmtree(pkg_app / ".mlf-build")

        pkg_hit = work / "pkg-build-hit"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", libs_dir,
             "--build-dir", pkg_hit, "--jobs", "2", "--timeout", "180", "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_env,
        )
        hit_report = json.loads((pkg_hit / "build-report.json").read_text(encoding="utf-8"))
        hit_kinds = [row["kind"] for row in hit_report["builds"]]
        require("runtime archives" in hit_kinds, f"expected runtime archives in build report: {hit_kinds}")
        require("runtime object" not in hit_kinds, f"unexpected runtime object compile in archive hit: {hit_kinds}")
        require(
            len(hit_report.get("runtime_header_bindings", [])) > 0
            and len(hit_report["runtime_header_bindings"][0].get("bindings", [])) > 0,
            f"missing merged runtime_header_bindings in --jobs 2 report: {hit_report.get('runtime_header_bindings')}",
        )

        # 7a-serial: --jobs 1 also merges runtime_header_bindings into top-level build-report.json
        pkg_hit_j1 = work / "pkg-build-hit-j1"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", libs_dir,
             "--build-dir", pkg_hit_j1, "--jobs", "1", "--timeout", "180", "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_env,
        )
        hit_report_j1 = json.loads((pkg_hit_j1 / "build-report.json").read_text(encoding="utf-8"))
        require(
            len(hit_report_j1.get("runtime_header_bindings", [])) > 0
            and len(hit_report_j1["runtime_header_bindings"][0].get("bindings", [])) > 0,
            f"missing merged runtime_header_bindings in --jobs 1 report: {hit_report_j1.get('runtime_header_bindings')}",
        )

        # 7b. Tampered archive + wrong-type JSON + invalid UTF-8 (0xff) fallback on mlfpkg (no panic/abort)
        for label, bad_dir in [
            ("tampered", tampered_dir),
            ("badjson-array", bad_json_dirs["array"]),
            ("badutf8-ff", bad_json_dirs["invalid-utf8-ff"]),
        ]:
            pkg_fb = work / f"pkg-build-fb-{label}"
            res_fb = run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
                 "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", bad_dir,
                 "--build-dir", pkg_fb, "--jobs", "2", "--timeout", "180", "test", "--target", "hello"],
                cwd=ROOT,
                env=pkg_env,
            )
            fb_report = json.loads((pkg_fb / "build-report.json").read_text(encoding="utf-8"))
            fb_kinds = [row["kind"] for row in fb_report["builds"]]
            require("runtime object" in fb_kinds, f"expected runtime object fallback for {label}: {fb_kinds}")
            require("runtime archives" not in fb_kinds, f"unexpected runtime archives for {label}: {fb_kinds}")
            require("falling back to source compile" in collect_err(res_fb, pkg_fb), f"missing fallback warning for {label}")

        # 7c. Cache-key isolation: rebuilt archive B (after external CPATH header change, same fp!) must NOT hit cached A
        shared_cache = work / "shared-pkg-cache"
        pkg_cpath_env = dict(pkg_env, CPATH=f"{cpath1}:{cpath2}")
        pkg_a = work / "pkg-cpath-a"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", libs_cpath_a,
             "--cache-dir", shared_cache, "--build-dir", pkg_a, "--jobs", "2", "--timeout", "180",
             "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_cpath_env,
        )
        rep_a = json.loads((pkg_a / "build-report.json").read_text(encoding="utf-8"))
        arch_rows_a = [r for r in rep_a["builds"] if r["kind"] == "runtime archives"]
        require(len(arch_rows_a) == 1 and arch_rows_a[0]["cached"] is False, f"unexpected build A rows: {arch_rows_a}")

        # Mutate external header and build archive B (note: inputs.fp is identical!)
        ext_hdr.write_text("#include_next <limits.h>\n/* ext v2 cache isolation */\n", encoding="utf-8")
        libs_cpath_b = work / "runtime-libs-cpath-b"
        cmd_cp_b = [manager, "--clang", args.clang, "--runtime", runtime_c]
        cmd_cp_b += ["runtime-libs", libs_cpath_b]
        run_checked(cmd_cp_b, cwd=ROOT, env=pkg_cpath_env)
        m_cp_b = verify_manifest(libs_cpath_b, runtime_c.parent)
        require(m_cp_b["input_fingerprint"] == m_cp_a["input_fingerprint"], "test setup expected equal input_fingerprint")
        require(m_cp_b["header_dependencies"] != m_cp_a["header_dependencies"], "test setup expected different header_dependencies")

        pkg_b = work / "pkg-cpath-b"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", libs_cpath_b,
             "--cache-dir", shared_cache, "--build-dir", pkg_b, "--jobs", "2", "--timeout", "180",
             "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_cpath_env,
        )
        rep_b = json.loads((pkg_b / "build-report.json").read_text(encoding="utf-8"))
        arch_rows_b = [r for r in rep_b["builds"] if r["kind"] == "runtime archives"]
        require(len(arch_rows_b) == 1 and arch_rows_b[0]["cached"] is False, f"archive B wrongly hit cached A: {arch_rows_b}")
        require(arch_rows_b[0]["key"] != arch_rows_a[0]["key"], "archive B reused cache key of archive A")

        # 7d. Mixed runtime.o injected into runtime archives cache entry (even with artifact.json updated) must be rejected/rebuilt
        arch_cache_dir = shared_cache / arch_rows_b[0]["key"]
        fake_obj = arch_cache_dir / "runtime.o"
        fake_obj.write_bytes(b"FAKE-OBJECT")
        stamp_path = arch_cache_dir / "artifact.json"
        stamp_doc = json.loads(stamp_path.read_text(encoding="utf-8"))
        stamp_doc["files"]["runtime.o"] = sha256_file(fake_obj)
        stamp_path.write_text(canonical_json(stamp_doc) + "\n", encoding="utf-8")
        pkg_mixed = work / "pkg-cpath-mixed"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c, "--runtime-libs", libs_cpath_b,
             "--cache-dir", shared_cache, "--build-dir", pkg_mixed, "--jobs", "2", "--timeout", "180",
             "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_cpath_env,
        )
        rep_mixed = json.loads((pkg_mixed / "build-report.json").read_text(encoding="utf-8"))
        mixed_rows = [r for r in rep_mixed["builds"] if r["kind"] == "runtime archives"]
        require(len(mixed_rows) == 1 and mixed_rows[0]["cached"] is False, f"mixed archive cache entry was not rebuilt: {mixed_rows}")
        require(not fake_obj.exists(), "mixed runtime.o survived archive cache rebuild")

        # 7e. Stray unregistered .a in a runtime.o cache dir must not cause mis-dispatch
        stray_cache = work / "stray-pkg-cache"
        pkg_fresh1 = work / "pkg-fresh-1"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c,
             "--cache-dir", stray_cache, "--build-dir", pkg_fresh1, "--jobs", "2", "--timeout", "180",
             "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_env,
        )
        rep_fresh1 = json.loads((pkg_fresh1 / "build-report.json").read_text(encoding="utf-8"))
        rt_rows = [r for r in rep_fresh1["builds"] if r["kind"] == "runtime object"]
        require(len(rt_rows) == 1, f"expected runtime object build row: {rt_rows}")
        rt_cache_dir = stray_cache / rt_rows[0]["key"]
        require((rt_cache_dir / "runtime.o").is_file(), f"missing runtime.o in {rt_cache_dir}")
        (rt_cache_dir / "libmlf_runtime_core.a").write_bytes(b"NOT-A-VALID-ARCHIVE")
        pkg_fresh2 = work / "pkg-fresh-2"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
             "--clang", args.clang, "--runtime", runtime_c,
             "--cache-dir", stray_cache, "--build-dir", pkg_fresh2, "--jobs", "2", "--timeout", "180",
             "test", "--target", "hello"],
            cwd=ROOT,
            env=pkg_env,
        )
        # 7f. Sibling <prefix>/lib/mlf-runtime auto-discovery without --runtime-libs
        # (both in-session without --timeout and runner-supervised with --timeout),
        # silent tampered fallback (checked across parent + *.stderr), relative
        # --runtime-libs / MLF_RUNTIME_LIBS_DIR under default fused schedule, and
        # external CPATH header-binding isolation on auto-discovered mismatch.
        auto_prefix = work / "auto-prefix"
        (auto_prefix / "bin").mkdir(parents=True)
        auto_compiler = auto_prefix / "bin" / compiler.name
        shutil.copy2(compiler, auto_compiler)
        auto_libs = auto_prefix / "lib" / "mlf-runtime"
        shutil.copytree(libs_dir, auto_libs)
        for label, extra_flags in (("in-session", []), ("timeout-runner", ["--timeout", "180"])):
            pkg_auto_hit = work / f"pkg-auto-hit-{label}"
            run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", auto_compiler,
                 "--clang", args.clang, "--runtime", runtime_c,
                 "--cache-dir", work / f"auto-cache-hit-{label}", "--build-dir", pkg_auto_hit,
                 "--jobs", "1", *extra_flags, "build", "--target", "hello"],
                cwd=ROOT,
                env=pkg_env,
            )
            rep_auto_hit = json.loads((pkg_auto_hit / "build-report.json").read_text(encoding="utf-8"))
            auto_arch_rows = [r for r in rep_auto_hit["builds"] if r["kind"] == "runtime archives"]
            require(len(auto_arch_rows) == 1, f"expected auto-discovered runtime archives reuse ({label}): {rep_auto_hit['builds']}")
            require(not any("-c" in c.get("argv", []) and str(runtime_c) in c.get("argv", [])
                            for c in rep_auto_hit.get("commands", [])),
                    f"auto-discovered runtime-libs unexpectedly compiled runtime.c ({label})")
            if label == "in-session":
                require(any(c.get("in_session") for c in rep_auto_hit.get("commands", [])),
                        f"expected in_session commands for {label}: {rep_auto_hit.get('commands')}")
            else:
                require(all(t.get("pid", 0) > 0 for t in rep_auto_hit["scheduler_results"][0]["tasks"]),
                        f"expected real mlf-build-runner worker PIDs (>0) for {label}: {rep_auto_hit['scheduler_results'][0]['tasks']}")

        (auto_libs / "libmlf_runtime_core.a").write_bytes(b"TAMPERED-AUTO-ARCHIVE")
        pkg_auto_fb = work / "pkg-auto-fallback"
        auto_fb_proc = run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", auto_compiler,
             "--clang", args.clang, "--runtime", runtime_c,
             "--cache-dir", work / "auto-cache-fb", "--build-dir", pkg_auto_fb, "--jobs", "1",
             "build", "--target", "hello"],
            cwd=ROOT,
            env=pkg_env,
        )
        rep_auto_fb = json.loads((pkg_auto_fb / "build-report.json").read_text(encoding="utf-8"))
        auto_fb_rows = [r for r in rep_auto_fb["builds"] if r["kind"] == "runtime object"]
        require(len(auto_fb_rows) == 1, f"tampered auto-discovered runtime-libs did not fall back to runtime object: {rep_auto_fb['builds']}")
        auto_fb_all_err = collect_err(auto_fb_proc, pkg_auto_fb)
        require("runtime-libs verification failed" not in auto_fb_all_err,
                f"tampered auto-discovered fallback should stay quiet on stderr/*.stderr: {auto_fb_all_err}")

        # Relative --runtime-libs ./rel-libs and MLF_RUNTIME_LIBS_DIR=./rel-libs under default fused schedule
        rel_cwd = work / "rel-cwd"
        rel_cwd.mkdir()
        rel_libs = rel_cwd / "rel-libs"
        shutil.copytree(libs_dir, rel_libs)
        for label, extra_args, extra_env in (
            ("rel-flag", ["--runtime-libs", "./rel-libs"], pkg_env),
            ("rel-env", [], dict(pkg_env, MLF_RUNTIME_LIBS_DIR="./rel-libs")),
        ):
            pkg_rel = work / f"pkg-{label}"
            run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
                 "--clang", args.clang, "--runtime", runtime_c, *extra_args,
                 "--cache-dir", work / f"cache-{label}", "--build-dir", pkg_rel, "--jobs", "1",
                 "build", "--target", "hello"],
                cwd=rel_cwd,
                env=extra_env,
            )
            rep_rel = json.loads((pkg_rel / "build-report.json").read_text(encoding="utf-8"))
            rel_rows = [r for r in rep_rel["builds"] if r["kind"] == "runtime archives"]
            require(len(rel_rows) == 1, f"{label} did not reuse relative runtime-libs under default fused schedule: {rep_rel['builds']}")

        # Auto-discovered mismatch with external CPATH header mutation v1 -> v2 -> v3 must not reuse stale v2 runtime.o
        auto_cpath_dir = work / "auto-cpath-inc"
        auto_cpath_dir.mkdir()
        auto_cpath_hdr = auto_cpath_dir / "limits.h"
        auto_cpath_hdr.write_text("#include_next <limits.h>\n/* auto-v1 */\n", encoding="utf-8")
        auto_cpath_env = dict(pkg_env, CPATH=str(auto_cpath_dir))
        auto_cpath_prefix = work / "auto-cpath-prefix"
        (auto_cpath_prefix / "bin").mkdir(parents=True)
        auto_cpath_compiler = auto_cpath_prefix / "bin" / compiler.name
        shutil.copy2(compiler, auto_cpath_compiler)
        auto_cpath_libs = auto_cpath_prefix / "lib" / "mlf-runtime"
        run_checked(
            [manager, "--clang", args.clang, "--runtime", runtime_c, "runtime-libs", auto_cpath_libs],
            cwd=ROOT,
            env=auto_cpath_env,
        )
        auto_shared_cache = work / "auto-cpath-shared-cache"
        auto_cpath_hdr.write_text("#include_next <limits.h>\n/* auto-v2 */\n", encoding="utf-8")
        pkg_auto_v2 = work / "pkg-auto-v2"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", auto_cpath_compiler,
             "--clang", args.clang, "--runtime", runtime_c,
             "--cache-dir", auto_shared_cache, "--build-dir", pkg_auto_v2, "--jobs", "1",
             "build", "--target", "hello"],
            cwd=ROOT,
            env=auto_cpath_env,
        )
        rep_auto_v2 = json.loads((pkg_auto_v2 / "build-report.json").read_text(encoding="utf-8"))
        v2_rows = [r for r in rep_auto_v2["builds"] if r["kind"] == "runtime object"]
        require(len(v2_rows) == 1 and v2_rows[0]["cached"] is False, f"expected v2 runtime object fallback compile: {v2_rows}")

        auto_cpath_hdr.write_text("#include_next <limits.h>\n/* auto-v3 */\n", encoding="utf-8")
        pkg_auto_v3 = work / "pkg-auto-v3"
        run_checked(
            [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", auto_cpath_compiler,
             "--clang", args.clang, "--runtime", runtime_c,
             "--cache-dir", auto_shared_cache, "--build-dir", pkg_auto_v3, "--jobs", "1",
             "build", "--target", "hello"],
            cwd=ROOT,
            env=auto_cpath_env,
        )
        rep_auto_v3 = json.loads((pkg_auto_v3 / "build-report.json").read_text(encoding="utf-8"))
        v3_rows = [r for r in rep_auto_v3["builds"] if r["kind"] == "runtime object"]
        require(len(v3_rows) == 1 and v3_rows[0]["cached"] is False, f"v3 wrongly reused stale v2 runtime.o: {v3_rows}")
        require(v3_rows[0]["key"] != v2_rows[0]["key"], "v3 reused v2 runtime object cache key after CPATH header change")

        if os.name == "posix":
            # POSIX backslash literal preservation on ordinary build (--pgo-use & --build-dir must not rewrite \ to /)
            bs_cwd = work / "bs-pgo-cwd"
            (bs_cwd / "p").mkdir(parents=True)
            bs_prof = bs_cwd / "p\\one.profdata"
            sl_prof = bs_cwd / "p/one.profdata"
            bs_prof.write_bytes(b"LITERAL-BACKSLASH-PGO-V1\n")
            sl_prof.write_bytes(b"SLASH-DECOY-PGO\n")
            bs_sha_v1 = sha256_file(bs_prof)
            sl_sha = sha256_file(sl_prof)
            require(bs_sha_v1 != sl_sha, "test setup expected distinct profile digests")
            real_clang_path = shutil.which(args.clang) or str(args.clang)
            strip_pgo_clang = work / "strip-pgo-clang.py"
            strip_pgo_clang.write_text(
                f"#!{sys.executable}\n"
                "import os, sys\n"
                "args = [a for a in sys.argv[1:] if not a.startswith('-fprofile-use=')]\n"
                f"os.execv({real_clang_path!r}, [{real_clang_path!r}, *args])\n",
                encoding="utf-8",
            )
            strip_pgo_clang.chmod(strip_pgo_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
            bs_cache = work / "bs-pgo-cache"
            run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
                 "--clang", strip_pgo_clang, "--runtime", runtime_c,
                 "--pgo-target", "hello", "--pgo-use", "p\\one.profdata",
                 "--cache-dir", bs_cache, "--build-dir", "out\\dir", "--jobs", "1",
                 "build", "--target", "hello"],
                cwd=bs_cwd,
                env=pkg_env,
            )
            bs_out_dir = bs_cwd / "out\\dir"
            require((bs_out_dir / "bin" / "hello").is_file(), f"literal backslash --build-dir missing binary: {bs_out_dir}")
            require(not (bs_cwd / "out" / "dir").exists(), "backslash --build-dir was wrongly rewritten to out/dir")
            rep_bs1 = json.loads((bs_out_dir / "build-report.json").read_text(encoding="utf-8"))
            exe_bs1 = [r for r in rep_bs1["builds"] if r["kind"].startswith("executable ") and r["kind"].endswith(":hello")]
            require(len(exe_bs1) == 1, f"expected executable build row in bs1: {rep_bs1['builds']}")
            rt_bs1 = [r for r in rep_bs1["builds"] if r["kind"] == "runtime object"]
            require(len(rt_bs1) == 1, f"expected runtime object build row under PGO: {rep_bs1['builds']}")
            # Verify literal p\one.profdata path & sha256 bound (not decoy p/one.profdata)
            pgo_cfg = rep_bs1.get("config", {}).get("native-pgo", {}).get("profile", {})
            if pgo_cfg:
                require(pgo_cfg.get("sha256") == bs_sha_v1 and pgo_cfg.get("path", "").endswith("p\\one.profdata"),
                        f"PGO config used wrong profile: {pgo_cfg}")
            # Mutate ONLY literal p\one.profdata and verify cache key changes (proving literal file was hashed)
            bs_prof.write_bytes(b"LITERAL-BACKSLASH-PGO-V2\n")
            run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", compiler,
                 "--clang", strip_pgo_clang, "--runtime", runtime_c,
                 "--pgo-target", "hello", "--pgo-use", "p\\one.profdata",
                 "--cache-dir", bs_cache, "--build-dir", "out\\dir-v2", "--jobs", "1",
                 "build", "--target", "hello"],
                cwd=bs_cwd,
                env=pkg_env,
            )
            rep_bs2 = json.loads((bs_cwd / "out\\dir-v2" / "build-report.json").read_text(encoding="utf-8"))
            rt_bs2 = [r for r in rep_bs2["builds"] if r["kind"] == "runtime object"]
            require(len(rt_bs2) == 1 and rt_bs2[0]["key"] != rt_bs1[0]["key"],
                    f"mutating literal p\\one.profdata did not invalidate PGO runtime cache key: {rt_bs1} vs {rt_bs2}")

            # Non-PGO POSIX literal backslash --build-dir (out\dir) through both sibling
            # archive verification (in-session + timeout runner) and tampered source fallback.
            def leftover_exclusive_dirs(root_dir):
                return [
                    str(p) for p in root_dir.rglob("*")
                    if p.is_dir() and (
                        p.name.startswith(".mlf-runtime-libs-verify-")
                        or p.name.startswith(".mlf-runtime-fallback-")
                        or p.name.startswith(".mlf-runtime-libs-work-")
                    )
                ]

            bs_auto_prefix = work / "bs-auto-prefix"
            (bs_auto_prefix / "bin").mkdir(parents=True)
            bs_auto_compiler = bs_auto_prefix / "bin" / compiler.name
            shutil.copy2(compiler, bs_auto_compiler)
            bs_auto_libs = bs_auto_prefix / "lib" / "mlf-runtime"
            shutil.copytree(libs_dir, bs_auto_libs)
            bs_nonpgo_cwd = work / "bs-nonpgo-cwd"
            bs_nonpgo_cwd.mkdir()
            for label, extra_flags in (("in-session", []), ("timeout-runner", ["--timeout", "180"])):
                rel_out = f"out\\dir-{label}"
                run_checked(
                    [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", bs_auto_compiler,
                     "--clang", args.clang, "--runtime", runtime_c,
                     "--cache-dir", work / f"bs-nonpgo-cache-{label}", "--build-dir", rel_out,
                     "--jobs", "1", *extra_flags, "build", "--target", "hello"],
                    cwd=bs_nonpgo_cwd,
                    env=pkg_env,
                )
                out_dir = bs_nonpgo_cwd / rel_out
                require((out_dir / "bin" / "hello").is_file(), f"non-PGO backslash build missing binary ({label}): {out_dir}")
                require(not (bs_nonpgo_cwd / "out").exists(), f"non-PGO backslash --build-dir wrongly created out/ ({label})")
                require(not leftover_exclusive_dirs(out_dir),
                        f"leftover exclusive temp dirs in non-PGO backslash hit ({label}): {leftover_exclusive_dirs(out_dir)}")
                rep_np = json.loads((out_dir / "build-report.json").read_text(encoding="utf-8"))
                np_arch = [r for r in rep_np["builds"] if r["kind"] == "runtime archives"]
                np_obj = [r for r in rep_np["builds"] if r["kind"] == "runtime object"]
                require(len(np_arch) == 1 and len(np_obj) == 0,
                        f"expected non-PGO backslash runtime archives hit ({label}): {rep_np['builds']}")
                if label == "in-session":
                    require(any(c.get("in_session") for c in rep_np.get("commands", [])),
                            f"expected in_session commands for non-PGO backslash ({label})")
                else:
                    require(all(t.get("pid", 0) > 0 for t in rep_np["scheduler_results"][0]["tasks"]),
                            f"expected runner worker PIDs (>0) for non-PGO backslash ({label})")

            (bs_auto_libs / "libmlf_runtime_core.a").write_bytes(b"TAMPERED-BS-AUTO-ARCHIVE")
            rel_fb_out = "out\\dir-fallback"
            bs_fb_proc = run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", bs_auto_compiler,
                 "--clang", args.clang, "--runtime", runtime_c,
                 "--cache-dir", work / "bs-nonpgo-cache-fb", "--build-dir", rel_fb_out,
                 "--jobs", "1", "build", "--target", "hello"],
                cwd=bs_nonpgo_cwd,
                env=pkg_env,
            )
            fb_out_dir = bs_nonpgo_cwd / rel_fb_out
            require((fb_out_dir / "bin" / "hello").is_file(), f"non-PGO backslash fallback missing binary: {fb_out_dir}")
            require(not (bs_nonpgo_cwd / "out").exists(), "non-PGO backslash fallback wrongly created out/")
            require(not leftover_exclusive_dirs(fb_out_dir),
                    f"leftover exclusive temp dirs in non-PGO backslash fallback: {leftover_exclusive_dirs(fb_out_dir)}")
            rep_np_fb = json.loads((fb_out_dir / "build-report.json").read_text(encoding="utf-8"))
            require(len([r for r in rep_np_fb["builds"] if r["kind"] == "runtime object"]) == 1
                    and len([r for r in rep_np_fb["builds"] if r["kind"] == "runtime archives"]) == 0,
                    f"non-PGO backslash tampered archive did not fall back cleanly: {rep_np_fb['builds']}")
            require("runtime-libs verification failed" not in collect_err(bs_fb_proc, fb_out_dir),
                    "non-PGO backslash auto-discovered fallback should stay quiet")

            # 3-way runner-supervised slow-probe contrast (in-budget success, over-budget 124, genuine SIGKILL 137)
            probe_hook_clang = work / "clang-probe-hook.sh"
            probe_hook_clang.write_text(
                "#!/bin/sh\n"
                "is_probe=0\n"
                "for arg in \"$@\"; do\n"
                "  case \"$arg\" in\n"
                "    *target-probe.c) is_probe=1 ;;\n"
                "  esac\n"
                "done\n"
                "if [ \"$is_probe\" = \"1\" ]; then\n"
                "  case \"${MLF_TEST_PROBE_MODE:-pass}\" in\n"
                "    sleep12) /bin/sleep 1.2 ;;\n"
                "    sleep15) exec /bin/sleep 15 ;;\n"
                "    sigkill) kill -9 \"$PPID\"; exit 1 ;;\n"
                "  esac\n"
                "fi\n"
                f"exec {shlex.quote(real_clang_path)} \"$@\"\n",
                encoding="utf-8",
            )
            probe_hook_clang.chmod(probe_hook_clang.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
            probe_prefix = work / "probe-prefix"
            (probe_prefix / "bin").mkdir(parents=True)
            probe_compiler = probe_prefix / "bin" / compiler.name
            shutil.copy2(compiler, probe_compiler)
            probe_libs = probe_prefix / "lib" / "mlf-runtime"
            run_checked(
                [manager, "--clang", probe_hook_clang, "--runtime", runtime_c, "runtime-libs", probe_libs],
                cwd=ROOT,
                env=pkg_env,
            )
            # (a) In-budget slow target-probe.c (1.2s under --timeout 60) succeeds reusing runtime archives
            pkg_probe_ok = work / "pkg-probe-ok"
            probe_cache_ok = work / "probe-cache-ok"
            run_checked(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", probe_compiler,
                 "--clang", probe_hook_clang, "--runtime", runtime_c,
                 "--cache-dir", probe_cache_ok, "--build-dir", pkg_probe_ok,
                 "--jobs", "1", "--timeout", "60", "build", "--target", "hello"],
                cwd=ROOT,
                env=dict(pkg_env, MLF_TEST_PROBE_MODE="sleep12"),
            )
            rep_pok = json.loads((pkg_probe_ok / "build-report.json").read_text(encoding="utf-8"))
            pok_rt = [r for r in rep_pok["builds"] if r["kind"] == "runtime archives"]
            require(len(pok_rt) == 1, f"in-budget slow probe did not reuse runtime archives: {rep_pok['builds']}")
            # (b) Over-budget slow target-probe.c (15s under --timeout 6) -> runner records runtime-* failed 124 + blocked
            probe_cache_to = work / "probe-cache-to"
            shutil.copytree(probe_cache_ok, probe_cache_to)
            shutil.rmtree(probe_cache_to / pok_rt[0]["key"], ignore_errors=True)
            pkg_probe_to = work / "pkg-probe-to"
            res_pto = run_cmd(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", probe_compiler,
                 "--clang", probe_hook_clang, "--runtime", runtime_c,
                 "--cache-dir", probe_cache_to, "--build-dir", pkg_probe_to,
                 "--jobs", "1", "--timeout", "6", "build", "--target", "hello"],
                cwd=ROOT,
                env=dict(pkg_env, MLF_TEST_PROBE_MODE="sleep15"),
            )
            require(res_pto.returncode != 0, "over-budget slow probe unexpectedly succeeded")
            rep_pto = json.loads((pkg_probe_to / "build-report.json").read_text(encoding="utf-8"))
            sched_pto = rep_pto["scheduler_results"][-1]
            failed_pto = [t for t in sched_pto["tasks"] if t["state"] == "failed"]
            blocked_pto = [t for t in sched_pto["tasks"] if t["state"] == "blocked"]
            require(sched_pto["exit_code"] == 124 and len(failed_pto) == 1
                    and failed_pto[0]["id"].startswith("runtime-") and failed_pto[0]["exit_code"] == 124
                    and len(blocked_pto) > 0,
                    f"expected runner 124 timeout on runtime-* task with blocked downstream, got {sched_pto}")
            # (c) Genuine SIGKILL during target-probe.c under --timeout 60 -> runner records runtime-* failed 137
            probe_cache_kill = work / "probe-cache-kill"
            shutil.copytree(probe_cache_ok, probe_cache_kill)
            shutil.rmtree(probe_cache_kill / pok_rt[0]["key"], ignore_errors=True)
            pkg_probe_kill = work / "pkg-probe-kill"
            res_pkill = run_cmd(
                [manager, "--manifest", pkg_app / "mlf-package.json", "--compiler", probe_compiler,
                 "--clang", probe_hook_clang, "--runtime", runtime_c,
                 "--cache-dir", probe_cache_kill, "--build-dir", pkg_probe_kill,
                 "--jobs", "1", "--timeout", "60", "build", "--target", "hello"],
                cwd=ROOT,
                env=dict(pkg_env, MLF_TEST_PROBE_MODE="sigkill"),
            )
            require(res_pkill.returncode != 0, "SIGKILL probe unexpectedly succeeded")
            rep_pkill = json.loads((pkg_probe_kill / "build-report.json").read_text(encoding="utf-8"))
            sched_pkill = rep_pkill["scheduler_results"][-1]
            failed_pkill = [t for t in sched_pkill["tasks"] if t["state"] == "failed"]
            require(sched_pkill["exit_code"] == 137 and len(failed_pkill) == 1
                    and failed_pkill[0]["id"].startswith("runtime-") and failed_pkill[0]["exit_code"] == 137,
                    f"expected runner 137 SIGKILL on runtime-* task, got {sched_pkill}")
        print("[PASS] 7. mlfpkg --runtime-libs reuse, sibling auto-discovery, relative/backslash paths, supervised slow-probe 3-way contrast, CPATH fallback binding, bad-JSON fallback, external-header cache isolation, and stray-.a resistance passed")

    print("All MLF-RUNTIME-LIBS-2 end-to-end checks passed.")


if __name__ == "__main__":
    main()
