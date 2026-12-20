#!/usr/bin/env python3
"""Exercise direct package compilation through the actual compiler, manager and build runner."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import struct
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[2]
DIRECT = "mlf-ncg"
LIBRARY = "helper/0.1.0/library"
ROOT_ID = "example/0.1.0/target-demo"


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def check_object(path, fmt=None):
    data = path.read_bytes()
    if fmt is None:
        if platform.system() == "Linux":
            arch = platform.machine().lower()
            fmt = "elf64-x86_64" if arch in ("x86_64", "amd64") else "elf64-arm64"
        else:
            fmt = "macho"
    if fmt in ("elf64-arm64", "elf64-x86_64"):
        expected_machine = 62 if fmt == "elf64-x86_64" else 183
        require(len(data) >= 64, f"truncated ELF64 object in {path}")
        require(data[:7] == b"\x7fELF\x02\x01\x01", f"wrong ELF64 ident in {path}")
        e_type, e_machine, e_version = struct.unpack_from("<HHI", data, 16)
        require((e_type, e_machine, e_version) == (1, expected_machine, 1), f"wrong ELF64 target or type in {path}")
        return
    require(len(data) >= 32, f"truncated Mach-O object in {path}")
    magic, cpu, _, kind = struct.unpack_from("<4I", data, 0)
    require((magic, cpu, kind) == (0xfeedfacf, 0x100000c, 1), f"wrong target or object type in {path}")


def mutate_macho_cpu(valid_macho, cpu):
    buf = bytearray(valid_macho)
    struct.pack_into("<I", buf, 4, cpu)
    return bytes(buf)


def mutate_elf64_machine(valid_elf, machine):
    buf = bytearray(valid_elf)
    struct.pack_into("<H", buf, 18, machine)
    return bytes(buf)


def mutate_elf64_shstrndx(valid_elf, shstrndx):
    buf = bytearray(valid_elf)
    struct.pack_into("<H", buf, 62, shstrndx)
    return bytes(buf)


def mutate_elf64_section_field(valid_elf, target_sh_type, field_offset, new_value):
    buf = bytearray(valid_elf)
    e_shoff = struct.unpack_from("<Q", buf, 40)[0]
    e_shentsize, e_shnum = struct.unpack_from("<HH", buf, 58)
    for i in range(e_shnum):
        p = e_shoff + i * e_shentsize
        sh_type = struct.unpack_from("<I", buf, p + 4)[0]
        if sh_type == target_sh_type:
            struct.pack_into("<I", buf, p + field_offset, new_value)
            return bytes(buf)
    raise AssertionError(f"section type {target_sh_type} not found in ELF64 fixture")


def manifest(directory, name, **fields):
    directory.mkdir()
    path = directory / "mlf-package.json"
    path.write_text(json.dumps(dict(format=1, name=name, version="0.1.0", **fields)) + "\n")
    return path


def exercise(tools, work):
    emlf, manager = tools.emlf.resolve(strict=True), tools.mlfpkg.resolve(strict=True)
    clang = Path(shutil.which(tools.clang) or tools.clang).resolve(strict=True)
    runner = tools.runner.resolve(strict=True)
    env = dict(os.environ, MLF_RUNTIME=str(ROOT / "runtime/mlf_runtime.c"),
               MLF_BUILD_RUNNER=str(runner), CC=str(clang))
    env.pop("MLF_RUNTIME_LIBS_DIR", None)

    def run(*args, error=None, env_override=None):
        result = subprocess.run(args, cwd=work, env=env_override or env, capture_output=True, timeout=300)
        if error is not None:
            require(result.returncode > 0 and error in result.stderr, (args, result.stderr))
        else:
            require(result.returncode == 0, (args, result.stderr))
        return result.stdout

    # Exercise direct emission for all supported targets and reject bad triples.
    source = work / "Tiny.emlf"
    source.write_text("module Main where\nmain = printInt (addInt 7 20)\n")
    output = work / "tiny.o"
    run(emlf, "--emit-object", "--object", output, source)
    check_object(output, "macho")
    cross_darwin = work / "tiny-darwin.o"
    cross_linux = work / "tiny-linux.o"
    cross_x86_64 = work / "tiny-x86_64.o"
    run(emlf, "--emit-object", "--object", cross_darwin, "--target", "arm64-apple-macos", source)
    check_object(cross_darwin, "macho")
    run(emlf, "--emit-object", "--object", cross_linux, "--target", "aarch64-unknown-linux-gnu", source)
    check_object(cross_linux, "elf64-arm64")
    run(emlf, "--emit-object", "--object", cross_x86_64, "--target", "x86_64-unknown-linux-gnu", source)
    check_object(cross_x86_64, "elf64-x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "riscv64-unknown-linux-gnu", source, error=b"Linux x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "aarch64-unknown-linux-gnuBAD", source, error=b"Linux x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "x86_64-pc-linux-gnuBAD", source, error=b"Linux x86_64")
    # A minimal script uses no checked Prelude. In a split LLVM-built
    # compiler this can leave the imported empty-map slot pointing to an
    # updated thunk when the object writer inserts the first symbol.
    probe = work / "expression.o"
    seen = set()
    for nursery in (None, 1, 2, 4, 8, 32, 64):
        if nursery is not None:
            env.update(MLF_NURSERY_MB=str(nursery), MLF_GC_VERIFY="2")
        run(emlf, "--emit-object", "--object", probe, "--expr", "printInt 42")
        check_object(probe, "macho")
        seen.add(sha(probe))
    require(len(seen) == 1, "object bytes depend on collection timing")
    for name in ("MLF_NURSERY_MB", "MLF_GC_VERIFY"):
        env.pop(name, None)
        if name in os.environ:
            env[name] = os.environ[name]
    before = sha(output), sha(source)
    run(emlf, "--emit-object", "--object", source, source, error=b"replace")
    run(emlf, "--emit-object", "--object", output, "--expr", "42", error=b"IO ()")
    run(emlf, "build", "--emit", "object", "--object", output, "--object", source, error=b"duplicate")
    scratch = Path(str(output) + ".new")
    scratch.write_bytes(b"unrelated")
    run(emlf, "--emit-object", "--object", output, source, error=b"scratch")
    require(scratch.read_bytes() == b"unrelated", "scratch publication overwrote an existing file")
    scratch.unlink()
    require((sha(output), sha(source)) == before, "rejected emission modified a source or prior object")

    lib, app = work / "lib", work / "app"
    manifest(lib, "helper", library={"modules": {"Helper": "Helper.emlf"}})
    helper = lib / "Helper.emlf"
    helper.write_text("module Helper (count) where\ncount n = addInt n 40\n")
    path = manifest(app, "example", dependencies={"helper": {"path": "../lib"}},
                    executables={"demo": {"main": "Main.emlf"}},
                    tests={"echo": {"main": "Main.emlf", "stdout": "42\n"}})
    main = app / "Main.emlf"
    main.write_text("module Main where\nimport qualified Helper\nmain = printInt (Helper.count 2)\n")
    build, cache = work / "build", work / "cache"
    options = [manager, "--compiler", emlf, "--manifest", path, "--runtime", env["MLF_RUNTIME"],
               "--clang", clang, "--build-dir", build, "--cache-dir", cache, "--jobs", "1"]
    stages = ["build", "--target", "demo", "--crate-layout", "multi", "--link-mode", "native"]
    run(*options, "--backend=mlf-ncg", "--ncg", clang, *stages, error=b"conflict")
    run(*options, "--backend=mlf-ncg", "--pgo-generate", "demo", *stages, error=b"PGO")
    run(*options, "--backend=bad", *stages, error=b"unknown backend")
    host_key = (platform.system(), platform.machine())
    if host_key == ("Darwin", "arm64"):
        host_fmt = "macho"
        host_triple = "arm64-apple-macos"
        other_triple = "aarch64-unknown-linux-gnu"
        host_desc = b"Darwin arm64"
        other_desc = b"Linux arm64"
    elif host_key == ("Linux", "aarch64") or host_key == ("Linux", "arm64"):
        host_fmt = "elf64-arm64"
        host_triple = "aarch64-unknown-linux-gnu"
        other_triple = "arm64-apple-macos"
        host_desc = b"Linux arm64"
        other_desc = b"Darwin arm64"
    elif host_key == ("Linux", "x86_64") or host_key == ("Linux", "amd64"):
        host_fmt = "elf64-x86_64"
        host_triple = "x86_64-unknown-linux-gnu"
        other_triple = "arm64-apple-macos"
        host_desc = b"Linux x86_64"
        other_desc = b"Darwin arm64"
    else:
        run(*options, "--backend=mlf-ncg", *stages, error=b"Darwin arm64")
        run(*options, "--backend=llvm", *stages)
        require(run(build / "bin/demo") == b"42\n", "LLVM control result")
        print("PASS direct cross-emission, unsupported package host rejection and LLVM control")
        return
    is_elf = host_fmt.startswith("elf64-")

    for backend in (DIRECT, "llvm"):
        target, folder = work / ("standalone-" + backend), work / ("stage-" + backend)
        run(emlf, "build", "--backend=" + backend, source, "-o", target, "--build-dir", folder)
        require(run(target) == b"27\n", "standalone result")
        receipt = json.loads((folder / "receipt.json").read_text())
        require(receipt["complete"] and receipt["user_object_sha256"] == sha(folder / "program.o"),
                "invalid user object receipt")
        if backend == DIRECT:
            require(receipt["backend"] == DIRECT and receipt["llvm_jobs"] == 0 and receipt["object_jobs"] == 1
                    and receipt["producer"]["sha256"] == sha(emlf) and "llvm_sha256" not in receipt,
                    "unexpected standalone producer")
            require(not list(folder.glob("*.ll")) and not list(folder.glob("llvm.*")), "LLVM intermediate or log")
        else:
            require(receipt["llvm_sha256"] == sha(folder / "program.ll"), "missing LLVM record")

    # Standalone direct builds must reject a CC -dumpmachine result that disagrees with the host.
    fake_cc = work / "fake-cc"
    fake_cc.write_text(f"#!/bin/sh\necho {other_triple}\n")
    fake_cc.chmod(0o755)
    run(emlf, "build", "--backend=" + DIRECT, source, "-o", work / "bad-cc-out",
        "--build-dir", work / "stage-bad-cc", error=b"mlf-ncg requires",
        env_override=dict(env, CC=str(fake_cc)))

    run(*options, "--backend=llvm", "--backend-crate", "bad=mlf-ncg", *stages, error=b"selected crate")

    def package(backend, schedule="split", override=None):
        args = ["--backend=" + backend]
        if override:
            args += ["--backend-crate", LIBRARY + "=" + override]
        run(*options, *args, *stages, "--schedule", schedule)
        report = json.loads((build / "build-report.json").read_text())
        require(report["complete"] and report["toolchain"]["backend"] == backend, "wrong package backend")
        require(run(build / "bin/demo") == b"42\n", "package result")
        units = {r["crate_id"]: r for r in report["codegen"]}
        require(len(report["codegen"]) == 2 and set(units) == {ROOT_ID, LIBRARY}, "wrong codegen inventory")
        for identity, expected in ((LIBRARY, override or backend), (ROOT_ID, backend)):
            row = units[identity]
            require(row["backend"] == expected, (identity, row["backend"], expected))
            obj = Path(row["object"]["path"])
            require(obj.parent == cache / row["key"] and row["object"]["sha256"] == sha(obj), "wrong cache entry")
            require(row["producer"]["sha256"] == sha(emlf), "wrong producer")
            check_object(obj, host_fmt)
        return report, units

    cold, units = package(DIRECT)
    require(not list(cache.rglob("*.ll")), "LLVM intermediate on direct path")
    commands = [r["argv"] for r in cold["commands"] if r["argv"][0] == str(emlf)]
    require(len(commands) == 2, "expected one compiler action per crate")
    for unit in units.values():
        require(any(argv[1:6] == ["build", "--emit", unit["kind"], "--object", unit["emitted_path"]]
                    for argv in commands), "object command does not match report")
    warm, hits = package(DIRECT, "fused")
    require(not warm["commands"] and all(row["cached"] for row in hits.values()), "expected cross-schedule hits")

    # Change a byte without truncating the Mach-O header. Both the immutable
    # publication and the independently regenerated provider must be checked.
    for owner in (ROOT_ID, LIBRARY):
        record = units[owner]["object"]
        obj = Path(record["path"])
        data = obj.read_bytes()
        obj.write_bytes(data[:-1] + bytes([data[-1] ^ 1]))
        _, repaired = package(DIRECT)
        require(repaired[owner]["object"] == record and sha(obj) == record["sha256"], "damaged object reused")

    # A stamp with a recomputed file checksum still disagrees with the
    # compiler's publication evidence and must also miss the object cache.
    root_object = Path(units[ROOT_ID]["object"]["path"])
    stamp_path = root_object.parent / "artifact.json"
    stamp = json.loads(stamp_path.read_text())
    root_object.write_bytes(root_object.read_bytes() + b"X")
    stamp["files"]["program.o"] = sha(root_object)
    stamp_path.write_text(json.dumps(stamp))
    _, restored = package(DIRECT)
    require(restored[ROOT_ID]["object"] == units[ROOT_ID]["object"], "forged object checksum reused")

    # Reject forged objects via single-field mutations on a real emitted object
    # (plus non-object bytes, cross-format real object, and truncated ELF64 header)
    # even when digests match.
    query_path = root_object.parent / "codegen-query.json"
    orig_root = root_object.read_bytes()
    forged_cases = [
        ("non-object", b"not-an-object" * 6),
        ("cross-format", cross_darwin.read_bytes() if is_elf else cross_linux.read_bytes()),
        ("wrong-arch", mutate_elf64_machine(orig_root, 183 if host_fmt == "elf64-x86_64" else 62) if is_elf else mutate_macho_cpu(orig_root, 0x01000007)),
        ("truncated-elf", b"\x7fELF\x02\x01\x01" + bytes(20)),
    ]
    if is_elf:
        forged_cases.extend([
            ("bad-shstrndx", mutate_elf64_shstrndx(orig_root, 0)),
            ("bad-symtab-link", mutate_elf64_section_field(orig_root, 2, 40, 1)),
            ("bad-symtab-info", mutate_elf64_section_field(orig_root, 2, 44, 0)),
            ("bad-rela-link", mutate_elf64_section_field(orig_root, 4, 40, 9)),
            ("bad-rela-info-self", mutate_elf64_section_field(orig_root, 4, 44, 5)),
            ("bad-rela-info-empty", mutate_elf64_section_field(orig_root, 4, 44, 4)),
        ])
    for label, payload in forged_cases:
        query_doc = json.loads(query_path.read_text())
        stamp = json.loads(stamp_path.read_text())
        root_object.write_bytes(payload)
        forged_digest = sha(root_object)
        query_doc["object_sha256"] = forged_digest
        query_path.write_text(json.dumps(query_doc))
        stamp["files"]["program.o"] = forged_digest
        stamp["files"]["codegen-query.json"] = sha(query_path)
        stamp_path.write_text(json.dumps(stamp))
        _, repaired_header = package(DIRECT)
        require(repaired_header[ROOT_ID]["object"] == units[ROOT_ID]["object"], f"forged {label} header reused")

    # Same header check for a forged cached library unit.o + native.json.
    lib_object = Path(units[LIBRARY]["object"]["path"])
    lib_native_path = lib_object.parent / "native.json"
    lib_stamp_path = lib_object.parent / "artifact.json"
    lib_native = json.loads(lib_native_path.read_text())
    lib_stamp = json.loads(lib_stamp_path.read_text())
    lib_object.write_bytes(b"not-a-mach-o-object" * 4)
    forged_lib_digest = sha(lib_object)
    lib_native["sha256"] = forged_lib_digest
    lib_native_path.write_text(json.dumps(lib_native))
    lib_stamp["files"]["unit.o"] = forged_lib_digest
    lib_stamp["files"]["native.json"] = sha(lib_native_path)
    lib_stamp_path.write_text(json.dumps(lib_stamp))
    _, repaired_lib_header = package(DIRECT)
    require(repaired_lib_header[LIBRARY]["object"] == units[LIBRARY]["object"], "forged library object header reused")

    for backend, other in (("llvm", DIRECT), (DIRECT, "llvm")):
        _, mixed = package(backend, override=other)
        for owner in (ROOT_ID, LIBRARY):
            for field in ("exports_sha256", "imports_sha256", "constructor_tags_sha256",
                          "runtime_abi", "export_abi", "data_layout"):
                require(mixed[owner][field] == units[owner][field], f"{field} mismatch for {owner}")
            if mixed[owner]["backend"] == "llvm":
                require(mixed[owner]["key"] != units[owner]["key"], "LLVM and direct object cache collision")

    for backend in (DIRECT, "llvm"):
        run(*options, "--backend=mlf-ncg", "--backend-crate", "example/0.1.0/target-test-echo=" + backend,
            "test", "--target", "echo")
        report = json.loads((build / "build-report.json").read_text())
        test, = report["tests"]
        require(test["passed"] and test["backends"] == ["interpreter", backend], "mislabelled test producer")
        require(test["stdout_sha256"] == sha(build / "tests/echo" / (backend + ".stdout")), "wrong test log")

    # Switching the leaf backend changes the path of its checked unfoldings.
    # An identical table can serve an already-built intermediate library, but
    # the new provider must still be admitted before the final link.
    sample = work / "packages"
    for relative in ("", "message", "greeting"):
        directory = ROOT / "examples/packages" / relative
        target = sample / relative
        target.mkdir()
        for item in [directory / "mlf-package.json", *directory.glob("*.emlf")]:
            shutil.copyfile(item, target / item.name)
    leaf, consumer = "message/0.1.0/library", "greeting/0.1.0/library"

    def chain(override):
        args = ["--backend-crate", leaf + "=llvm"] if override else []
        run(manager, "--compiler", emlf, "--manifest", sample / "mlf-package.json", "--runtime", env["MLF_RUNTIME"],
            "--clang", clang, "--build-dir", build, "--cache-dir", cache, "--jobs", "1", "--backend=mlf-ncg",
            *args, "build", "--target", "hello", "--crate-layout", "multi", "--schedule", "split",
            "--link-mode", "native")
        require(run(build / "bin/hello") == b"Hello, local packages!\n", "transitive link result")
        return {r["crate_id"]: r for r in json.loads((build / "build-report.json").read_text())["codegen"]}

    initial = chain(False)
    switched = chain(True)
    require(switched[leaf]["key"] != initial[leaf]["key"] and not switched[leaf]["cached"], "stale leaf producer")
    require(switched[consumer]["cached"] and switched[consumer]["object"] == initial[consumer]["object"],
            "relocating identical provider bytes recompiled a consumer")
    table = Path(switched[leaf]["object"]["path"]).with_name("unfoldings.mlfu")
    original = table.read_bytes()
    table.write_bytes(original + b"damage")
    repaired = chain(True)
    require(not repaired[leaf]["cached"] and table.read_bytes() == original, "corrupt unfolding table reused")

    # Re-emission from a checked root must work without the source tree. A
    # warm object cache never grants admission to a corrupted checked input.
    helper.unlink()
    main.unlink()
    metadata = Path(units[ROOT_ID]["metadata"])
    query = work / "object-query.json"
    obj_cache = work / "object-cache"

    def emit_cached(triple, fmt):
        cmd = [emlf, "build", "--emit", "object", "--object", output, "--target", triple, "--interface", metadata,
               "--cache", obj_cache, "--query-report", query]
        run(*cmd)
        check_object(output, fmt)
        return json.loads(query.read_text()), sha(output), cmd

    # Verify target-isolated object caching across Darwin -> Linux ARM64 -> Linux x86_64 -> Darwin on the same metadata & cache dir.
    q_d1, darwin_digest, _ = emit_cached("arm64-apple-macos", "macho")
    require(not q_d1["input_reused"], "unexpected cold Darwin cache hit")
    q_d2, darwin_digest_2, _ = emit_cached("arm64-apple-macos", "macho")
    require(q_d2["input_reused"] and darwin_digest_2 == darwin_digest, "Darwin object input cache miss")
    q_l1, linux_digest, _ = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
    require(not q_l1["input_reused"] and linux_digest != darwin_digest, "Linux cache collided with Darwin")
    q_l2, linux_digest_2, _ = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
    require(q_l2["input_reused"] and linux_digest_2 == linux_digest, "Linux object input cache miss")
    q_x1, x86_digest, _ = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
    require(not q_x1["input_reused"] and x86_digest not in (darwin_digest, linux_digest), "Linux x86_64 cache collided")
    q_x2, x86_digest_2, _ = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
    require(q_x2["input_reused"] and x86_digest_2 == x86_digest, "Linux x86_64 object input cache miss")
    q_d3, darwin_digest_3, _ = emit_cached("arm64-apple-macos", "macho")
    require(q_d3["input_reused"] and darwin_digest_3 == darwin_digest, "Darwin cache evicted by Linux emission")
    if host_fmt == "elf64-arm64":
        q_l3, digest, command = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
        require(q_l3["input_reused"] and digest == linux_digest, "Linux cache evicted by Darwin roundtrip")
    elif host_fmt == "elf64-x86_64":
        q_x3, digest, command = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
        require(q_x3["input_reused"] and digest == x86_digest, "Linux x86_64 cache evicted by Darwin roundtrip")
    else:
        digest = darwin_digest
        command = [emlf, "build", "--emit", "object", "--object", output, "--target", host_triple, "--interface", metadata,
                   "--cache", obj_cache, "--query-report", query]
    target, plan, request = work / "target.json", work / "plan.json", work / "request.json"

    def rejected_plan(snapshot, providers, expected, emit_target=host_triple):
        target.write_text(json.dumps(snapshot))
        plan.write_text(json.dumps({"format": "MLF-PINNED-NATIVE-DEPENDENCIES-1", "target_sha256": sha(target),
                                    "dependencies": providers}))
        request.write_text(json.dumps({"format": "mlf-native-request-v1", "kind": "program", "target": str(target),
                                       "dependencies": str(plan), "sha256": sha(plan), "report": str(work / "modes.json")}))
        run(emlf, "build", "--emit", "object", "--object", output, "--target", emit_target, "--interface", metadata,
            "--native-request", request, error=expected)
        require(sha(output) == digest, "rejected native request replaced an output")

    snapshot = cold["toolchain"]["native-crate-target"]
    rejected_plan(dict(snapshot, target_triple="x86_64-apple-macos"), [], host_desc)
    rejected_plan(dict(snapshot, target_triple="aarch64-apple-darwinBAD"), [], host_desc)
    rejected_plan(dict(snapshot, target_triple=other_triple), [], host_desc)
    other_layout = "e-m:e-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128" if host_fmt == "macho" else "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32"
    rejected_plan(dict(snapshot, target_triple=other_triple, data_layout=other_layout), [], host_desc)
    rejected_plan(snapshot, [], other_desc, emit_target=other_triple)
    rejected_plan(dict(snapshot, profile={"mode": "generate"}), [], b"LLVM PGO")
    rejected_plan(snapshot, [{"crate_id": LIBRARY, "object": {"path": str(output), "sha256": digest}}], b"replace")

    # Verify a real non-empty pinned provider is admitted as native for the matching target
    # and rejected from native mode when only its object file is swapped to the other target.
    lib_obj = Path(units[LIBRARY]["object"]["path"]).resolve()
    saved_plan = json.loads((Path(units[ROOT_ID]["object"]["path"]).parent / "native-plan.json").read_text())
    provider_row = next(r for r in saved_plan["dependencies"] if r["crate_id"] == LIBRARY)
    require(Path(provider_row["object"]["path"]).resolve() == lib_obj, ("unexpected provider object", provider_row))

    def run_pinned(row, out_path, modes_path):
        target.write_text(json.dumps(snapshot))
        plan.write_text(json.dumps({"format": "MLF-PINNED-NATIVE-DEPENDENCIES-1", "target_sha256": sha(target),
                                    "dependencies": [row]}))
        request.write_text(json.dumps({"format": "mlf-native-request-v1", "kind": "program", "target": str(target),
                                       "dependencies": str(plan), "sha256": sha(plan), "report": str(modes_path)}))
        run(emlf, "build", "--emit", "object", "--object", out_path, "--target", host_triple, "--interface", metadata,
            "--native-request", request)
        return json.loads(modes_path.read_text())

    ctrl_modes = run_pinned(provider_row, work / "pinned-control.o", work / "modes-control.json")
    ctrl_dep = {d["dependency"]: d for d in ctrl_modes["dependency_modes"]}[LIBRARY]
    ctrl_obj_paths = [o["path"] for o in ctrl_modes["objects"]]
    require(ctrl_dep["mode"] == "native" and LIBRARY in ctrl_modes["selected"] and str(lib_obj) in ctrl_obj_paths,
            ("expected native provider", ctrl_modes))

    other_obj = (cross_darwin if is_elf else cross_linux).resolve()
    bad_row = dict(provider_row, object={"path": str(other_obj), "sha256": sha(other_obj)})
    bad_modes = run_pinned(bad_row, work / "pinned-wrong.o", work / "modes-wrong.json")
    bad_dep = {d["dependency"]: d for d in bad_modes["dependency_modes"]}[LIBRARY]
    bad_obj_paths = [o["path"] for o in bad_modes["objects"]]
    require(bad_dep["mode"] != "native" and LIBRARY not in bad_modes["selected"] and "target mismatch" in bad_dep["reason"],
            ("wrong-target provider accepted as native", bad_modes))
    require(str(other_obj) not in bad_obj_paths, ("wrong-target object listed", bad_modes))
    for victim in (metadata, Path(units[LIBRARY]["metadata"]).with_suffix(".mlfco")):
        saved = victim.read_bytes()
        victim.write_bytes(saved[:-1])
        try:
            run(*command, error=b"")
            require(sha(output) == digest, "damaged metadata published an object")
        finally:
            victim.write_bytes(saved)
    print("PASS standalone, split, cross-schedule reuse, object repair, mixed links and source-free admission")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emlf", type=Path, required=True)
    parser.add_argument("--mlfpkg", type=Path, required=True)
    parser.add_argument("--runner", type=Path, required=True)
    parser.add_argument("--clang", default="clang")
    with tempfile.TemporaryDirectory(prefix="mlf-direct-package-") as directory:
        exercise(parser.parse_args(), Path(directory).resolve())
