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


def check_object(path):
    with path.open("rb") as stream:
        magic, cpu, _, kind = struct.unpack("<4I", stream.read(16))
    require((magic, cpu, kind) == (0xfeedfacf, 0x100000c, 1), f"wrong target or object type in {path}")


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

    def run(*args, error=None):
        result = subprocess.run(args, cwd=work, env=env, capture_output=True, timeout=300)
        if error is not None:
            require(result.returncode > 0 and error in result.stderr, (args, result.stderr))
        else:
            require(result.returncode == 0, (args, result.stderr))
        return result.stdout

    # A single executable source is sufficient to test binary emission even
    # when this host has no Darwin linker. Failure preserves an older output.
    source = work / "Tiny.emlf"
    source.write_text("module Main where\nmain = printInt (addInt 7 20)\n")
    output = work / "tiny.o"
    run(emlf, "--emit-object", "--object", output, source)
    check_object(output)
    # A minimal script uses no checked Prelude. In a split LLVM-built
    # compiler this can leave the imported empty-map slot pointing to an
    # updated thunk when the object writer inserts the first symbol.
    probe = work / "expression.o"
    seen = set()
    for nursery in (None, 1, 2, 4, 8, 32, 64):
        if nursery is not None:
            env.update(MLF_NURSERY_MB=str(nursery), MLF_GC_VERIFY="2")
        run(emlf, "--emit-object", "--object", probe, "--expr", "printInt 42")
        check_object(probe)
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
    if platform.system() != "Darwin" or platform.machine() != "arm64":
        run(*options, "--backend=mlf-ncg", *stages, error=b"Darwin arm64")
        run(*options, "--backend=llvm", *stages)
        require(run(build / "bin/demo") == b"42\n", "LLVM control result")
        print("PASS direct cross-emission, unsupported package host rejection and LLVM control")
        return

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
            check_object(obj)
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

    # Even when both artifact.json and codegen-query.json digests match a
    # forged non-Mach-O object, outer cache validation rejects the header.
    query_path = root_object.parent / "codegen-query.json"
    query_doc = json.loads(query_path.read_text())
    stamp = json.loads(stamp_path.read_text())
    root_object.write_bytes(b"not-a-mach-o-object" * 4)
    forged_digest = sha(root_object)
    query_doc["object_sha256"] = forged_digest
    query_path.write_text(json.dumps(query_doc))
    stamp["files"]["program.o"] = forged_digest
    stamp["files"]["codegen-query.json"] = sha(query_path)
    stamp_path.write_text(json.dumps(stamp))
    _, repaired_header = package(DIRECT)
    require(repaired_header[ROOT_ID]["object"] == units[ROOT_ID]["object"], "forged object header reused")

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
    command = [emlf, "build", "--emit", "object", "--object", output, "--interface", metadata,
               "--cache", work / "object-cache", "--query-report", query]
    run(*command)
    check_object(output)
    digest = sha(output)
    run(*command)
    require(json.loads(query.read_text())["input_reused"] and sha(output) == digest, "object input cache miss")
    target, plan, request = work / "target.json", work / "plan.json", work / "request.json"

    def rejected_plan(snapshot, providers, expected):
        target.write_text(json.dumps(snapshot))
        plan.write_text(json.dumps({"format": "MLF-PINNED-NATIVE-DEPENDENCIES-1", "target_sha256": sha(target),
                                    "dependencies": providers}))
        request.write_text(json.dumps({"format": "mlf-native-request-v1", "kind": "program", "target": str(target),
                                       "dependencies": str(plan), "sha256": sha(plan), "report": str(work / "modes.json")}))
        run(emlf, "build", "--emit", "object", "--object", output, "--interface", metadata,
            "--native-request", request, error=expected)
        require(sha(output) == digest, "rejected native request replaced an output")

    snapshot = cold["toolchain"]["native-crate-target"]
    rejected_plan(dict(snapshot, target_triple="x86_64-apple-macos"), [], b"Darwin arm64")
    rejected_plan(dict(snapshot, target_triple="aarch64-apple-darwinBAD"), [], b"Darwin arm64")
    rejected_plan(dict(snapshot, profile={"mode": "generate"}), [], b"LLVM PGO")
    rejected_plan(snapshot, [{"crate_id": LIBRARY, "object": {"path": str(output), "sha256": digest}}], b"replace")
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
