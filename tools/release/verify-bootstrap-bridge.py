"""Check the actual cold producer, native manager and raw timing rows before handoff or resume."""
import argparse
from collections import Counter
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tomllib


GHC = "MLF/shared-haskell-v1 GHC"
NATIVE = "MLF/shared-haskell-v1 native-MLF"
BUDGET = 5_500_000_000
BACKENDS = ("llvm", "mlf-ncg")
VALID_GHC_JOBS = ("1", "2", "4")
UNIT_KEYS = (
    "backend", "crate_id", "kind", "key", "object", "emitted_path", "codegen",
    "runtime_abi", "export_abi", "data_layout", "exports_sha256",
    "imports_sha256", "constructor_tags_sha256",
)
TRACE_KEYS = {"cache", "units", "commands", "probes", "producer"}
AUDIT_PATH = Path(__file__).resolve().parents[2] / "tools/shared/arm64_audit.py"
_AUDIT_SPEC = importlib.util.spec_from_file_location("arm64_audit", AUDIT_PATH)
arm64_audit = importlib.util.module_from_spec(_AUDIT_SPEC)
_AUDIT_SPEC.loader.exec_module(arm64_audit)


def require(ok, message):
    if not ok:
        raise ValueError(message)


def read(path):
    return json.loads(path.read_text())


def digest(path):
    with path.open("rb") as stream:
        h = hashlib.sha256()
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            h.update(block)
        return h.hexdigest()


def path_id(path, saved_path):
    return {"path": str(saved_path), "sha256": digest(path)}


def observe(path, arg, expected):
    actual = subprocess.check_output([str(path), arg], text=True, timeout=30)
    require(actual == expected + "\n", "wrong executable identity: " + str(path))


def check_events(build):
    expected = []
    for phase in ("seed-toolchain", "native-bridge"):
        identity = "bootstrap/macos/" + phase
        expected.extend([{"start": identity}, {"id": identity, "status": "pass", "observed_exit": 0}])
    observed = [json.loads(line) for line in (build / "bridge.events.jsonl").read_text().splitlines()]
    require(observed == expected, "incomplete or out-of-order bridge events")


def check_timing(timing, source, original, context):
    commands = list((timing / "commands").iterdir())
    bounds = None
    inventory = Counter()
    events = Counter()
    samples = []
    for sample in commands:
        require(sample.is_dir() and {p.name for p in sample.iterdir()} == {"command.json", "time.txt", "result.json"},
                "incomplete raw timing sample: " + sample.name)
        row, command = read(sample / "result.json"), read(sample / "command.json")
        kind = row["kind"]
        require(kind in ("manager-bootstrap", "mlf", "clang") and sample.name.startswith(kind + "."),
                "unexpected checkpoint timing kind")
        require(row["complete"] is True and row["exit_code"] == 0 and
                all(row.get(k) == v for k, v in command.items()), "incomplete or inconsistent measurement")
        require(set(command) == {"kind", "cwd", "started_utc", "argv", "phase"}, "incomplete timing command")
        argv = row["argv"]
        if kind == "manager-bootstrap":
            expected_argv = [
                str(source / "tools/release/bootstrap-manager.sh"),
                *(["--backend=mlf-ncg"] if context["backend"] == "mlf-ncg" else []),
                str(original / "manager-bootstrap"),
            ]
            require(argv == expected_argv
                    and row["cwd"] == str(source), "measurement identifies another manager build")
            bounds = row["started_utc"], row["finished_utc"]
        else:
            expected = context["compiler" if kind == "mlf" else "clang"]["path"]
            require(argv and argv[0] == expected, "wrong measured tool")
        raw = (sample / "time.txt").read_text()
        for name, label in (("wall_seconds", "real"), ("user_seconds", "user"), ("system_seconds", "sys")):
            [value] = re.findall(r"^" + label + r" +([0-9.]+) *$", raw, re.MULTILINE)
            require(float(value) == row[name], "raw time disagrees with result: " + sample.name)
        [rss] = re.findall(r"^ *([0-9]+) +maximum resident set size *$", raw, re.MULTILINE)
        require(0 < int(rss) == row["peak_rss_bytes"] <= BUDGET, "raw measurement outside bootstrap RSS budget")
        for name, label in (("page_reclaims", "page reclaims"), ("page_faults", "page faults"), ("swaps", "swaps")):
            [count] = re.findall(r"^ *([0-9]+) +" + label + r" *$", raw, re.MULTILINE)
            require(int(count) == row[name], "raw resource counter disagrees with result: " + sample.name)
        payload = {k:row[k] for k in ("wall_seconds", "user_seconds", "system_seconds", "peak_rss_bytes", "argv")}
        events["START", row["started_utc"], kind, json.dumps(argv)] += 1
        events["END", kind, "0", json.dumps(payload, sort_keys=True)] += 1
        inventory[kind] += 1
        samples.append((row["started_utc"],row["finished_utc"]))
    require(inventory["manager-bootstrap"] == 1 and inventory["mlf"] and inventory["clang"], "missing manager timing inventory")
    require(all(bounds[0] <= start <= end <= bounds[1] for start, end in samples), "measurement outside native bridge")
    actual = Counter()
    for line in (timing / "events.log").read_text().splitlines():
        action, a, b, value = line.split(" ", 3)
        require(action in ("START", "END"), "unexpected timing event")
        actual[action, a, b, json.dumps(json.loads(value), sort_keys=action == "END")] += 1
    require(actual == events, "raw timing log and sample inventory disagree")


def check_report(directory, original, tools, inputs, producer):
    report = read(directory / "build-report.json")
    tc = report["toolchain"]
    require(report["complete"] is True and report["implementation"] == "MLF" and
            all(tc.get(k) == v for k,v in inputs.items()) and report["cache_directory"] == str(original / "cache"),
            "incorrect build report producer: " + directory.name)
    scheduled = report["scheduler"]
    done = report["scheduler_results"]
    require(scheduled and len(scheduled) == len(done) and
            all(s["helper"] == tools["input_runner"] and d["invocation_id"] == s["invocation_id"] and
                d["complete"] is True and d["exit_code"] == 0 for s,d in zip(scheduled, done)),
            "incorrect scheduler evidence: " + directory.name)
    pubs = report["pending-publications"]
    require(sorted(p["name"] for p in pubs) == sorted(tools["outputs"]), "unexpected native publications")
    for p in pubs:
        name, key = p["name"], p["key"]
        require(re.fullmatch("[a-f0-9]{64}", key) and
                [item["key"] for item in report["builds"] if item["kind"] == "executable mlf-compiler:" + name] == [key],
                "ambiguous native publication: " + name)
        artifact = original / "cache" / key
        require(p["artifact"] == str(artifact) and p["binary"] == str(artifact / "program") and
                p["files"]["program"] == tools["outputs"][name]["sha256"], "published executable changed: " + name)
        if producer:
            saved = read(directory / "cache" / key / "artifact.json")
            require(saved["key"] == key and saved["files"] == p["files"] and
                    digest(directory / "cache" / key / "program") == p["files"]["program"], "producer cache mismatch")
    return report


def check_manager_sources(report, seed_report, repo):
    """The bootstrap manager is a build-only invocation, not a test driver."""
    for row, identity, targets in ((seed_report, GHC, ["emlf", "mlfpkg"]), (report, NATIVE, ["mlfpkg"])):
        require(type(row["format"]) is int and row["format"] == 1 and
                row["implementation"] == "MLF" and row["complete"] is True and
                row["toolchain"]["implementation-identity"] == identity and row["tests"] == [] and
                sorted(t["target"] for t in row["build_strategies"]) == targets and
                sorted(t["name"] for t in row["pending-publications"]) == targets,
                "unexpected bootstrap build scope")
    snapshot = report["packages"]
    require(snapshot == seed_report["packages"] and
            type(snapshot["format"]) is int and snapshot["format"] == 1,
            "bootstrap package snapshots differ")
    [root] = [item for item in snapshot["packages"] if item["path"] == "."]
    manifest = repo / "mlf.toml"
    entry = "package/MLF/Entry/Mlfpkg.hs"
    require(root["name"] == "mlf-compiler" and root["manifest"] == digest(manifest) and
            tomllib.loads(manifest.read_text(encoding='utf-8'))["executables"]["mlfpkg"]["main"] == entry and
            root["sources"][entry] == digest(repo / entry), "wrong manager source")


def gmp_identity(pkg_config):
    # Mirror Package.Build.flagIdentity (including the first matching library).
    # Start from the consumer's verified tool, not paths supplied by a receipt.
    flags = shlex.split(subprocess.check_output(
        [str(pkg_config), "--cflags", "--libs", "gmp"], text=True, timeout=30))
    includes = [Path(f[2:]) for f in flags if f.startswith("-I")]
    directories = [Path(f[2:]) for f in flags if f.startswith("-L")]
    require(all(p.is_absolute() for p in includes + directories), "relative GMP search path")
    headers = {str(h): digest(h) for p in includes for h in p.rglob("*.h") if h.is_file()}
    libraries = {}
    for f in flags:
        if Path(f).is_absolute() and Path(f).is_file():
            lib = Path(f)
        elif f.startswith("-l"):
            candidates = (p / ("lib" + f[2:] + suffix) for p in directories
                          for suffix in (".dylib", ".so", ".dll.a", ".a"))
            lib = next((p for p in candidates if p.is_file()), None)
            require(lib is not None, "unresolved native library: " + f)
        else:
            continue
        require(lib.is_absolute(), "relative native library")
        libraries[str(lib.resolve(strict=True))] = digest(lib)
    require(any(Path(h).name == "gmp.h" for h in headers) and
            any(Path(p).name.startswith("libgmp.") for p in libraries),
            "incomplete Darwin GMP evidence")
    return {"flags": flags, "headers": headers, "libraries": libraries}


def check_toolchain_backend(toolchain, expected_backend, label):
    require(toolchain.get("ncg") is None, "unexpected external ncg in " + label)
    require(toolchain.get("backend-crates") is None, "unexpected backend-crates override in " + label)
    recorded = toolchain.get("backend")
    if expected_backend == "llvm":
        require(recorded in (None, "llvm"), "unexpected backend in " + label)
    else:
        require(recorded == "mlf-ncg", "wrong backend in " + label)


def check_object_trace(receipt, report, compiler_path, clang_path, runtime_source,
                       libraries, programs, producer, label):
    require("object_trace" in receipt, "missing object_trace in " + label)
    trace = receipt["object_trace"]
    require(isinstance(trace, dict) and set(trace) == TRACE_KEYS, "invalid object_trace in " + label)
    arm64_audit.validate_pack_trace(
        trace, compiler_path, clang_path, runtime_source,
        libraries=libraries, programs=programs,
    )
    chain = report["toolchain"]
    require(trace["cache"] == report["cache_directory"], "object_trace cache mismatch in " + label)
    require(trace["probes"] == report["probes"], "object_trace probes mismatch in " + label)
    require(trace["producer"] == chain["compiler"], "object_trace producer mismatch in " + label)
    expected_commands = [{k: row[k] for k in ("argv", "cwd", "exit_code")} for row in report["commands"]]
    require(trace["commands"] == expected_commands, "object_trace commands mismatch in " + label)
    expected_units = []
    for row in report["codegen"]:
        require(row.get("backend") == arm64_audit.DIRECT and row.get("cached") is False
                and row.get("producer") == chain["compiler"],
                "unexpected backend or cached row in codegen inventory for " + label)
        if row["kind"] == "object":
            arm64_audit._fresh_root(row)
        expected_units.append({k: row[k] for k in UNIT_KEYS})
    require(trace["units"] == expected_units, "object_trace units mismatch in " + label)
    if producer:
        rebuilt = arm64_audit.pack_trace(
            report, compiler_path, clang_path, runtime_source,
            libraries=libraries, programs=programs, target="darwin-arm64",
        )
        require(trace == rebuilt, "object_trace disagrees with on-disk build in " + label)


def check_native_inputs(report, seed_report, source, repo):
    """Authenticate the two producers and the selected native inputs on this host."""
    check_manager_sources(report, seed_report, repo)
    toolchain = report["toolchain"]
    for name, tc in (("seed", seed_report["toolchain"]), ("manager", toolchain)):
        require(tc.get("ncg") is None, "unexpected external ncg in " + name)
        require(tc.get("backend-crates") is None, "unexpected backend-crates override in " + name)
        require(tc.get("backend") in (None, *BACKENDS), "unsupported backend in " + name)
    require((toolchain.get("backend") or "llvm") == (seed_report["toolchain"].get("backend") or "llvm"),
            "different seed and manager backend")
    require(toolchain["system"] == "Darwin" and toolchain["machine"] == "arm64", "wrong native platform")
    for key in ("system", "machine", "runtime-path", "runtime", "pkg-config", "gmp", "native_environment"):
        require(toolchain[key] == seed_report["toolchain"][key], "different seed and manager " + key)
    pkg_config = shutil.which("pkg-config")
    require(pkg_config, "missing consumer pkg-config")
    pkg = Path(pkg_config).resolve(strict=True)
    require(path_id(pkg, pkg) == toolchain["pkg-config"], "different consumer pkg-config")
    keys = ("SDKROOT", "MACOSX_DEPLOYMENT_TARGET", "CPATH", "C_INCLUDE_PATH", "LIBRARY_PATH")
    require(toolchain["native_environment"] == {key: os.environ.get(key, "") for key in keys},
            "native build environment changed")
    runtime = {str(source / "runtime" / p.name): digest(p) for p in (repo / "runtime").iterdir()
               if p.suffix in (".c", ".h")}
    entry = str(source / "runtime/mlf_runtime.c")
    require(entry in runtime and toolchain["runtime-path"] == entry and
            toolchain["runtime"] == runtime, "runtime input changed")
    require(toolchain["gmp"] == gmp_identity(pkg), "different native GMP inputs")

    # Package.Build records these rows on demand. Only Tests.TestCompilation
    # requests extra native dependencies, never the build-only bridge above.
    # Never reinterpret an invalid or incomplete *present* record as absence.
    for row in (seed_report, report):
        if "native_inputs" not in row:
            continue
        rows = row["native_inputs"]
        require(isinstance(rows, list) and rows, "invalid native input inventory")
        for dependency in rows:
            require(isinstance(dependency, dict) and
                    all(isinstance(dependency.get(k), dict) for k in ("headers", "libraries")) and
                    (dependency["headers"] or dependency["libraries"]), "invalid native dependency")
            for category in ("headers", "libraries"):
                for name, expected in dependency[category].items():
                    require(Path(name).is_absolute() and digest(Path(name)) == expected,
                            "native dependency changed: " + name)


def verify(build, producer, expected_backend="llvm"):
    require(expected_backend in BACKENDS, "unsupported bootstrap backend: " + str(expected_backend))
    require({p.name for p in build.iterdir()} == {"current-seed","manager-bootstrap","timing","bridge.events.jsonl"},
            "checkpoint requires a fresh root with exactly the four bridge entries")
    seed, manager, timing = build / "current-seed", build / "manager-bootstrap", build / "timing"
    if not producer:
        # Keep the consumer from following archive links or running a retained root/cache/wrapper.
        for path in [build, *build.rglob("*")]:
            require(not path.is_symlink() and (path.is_file() or path.is_dir()), "unexpected checkpoint member: " + str(path))
    require({p.name for p in timing.iterdir()} <= {"commands","context.json","events.log","host.txt","bin"}
            and (timing / "host.txt").stat().st_size > 0, "unexpected or missing bridge timing input")
    if (timing / "bin").exists():
        require({p.name for p in (timing / "bin").iterdir()} == {"emlf","clang"}, "unexpected timing wrapper")
    ctx = read(timing / "context.json")
    require(ctx["backend"] == expected_backend, "checkpoint backend context mismatch")
    original = Path(ctx["compiler"]["path"]).parents[2]
    repo = Path.cwd().resolve()
    source = Path(read(seed/"stage0/receipt.json")["build_driver"]["path"]).parents[2]
    commit = subprocess.check_output(["git","rev-parse","HEAD"], text=True).strip()
    require(original.is_absolute() and source.is_absolute() and ctx["commit"] == commit, "checkpoint source mismatch")
    if producer:
        require(original == build and source == repo, "the bridge must be sealed in its original producer checkout")
    require(int(os.environ.get("MLF_BOOTSTRAP_MAX_RSS_BYTES", BUDGET)) == ctx["memory_budget_bytes"] == BUDGET and
            ctx["rss_units"] == "bytes" and ctx["gc_environment"] ==
            {k:os.environ.get(k, "") for k in ("GC_FREE_SPACE_DIVISOR","GC_INITIAL_HEAP_SIZE","GC_MAXIMUM_HEAP_SIZE")},
            "checkpoint GC or RSS policy mismatch")
    clang = Path(shutil.which("clang")).resolve(strict=True)
    require(digest(clang) == ctx["clang"]["sha256"], "different consumer clang")
    ghc, native = read(seed/"stage0/receipt.json"), read(seed/"bootstrap.json")
    bridge = read(manager/"bootstrap.json")
    orig_seed, orig_manager = original/"current-seed", original/"manager-bootstrap"
    require(native["complete"] is True and native["source"] == commit and native["route"] == "ghc-to-native"
            and native["commands"] and all(c["exit_code"] == 0 for c in native["commands"]),
            "current cold seed producer required")
    commands = native["commands"]
    stage0_argv = commands[0].get("argv")
    require(
        isinstance(stage0_argv, list) and len(stage0_argv) == 10
        and type(stage0_argv[0]) is str and bool(stage0_argv[0])
        and stage0_argv[1:7] == [
            "-B", str(source / "tools/shared/build.py"), "--bootstrap-only",
            "--optimization", "2", "--ghc-jobs",
        ]
        and type(stage0_argv[7]) is str and stage0_argv[7] in VALID_GHC_JOBS
        and stage0_argv[8:] == ["--build-dir", str(orig_seed / "stage0")]
        and all(c["cwd"] == str(source) for c in commands),
        "missing cold GHC invocation",
    )
    modules = {m['module']: m['path'] for m in tomllib.loads((repo/"shared-sources.toml").read_text(encoding='utf-8'))['modules']}
    require(modules.keys() == ghc["shared_inputs"].keys(), "incomplete GHC source inventory")
    for name, rel in modules.items():
        item = ghc["shared_inputs"][name]
        require(item["path"] == str(source/rel) and item["sha256"] == digest(repo/rel),
                "GHC checkout input changed: " + name)
    s0, s1 = native["stage0"], native["stage1"]
    require(ghc["complete"] is True and ghc["typecheck_only"] is False and ghc["producer_host"] == "GHC" and
            ghc["ghc"]["version"] == "9.14.1" and ghc["implementation_identity"] == s0["identity"] == GHC and
            s0["receipt"] == path_id(seed/"stage0/receipt.json", orig_seed/"stage0/receipt.json") and
            all(s0["tools"][n] == ghc["outputs"][n] for n in ("emlf","mlfpkg","compiler-tests")) and
            ghc["manifest_sha256"] == digest(repo/"shared-sources.toml") and
            s1["identity"] == NATIVE and s1["report"] == path_id(seed/"build-report.json", orig_seed/"build-report.json"),
            "invalid current-to-native producer chain")
    require("ncg" not in native, "unexpected external ncg in bootstrap checkpoint")
    require(native["backend"] == expected_backend, "seed backend mismatch")
    require(bridge["backend"] == expected_backend, "manager backend mismatch")
    require(native["inputs"][0]["sha256"] == digest(clang) and
            native["inputs"][1:] == [path_id(repo/r, source/r) for r in (
                "tools/shared/build_native_seed.py",
                "runtime/mlf_build_runner.c",
                "tools/shared/arm64_audit.py")],
            "current seed input bytes differ")
    pair = {n:path_id(seed/"bin"/n, orig_seed/"bin"/n) for n in ("emlf","mlfpkg")}
    new_manager = path_id(manager/"bin/mlfpkg", orig_manager/"bin/mlfpkg")
    seed_runner = path_id(seed/"bin/mlf-build-runner", orig_seed/"bin/mlf-build-runner")
    manager_runner = digest(manager/"bin/mlf-build-runner")
    require(pair == s1["tools"] and ctx["seed_manager"] == pair["mlfpkg"] and
            ctx["compiler"] == ctx["current_compiler"] == pair["emlf"] and ctx["manager"] == new_manager and
            s0["runner_protocol"] == s1["runner_protocol"] == bridge["build_runner_protocol"] == 1 and
            s0["runner"] == {"path":str(orig_seed/"mlf-build-runner"),"sha256":seed_runner["sha256"]} and
            s1["runner"] == seed_runner, "native input bytes or paths differ")
    require(bridge["complete"] is True and bridge["route"] == "shared-aware-native" and
            bridge["compiler"] == pair["emlf"]["path"] and bridge["compiler_sha256"] == pair["emlf"]["sha256"] and
            bridge["seed_manager_sha256"] == pair["mlfpkg"]["sha256"] and bridge["manager_sha256"] == new_manager["sha256"] and
            bridge["build_report_sha256"] == digest(manager/"build-report.json") and
            bridge["build_runner_sha256"] == manager_runner, "native manager provenance mismatch")
    seed_report = check_report(
        seed, orig_seed, {"outputs": pair, "input_runner": s0["runner"]},
        {"implementation-identity": GHC, "compiler": s0["tools"]["emlf"],
         "manager": s0["tools"]["mlfpkg"], "clang": native["inputs"][0]}, producer)
    manager_report = check_report(
        manager, orig_manager, {"outputs": {"mlfpkg": new_manager}, "input_runner": seed_runner},
        {"implementation-identity": NATIVE, "compiler": pair["emlf"], "manager": pair["mlfpkg"]}, producer)
    check_native_inputs(manager_report, seed_report, source, repo)
    check_toolchain_backend(seed_report["toolchain"], expected_backend, "seed report")
    check_toolchain_backend(manager_report["toolchain"], expected_backend, "manager report")
    manager_clang = manager_report["toolchain"]["clang"]
    require(manager_clang["path"] == str(original/"timing/bin/clang"), "manager used a different clang wrapper")
    if (timing/"bin/clang").exists():
        require(manager_clang["sha256"] == digest(timing/"bin/clang"), "changed original clang wrapper")
    if expected_backend == "llvm":
        require("object_trace" not in native, "unexpected object_trace in seed bootstrap")
        require("object_trace" not in bridge, "unexpected object_trace in manager bootstrap")
    else:
        runtime_source = str(source / "runtime/mlf_runtime.c")
        seed_libraries = sum(j["kind"] == "library" for s in seed_report["scheduler"] for j in s["jobs"])
        manager_libraries = sum(j["kind"] == "library" for s in manager_report["scheduler"] for j in s["jobs"])
        check_object_trace(
            native, seed_report, s0["tools"]["emlf"]["path"], native["inputs"][0]["path"],
            runtime_source, seed_libraries, 2, producer, "seed bootstrap",
        )
        check_object_trace(
            bridge, manager_report, pair["emlf"]["path"], manager_clang["path"],
            runtime_source, manager_libraries, 1, producer, "manager bootstrap",
        )
    for tool in (seed/"bin/emlf", seed/"bin/mlfpkg", manager/"bin/mlfpkg"):
        observe(tool, "--implementation-identity", NATIVE)
    for runner in (seed/"bin/mlf-build-runner", manager/"bin/mlf-build-runner"):
        observe(runner, "--protocol-version", "1")
    check_timing(timing, source, original, ctx)
    check_events(build)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build", type=Path)
    parser.add_argument("mode", choices=["producer","resume"])
    parser.add_argument("--backend", choices=BACKENDS, default="llvm")
    args = parser.parse_args()
    try:
        verify(args.build.resolve(strict=True), args.mode == "producer", args.backend)
    except (KeyError, ValueError, OSError, subprocess.SubprocessError, TypeError, IndexError) as error:
        parser.exit(1, "Invalid manager checkpoint: " + str(error) + "\n")
