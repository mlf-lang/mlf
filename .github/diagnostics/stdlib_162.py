#!/usr/bin/env python3
"""One disposable paired screen, not a workflow gate, benchmark or cache publisher.

Two detached worktrees of the same base, at the SAME lexical name. The
driver-only experimental overlay is IDENTICAL in both (included in the
builder's source identity); treatment is a private A/B selector. Nothing
in the normal production workflow or source checkout is changed.
"""
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import shutil
import subprocess
import sys
import time

SOURCE_DIGESTS = {
    "tools/experimental/prepared-libraries/build.py": "67f893dbc3fcd45c79fe5c0d66937916fcba6b26aba4c93aaa43ecb0a7d70ecc",
    "tools/shared/verify_prepared_libraries.py": "a9e46dc0d84c741ab7967693e8e470929416347814d4cfa66e3ebb1b297f65d8",
    "tools/shared/generator_modules.py": "895a9b524746a261cdb1aeda46c0d7ac00139748fc0bc3fd44847fc2c5eb18ab",
    "tools/shared/build.py": "8944f02d478ea99cc0416029b2deca6aab8115a55d6e49edc00926c220d69eeb"
}
GEN, VERIFY, MODULES, DRIVER = SOURCE_DIGESTS
PROBE = "MLF_162_STDLIB_ARM"


def require(value, problem):
    if not value:
        raise ValueError(problem)


def digest(b):
    return hashlib.sha256(b).hexdigest()


def sha(path):
    h = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for part in iter(lambda: stream.read(1024*1024), b""):
            h.update(part)
    return h.hexdigest()


def read(p):
    return json.loads(Path(p).read_bytes())


def replace(s, anchor, body):
    require(s.count(anchor) == 1, "source drift: " + anchor)
    return s.replace(anchor, body)


def patch(name, data):
    require(digest(data) == SOURCE_DIGESTS[name], "wrong source: " + name)
    s = data.decode()
    if name == GEN:
        at = "        executable = build / name"
        s = replace(s, at, '''        if os.environ["MLF_162_STDLIB_ARM"] == "B":
            driver = runpy.run_path(str(snapshot / "tools/shared/build.py"))
            flags = [*driver["EXHAUSTIVENESS_FLAGS"], "-XHaskell2010", "-package-env", "-",
                     "-clear-package-db", "-global-package-db", "-no-user-package-db",
                     "-hide-all-packages", *driver["optimization_flags"]("2"),
                     *driver["DEMAND_FLAGS"], "-i", *["-i" + str(p.resolve()) for p in source_roots],
                     "-odir", objects, "-hidir", objects]
            for package in driver["PACKAGES"]:
                flags += ["-package", package]
''' + at)
    elif name == VERIFY:
        s = replace(s, "import stat", "import stat\nimport os")
        at = "    commands = {}"
        # Independent canonical reconstruction, not the driver's own output.
        s = replace(s, at, '''    if os.environ["MLF_162_STDLIB_ARM"] == "B":
        require(flags[7:16] == ["-O2","-fpedantic-bottoms","-fno-state-hack",
             "-Werror=incomplete-patterns","-Werror=incomplete-uni-patterns","-Wno-star-is-type",
             "-Wno-overlapping-patterns","-Wno-deprecations","-i"], "changed flag inventory")
        flags = [*flags[10:12], *flags[:8], "-flate-dmd-anal", "-fstatic-argument-transformation",
                 *flags[8:10], *flags[15:]]
''' + at)
    elif name == MODULES:
        s = replace(s, "def seed(job, first, destination, ghc, cc):",
                    "def seed(job, first, destination, ghc, cc, *, final=False):")
        at = '    require(destination == job / "native/first/objects" and destination.resolve(strict=True) == destination'
        s = replace(s, at, '''    if final:
        require(os.environ["MLF_162_STDLIB_ARM"] == "B", "unexpected seed")
    allowed = job / ("objects" if final else "native/first/objects")
    require(destination == allowed and destination.resolve(strict=True) == destination''')
    elif name == DRIVER:
        at = "    incremental = receipt.get('object_cache', {}).get('status') == 'reused'"
        s = replace(s, at, '''    if os.environ["MLF_162_STDLIB_ARM"] == "B":
        import runpy
        before_seed = time.monotonic()
        handoff = runpy.run_path(str(ROOT / "tools/shared/generator_modules.py"))
        require_trial = handoff["require"]
        require_trial(options.bootstrap_only and not options.typecheck_only and options.object_cache is None
                      and options.optimization == "2" and options.ghc_jobs == 4
                      and ROOT == output / "sources" and sys.platform == "linux"
                      and prepared["kind"] == "prepared" and prepared["native"]["kind"] == "installed",
                      "experimental scope changed")
        first = json.loads((output / "build/receipt.json").read_bytes())
        recorded = first["native_module_seed"]
        require_trial(first["input_identity"] == prepared["input_identity"], "different producer inputs")
        require_trial(first["ghc_jobs"] == 4 and first["complete"] is True, "different producer width")
        command, = [r["argv"] for r in first["commands"] if r["label"] == "build-generate-prepared-libraries"]
        generator_dir = output / "build/generate-prepared-libraries-objects"
        final_flags = list(receipt["flags"])
        for key in ("-odir", "-hidir"):
            final_flags[final_flags.index(key)+1] = str(generator_dir)
        require_trial(command[:-5] == [str(ghc), "--make", "-j4", *EXHAUSTIVENESS_FLAGS, *final_flags],
                      "generator and installed compiler module flags differ")
        require_trial(set(recorded["modules"]) <= expected_resolution.keys() - {"Main",
                      "MLF.PreparedLibraryData", "MLF.PreparedNativeData"}, "ineligible module")
        require_trial(all(sha(expected_resolution[k]) == v["source"]
                      for k, v in recorded["modules"].items()), "module source drift")
        require_trial(os.environ["GHC_ENVIRONMENT"] == "-" and os.environ["GHCRTS"] == ""
                      and os.environ["LC_ALL"] == "C.UTF-8", "different compiler environment")
        # Verified by the very same install-local seed primitive as the native generator.
        key = handoff["seed"](output, first, output / "objects", ghc, cc, final=True)
        require_trial(key == json.loads((output / "native/receipt.json").read_bytes())["module_seed_sha256"],
                      "native/final provenance mismatch")
        receipt["object_cache"] = {"status":"reused", "candidates":sorted(recorded["modules"]),
            "origin":"experiment-local authenticated Generate.hs pairs", "sha256":key,
            "handoff_seconds":time.monotonic()-before_seed}
        save()
''' + at)
        at = "    receipt['complete'] = True"
        s = replace(s, at, '''    if os.environ["MLF_162_STDLIB_ARM"] == "B":
        before_post = time.monotonic()
        require_trial(handoff["inventory"](output) == recorded["modules"], "generator object drift")
        require_trial(handoff["identity"](ROOT, ghc, cc) == recorded["toolchain_sha256"], "tool drift")
        cache = receipt["object_cache"]
        hits = sorted(set(cache["candidates"]) - set(cache["recompiled"]))
        for module in hits:
            for extension in (".hi", ".o"):
                rel = str(Path("objects", *module.split(".")).with_suffix(extension))
                require_trial(receipt["object_inputs"][rel] == recorded["modules"][module][extension],
                              "claimed hit changed: " + rel)
        cache.update(verified_hits=hits, recheck_seconds=time.monotonic()-before_post)
''' + at)
    else:
        raise ValueError("unexpected overlay")
    compile(s, name, "exec")
    return s.encode()


def git(cwd, *argv):
    return subprocess.check_output(["git", "-C", str(cwd), *argv], text=True).strip()


def put(path, payload):
    stage = path.with_suffix(".pending")
    stage.write_text(json.dumps(payload, sort_keys=True, indent=2) + "\n")
    stage.replace(path)


def save_inputs(root, target):
    # git worktree is detached, private and empty of build outputs.
    require(git(root, "status", "--porcelain", "--ignored") == "", "worktree is not pristine")
    before = {}
    for name, pin in SOURCE_DIGESTS.items():
        f = root / name
        require(f.resolve(strict=True) == f and sha(f) == pin, "bad driver input: " + name)
        new = patch(name, f.read_bytes())
        f.write_bytes(new)
        before[name] = sha(f)
    require(set(git(root, "diff", "--name-only").splitlines()) == set(SOURCE_DIGESTS),
            "unexpected overlay files")
    git(root, "diff", "--check")
    (target / "driver-only.patch").write_text(git(root, "diff", "--no-ext-diff") + "\n")
    return before


def charge():
    r = resource.getrusage(resource.RUSAGE_CHILDREN)
    return r.ru_utime + r.ru_stime


def budget():
    return int(os.environ["STUDY_EPOCH"]) + 2140 - time.time()


def call(folder, label, command, env, record, save):
    remaining = int(budget())
    require(remaining > 15, "too little time for " + label)
    start, cpu = time.monotonic(), charge()
    step = {"argv": command, "utc": time.time(), "timeout": remaining}
    record["steps"][label] = step
    save()
    with (folder / (label + ".stdout")).open("wb") as out, (folder / (label + ".stderr")).open("wb") as err:
        result = subprocess.run(["timeout", "--kill-after=8s", str(remaining) + "s", *command],
                                cwd=record["root"], env=env, stdout=out, stderr=err)
    step.update(wall=time.monotonic() - start, child_cpu=charge()-cpu, exit=result.returncode)
    step["stdout_sha256"] = sha(folder / (label + ".stdout"))
    step["stderr_sha256"] = sha(folder / (label + ".stderr"))
    if result.returncode:
        # Keep only our own compiler diagnostic classes in the log. Raw outputs
        # survive in the short-lived evidence archive, even after timeout.
        lines = (folder / (label + ".stderr")).read_text(errors="replace").splitlines()
        step["diagnoses"] = [line[:400] for line in lines
            if line.startswith(("AssertionError:", "ValueError:", "RuntimeError:", "KeyError:"))][-5:]
    save()
    print(record["arm"], label, json.dumps(step), flush=True)
    require(result.returncode == 0, label + " failed")


def retain(root, folder):
    # Raw installation records, actual regeneration comparisons and witnesses;
    # no SDK, binaries, source tree, script environment or credentials.
    base = root / ".mlf-build"
    paths = ["stdlib-default/build/receipt.json", "stdlib-default/regeneration/receipt.json",
             "stdlib-default/native/receipt.json", "stdlib-default/receipt.json",
             "stdlib-default/builtin-verification/receipt.json", "stdlib-default-controls/receipt.json",
             "stdlib-default/identity-input.json", "stdlib-default/request.json",
             "stdlib-default/artifacts/generation.json", "stdlib-default/native/manifest.json",
             "stdlib-default/native/runtime-contract.json", "stdlib-default/native/request.json",
             "stdlib-default/shared-codegen.log", "stdlib-default/shared-profile.log",
             "stdlib-default/implementation-identity.log", "stdlib-default/ghc-info.txt",
             "installed.json", "verified.json"]
    for glob in ("stdlib-default-controls/*.stdout", "stdlib-default-controls/*.stderr",
                 "stdlib-default/build/*-libraries.std*", "stdlib-default/regeneration/rebuild-generator.std*",
                 "stdlib-default/native/*-producer.std*"):
        paths.extend(str(p.relative_to(base)) for p in base.glob(glob))
    for path in sorted(set(paths)):
        src, dst = base / path, folder / "records" / path
        if src.is_file() and src.resolve() == src:
            dst.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(src, dst)
            require(sha(src) == sha(dst), "raw copy differs")


def logged_rows(root):
    mlf = root / ".mlf-build"
    installed = mlf / "stdlib-default"
    controls = mlf / "stdlib-default-controls"
    names = ["build", "regeneration", "native", ".", "controls"]
    receipts = [read(t / "receipt.json") for t in
                [installed/"build", installed/"regeneration", installed/"native", installed, controls]]
    for name, receipt in zip(names, receipts):
        require(receipt["complete"] is True and receipt["commands"], "failed phase: " + name)
        require(all(t.get("exit_code") == 0 if name != "controls" else t["state"] == "passed"
                    for t in receipt["commands"]), "bad command: " + name)
    return installed, controls, receipts


def outputs(root):
    job = root / ".mlf-build/stdlib-default"
    fresh = read(job / "regeneration/receipt.json")
    native = read(job / "native/receipt.json")
    compiler = read(job / "receipt.json")
    require(fresh["complete"] and native["complete"] and compiler["complete"], "incomplete installation")
    files = {}
    for unit in [fresh, native]:
        require(unit["comparisons"] and len(unit["comparisons"]) == len(unit["first_outputs"]),
                "no independent byte proof")
        for row in unit["comparisons"]:
            path = Path(row["path"])
            earlier = unit["first_outputs"][str(path)]
            require(path.resolve() == path and path.is_relative_to(job)
                    and row["bytes_equal"] is True and sha(path) == earlier["sha256"] == sha(earlier["path"]),
                    "byte proof does not match installed file")
            files[path.relative_to(job).as_posix()] = earlier["sha256"]
    # Also bind canonical source root and lexical data, but not variable clock files.
    for name in ["sources/bootstrap/MLF/PreparedLibraryData.hs", "sources/bootstrap/MLF/PreparedNativeData.hs",
                 "source-pins.json", "owned-source.json", "identity-input.json", "request.json",
                 "native/request.json", "artifacts/generation.json", "build/receipt.json",
                 "regeneration/receipt.json", "native/receipt.json", "receipt.json"]:
        files[name] = sha(job / name)
    require(len(fresh["comparisons"]) == 5 and native["comparisons"], "partial regeneration")
    for name, row in compiler["outputs"].items():
        require(row["sha256"] == sha(row["path"]) and Path(row["path"]) == job / "bin" / name,
                "changed compiler executable")
        files["bin/" + name] = row["sha256"]
    for name, pin in compiler["object_inputs"].items():
        require(name.startswith("objects/") and sha(job / name) == pin, "changed compiler object")
        files[name] = pin
    return files


def suite_report(path, expected):
    r = read(path)
    ids = r["expected_ids"]
    seen = [x["id"] for x in r["results"]]
    require(r["status"] == "pass" and r["complete"] and not r["missing_ids"]
            and r["exit_code"] == 0 and len(ids) == len(set(ids)) == len(seen) == expected
            and ids == seen and all(x["status"] == "pass" for x in r["results"]), "suite proof")
    return ids


def inventory(root, arm):
    job, controls, (first, fresh, native, compiler, panel) = logged_rows(root)
    commands = panel["commands"]
    checks = [e["name"] for e in commands]
    ids = suite_report(job.parent / "installed.json", 41)
    verify_ids = suite_report(job.parent / "verified.json", 1)
    require(verify_ids == ["native-install-verification/provider-integrity"], "mutation control")
    require(panel["complete"] and panel["status"] == "passed" and panel["framework_selection"] is None
            and panel["framework_plan"] == panel["framework_cases_passed"] and len(panel["framework_plan"]) == 41
            and panel["installed_frontend_controls_passed"] and panel["immutable_inputs_verified_after"]
            and panel["native_execution"] and not panel["compiler_modules_rebuilt"]
            and panel["producer_receipt_sha256"] == sha(job / "receipt.json"), "native library checks")
    require(len(checks) == len(set(checks)) == 112 and sum(x["exit_code"] != 0 for x in commands) == 18,
            "control/negative count changed")
    for e in commands:
        for stream in ("stdout", "stderr"):
            require(sha(controls / (e["name"] + "." + stream)) == e[stream + "_sha256"], "control output")
    require(first["immutable_inputs_verified_after"] and fresh["immutable_inputs_verified_after"]
            and first["input_identity"] == fresh["input_identity"] == compiler["prepared_verification"]["input_identity"]
            and compiler["optimization"] == "2" and compiler["ghc_jobs"] == first["ghc_jobs"] == 4
            and compiler["complete"] and not compiler["typecheck_only"], "producer identity")
    require(compiler["ghc"]["version"] == "9.14.1" and sha(compiler["ghc"]["path"]) == compiler["ghc"]["sha256"]
            and sha(compiler["cc"]["path"]) == compiler["cc"]["sha256"], "pinned tools")
    native_seed = first["native_module_seed"]
    require(digest(json.dumps(native_seed, sort_keys=True, separators=(",", ":")).encode())
            == native["module_seed_sha256"], "seed identity")
    receipts = [first, fresh, native, compiler]
    timeline, plans = {}, {}
    for i, phase in enumerate(("prepared", "prepared_cold", "native", "compiler")):
        for e in receipts[i]["commands"]:
            k = phase + "/" + (e.get("label") or Path(e["log"]).stem)
            require(k not in timeline, "duplicate phase label")
            timeline[k] = e[("diagnostic_seconds","diagnostic_seconds","wall_seconds","seconds")[i]]
            plans[k] = e["argv"]
    for key in ("prepared_cold/rebuild-generator","native/fresh-producer","compiler/shared-compile"):
        require("-fforce-recomp" in plans[key], "missing cold evidence")
    require("-fno-code" in plans["compiler/shared-compile"]
            and "-ddump-types" in plans["compiler/shared-compile"]
            and "-j1" in plans["compiler/shared-compile"] and "-j4" in plans["compiler/shared-codegen"]
            and ("-fforce-recomp" in plans["compiler/shared-codegen"]) == (arm == "A"),
            "changed audit or codegen")
    require("-fforce-recomp" not in plans["native/first-producer"], "lost native seed")
    shared = compiler["resolved_modules"]
    host = compiler["resolved_host_modules"]
    require(len(shared) == 158 and len(host) == 4 and set(shared) == set(compiler["inferred_shared_interfaces"]),
            "module inventory")
    cache = compiler.get("object_cache")
    compiled = set(re.findall(r"Compiling\s+([\w.]+)\s+\(", (job/"shared-codegen.log").read_text()))
    if arm == "A":
        require(cache is None and compiled == (shared.keys() | host.keys()), "not full A")
    else:
        require(cache["sha256"] == native["module_seed_sha256"] and set(cache["candidates"]) == set(native_seed["modules"])
                and set(cache["recompiled"]) == compiled and
                set(cache["verified_hits"]) == set(cache["candidates"])-compiled and
                not set(cache["verified_hits"]) & {"Main","MLF.PreparedLibraryData","MLF.PreparedNativeData"}
                and compiled | set(cache["verified_hits"]) == (shared.keys() | host.keys()),
                "incomplete module accounting")
    phase_files = ["build/build-generate-prepared-libraries", "regeneration/rebuild-generator",
                   "native/first-producer", "native/fresh-producer"]
    seen = {}
    for prefix in phase_files:
        logs = "\n".join((job / (prefix + ext)).read_text(errors="replace") for ext in (".stdout", ".stderr"))
        seen[prefix] = re.findall(r"Compiling\s+([\w.]+)\s+\(", logs)
        require("Main" in seen[prefix] and len(seen[prefix]) == len(set(seen[prefix])),
                "incomplete generator diagnostics: " + prefix)
    require(set(seen[phase_files[0]]) == set(seen[phase_files[1]]) == set(native_seed["modules"]) | {"Main"}
            and set(seen[phase_files[2]]) <= set(seen[phase_files[3]]), "generator cold inventory")
    return {
        "generator_modules":seen, "suite_ids":ids, "verification_ids":verify_ids, "framework_plan": panel["framework_plan"],
        "commands":[{k:r.get(k) for k in ("name","argv","cwd","exit_code","stdin_sha256","stdout_sha256",
                                         "stderr_sha256","dependency_modes","timeout_seconds","environment_overrides")}
                    for r in commands],
        "invocations":plans, "timing":timeline, "installation_wall":native["installation_wall_seconds"],
        "keys":{k:compiler[k] for k in ("implementation_identity","manifest_sha256","configuration_inputs","host_inputs",
                "shared_inputs","flags","ghc","cc","ghc_settings","ghc_info_sha256","installed_dependencies",
                "build_driver","toolchain","frontend_semantics","primitive_abi","builtin_interface",
                "inferred_shared_interfaces")},
        "installed_packages": sorted((job/"packages.txt").read_text().rstrip("\n").split("\n---\n")),
        "input_identity":first["input_identity"], "toolchain_sha256":native_seed["toolchain_sha256"],
        "inputs_native":native["inputs"], "native_tools":native["native_tool_inputs"],
        "native_link_inputs":native["link_inputs"], "runtime_dependencies":native["runtime_dependencies"],
        "compiled":sorted(compiled), "cache":cache, "control_artifacts":panel["artifacts"],
        "seed_names":sorted(native_seed["modules"]), "preparation_capture":first["native_module_capture_seconds"],
        "native_handoff":native["module_seed_seconds"], "regeneration_counts":[len(fresh["comparisons"]),len(native["comparisons"])]
    }


def match_invocations(left, right):
    require(list(left) == list(right), "phase inventory or order")
    changes = {"prepared/build-generate-prepared-libraries", "prepared_cold/rebuild-generator",
               "native/first-producer", "native/fresh-producer"}
    require(changes <= left.keys(), "missing generator")
    for key, row in left.items():
        expected = list(row)
        if key in changes:
            k = row.index("-XHaskell2010")
            require(row[k+7:k+16] == ["-O2","-fpedantic-bottoms","-fno-state-hack","-Werror=incomplete-patterns",
                          "-Werror=incomplete-uni-patterns","-Wno-star-is-type","-Wno-overlapping-patterns",
                          "-Wno-deprecations","-i"], "unexpected reference profile")
            expected = (row[:k] + row[k+10:k+12] + row[k:k+8] +
                ["-flate-dmd-anal", "-fstatic-argument-transformation"] + row[k+8:k+10] + row[k+15:])
        if key == "compiler/shared-codegen":
            expected.remove("-fforce-recomp")
        require(expected == right[key], "changed command: " + key)


def compare(a, b):
    left, right = a["observed"], b["observed"]
    match_invocations(left["invocations"], right["invocations"])
    fixed = ("suite_ids","verification_ids","framework_plan","commands","keys","installed_packages",
             "input_identity","toolchain_sha256","inputs_native","native_tools","native_link_inputs",
             "runtime_dependencies","seed_names","regeneration_counts")
    differences = [k for k in fixed if left[k] != right[k]]
    differences.extend(k for k in ("root", "overlay", "driver_patch", "mutation_labels") if a[k] != b[k])
    # Receipts themselves contain clocks, command profiles and diagnostic evidence.
    # Only the four such records are excluded from cross-arm byte equality.
    different = {}
    for name, first, other in (("installed", a["bytes"], b["bytes"]),
                               ("probes", left["control_artifacts"], right["control_artifacts"])):
        ignore = {"build/receipt.json","regeneration/receipt.json","native/receipt.json","receipt.json"} if name == "installed" else set()
        different[name] = sorted(key for key in set(first) | set(other)
                                 if key not in ignore and first.get(key) != other.get(key))
        different[name + "_counts"] = [len(first) - len(ignore), len(other) - len(ignore)]
    for k in ("build/build-generate-prepared-libraries","regeneration/rebuild-generator","native/fresh-producer"):
        if sorted(left["generator_modules"][k]) != sorted(right["generator_modules"][k]):
            differences.append("cold module inventory: " + k)
    # Keep treatment-bound generator executables separate: inputs intentionally
    # changed, but the generated products must still match byte for byte.
    return {"different_contracts": differences, "different_bytes":different,
            "equal": not differences and not different["installed"] and not different["probes"],
            "A_minus_B_install":a["steps"]["install"]["wall"]-b["steps"]["install"]["wall"],
            "A_minus_B_all_steps":a["steps_wall"]-b["steps_wall"],
            "A_minus_B_install_cpu":a["steps"]["install"]["child_cpu"]-b["steps"]["install"]["child_cpu"],
            "A_minus_B_preparation":{k:left["timing"][k]-right["timing"][k] for k in left["timing"]},
            "A_codegen":len(left["compiled"]),"B_codegen":len(right["compiled"]),
            "authenticated_final_hits":len(right["cache"]["verified_hits"])}


def compact(record, destination):
    def fingerprint(obj):
        return digest(json.dumps(obj, sort_keys=True, separators=(",", ":")).encode())

    result = {k:v for k,v in record.items() if k not in {"pair","arms"}}
    result["summary_sha256"] = sha(destination / "summary.json")
    result["arms"] = []
    for arm in record["arms"]:
        row = {k:arm[k] for k in ("arm","complete","steps_wall","steps_child_cpu","instrumented_elapsed",
                                  "driver_patch") if k in arm}
        row["steps"] = {name: {k:step[k] for k in ("exit","wall","child_cpu") if k in step}
                        for name, step in arm["steps"].items()}
        if "observed" in arm:
            ob = arm["observed"]
            row["identities"] = {k:fingerprint(ob[k]) for k in
                ("keys","input_identity","toolchain_sha256","suite_ids","verification_ids","commands")}
            row["generator_modules"] = {k:len(v) for k,v in ob["generator_modules"].items()}
            row["timing"] = {k:v for k,v in ob["timing"].items()
                if k.startswith(("prepared/","prepared_cold/","compiler/")) or k.endswith("-producer")}
            row["charged"] = {k:ob[k] for k in ("preparation_capture","native_handoff","installation_wall")}
            cache = ob["cache"] or {}
            row["final_handoff"] = {k:cache[k] for k in ("handoff_seconds","recheck_seconds") if k in cache}
            row["counts"] = [len(ob[k]) for k in ("compiled","commands","suite_ids","verification_ids")]
            row["negatives"] = sum(t["exit_code"] != 0 for t in ob["commands"])
            row["regenerated"] = ob["regeneration_counts"]
            row["hits"] = len(cache.get("verified_hits", []))
            row["mutations"] = len(arm["mutation_labels"])
        result["arms"].append(row)
    if "pair" in record:
        pair = record["pair"]
        result["pair"] = {k:v for k,v in pair.items() if not isinstance(v,dict)}
        for family in ("installed","probes"):
            items = pair["different_bytes"][family]
            result["pair"][family] = {"counts":pair["different_bytes"][family+"_counts"],
                "mismatches":len(items), "names_sha256":fingerprint(items),
                "extensions":{ext:sum(k.endswith(ext) for k in items) for ext in (".hi",".o")},
                "bins":[k for k in items if k.startswith("bin/")]}
    put(destination / "result.json", result)
    for row in result["arms"]:
        print("ARM162",json.dumps(row, sort_keys=True), flush=True)
    print("FINAL162", sha(destination / "result.json"),
        json.dumps({k:v for k,v in result.items() if k != "arms"}, sort_keys=True), flush=True)


def drive():
    base, tree = sys.argv[1:]
    outer = Path.cwd().resolve()
    destination = outer / ".mlf-build/study-stdlib"
    destination.mkdir(parents=True, exist_ok=False)
    work = Path(os.environ["RUNNER_TEMP"]).resolve() / "mlf-162-work"
    root = work / "source"
    work.mkdir(exist_ok=False)
    record = {"base":base, "tree":tree, "diagnostic":git(outer,"rev-parse","HEAD"),
              "run":os.environ["GITHUB_RUN_ID"], "attempt":os.environ["GITHUB_RUN_ATTEMPT"],
              "runner":os.environ["RUNNER_OS"], "arch":os.environ["RUNNER_ARCH"],
              "single_pair_only":True, "scope":"installation and installed controls only; not CI/PR gate evidence",
              "complete":False,"arms":[]}
    target = destination / "summary.json"

    def save():
        put(target, record)

    save()
    try:
        require(not os.environ.get("MLF_DIRECT_RUNTIME_SESSION") and PROBE not in os.environ,
                "ambient experiment or service requested")
        require(git(outer,"rev-parse","HEAD^") == base and git(outer,"rev-parse",base+"^{tree}") == tree,
                "unpinned source")
        require(budget() >= 1880, "not enough time for a two-arm screen plus evidence upload")
        for arm in ("A","B"):
            if arm == "B":
                a = record["arms"][0]
                require(budget() >= max(940, a["steps_wall"]*1.15+45), "projected overrun; no second attempt")
            require(not root.exists() and shutil.disk_usage(work).free >= 5*1024**3, "workspace pressure")
            tag = destination / arm
            tag.mkdir()
            current = {"root":str(root),"arm":arm,"steps":{},"complete":False,"remaining_before":budget()}
            record["arms"].append(current)
            save()
            git(outer,"worktree","add","--detach",str(root),base)
            require(git(root,"rev-parse","HEAD") == base and git(root,"rev-parse","HEAD^{tree}") == tree,
                    "checkout identity")
            current["overlay"] = save_inputs(root, tag)
            current["driver_patch"] = sha(tag/"driver-only.patch")
            home, tmp = root/".mlf-build/home", root/".mlf-build/tmp"
            home.mkdir(parents=True)
            tmp.mkdir()
            env = dict(os.environ, HOME=str(home), XDG_CACHE_HOME=str(home/".cache"), TMPDIR=str(tmp),
                       GHC_ENVIRONMENT="-", GHCRTS="", LC_ALL="C.UTF-8", PYTHONDONTWRITEBYTECODE="1")
            env[PROBE] = arm
            require(not (root/".mlf-build/stdlib-default").exists() and
                    not (root/".mlf-build/stdlib-default-controls").exists(), "prior work")
            try:
                start = time.monotonic()
                call(tag, "install", ["python3","-B","tools/shared/build.py","--optimization","2",
                    "--ghc-jobs","4","--build-dir",".mlf-build/stdlib-default"], env, current, save)
                preserved = outputs(root)
                call(tag, "checks", ["python3","-B","tools/testing/run.py","installed-native-library",
                     "--report",".mlf-build/installed.json","--",
                     "--build-receipt",".mlf-build/stdlib-default/receipt.json",
                     "--output",".mlf-build/stdlib-default-controls","--clang","clang",
                     "--frontend-source-root",".mlf-build/stdlib-default/sources/libraries/mlf-foundation"],
                     env, current, save)
                require(outputs(root) == preserved, "control did not restore original installation")
                call(tag, "mutations", ["python3","-B","tools/testing/run.py","native-install-verification",
                     "--report",".mlf-build/verified.json"], env, current, save)
                current["instrumented_elapsed"] = time.monotonic()-start
                current["steps_wall"] = sum(step["wall"] for step in current["steps"].values())
                current["steps_child_cpu"] = sum(step["child_cpu"] for step in current["steps"].values())
                current["bytes"] = outputs(root)
                require(current["bytes"] == preserved, "mutation did not restore original installation")
                lines = (tag/"mutations.stdout").read_text().splitlines()
                current["mutation_labels"] = [line for line in lines if line.startswith("PASS ")]
                for token in ("object corruption", "backup corruption", "changed generator handoff",
                              "non-independent generator replay", "object plus self-rehashed manifests and registry",
                              "original installation restored"):
                    require("PASS "+token in current["mutation_labels"], "missing mutation: " + token)
                current["observed"] = inventory(root, arm)
                require(all(sha(root/p) == v for p,v in current["overlay"].items()), "driver drift")
                current["complete"] = True
                save()
            finally:
                retain(root, tag)
            if arm == "A":
                # Preserve everything; do not place it under the next source tree.
                git(outer,"worktree","move",str(root),str(work/"held-A"))
                require(not root.exists(), "first worktree was retained at the input location")

        pair = compare(*record["arms"])
        record["pair"] = pair
        save()
        print("screen", json.dumps({k:v for k,v in pair.items() if not isinstance(v,dict)}), flush=True)
        require(pair["equal"], "cross-arm output or provenance mismatch; no promotion")
        require(pair["authenticated_final_hits"] > 0, "no verified reuse")
        record["complete"] = True
    except BaseException as error:
        record["failure"] = f"{type(error).__name__}: {error}"
        raise
    finally:
        record["remaining_after"] = budget()
        save()
        compact(record, destination)


if __name__ == "__main__":
    drive()
