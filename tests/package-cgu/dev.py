"""Measure M1 CGUs from admitted checked inputs on Darwin arm64. See README.md."""
import argparse
import csv
import json
import os
from pathlib import Path
import platform
import re
import shlex
import subprocess as sp
import threading
import time

from bridge import ROOT, output, stackmap, tool, verify_object
from dev_inputs import EDIT as BRANCH, ORIGINAL, PROBE, digest, generate, limited, require

MODES = {"crate": 1, "local4": 4, "module": 17}
EDIT = "Bootstrap.OpenFragment"
EXPECTED = b"devz3azprobe\n6\n"


def save(path, obj):
    path.write_text(json.dumps(obj, indent=2) + "\n")


def sample(pid, samples, stop):
    # macOS reports KiB in ps. Never subtract two cumulative high-water marks.
    while not stop.is_set():
        t = time.monotonic_ns()
        p = sp.run(["/bin/ps", "-o", "rss=", "-p", str(pid)], capture_output=True)
        if not p.returncode and p.stdout.strip().isdigit():
            samples.append([t, time.monotonic_ns(), int(p.stdout) * 1024])
        stop.wait(0.025)


def measure(d, kib, command):
    samples, times = [], []
    stop = threading.Event()
    with sp.Popen(limited(kib, command), cwd=d, stdout=sp.PIPE) as child:
        worker = threading.Thread(target=sample, args=(child.pid, samples, stop), daemon=True)
        worker.start()
        try:
            with (d / "events.log").open("wb") as log:
                for line in child.stdout:
                    times.append(time.monotonic_ns())
                    log.write(line)
                    if b"|object|" not in line and b"|built|" not in line:
                        print(line.decode().strip()[:160], flush=True)
            status = child.wait()
        finally:
            stop.set()
            worker.join()
    save(d / "samples.json", dict(times=times, rss=samples, argv=list(map(str, command)), status=status))
    require(not status, f"driver failed in {d}")


def execute(image, kib, bad=False):
    argv = [image, "force"] if bad else [image]
    env = dict(os.environ, MLF_GC_VERIFY="2", MLF_STACKMAP_STATS="1")
    proc = sp.run(limited(kib, argv), capture_output=True, env=env, timeout=60)
    label = "bottom" if bad else "run"
    for ext, data in (("out", proc.stdout), ("err", proc.stderr)):
        image.with_suffix(f".{label}.{ext}").write_bytes(data)
    if bad:
        save(image.with_suffix(".bottom.json"), {"returncode": proc.returncode})
        require(proc.returncode == 1 and proc.stdout == EXPECTED
                and b"Runtime: dev-lazy-bottom" in proc.stderr, proc)
    else:
        require(proc.returncode == 0 and proc.stdout == EXPECTED, proc)
    return proc.stdout


def relink(cc, libs, d, label, kib, operands):
    # Extract the selected SDK's exact ld invocation, time only that invocation.
    exe = d / (label + "-ld.image")
    rsp = d / (label + ".rsp")
    p = sp.run([cc, "-###", "-Wl,-dead_strip", "@" + str(rsp), *libs, "-o", exe],
               check=True, text=True, capture_output=True)
    commands = [shlex.split(s) for s in p.stderr.splitlines() if s.lstrip().startswith('"')]
    command, = [a for a in commands if Path(a[0]).name == "ld"]
    require(Path(command[0]).resolve() == tool("ld") and command[command.index("-o")+1] == str(exe),
            "unexpected linker")
    require([p for p in command if p in operands] == operands, "different linker input order")
    before = time.monotonic_ns()
    sp.run(command, check=True, cwd=d)
    after = time.monotonic_ns()
    save(d / (label + ".ld.json"), dict(start=before, end=after, argv=command))
    return execute(exe, kib)


def events(d):
    raw = json.loads((d / "samples.json").read_bytes())
    rows = {}
    lines = (d / "events.log").read_text().splitlines()
    require(raw["status"] == 0 and len(lines) == len(raw["times"]), "truncated events")
    pending = None
    timings = {}
    for line, seen in zip(lines, raw["times"]):
        ns, kind, *fields = line.split("|")
        t = int(ns)
        if kind == "begin":
            mode, phase = fields
            require(pending is None and not timings, "dangling job timing")
            row = rows[phase] = dict(mode=mode, phase=phase, start=t, seen=seen, objects=[])
        elif kind == "planned":
            row["planned"] = t
        elif kind == "job":
            require(pending is None, f"overlapping job {fields}")
            pending = (fields, t, seen)
        elif kind == "built":
            role, uid, state = fields
            require(pending is not None and pending[0] == [role, uid], uid)
            key = (role, uid)
            require(key not in timings, f"duplicate job {key}")
            timings[key] = (state, t - pending[1], [pending[2], seen])
            pending = None
        elif kind == "object":
            role, uid, state, members, file, sha, width, n, size, calls, addresses, public, imports, external, key, cert = fields
            require(pending is None, f"unclosed job before object {uid}")
            built_state, elapsed, window = timings.pop((role, uid))
            require(built_state == state, (role, uid, built_state, state))
            obs = dict(role=role, uid=uid, state=state, members=members.split(",") if members else [],
                       file=file, sha=sha, width=int(width), key=key, cert=cert,
                       stack=[int(n), int(size)], ns=elapsed, seen=window)
            for name, value in zip(("calls", "addresses", "public", "imports", "external"),
                                   (calls, addresses, public, imports, external)):
                obs[name] = value.split(",") if value else []
            row["objects"].append(obs)
        elif kind == "verified":
            require(pending is None and not timings, "unmatched job timing before verified")
            row.update(verified=t, stack=list(map(int, fields)), end_seen=seen)
        elif kind == "linked":
            row.update(linked=t)
        else:
            require(kind in ("loading", "checked", "done"), kind)
    require(list(rows) == ["cold", "warm", "edit"] and kind == "done" and pending is None and not timings, "incomplete phases")
    for item in rows.values():
        item["rss"] = [[a, b, n] for a, b, n in raw["rss"] if item["seen"] <= a <= b <= item["end_seen"]]
    return rows


def summary(row, kib, ld):
    objects = row["objects"]
    target = [o for o in objects if o["role"] == "business"]
    samples = row["rss"]
    require(samples, "empty RSS sample interval")
    peak = max(s[2] for s in samples)
    hot = [n for a, b, n in samples if any(o["seen"][0] <= a <= b <= o["seen"][1] for o in target)]
    return dict(stack_kib=kib, mode=row["mode"], phase=row["phase"], cgus=len(target),
                hits=sum(o["state"] == "hit" for o in target),
                rebuilt=sum(o["state"] == "new" for o in target),
                target_ns=sum(o["ns"] for o in target),
                planning_ns=row["planned"]-row["start"], compile_ns=row["verified"]-row["start"],
                link_ns=row["linked"]-row["verified"], ld_ns=ld["end"]-ld["start"],
                target_bytes=sum(o["width"] for o in target), all_bytes=sum(o["width"] for o in objects),
                peak_rss_bytes=peak, target_sample_peak_bytes=max(hot, default=None),
                rss_samples=len(samples), target_samples=len(hot),
                **{role+"_ns": sum(o["ns"] for o in objects if o["role"] == role)
                   for role in ("support", "probe", "glue", "helpers")})


def check_walk(log, functions):
    stats = {k: int(v) for k, v in re.findall(r"(\w+)=(\d+)", log)}
    require(stats["active"] == 1 and stats["fallback_tails"] == 0 and stats["mlf_frames"] > 0
            and stats["major_walks"] > 0 and stats["funcs"] == functions, log)
    return stats


def check_case(d, kib, mode, cc, nm, libs, runtime, reference):
    rows = events(d)
    before = None
    result = []
    seen = set()
    for label, row in rows.items():
        objects = row["objects"]
        require(mode == row["mode"], mode)
        units = [o for o in objects if o["role"] == "business"]
        names = [n for o in units for n in o["members"]]
        require(len(units) == MODES[mode] and len(set(names)) == len(names) == 17, names)
        require([o["role"] for o in objects] ==
                ["support", *(["business"] * len(units)), "probe", "helpers", "glue"], "unexpected closure")
        require(sorted(set(n for o in objects for n in o["calls"])) == objects[-2]["public"],
                "incomplete helper closure")
        for o in objects:
            path = Path(o["file"])
            if path not in seen:
                require(o["state"] == "new" and path.stat().st_size == o["width"], path)
                verify_object([o["state"], path, o["sha"], *o["stack"], o["calls"], o["addresses"],
                               o["public"], o["imports"], o["external"]], nm)
                seen.add(path)
            else:
                require(o["state"] == "hit", path)
        if before is None:
            before = objects
        else:
            require(len(objects) == len(before), "changed object inventory")
            for a, b in zip(before, objects):
                change = label == "edit" and EDIT in a["members"]
                require(a["uid"] == b["uid"] and a["members"] == b["members"], "membership drift")
                require((b["state"] == "new") == change, "wrong hit")
                for field in ("key", "cert", "file", "sha"):
                    require((a[field] != b[field]) == change, [b["role"], field, change])
        expected = [o["file"] for o in objects] + [str(runtime)]
        operands = shlex.split((d / f"{label}.rsp").read_text())
        image = d / f"{label}.image"
        require(operands == expected, "response order")
        require(stackmap(image, 3, linked=True) == tuple(row["stack"]) ==
                tuple(map(sum, zip(*(o["stack"] for o in objects)))), "MSM1 totals")
        stdout = execute(image, kib)
        if reference is None:
            reference = stdout
        funcs = row["stack"][0]
        stats = check_walk(image.with_suffix(".run.err").read_text(), funcs)
        execute(image, kib, bad=True)
        check_walk(image.with_suffix(".bottom.err").read_text(), funcs)
        require(relink(cc, libs, d, label, kib, operands) == stdout == reference, "different output")
        check_walk((d / (label + "-ld.run.err")).read_text(), funcs)
        ld = json.loads((d / (label + ".ld.json")).read_bytes())
        row.update(stats=stats, stdout=stdout.decode(), ld=ld)
        result.append(summary(row, kib, ld))
        print("PASS", result[-1], flush=True)
    require(digest(d / "cold.image") == digest(d / "warm.image"), "retained output drift")
    save(d / "results.json", rows)
    return result, reference


def totals(directory):
    output_rows = []
    previous = {}
    source = None
    for kib in (2048, 8192):
        pins = json.loads((directory / f"pins-{kib}.json").read_bytes())
        identity = [pins[k] for k in ("source_root", "producer", "files", "probe", "edit")]
        require(pins["stack_kib"] == kib and (source is None or source == identity), "different input sources")
        source = identity
        for mode in MODES:
            d = directory / f"{mode}-{kib}"
            rows = events(d)
            saved = json.loads((d / "results.json").read_bytes())
            for label, row in rows.items():
                require(all(saved[label][k] == v for k, v in row.items()), "raw log mismatch")
                ld = json.loads((d / (label + ".ld.json")).read_bytes())
                require(ld == saved[label]["ld"] and ld["end"] > ld["start"], "ld evidence")
                code = json.loads((d / (label + ".bottom.json")).read_bytes())["returncode"]
                require(type(code) is int and code == 1, "force exit status")
                for ext in (".run.out", "-ld.run.out", ".bottom.out"):
                    require((d / (label + ext)).read_bytes() == EXPECTED, "output evidence")
                for ext in (".run.err", "-ld.run.err", ".bottom.err"):
                    log = (d / (label + ext)).read_text()
                    check_walk(log, row["stack"][0])
                    if ext == ".bottom.err":
                        require("Runtime: dev-lazy-bottom" in log, "force evidence")
                output_rows.append(summary(row, kib, ld))
                for o in row["objects"]:
                    k = (o["uid"], label) if o["role"] == "support" else (mode, o["uid"], label)
                    values = [o["members"], o["sha"], o["key"], o["cert"]]
                    require(previous.setdefault(k, values) == values, f"non-deterministic object {k}")
    save(directory / "summary.json", output_rows)
    with (directory / "summary.csv").open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(output_rows[0]))
        writer.writeheader()
        writer.writerows(output_rows)


def run(probe, producer, directory):
    require((platform.system(), platform.machine()) == ("Darwin", "arm64"), "requires Darwin arm64")
    directory.mkdir()
    cc, nm, ld = map(tool, ("clang", "nm", "ld"))
    sdk = output("xcrun", "--show-sdk-path")
    sysroot = "-isysroot" + sdk
    cflags = shlex.split(output("pkg-config", "--cflags", "gmp"))
    libs = [sysroot, *shlex.split(output("pkg-config", "--libs", "gmp")), "-lm"]
    runtime = directory / "runtime.o"
    sp.run([cc, "-O2", "-std=c11", "-fno-omit-frame-pointer", sysroot, *cflags,
            "-c", ROOT / "runtime/mlf_runtime.c", "-o", runtime], check=True)
    toolchain = dict(cc=str(cc), compiler=digest(cc), ld=digest(ld), sdk=sdk,
                     sdk_version=output("xcrun", "--show-sdk-version"), version=output(cc, "--version"),
                     gmp=output("pkg-config", "--modversion", "gmp"), libs=libs,
                     runtime=digest(runtime), probe=digest(probe), producer=digest(producer))
    save(directory / "driver.json", toolchain)
    reference = None
    for kib in (2048, 8192):
        inputs = directory / f"inputs-{kib}"
        # Source locations can be embedded in real native object bytes.
        generate(ROOT, producer, inputs, kib)
        pins = json.loads((inputs / "inputs.json").read_bytes())
        require(pins["source_root"] == str(ROOT), "different source root")
        require(pins["producer"] == digest(producer) and pins["stack_kib"] == kib, "different producer")
        probe_source = inputs / "CguProbe.hs"
        variant = inputs / "Edit.hs"
        source = (ROOT / "libraries/mlf-crates/Bootstrap/OpenFragment.hs").read_text()
        require(source.count(ORIGINAL) == 1 and variant.read_text() == source.replace(ORIGINAL, BRANCH)
                and digest(variant) == pins["edit"], "private edit drift")
        require(probe_source.read_text() == PROBE and digest(probe_source) == pins["probe"], "probe drift")
        require(len(pins["objects"]) == 20 and len(pins["files"]) == 75, "input inventory")
        for base, field in ((inputs, "objects"), (ROOT, "files")):
            require(all(digest(base / name) == h for name, h in pins[field].items()), "input drift")
        save(directory / f"pins-{kib}.json", pins)
        for mode in MODES:
            d = directory / f"{mode}-{kib}"
            d.mkdir()
            print("BEGIN", mode, kib, flush=True)
            measure(d, kib, [probe, inputs, d, mode, nm, digest(probe),
                             cc, digest(directory / "driver.json"), runtime, *libs])
            _, reference = check_case(d, kib, mode, cc, nm, libs, runtime, reference)
    totals(directory)
    print("PASS checked CGUs 1/4/17 on both hard stacks", flush=True)


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("directory", type=Path)
    cli.add_argument("--probe", type=Path)
    cli.add_argument("--emlf", type=Path)
    cli.add_argument("--replay", action="store_true")
    args = cli.parse_args()
    if args.replay:
        totals(args.directory)
    elif args.probe and args.emlf:
        run(args.probe.resolve(strict=True), args.emlf.resolve(strict=True), args.directory.resolve())
    else:
        cli.error("--probe and --emlf are required to run the experiment")
