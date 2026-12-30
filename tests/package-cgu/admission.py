#!/usr/bin/env python3
"""Check native CGU admission and publication on Darwin arm64.

python3 -B tests/package-cgu/admission.py --build-receipt \
    .mlf-build/shared-ghc/receipt.json --output /path/to/new-directory

The producer is the real 7B NativeStream boundary. The checker and inspector
records live only for the lifetime of one probe with one private cache.
"""
import argparse
import json
import os
from pathlib import Path
import platform
import re
import resource
import runpy
import shlex
import struct
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "tools/shared"))
import build
from test_cgu_workproduct import frame, record, sha, symbol, unit
from test_direct import authenticate_build

bridge = runpy.run_path(str(HERE / "bridge.py"))
require, digest, stackmap, tool, output = (bridge[k] for k in
    ("require", "digest", "stackmap", "tool", "output"))
DIRECT = {"canonical": ("NNN", "192\n"), "worker": ("NNN", "-9\n")}
CASES = {**DIRECT, **{k: v for k, v in bridge["CASES"].items() if k != "prepared"}}
CASES["m1"] = ("NNN", "17\n")
CASES["back"] = ("HHN", "17\n")
CASES["hot"] = ("HHH", "17\n")
CASES["extend"] = ("HNN", "17\n")
CAPS = {"darwin-arm64": 4, "linux-arm64": 4, "linux-x86_64": 4, "windows-x86_64": 3}
REJECT = set("""
    local wrong-cap image runtime format layout-field m1-direct m2-worker zero
    m3-canonical worker-repeat worker-range worker-absent certificate pin raw-entry
    manifest object cross-layer unit-entry dependency unit-calls-init getter-signature
    tag-u47 tag-name tag-owner family grant-path grant-origin visibility kind layout
    reordered-init missing-init init-signature fake-init repeat-init branch indirect
    init-call no-units no-helpers unit-order link-order link-no-helpers link-stack
    old-union link-old-union worker-order canonical-raw same-arity-type
    orphan-cold orphan-hot same-work-corrupt grant-last-hop grant-other-symbol long-closure
""".split()) | {k + "-" + t for t in CAPS for k in ("over", "truncate", "fallback")}


def stack_size(path):
    data = path.read_bytes()
    require(data[:4] == b"\xcf\xfa\xed\xfe", path)
    pos = 32
    for _ in range(struct.unpack_from("<I", data, 16)[0]):
        cmd, size = struct.unpack_from("<II", data, pos)
        if cmd == 0x80000028:  # LC_MAIN
            return struct.unpack_from("<Q", data, pos + 16)[0]
        pos += size
    raise AssertionError(path)


def limited(args, size, **kwargs):
    def limit():
        resource.setrlimit(resource.RLIMIT_STACK, (size, size))
        require(resource.getrlimit(resource.RLIMIT_STACK) == (size, size), size)
    require(stack_size(args[0]) == size, (args[0], size, stack_size(args[0])))
    return subprocess.run(args, preexec_fn=limit, check=True, timeout=900, **kwargs)


def build_probe(directory, receipt, producer):
    objects = receipt.parent / "objects"
    ghc = producer["ghc"]["path"]
    flags = [ghc, "-package-env", "-", "-no-user-package-db", "-O2", *build.DEMAND_FLAGS]
    for package in build.PACKAGES:
        flags += ["-package", package]
    links = []
    for name, checksum in sorted(producer["object_inputs"].items()):
        path = receipt.parent / name
        require(digest(path) == checksum, path)
        if name.endswith(".o") and path != objects / "Main.o":
            links.append(path)
    # Compile private copies of the GHC host support objects.
    for source in (ROOT / "host/ghc/cbits/host.c", ROOT / "runtime/mlf_process_supervisor.c"):
        obj = directory / (source.stem + ".o")
        subprocess.run([producer["cc"]["path"], "-O2", "-std=c11", "-I" + str(ROOT / "runtime"),
                        "-c", source, "-o", obj], check=True)
        links.append(obj)
    subprocess.run([*flags, "-i", "-i" + str(objects), "-c", HERE / "Admission.hs",
                    "-ohi", directory / "Main.hi", "-o", directory / "Main.o"], check=True)
    return [*flags, directory / "Main.o", *links]


def run(directory, linker, mib):
    directory.mkdir()
    size = mib * 2**20
    stack = f"-Wl,-stack_size,{size:#x}"
    probe = directory / "probe"
    subprocess.run([*linker, "-optl" + stack, "-o", probe], check=True)
    cc, nm = tool("clang"), tool("nm")
    sdk = output("xcrun", "--show-sdk-path")
    require(sdk.startswith("/"), sdk)
    sysroot = "-isysroot" + sdk
    runtime = directory / "runtime.o"
    cflags = shlex.split(output("pkg-config", "--cflags", "gmp"))
    libs = [sysroot, *shlex.split(output("pkg-config", "--libs", "gmp")), "-lm"]
    subprocess.run([cc, "-O2", "-std=c11", "-fno-omit-frame-pointer", sysroot, *cflags,
                    "-c", ROOT / "runtime/mlf_runtime.c", "-o", runtime], check=True)
    inputs = [str(cc), digest(cc), output(cc, "--version"), digest(tool("ld")),
              sdk, output("xcrun", "--show-sdk-version"),
              output("pkg-config", "--modversion", "gmp"), stack, *libs]
    identity = json.dumps(inputs).encode()
    (directory / "driver.json").write_bytes(identity)
    args = [probe, directory, nm, digest(probe), cc, sha(identity), runtime, stack, *libs]
    env = dict(os.environ, MLF_GC_VERIFY="2", MLF_STACKMAP_STATS="1")
    log = directory / "events.log"
    with log.open("w") as stream:
        limited(args, size, cwd=directory, env=env, stdout=stream)
    return verify(directory, nm, runtime, log.read_text(), size, env, digest(probe))


def key_check(row, role, image, mode):
    # Both encodings use a counted frame for text, but numeric widths,
    # environment fields, and the identity of helper objects differ.
    common = ["fixture", image, "checked-v1", "mlf-ncg-darwin-arm64-v1",
              "arm64-apple-macos", "MachO", "mach-o-64-le-mh-object-v1", "le",
              frame("arm64-generic"), "pic", frame("-g")]
    storage = [*common, "v10", "MSM1"]
    work, slot = row[14][0], Path(row[1]).parent.name
    if role == "shared":
        roots = frame(*row[7])
        witness = sha(frame("mlf.helper-producer/v1", frame(*storage)))
        expected = sha(frame("mlf.helpers/v1", witness, roots))
        common[5] = "mach-o"
        common[8] = record("arm64-generic")
        common[10] = record("-g")
        env = record(*common, "v10", "MSM1", "hybrid", mode, 4)
        require(work == sha(record("mlf.wp.helpers/v1", env, record(*row[7]))), row)
    else:
        identity = sha(record("mlf.s7.identity/v1", role, work))
        env = frame(*storage, "SharedHelpers", mode, "M2-k1-4")
        expected = sha(frame("mlf.wp/v1", env, identity, frame(), frame()))
    require(slot == expected and slot != work, (slot, expected, work))


def verify(directory, nm, runtime, log, limit, env, image_hash):
    groups = {label: [] for label in CASES}
    links, caps, rejected, seen, checks = {}, {}, {}, {}, {}
    for line in log.splitlines():
        kind, label, *data = line.split("|")
        if kind == "cap":
            caps[label] = int(data[0])
        elif kind == "check":
            require(label not in checks, label)
            checks[label] = data
        elif kind == "reject":
            require(label not in rejected and len(data) == 1, line)
            rejected[label] = data[0]
        elif kind == "object":
            row = data[:5] + [s.split(",") if s else [] for s in data[5:]]
            require(len(row) == 16 and len(row[14]) == len(row[15]) == 1, row)
            previous = seen.get(row[1])
            if previous and previous[14] == row[14]:
                require(row[0] == "hit" and row[1:] == previous[1:], row)
            else:
                require(row[0] == "new", row)
                if previous:
                    require(label in ("m1", "back") and row[15] != previous[15], row)
                bridge["verify_object"](row[:10], nm)
            seen[row[1]] = row
            groups[label].append(row)
        else:
            require(kind == "link" and label not in links, line)
            links[label] = data
    require(caps == CAPS and set(rejected) == REJECT, (caps, set(rejected) ^ REJECT))
    require(list(links) == list(CASES), links)
    getter = "mlf_g_" + sha(symbol("value", package="T"))
    init = ["mlf_u_" + unit(frame("T", name)) + "_init" for name in "AB"]
    tag = "17=" + sha(record("mlf.s7.ctor/v1", "T.A.F", "Mk"))
    require(init != sorted(init), init)
    for path, row in seen.items():
        require(digest(Path(path).parent / "manifest") == row[15][0], row)
    direct_init = ["mlf_u_" + unit(frame("T", "A"), frame("T", "Z")) + "_init", init[1]]
    long_calls = [direct_init[0], *(f"mlf_u_{i:064d}_init" for i in range(10000, 29998)), init[1]]
    long_hash = sha(frame("entry", frame(*long_calls), False))
    # The 7C frame stores each binder ordinal as a big-endian u32.
    zero = struct.pack(">I", 0)
    alpha = sha(frame("test.alpha/v1", False, frame("forall", "bottom", "arrow", "var", zero, "var", zero)))
    require(checks == {"alpha-equivalent": [alpha], "empty-chunk": ["Z+Spare"],
                       "restricted-hops": ["3"], "long-trace": ["20000", long_hash]}, checks)
    undefined = output(nm, "-u", "-j", directory / "long.o").splitlines()
    require(sorted(n[1:] for n in undefined if n.startswith("_mlf_u_")) == sorted(long_calls), "init refs")
    print("PASS", limit, "init calls", len(long_calls), "alpha", alpha, flush=True)
    results = {}
    for label, (pattern, expected) in CASES.items():
        rows = groups[label]
        actual = "".join("H" if row[0] == "hit" else "N" for row in rows)
        require(actual == pattern, (label, actual))
        mode = {"worker": "M3", "m1": "M1"}.get(label, "M2")
        direct = label in DIRECT
        units = rows[:-1] if direct else rows[:-2]
        glue = rows[-1] if direct else rows[-2]
        trace = direct_init if direct else init[:len(units)]
        if label == "worker":
            called = "mlf_w_" + sha(symbol("", "dictionary", detail="T.K Int", package="T"))
        elif label == "canonical":
            called = "mlf_c_" + sha(symbol("value", package="T"))
        else:
            called = getter
        for i, row in enumerate(units):
            key_check(row, "unit", image_hash, mode)
            require(row[7] == (sorted([called, trace[0]]) if i == 0 else [trace[1]]), row)
            expected_edges = [trace[0][6:70]] if i else []
            require(row[10] == [trace[i]] and row[12] == expected_edges and row[13] == ([] if direct else [tag]), row)
            require(not any(n.startswith("mlf_u_") for n in row[8]), row)
            require(row[11] == ([getter] if i and not direct else []), row)
            require((called in row[8]) == bool(i), row)
        key_check(glue, "glue", image_hash, mode)
        require(glue[10] == ["mlf_entry"] and glue[12] == trace, glue)
        require(sorted(n for n in glue[8] if n.startswith("mlf_u_")) == sorted(trace), glue)
        if direct:
            roots = []
            require(all(not row[5] and not row[6] for row in rows), rows)
        else:
            helpers = rows[-1]
            key_check(helpers, "shared", image_hash, mode)
            require(units[0][6] == ["mlf.curry.step0.2"], units)
            roots = sorted({name for row in rows[:-1] for name in row[5]})
            require(helpers[7] == roots and not helpers[5] and not helpers[6], helpers)
            require(roots == ["mlf.force.deferred"] + (["mlf.unbox.int64"] if label == "extend" else []), roots)
            require(glue[5] == roots[1:], glue)
        status, count, size = links[label]
        require(status == ("retained" if label in ("warm", "hot") else "relinked"), (label, status))
        totals = tuple(sum(int(row[i]) for row in rows) for i in (3, 4))
        image = directory / (label + ".image")
        require(stackmap(image, 3, linked=True) == totals == (int(count), int(size)), label)
        paths = [row[1] for row in rows]
        rsp = shlex.split((directory / (label + ".rsp")).read_text())
        ordered = paths if direct else paths[:-2] + [paths[-1], paths[-2]]
        require(rsp == ordered + [str(runtime)], (label, rsp))
        require((directory / (label + ".out")).read_text() == expected, label)
        image.chmod(0o700)
        replay = limited([image], limit, cwd=directory, env=env, capture_output=True, text=True)
        require(replay.stdout == expected, (label, replay.stdout))
        for stats in ((directory / (label + ".err")).read_text(), replay.stderr):
            fields = {k: int(v) for k, v in re.findall(r"(\w+)=(\d+)", stats)}
            require(fields["active"] == 1 and fields["funcs"] == totals[0]
                    and fields["fallback_tails"] == 0 and fields["mlf_frames"] > 0
                    and fields["major_walks"] >= len(units), stats)
        results[label] = dict(cache=actual, link=status, helpers=roots, msm1=totals, image=digest(image),
                              stack=stack_size(image), stdout=replay.stdout, response=rsp)
        print("PASS", limit, label, actual, status, totals, repr(expected), flush=True)
    require(results["cold"]["image"] == results["warm"]["image"], "warm program changed")
    require(results["back"]["image"] == results["hot"]["image"], "returning warm program changed")
    old, changed, back, hot = [groups[label][-1] for label in ("drop", "m1", "back", "hot")]
    require(old[1] == changed[1] == back[1] == hot[1], "lost shared slot")
    require(old[14] != changed[14] and old[15] != changed[15], "stale helper publication")
    require(old[1:] == back[1:] == hot[1:], "mode round trip")
    before, after = groups["add"][1], groups["edit"][1]
    require(before[1] != after[1] and before[2] != after[2], "unedited consumer")
    print("PASS", len(seen), "objects,", len(rejected), "negative controls", flush=True)
    return dict(rlimit_stack=[limit, limit], lc_main=stack_size(directory / "probe"),
                probe=image_hash, cases=results, caps=caps, checks=checks, rejected=rejected)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-receipt", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    require((platform.system(), platform.machine()) == ("Darwin", "arm64"), "requires Darwin arm64")
    receipt = args.build_receipt.resolve(strict=True)
    directory = args.output.resolve()
    directory.mkdir()
    producer = authenticate_build(receipt, receipt.parent / "bin", ROOT)
    require(producer["optimization"] == "2", "expected an -O2 host snapshot")
    linker = build_probe(directory, receipt, producer)
    runs = [run(directory / str(stack), linker, stack) for stack in (2, 8)]
    authenticate_build(receipt, receipt.parent / "bin", ROOT)
    data = dict(complete=True, build_receipt=digest(receipt), runs=runs)
    (directory / "receipt.json").write_text(json.dumps(data, indent=2) + "\n")
