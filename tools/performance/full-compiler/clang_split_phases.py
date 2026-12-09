"""Replay retained split LLVM jobs with a Clang time trace and verify their object files."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

KEY = re.compile(r"([0-9a-f]{64})(?:\.work-[A-Za-z0-9_.-]+)?")
HEADER = re.compile(rb"^define\b[^@\n]*@([-.$A-Za-z_0-9]+)\(")
FLAGS = ["-O2", "-Wno-override-module", "-c"]


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def retained(path, original_root, cache):
    relative = Path(path).relative_to(original_root)
    if len(relative.parts) != 2 or not (match := KEY.fullmatch(relative.parts[0])):
        raise ValueError(f"unexpected split cache path {relative}")
    root = cache.resolve(strict=True)
    for key in dict.fromkeys([relative.parts[0], match[1]]):
        result = root / key / relative.name
        if result.is_file() and result.resolve(strict=True).is_relative_to(root):
            return result
    raise ValueError(f"missing retained split input {relative}")


def jobs(report, cache, selected):
    if not report.get("complete"):
        raise ValueError("a complete package build report is required")
    original = Path(report["cache_directory"])
    found = {}
    for row in report["commands"]:
        args = row["argv"]
        if "-c" not in args or not any(a.endswith(".ll") for a in args):
            continue
        unit = row["job_id"]
        if selected and unit not in selected:
            continue
        if (len(args) != 7 or args[1:4] != FLAGS or args[5] != "-o"
                or not args[4].endswith(".ll") or not args[6].endswith(".o")
                or row.get("exit_code") != 0):
            raise ValueError(f"unsupported LLVM compilation command for {unit}")
        if unit in found:
            raise ValueError(f"multiple LLVM compilation commands for {unit}")
        found[unit] = (retained(args[4], original, cache),
                       retained(args[6], original, cache))
    if not found or selected.difference(found):
        raise ValueError("requested LLVM jobs are absent from the report")
    return found


def definitions(path):
    result = {}
    name = None
    with path.open("rb") as stream:
        for line in stream:
            if name is None:
                if not line.startswith(b"define "):
                    continue
                match = HEADER.match(line)
                if not match or match[1] in result:
                    raise ValueError("unrecognized or duplicate LLVM function definition")
                name = match[1]
                size = 0
            size += len(line)
            if line.startswith(b"}"):
                result[name] = size
                name = None
    if name is not None or not result:
        raise ValueError("incomplete LLVM function definitions")
    return result


def totals(trace):
    events = json.loads(trace.read_bytes())["traceEvents"]
    out = {e["name"][6:]: {"us": e["dur"], "count": e["args"]["count"]}
           for e in events if e.get("ph") == "X"
           and e.get("name", "").startswith("Total ") and "count" in e.get("args", {})}
    if not {"ExecuteCompiler", "Backend"}.issubset(out):
        raise ValueError("Clang trace has no compiler or backend total")
    return out


def replay(ir, original_object, clang, opt, scratch):
    with tempfile.TemporaryDirectory(dir=scratch) as folder:
        work = Path(folder)
        obj = work / "replayed.o"
        trace = work / "timing.json"
        subprocess.run([clang, *FLAGS, ir, "-o", obj, "-ftime-trace=" + str(trace)], check=True)
        expected = digest(original_object)
        if digest(obj) != expected:
            raise ValueError(f"Clang did not reproduce {original_object.name} from {ir.name}")
        result = {"ir_sha256": digest(ir), "ir_bytes": ir.stat().st_size,
                  "object_sha256": expected, "clang_totals": totals(trace)}
        if opt:
            after = work / "after.ll"
            subprocess.run([opt, "-S", "-passes=globaldce", ir, "-o", after], check=True)
            before = definitions(ir)
            kept = definitions(after)
            if kept.keys() - before.keys():
                raise ValueError("unexpected new definition after GlobalDCE")
            gone = before.keys() - kept.keys()
            result["globaldce"] = {"functions": len(before), "removed": len(gone),
                                   "removed_original_bytes": sum(before[n] for n in gone)}
        return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", type=Path, required=True)
    parser.add_argument("--cache", type=Path, required=True)
    parser.add_argument("--clang", type=Path, required=True)
    parser.add_argument("--opt", type=Path, help="also count functions removed by LLVM GlobalDCE")
    parser.add_argument("--job", action="append", default=[], help="select a package report job ID, repeatable")
    parser.add_argument("--scratch", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.output.exists():
        parser.error("choose a new receipt path")
    clang = args.clang.resolve(strict=True)
    opt = args.opt.resolve(strict=True) if args.opt else None
    cpus = sorted(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else None
    entries = jobs(json.loads(args.report.read_bytes()), args.cache, set(args.job))
    result = {"format": 1, "report_sha256": digest(args.report), "clang_sha256": digest(clang),
              "opt_sha256": digest(opt) if opt else None, "cpu_affinity": cpus, "flags": FLAGS, "jobs": {}}
    for name, (ir, obj) in entries.items():
        result["jobs"][name] = replay(ir, obj, clang, opt, args.scratch)
        print(f"verified {name}", flush=True)
    with args.output.open("x", encoding="utf-8") as stream:
        stream.write(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()
