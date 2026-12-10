"""Count direct allocation-helper calls in the generated LLVM of a single-threaded native MLF program.

Pass the units from its original link in a fixed order. Recompile the instrumented
copies with the original Clang options, link the extra site_counters.c object, and
set MLF67_ALLOC_SHAPES to a new file for one checked run. Compare that run's output
with the original executable. Instrumented timings are excluded from speed ratios.
"""
import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path
import re

MAX_SITES = 262144
OWNER = re.compile(r"(?:mlf\.(?:(?:st\.)?(?:worker|result)|multi|curry|code)\.\d+(?:\.|$)|mlf_(?:crate|export)_|mlf_entry$|main$)")
FAMILY = (r"construct\.(?:1|2|wide)|allocate\.thunk(?:\.fill\.\d+)?|"
          r"allocate\.closure|thunk\.inline|application\.inline|"
          r"closure\.(?:inline|multi\.inline|capture\.\d+|chain)")
CALL = re.compile(r"\bcall [^@\n]*@mlf\.(" + FAMILY + r")\(([^)\n]*)\)")
ENTRY = re.compile(r"^define [^@\n]*@([^ (]+)")
UNIT = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]{0,127}")
COUNTER = '''#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <inttypes.h>
static uint64_t counts[262144];
void mlf67_note_site(uint64_t i){if(i>=262144)abort(); ++counts[i];}
__attribute__((destructor)) static void done(void){
 const char *out=getenv("MLF67_ALLOC_SHAPES"); if(!out)return;
 FILE *f=fopen(out,"wx"); if(!f)abort();
 for(unsigned i=0;i<262144;i++) if(counts[i])fprintf(f,"%u %"PRIu64"\\n",i,counts[i]);
 if(fclose(f))abort();
}'''


def sha(data):
    return hashlib.sha256(data).hexdigest()


def valid(condition, message):
    if not condition:
        raise ValueError(message)


def instrument(unit, source, first):
    """Return the LLVM and its static sites. Line numbers refer to the original unit."""
    valid(isinstance(unit, str) and UNIT.fullmatch(unit), "invalid unit name")
    valid(type(first) is int and 0 <= first <= MAX_SITES, "invalid first site")
    valid("@mlf67_note_" not in source, "unit already has diagnostic counters")
    owner = None
    rows, out = [], []
    for line_number, line in enumerate(source.splitlines(keepends=True), 1):
        if line.startswith("define "):
            decl = ENTRY.match(line)
            owner = decl[1] if decl and OWNER.match(decl[1]) else None
        elif line.startswith("}"):
            owner = None
        elif owner:
            code = line.partition(";")[0]
            if "call ptr @mlf." in code or "call fastcc ptr @mlf." in code:
                matches = CALL.findall(code)
                if matches:
                    valid(len(matches) == 1, "multiple helper calls on one line")
                    family, args = matches[0]
                    if family.startswith("construct."):
                        target = re.match(r"i64 (\d+)(?:, i64 (\d+))?", args)
                    else:
                        target = re.match(r"ptr @([^\s,]+)", args)
                    operand = target[1] if target else None
                    arity = target[2] if family == "construct.wide" and target else None
                    site = first + len(rows)
                    valid(site < MAX_SITES, "too many sites for the counter")
                    rows.append([owner, line_number, family, operand, arity])
                    out.append(f"  call void @mlf67_note_site(i64 {site})\n")
        out.append(line)
    return "".join(out) + "\ndeclare void @mlf67_note_site(i64)\n", rows


def validate_map(doc):
    valid(isinstance(doc, dict) and doc.get("format") == 1 and isinstance(doc.get("units"), list), "invalid map")
    places, seen = [], set()
    for u in doc["units"]:
        valid(isinstance(u, dict), "invalid unit")
        name = u.get("name")
        valid(isinstance(name, str) and UNIT.fullmatch(name) and name not in seen, "duplicate or invalid unit")
        seen.add(name)
        valid(all(isinstance(u.get(k), str) and re.fullmatch("[0-9a-f]{64}", u[k])
                  for k in ("source_sha256", "instrumented_sha256")), "invalid LLVM digest")
        valid(type(u.get("first")) is int and u["first"] == len(places), "non-contiguous unit")
        valid(isinstance(u.get("sites"), list), "invalid sites")
        previous = 0
        for row in u["sites"]:
            valid(isinstance(row, list) and len(row) == 5, "invalid site")
            owner, line, family, operand, arity = row
            valid(isinstance(owner, str) and re.fullmatch(r"[A-Za-z0-9_.$-]+", owner) and OWNER.match(owner)
                  and type(line) is int and line > previous, "invalid location")
            valid(isinstance(family, str) and re.fullmatch(FAMILY, family), "unknown allocation helper")
            valid(operand is None or isinstance(operand, str), "invalid helper operand")
            valid(arity is None or family == "construct.wide" and isinstance(arity, str)
                  and re.fullmatch(r"[0-9]+", arity), "invalid constructor arity")
            previous = line
            places.append([name, *row])
            valid(len(places) <= MAX_SITES, "too many sites")
    valid(bool(seen), "empty unit list")
    return places


def summarize(doc, counts):
    places = validate_map(doc)
    rows, totals = [], Counter()
    previous = -1
    for line in counts.splitlines():
        match = re.fullmatch(r"([0-9]+) ([0-9]+)", line)
        valid(bool(match), "invalid counter row")
        i, n = int(match[1]), int(match[2])
        valid(previous < i < len(places) and 0 < n < (1 << 64), "invalid counter value or order")
        previous = i
        totals[places[i][3]] += n
        rows.append([i, n, *places[i]])
    return {"static_sites": len(places), "executed_sites": len(rows), "direct_calls": sum(totals.values()),
            "by_helper": dict(sorted(totals.items())),
            "columns": ["site", "calls", "unit", "llvm_function", "original_line", "helper", "operand", "arity"],
            "sites": rows}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="action", required=True)
    ins = commands.add_parser("instrument")
    ins.add_argument("directory", type=Path, help="new directory for the copies, counter and site map")
    ins.add_argument("units", nargs="+", help="UNIT=LLVM_FILE, in original link order")
    summary = commands.add_parser("summarize")
    summary.add_argument("site_map", type=Path)
    summary.add_argument("counts", type=Path)
    summary.add_argument("output", type=Path, help="new JSON report")
    args = parser.parse_args()
    if args.action == "summarize":
        raw_map, raw_counts = args.site_map.read_bytes(), args.counts.read_bytes()
        result = summarize(json.loads(raw_map), raw_counts.decode("ascii"))
        result.update(map_sha256=sha(raw_map), counts_sha256=sha(raw_counts))
        with args.output.open("x", encoding="utf-8", newline="\n") as f:
            json.dump(result, f, separators=(",", ":"))
            f.write("\n")
        return
    inputs = {}
    for item in args.units:
        name, separator, path = item.partition("=")
        valid(separator and UNIT.fullmatch(name) and name not in inputs and path, "invalid or duplicate UNIT=FILE")
        inputs[name] = Path(path)
        valid(inputs[name].is_file(), "missing input file")
    args.directory.mkdir()
    units, first = [], 0
    for name, path in inputs.items():
        raw = path.read_bytes()
        emitted, sites = instrument(name, raw.decode("utf-8"), first)
        buf = emitted.encode("utf-8")
        (args.directory / (name + ".ll")).write_bytes(buf)
        units.append({"name": name, "first": first, "source_sha256": sha(raw),
                      "instrumented_sha256": sha(buf), "sites": sites})
        first += len(sites)
    (args.directory / "site_counters.c").write_bytes(COUNTER.encode("ascii"))
    (args.directory / "sites.json").write_bytes((json.dumps({"format": 1, "units": units}, separators=(",", ":")) + "\n").encode())


if __name__ == "__main__":
    main()
