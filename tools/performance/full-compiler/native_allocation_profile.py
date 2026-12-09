"""Add diagnostic counters to a copy of the LLVM for a native split producer.

Compile the copies with their recorded Clang arguments. Link them with the
original runtime and native_allocation_counters.c. Set MLF67_ALLOC_SHAPES to
a fresh filename for one single-threaded compiler action. Compare that action's
interface, object, query report and query payloads with the unmodified binary.
The counters measure allocation requests and calls. Instrumented timings and
heap occupancy are outside the scope of this probe.
"""
import argparse
from pathlib import Path
import re

FAMILIES = ("closure.inline", "closure.multi.inline", "thunk.inline",
            "application.inline", "allocate.closure", "allocate.thunk", "closure.chain")
CONSTRUCTOR = "define private ptr @mlf.allocate.constructor(i64 %identity, i64 %count, i64 %size) {\nentry:\n"


def instrument(source):
    """Return rewritten LLVM, the constructor probe flag and the helper names."""
    if "@mlf67_note_" in source:
        raise ValueError("allocation probe already present")
    head = "define private ptr @mlf.allocate.constructor("
    n = source.count(CONSTRUCTOR)
    if n != source.count(head) or n > 1:
        raise ValueError("unrecognized constructor allocator")
    source = source.replace(CONSTRUCTOR, CONSTRUCTOR +
                            "  call void @mlf67_note_constructor(i64 %identity, i64 %count, i64 %size)\n")
    found = []
    for i, name in enumerate(FAMILIES):
        pattern = (r"(?m)^(define private ptr @mlf\." + re.escape(name) +
                   r"\(([^\n]*)\)[^\n]*\{\nentry:\n)")
        width = "%count" if name in ("allocate.closure", "allocate.thunk") else (
            "%width" if name == "closure.chain" else "0")

        def probe(match):
            if width.startswith("%") and not re.search(r"\bi64 " + width + r"(?=[,) ]|$)", match[2]):
                raise ValueError("missing width in " + name)
            return match[1] + f"  call void @mlf67_note_alloc(i64 {i}, i64 {width})\n"

        expected = source.count("define private ptr @mlf." + name + "(")
        source, count = re.subn(pattern, probe, source)
        if count != expected or count > 1:
            raise ValueError("unrecognized allocation helper " + name)
        if count:
            found.append(name)
    declarations = "\ndeclare void @mlf67_note_constructor(i64, i64, i64)\ndeclare void @mlf67_note_alloc(i64, i64)\n"
    return source + declarations, bool(n), found


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("input", type=Path)
    p.add_argument("output", type=Path)
    args = p.parse_args()
    emitted, constructor, helpers = instrument(args.input.read_text(encoding="utf-8"))
    with args.output.open("x", encoding="utf-8", newline="\n") as f:
        f.write(emitted)
    print("constructor", int(constructor), "helpers", *helpers)


if __name__ == "__main__":
    main()
