#!/usr/bin/env python3
"""Audit LowIR helper contracts, all runtime declarations and primitive entries."""

import argparse
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[2]
RUNTIME = ROOT / "runtime"
DIRECT = {
    "ADD_INT": "mlf_add_int",
    "SUB_INT": "mlf_sub_int",
    "EQ_INT": "mlf_eq_int",
    "LT_INT": "mlf_lt_int",
    "EQ_STRING": "mlf.eq.string",
    "STRING_LENGTH": "mlf.length.string",
    "STRING_CODE_AT": "mlf.code.string",
    "MLF_COMPARE_STRING": "mlf.compare.string",
    "CONCAT_STRING_LIST": "mlf_concat_string_list",
    "PACK_STRING_FIELDS": "mlf_pack_string_fields",
    "STRING_UTF8_LENGTH": "mlf.length.utf8",
    "ST_RETURN": "mlf.st.return",
    "NEW_ST_ARRAY": "mlf.st.new",
    "READ_ST_ARRAY": "mlf.st.read",
    "WRITE_ST_ARRAY": "mlf.st.write",
    "LENGTH_ST_ARRAY": "mlf.st.length",
    "FREEZE_ST_ARRAY": "mlf.st.freeze",
}
LIBC = {
    "memcmp": ("1,1,6", "5"),
    "memcpy": ("1,1,6", "1"),
    "memmove": ("1,1,6", "1"),
    "memset": ("1,5,6", "1"),
}


def require(ok, detail):
    if not ok:
        raise ValueError(detail)


def representation(declaration):
    # LowIR.typeCode. A slot address (MlfValue **) is raw, whereas the
    # handle stored in it (MlfValue *) is a GC value.
    decl = declaration.strip()
    if decl == "void":
        return ""
    if re.match(r"MlfValue\s*\*(?!\*)", decl):
        return "0"
    if "*" in decl or decl.startswith("MlfCode"):
        return "1"
    return {
        "uint8_t": "3",
        "int": "5",
        "int32_t": "5",
        "uint32_t": "5",
        "size_t": "6",
        "int64_t": "6",
        "uint64_t": "6",
        "double": "7",
    }[decl.split()[0]]


def check_header(functions):
    header = (RUNTIME / "mlf_runtime.h").read_text()
    entries = re.findall(
        r"^(?:_Noreturn )?([^/\n]*?)(mlf_\w+)\((.*?)\);$", header, re.MULTILINE
    )
    expected = dict(LIBC)
    for result, name, arguments in entries:
        params = ",".join(map(representation, arguments.split(",")))
        expected[name] = (params, representation(result))
    require(functions == expected, functions.items() ^ expected.items())


def check_primitives(primitives):
    core = (RUNTIME / "mlf_runtime_core.c").read_text()
    header = (RUNTIME / "mlf_runtime_internal.h").read_text()
    enum = header.split("typedef enum {\n    IO_RETURN")[1].split("} Primitive;")[0]
    names = ["IO_RETURN"] + re.findall(r"\w+", enum)
    require(names.pop() == "PRIMITIVE_COUNT", "missing primitive count sentinel")
    table = core.split("static const size_t primitive_arities[] = {")[1].split("};")[0]
    arities = [int(n) for n in re.findall(r"\d+", table)]
    require(len(names) == len(arities) == len(primitives), "primitive table sizes")
    for index, (name, arity) in enumerate(zip(names, arities)):
        actual, count, _, entry = primitives[index]
        expected = name.replace("_", "").lower().removeprefix("mlf")
        actual = actual.lower().removeprefix("mlf")
        if actual == "ioegeterrorstring":
            actual = "ioerrorstring"
        require(actual == expected, (index, name, actual))
        require(count == arity, (index, name, arity, count))
        target = DIRECT.get(name, f"mlf_prim{arity}" if arity else "mlf_primitive")
        require(entry == target, (name, target, entry))
    for arity in (1, 2, 3):
        body = core.split(f"MlfValue *mlf_prim{arity}(")[1].split("\n}")[0]
        handled = set(re.findall(r"case (\w+):", body))
        required = {name for name, n in zip(names, arities) if n == arity}
        require(handled == required, (arity, handled ^ required))


def run(extra_imports):
    with tempfile.TemporaryDirectory(prefix="mlf-runtime-contracts-") as temp:
        exe = Path(temp) / "contracts"
        cmd = [
            "ghc", "-j1", "-O0", "-v0", "-Wno-deprecations", "-Wno-star-is-type",
            "-outputdir", temp, "-Iruntime", "-ihost/ghc",
            *[f"-i{path}" for path in extra_imports],
            "-ilibraries/mlf-foundation", "-ilibraries/mlf-language-core",
            "-ilibraries/mlf-llvm", "host/ghc/cbits/host.c",
            "runtime/mlf_process_supervisor.c", "tests/ncg-runtime/Contracts.hs",
            "-o", str(exe),
        ]
        subprocess.run(cmd, check=True, cwd=ROOT)
        return subprocess.check_output([exe], cwd=ROOT, text=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("-i", dest="imports", action="append", default=[], type=Path)
    parser.add_argument("--report", type=Path, help="write audited ABI table as TSV")
    args = parser.parse_args()
    table = run(args.imports)
    functions = {}
    primitives = {}
    for line in table.splitlines():
        kind, *fields = line.split("\t")
        if kind == "function":
            name, params, result = fields
            require(name not in functions, name)
            functions[name] = (params, result)
        else:
            require(kind == "primitive", kind)
            code, name, count, strict, entry = fields
            require(int(code) not in primitives, code)
            primitives[int(code)] = (name, int(count), strict, entry)
    check_header(functions)
    check_primitives(primitives)
    if args.report:
        args.report.write_text(table)
    print(f"verified {len(functions)} signatures, {len(primitives)} primitives and all helpers")


if __name__ == "__main__":
    main()
