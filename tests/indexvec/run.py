#!/usr/bin/env python3
"""Exercise typed graph storage on GHC, the MLF checker/interpreter, and compact-GC LLVM."""

import argparse
from pathlib import Path
import re
import shlex
import stat
import struct
import subprocess
import hashlib
import json
import sys

from packages import compare_managers
from crates import check_crates
from interfaces import check_interfaces
from link_fragments import check_diamond
from diagnostics import check_diagnostics

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
EXPECTED = b"0\n2\n7\n7\n66\n0\n1\n3\n9\n64\n2156\n"
WORLD_EXPECTED = b"7\n7\n9\n11\n0\n17\n7\n"

sys.path.insert(0, str(ROOT / "tools/testing"))
sys.path.insert(0, str(ROOT / "tools/shared"))
import build
import events
from artifact_binary_cases import corpus
from artifact_binary_reference import Invalid, Limits, explicit_document, read_document
from test_direct import authenticate_build

DEFAULT_TIMEOUT = 600
HOST_PROBES = (
    "Graphs",
    "PreparedCache",
    "Vector",
    "World",
    "DeclQueryControls",
    "ImportBindings",
    "PreparedImports",
    "FragmentAdmission",
    "DeclCore",
)
PRODUCER_PACKAGES = (*build.PACKAGES, "filepath")
LOCAL_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?([A-Z][A-Za-z0-9_.]*)", re.MULTILINE)

VECTOR_FAILURES = {
    **dict.fromkeys(["read-negative", "read-end", "huge", "get-end", "set-end"], b"IndexVec index out of bounds"),
    **dict.fromkeys(["snapshot-empty", "snapshot-negative"], b"array index out of bounds"),
    "capacity": b"invalid IndexVec length",
}
WORLD_FAILURES = ["read-negative", "write-end", "fixed-read-end", "fixed-write-end"]
COMPILE_NEGATIVES = [
    ("DomainMismatch", b"Package", b"Declaration"),
    ("Escape", b"type variable", b"cannot raise a protected type variable"),
    ("WorldEscape", b"type variable", b"rigid or protected type variable"),
    ("WorldGeneralize", b"type variable", b"type constructor mismatch"),
]


def case_id(identity):
    return "indexvec/" + identity


def inventory(wire_cases):
    return [
        *["packages", "crates", "interfaces", "link-diamond", "diagnostics"],
        *["host/" + name for name in ["graphs", "decl-query", "import-bindings", "prepared-imports", "fragments", "decl-core"]],
        "host/prepared-cache",
        *["prepared-equality/" + lane for lane in ("interpreter", "native-O0", "native-O2")],
        *["runtime-st/" + mode for mode in ["direct", "world-gc", "world-generic"]],
        *["vector/interpreter/" + name for name in ["success", "set-end", "snapshot-empty"]],
        *[f"vector/{backend}/{mode}" for backend in ("ghc", "llvm") for mode in ("success", *VECTOR_FAILURES)],
        "world/interpreter/success",
        *[f"world/{backend}/{mode}" for backend in ("ghc", "llvm") for mode in ("success", *WORLD_FAILURES)],
        *["codec/native/" + case.name for _, case in wire_cases],
        *["codec/limits/" + name for name in ("max-depth", "excess-depth", "max-work", "excess-work")],
        "codec/plan/dense-postorder",
        "codec/interpreter/selected-corpus",
        *[f"rejected/{name}/{backend}" for name, _, _ in COMPILE_NEGATIVES for backend in ("ghc", "mlf")],
    ]


def observe(identity, action, *args, **kwargs):
    identity = case_id(identity)
    events.start(identity)
    try:
        value = action(*args, **kwargs)
    except subprocess.TimeoutExpired as error:
        events.result(identity, "timeout", detail=str(error))
        raise
    except Exception as error:
        events.result(identity, "fail", detail=str(error))
        raise
    events.result(identity, "pass")
    return value


def run(argv, expected=None, failure=None, stdout=None, timeout=DEFAULT_TIMEOUT):
    result = subprocess.run(
        list(map(str, argv)),
        cwd=ROOT,
        stdout=stdout or subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )
    if failure is not None:
        if result.returncode == 0 or failure not in result.stderr:
            raise ValueError(f"{argv}: expected rejection {failure!r}, got {result.stderr[:1000]!r}")
    elif result.returncode or (expected is not None and result.stdout != expected):
        raise ValueError(
            f"{argv}: exit {result.returncode}, stdout={result.stdout!r}, stderr={result.stderr[-1200:]!r}"
        )
    return result.stdout


def sha(path):
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def regular_file(path):
    path = Path(path).absolute()
    if path.resolve(strict=True) != path or not stat.S_ISREG(path.lstat().st_mode):
        raise ValueError(f"real regular input required: {path}")
    return path


def snapshot_objects(old_objects):
    path = Path(old_objects)
    if path.is_symlink():
        raise ValueError(f"unexpected symlink for producer objects: {path}")
    root = path.resolve(strict=True)
    if not root.is_dir():
        raise ValueError(f"producer objects directory missing: {root}")
    entries = {}
    for entry in sorted(root.rglob("*")):
        info = entry.lstat()
        if stat.S_ISLNK(info.st_mode):
            raise ValueError(f"unexpected symlink in producer objects: {entry}")
        if not (stat.S_ISREG(info.st_mode) or stat.S_ISDIR(info.st_mode)):
            raise ValueError(f"unexpected nonregular entry in producer objects: {entry}")
        if stat.S_ISREG(info.st_mode):
            entries[entry.relative_to(root).as_posix()] = sha(entry)
    return entries


def authenticate_producer_objects(old_objects, object_inputs):
    """Verify the producer's read-only object/interface directory in place."""
    if not isinstance(object_inputs, dict) or not object_inputs:
        raise ValueError("producer omitted object/interface inventory")
    for key in object_inputs:
        rel = Path(key)
        if rel.is_absolute() or ".." in rel.parts or len(rel.parts) < 2 or rel.parts[0] != "objects":
            raise ValueError(f"unsafe producer object path: {key}")
    root = Path(old_objects).resolve(strict=True)
    snapshot = snapshot_objects(old_objects)
    actual_keys = {"objects/" + rel for rel in snapshot}
    expected_keys = set(object_inputs)
    if actual_keys != expected_keys:
        raise ValueError("producer object/interface path set differs from receipt")
    link_objects = []
    for rel, digest in snapshot.items():
        if digest != object_inputs["objects/" + rel]:
            raise ValueError(f"producer object changed: {root / rel}")
        if rel.endswith(".o") and rel != "Main.o":
            link_objects.append(root / rel)
    if not link_objects:
        raise ValueError("producer has no authenticated linkable objects")
    return link_objects, snapshot


def verify_readonly_objects(old_objects, expected_snapshot):
    if snapshot_objects(old_objects) != expected_snapshot:
        raise ValueError("producer objects modified during indexvec build")


def producer_ghc_flags(producer):
    optimization = producer.get("optimization")
    if optimization not in ("0", "2"):
        raise ValueError(f"unsupported producer optimization level: {optimization!r}")
    # Compile only the leaf test harness modules at -O0 while linking the
    # authenticated producer's precompiled objects (typically -O2), avoiding
    # multi-minute GHC optimization passes over 5k-line fixture modules.
    flags = [
        "-v0",
        "-w",
        "-package-env", "-",
        "-clear-package-db",
        "-global-package-db",
        "-no-user-package-db",
        "-hide-all-packages",
        "-O0",
        *build.DEMAND_FLAGS,
    ]
    for package in PRODUCER_PACKAGES:
        flags.extend(["-package", package])
    return flags


def prepare_producer(receipt_arg, emlf, out, root=ROOT):
    receipt_path = regular_file(receipt_arg)
    producer_dir = receipt_path.parent
    if out.is_relative_to(producer_dir) or producer_dir.is_relative_to(out):
        raise ValueError("output must be disjoint from the read-only producer")
    expected_emlf = (producer_dir / "bin/emlf").resolve(strict=True)
    if emlf != expected_emlf:
        raise ValueError(f"compiler {emlf} does not match producer {expected_emlf}")
    producer = authenticate_build(receipt_path, producer_dir / "bin", root=root)
    old_objects = producer_dir / "objects"
    link_objects, objects_before = authenticate_producer_objects(old_objects, producer.get("object_inputs"))
    return {
        "ghc": producer["ghc"]["path"],
        "cc": producer["cc"]["path"],
        "old_objects": old_objects,
        "link_objects": link_objects,
        "objects_before": objects_before,
        "ghc_flags": producer_ghc_flags(producer),
    }


def local_probe_modules(entry_name, source_dir=HERE):
    """Return local tests/indexvec module sources in dependency-first order."""
    available = {path.stem: path for path in source_dir.glob("*.hs")}
    if entry_name not in available:
        raise ValueError(f"missing probe source: {source_dir / (entry_name + '.hs')}")
    order = []
    visiting = set()
    visited = set()

    def visit(stem):
        if stem in visited:
            return
        if stem in visiting:
            raise ValueError(f"cyclic local probe import involving {stem}")
        visiting.add(stem)
        text = available[stem].read_text(encoding="utf-8")
        for imported in sorted(set(LOCAL_IMPORT_RE.findall(text))):
            if imported != stem and imported in available:
                visit(imported)
        visiting.remove(stem)
        visited.add(stem)
        order.append(stem)

    visit(entry_name)
    return [available[stem] for stem in order]


def probe_compile_command(producer_context, source, obj_dir):
    stem = Path(source).stem
    return [
        producer_context["ghc"],
        "-c",
        *producer_context["ghc_flags"],
        "-i",
        "-i" + str(producer_context["old_objects"]),
        "-i" + str(obj_dir),
        "-o",
        str(obj_dir / (stem + ".o")),
        "-ohi",
        str(obj_dir / (stem + ".hi")),
        str(source),
    ]


def probe_link_command(producer_context, probe_objects, host_objects, binary):
    return [
        producer_context["ghc"],
        *producer_context["ghc_flags"],
        *[str(path) for path in probe_objects],
        *[str(path) for path in producer_context["link_objects"]],
        *[str(path) for path in host_objects],
        "-o",
        str(binary),
    ]


def rejected_ghc_command(producer_context, source):
    return [
        producer_context["ghc"],
        "-c",
        *producer_context["ghc_flags"],
        "-i",
        "-i" + str(producer_context["old_objects"]),
        "-fno-code",
        str(source),
    ]


def graph_observations(document):
    fields = [len(document.nodes), len(document.roots), *document.roots]
    expanded_sizes = []
    for node, depth in zip(document.nodes, document.depths):
        fields.extend([depth, node.kind])
        expanded = 1
        if node.kind == 3:
            tag, children = node.data
            fields.extend([tag, len(children), *children])
            expanded += sum(expanded_sizes[i] for i in children)
        elif node.kind == 2:
            fields.append(document.symbols[node.data])
        else:
            fields.append(node.data)
        expanded_sizes.append(expanded)

    expanded_nodes = sum(expanded_sizes[i] for i in document.roots)
    work = sum(document.expanded_work[i] for i in document.roots)
    fields.extend([document.raw_size, len(document.nodes), document.edges, len(document.symbols),
                   sum(document.symbol_sizes), max(document.depths, default=0),
                   max(document.symbol_sizes, default=0), expanded_nodes, work - expanded_nodes, work])
    return "".join(f"{field}\n" for field in fields).encode("utf-8")


def check_codec_output(case, result):
    try:
        document = read_document(case.data, 7)
    except Invalid:
        document = None
    if document is not None:
        if not result.startswith(b"OK\n"):
            raise ValueError(f"native wire acceptance differs: {case.name}")
        digest = hashlib.sha256(case.data).hexdigest().encode() + b"\n"
        if not result.endswith(digest):
            raise ValueError(f"native wire did not roundtrip exactly: {case.name}")
        if result != b"OK\n" + graph_observations(document) + digest:
            raise ValueError(f"native wire graph differs from the reference: {case.name}")
    else:
        rejection = re.fullmatch(rb"E ([^\r\n]+)\n", result)
        if rejection is None or not rejection[1].strip():
            raise ValueError(f"native wire expected one rejection line: {case.name}, got {result[:200]!r}")


def prepared_equality(command, modes):
    # The host computes bit identity and numeric equality independently of MLF.
    # Send a whole lane at once so the interpreter loads the module just once.
    nan = 0x7FF8000000000001
    inf = 0x7FF0000000000000
    pairs = [(0, 0), (0, -(1 << 63)), (nan, nan), (nan, nan + 1), (inf, inf)]

    def number(bits):
        return struct.unpack(">d", struct.pack(">q", bits))[0]

    args = []
    expected = []
    for mode in modes:
        for a, b in pairs:
            args.extend([mode, a, b])
            expected.append(f"{int(a == b)}{int(number(a) == number(b))}\n")
    run([*command, *args], expected="".join(expected).encode())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument(
        "--build-receipt",
        type=Path,
        help="authenticated shared-ghc receipt whose read-only objects are reused for host probes",
    )
    parser.add_argument(
        "--reference-manager", type=Path, help="optional pre-change manager for plan and diagnostic comparison"
    )
    parser.add_argument("--reference-compiler", type=Path, help="compatible compiler for cross-crate byte comparison")
    parser.add_argument("--output", type=Path)
    parser.add_argument("--framework-list", action="store_true")
    args = parser.parse_args()
    wire_cases = [(index, case) for index, case in enumerate(corpus())
                  if case.schema == 7 and case.limits == Limits()]
    ids = [case_id(identity) for identity in inventory(wire_cases)]
    if args.framework_list:
        print(json.dumps(ids))
        return
    if args.compiler is None or args.output is None:
        parser.error("--compiler and --output are required")
    events.plan(ids)
    out = args.output.resolve()
    emlf = args.compiler.resolve(strict=True)
    producer_context = None
    if args.build_receipt is not None:
        producer_context = prepare_producer(args.build_receipt, emlf, out)
    out.mkdir(parents=True, exist_ok=False)
    observe("packages", compare_managers, out / "packages", emlf.with_name("mlfpkg"), args.reference_manager)
    observe("crates", check_crates, run, out / "crates", emlf, args.reference_compiler)
    observe("interfaces", check_interfaces, run, out / "interfaces", emlf, args.reference_compiler)
    observe("link-diamond", check_diamond, run, out / "link-diamond", emlf)
    observe("diagnostics", check_diagnostics, out / "diagnostics", emlf, args.reference_compiler)
    flags = shlex.split(
        subprocess.check_output(["pkg-config", "--cflags", "--libs", "gmp"], text=True)
    )
    host = []
    cc_bin = producer_context["cc"] if producer_context is not None else "cc"
    for source in [ROOT / "host/ghc/cbits/host.c", ROOT / "runtime/mlf_process_supervisor.c"]:
        obj = out / (source.stem + ".o")
        run([cc_bin, "-O2", "-Iruntime", "-c", source, "-o", obj])
        host.append(obj)
    ghc = [
        "ghc",
        "-v0",
        "-w",
        "-O0",
        "-ihost/ghc",
        "-ibootstrap",
        "-i" + str(HERE),
        *["-i" + str(d) for d in sorted((ROOT / "libraries").iterdir())],
    ]
    for name in HOST_PROBES:
        obj = out / name
        obj.mkdir()
        if producer_context is not None:
            probe_objects = []
            for module_source in local_probe_modules(name):
                run(probe_compile_command(producer_context, module_source, obj))
                probe_objects.append(obj / (module_source.stem + ".o"))
            run(probe_link_command(producer_context, probe_objects, host, obj / "probe"))
        else:
            test_roots = [HERE, ROOT / "tests/shared", ROOT / "testing"] if name == "Graphs" else []
            run([*ghc, *["-i" + str(root) for root in test_roots], "-odir", obj, "-hidir", obj,
                 HERE / (name + ".hs"), *host, "-o", obj / "probe"])
    if producer_context is not None:
        verify_readonly_objects(producer_context["old_objects"], producer_context["objects_before"])
    observe("host/graphs", run,
        [out / "Graphs/probe"],
        expected=b"1032 ordered SCC and reach comparisons, query DAG and package controls passed\n",
    )

    observe("host/prepared-cache", run, [out / "PreparedCache/probe"], expected=b"prepared cache checks passed\n")
    observe("host/decl-query", run, [out / "DeclQueryControls/probe", out / "decl-query-cache"])
    observe("host/import-bindings", run, [out / "ImportBindings/probe"], expected=b"consumer import ID controls passed\n")
    observe("host/prepared-imports", run, [out / "PreparedImports/probe", out / "crates"],
        expected=b"prepared source and checked crate import controls passed\n")

    observe("host/fragments", run, [out / "FragmentAdmission/probe", out], expected=b"raw and final fragment admission controls passed\n")
    observe("host/decl-core", run, [out / "DeclCore/probe"],
        expected=b"Core declaration slots, lexical shadowing, polymorphic imports and recursion passed\n")

    source = HERE / "Vector.hs"
    mlf = [emlf, "-i", ROOT / "libraries/mlf-foundation"]
    equality = HERE / "PreparedEquality.hs"
    compiler = [*mlf, "-i", ROOT / "libraries/mlf-crates", "-i", ROOT / "libraries/mlf-language-core"]
    observe("prepared-equality/interpreter", prepared_equality,
            [*compiler, "--run", equality, "--"], [0, 6, 13, 15, 17])
    with (out / "equality.ll").open("wb") as ir:
        run([*compiler, "--emit-llvm-gc", equality], stdout=ir)
    for level in ("O0", "O2"):
        binary = out / ("equality-" + level)
        run(["clang", "-" + level, "-Wno-override-module", out / "equality.ll",
             ROOT / "runtime/mlf_runtime.c", *flags, "-lm", "-o", binary])
        observe("prepared-equality/native-" + level, prepared_equality, [binary], range(18))

    with (out / "vector.ll").open("wb") as ir:
        run([*mlf, "--emit-llvm", source], stdout=ir)
    run(
        [
            "clang",
            "-O2",
            "-Wno-override-module",
            out / "vector.ll",
            ROOT / "runtime/mlf_runtime.c",
            *flags,
            "-lm",
            "-o",
            out / "native",
        ]
    )
    run(
        [
            "cc",
            "-O2",
            "-std=c11",
            "-Iruntime",
            HERE.parent / "native/runtime_st.c",
            ROOT / "runtime/mlf_runtime.c",
            *flags,
            "-lm",
            "-o",
            out / "runtime-st",
        ]
    )
    observe("runtime-st/direct", run, [out / "runtime-st"])
    for mode in ("world-gc", "world-generic"):
        observe("runtime-st/" + mode, run, [out / "runtime-st", mode])
    interpreted = [*mlf, "--run", source, "--"]
    observe("vector/interpreter/success", run, [*interpreted, "success"], expected=EXPECTED)
    for mode in ("set-end", "snapshot-empty"):
        observe("vector/interpreter/" + mode, run, [*interpreted, mode], failure=VECTOR_FAILURES[mode])
    for backend, exe in [("ghc", out / "Vector/probe"), ("llvm", out / "native")]:
        observe(f"vector/{backend}/success", run, [exe, "success"], expected=EXPECTED)
        for mode, diagnostic in VECTOR_FAILURES.items():
            observe(f"vector/{backend}/{mode}", run, [exe, mode], failure=diagnostic)
    world = HERE / "World.hs"
    with (out / "world.ll").open("wb") as ir:
        run([*mlf, "--emit-llvm", world], stdout=ir)
    run(["clang", "-O2", "-Wno-override-module", out / "world.ll",
         ROOT / "runtime/mlf_runtime.c", *flags, "-lm", "-o", out / "world-native"])
    observe("world/interpreter/success", run, [*mlf, "--run", world, "--", "success"], expected=WORLD_EXPECTED)
    for backend, exe in [("ghc", out / "World/probe"), ("llvm", out / "world-native")]:
        observe(f"world/{backend}/success", run, [exe, "success"], expected=WORLD_EXPECTED)
        for mode in WORLD_FAILURES:
            observe(f"world/{backend}/{mode}", run, [exe, mode], failure=b"IndexVec index out of bounds")
    # Record these independent rejections before the codec fixture builds.
    # The invalid declarations are still exported and checked even though main is harmless.
    for name, ghc_diagnostic, mlf_diagnostic in COMPILE_NEGATIVES:
        source = HERE / (name + ".hs")
        ghc_check = (
            rejected_ghc_command(producer_context, source)
            if producer_context is not None
            else [*ghc, "-fno-code", source]
        )
        observe(f"rejected/{name}/ghc", run, ghc_check, failure=ghc_diagnostic)
        observe(f"rejected/{name}/mlf", run, [*mlf, "--type", source], failure=mlf_diagnostic)
    if producer_context is not None:
        verify_readonly_objects(producer_context["old_objects"], producer_context["objects_before"])

    # The separate Python reader decides which default-limit wire files are valid.
    codec = HERE / "CodecProbe.hs"
    codec_mlf = [*mlf, "-i", ROOT / "libraries/mlf-crates"]
    with (out / "codec.ll").open("wb") as ir:
        run([*codec_mlf, "--emit-llvm", codec], stdout=ir)
    run(["clang", "-O2", "-Wno-override-module", out / "codec.ll",
         ROOT / "runtime/mlf_runtime.c", *flags, "-lm", "-o", out / "codec-native"])
    observe("codec/plan/dense-postorder", run, [out / "codec-native", "plan"],
            expected=b"16383\n16382\n14\n16383\n8190\n16381\n")
    corpus_dir = out / "codec-corpus"
    corpus_dir.mkdir()
    native_output = {}
    corpus_files = {}
    def native_wire_comparison(case, path):
        result = run([out / "codec-native", "check", path])
        check_codec_output(case, result)
        return result

    for index, case in wire_cases:
        path = corpus_dir / (str(index) + ".bin")
        path.write_bytes(case.data)
        native_output[case.name] = observe("codec/native/" + case.name, native_wire_comparison, case, path)
        corpus_files[case.name] = path
    # Exercise the representable maximum depth and expanded-work boundary
    # without expanding the shared value tree.
    depth_path = corpus_dir / "max-depth.bin"
    count = 65536
    depth_path.write_bytes(explicit_document([], [(0, 0)] +
        [(3, (2, (i - 1,))) for i in range(1, count)], [count - 1]))
    work_path = corpus_dir / "max-work.bin"
    work_path.write_bytes(explicit_document([], [(0, 0)] +
        [(3, (2, (i - 1, i - 1))) for i in range(1, 31)], [30]))
    observe("codec/limits/max-depth", run, [out / "codec-native", "limits", depth_path, "65536", "2147483647"],
        expected=b"OK\n65536\n65535\n65536\n")
    observe("codec/limits/excess-depth", run, [out / "codec-native", "limits", depth_path, "65535", "2147483647"],
        expected=b"E binary graph depth limit exceeded\n")
    observe("codec/limits/max-work", run, [out / "codec-native", "limits", work_path, "65536", "2147483647"],
        expected=b"OK\n31\n30\n31\n")
    observe("codec/limits/excess-work", run, [out / "codec-native", "limits", work_path, "65536", "2147483646"],
        expected=b"E binary expanded-work limit exceeded\n")
    chosen = ["empty", "int-zero", "all-scalars", "structural-sharing", "ordered-distinct-roots",
              "max-node-tag", "crc-mismatch", "root-out-of-range", "child-forward",
              "duplicate-int-node", "duplicate-structural-node", "unused-symbol", "unused-node",
              "root-postorder", "children-postorder", "node-padding-bits", "root-padding-bits"]
    observe("codec/interpreter/selected-corpus", run, [*codec_mlf, "--run", codec, "--", "check", *[corpus_files[name] for name in chosen]],
        expected=b"".join(native_output[name] for name in chosen))
    print("Passed ordered graph, package scheduling, typed index, IO-world, wire corpus, region, interpreter and LLVM controls.")


if __name__ == "__main__":
    main()
