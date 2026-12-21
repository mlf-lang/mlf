#!/usr/bin/env python3
"""Verify workerTailPadding eliminates mixed-arity mutual tail-call demotions."""
import argparse
import os
from pathlib import Path
import platform
import re
import resource
import shlex
import shutil
import struct
import subprocess
import tempfile


def find_llvm_objdump():
    for name in ("llvm-objdump", "llvm-objdump-21", "llvm-objdump-20", "llvm-objdump-19", "llvm-objdump-18", "llvm-objdump-17"):
        found = shutil.which(name)
        if found and Path(found).is_file():
            return found
    for candidate in (
        "/opt/homebrew/opt/llvm/bin/llvm-objdump",
        "/usr/local/opt/llvm/bin/llvm-objdump",
    ):
        if Path(candidate).is_file():
            return candidate
    for p in sorted(Path("/usr/lib").glob("llvm-*/bin/llvm-objdump"), reverse=True):
        if p.is_file():
            return str(p)
    raise RuntimeError("llvm-objdump not found")


def host_target_args():
    if platform.system() == "Linux":
        arch = platform.machine().lower()
        triple = "x86_64-unknown-linux-gnu" if arch in ("x86_64", "amd64") else "aarch64-unknown-linux-gnu"
        return ["--target", triple]
    return []


FORMAT_SPECS = {
    "macho-arm64": ("arm64", re.compile(r"ARM64_RELOC_BRANCH26\s+([^\s+-]+)")),
    "elf-arm64": ("arm64", re.compile(r"R_AARCH64_(?:CALL26|JUMP26)\s+([^\s+-]+)")),
    "elf-x86_64": ("x86_64", re.compile(r"R_X86_64_(?:PLT32|PC32)\s+([^\s+-]+)")),
    "coff-x86_64": ("x86_64", re.compile(r"IMAGE_REL_AMD64_REL32\s+([^\s+-]+)")),
}


def verify_object_header(obj: Path, fmt: str):
    """Verify object file magic and machine header match the expected target format."""
    data = obj.read_bytes()
    if fmt == "macho-arm64":
        if len(data) < 8 or data[:4] != b"\xcf\xfa\xed\xfe":
            raise ValueError(f"{obj}: expected Mach-O 64-bit magic for {fmt}")
        cputype = struct.unpack_from("<I", data, 4)[0]
        if cputype != 0x0100000C:
            raise ValueError(f"{obj}: expected Mach-O ARM64 cputype 0x0100000c, got {cputype:#x}")
    elif fmt == "elf-arm64":
        if len(data) < 20 or data[:5] != b"\x7fELF\x02":
            raise ValueError(f"{obj}: expected ELF64 magic for {fmt}")
        machine = struct.unpack_from("<H", data, 18)[0]
        if machine != 183:
            raise ValueError(f"{obj}: expected ELF EM_AARCH64 (183), got {machine}")
    elif fmt == "elf-x86_64":
        if len(data) < 20 or data[:5] != b"\x7fELF\x02":
            raise ValueError(f"{obj}: expected ELF64 magic for {fmt}")
        machine = struct.unpack_from("<H", data, 18)[0]
        if machine != 62:
            raise ValueError(f"{obj}: expected ELF EM_X86_64 (62), got {machine}")
    elif fmt == "coff-x86_64":
        if len(data) < 20 or data[:4] in (b"\x7fELF", b"\xcf\xfa\xed\xfe"):
            raise ValueError(f"{obj}: expected COFF64 header for {fmt}, got non-COFF magic {data[:4]!r}")
        machine = struct.unpack_from("<H", data, 0)[0]
        if machine != 0x8664:
            raise ValueError(f"{obj}: expected COFF IMAGE_FILE_MACHINE_AMD64 (0x8664), got {machine:#x}")
    else:
        raise ValueError(f"unsupported object format {fmt!r}")


def parse_call_graph(disasm: str, fmt: str):
    """Return (functions, edges) for relocatable .o/.obj files using format-specific relocations."""
    arch, reloc_re = FORMAT_SPECS[fmt]
    fn_re = re.compile(r"^[0-9a-f]+ <([^>]+)>:$")

    def norm(sym: str) -> str:
        return sym[1:] if fmt == "macho-arm64" and sym.startswith("_") else sym

    funcs = set()
    edges = []  # (caller, callee, is_tail)
    cur = None
    last_kind = None
    for line in disasm.splitlines():
        m = fn_re.match(line)
        if m:
            cur = norm(m.group(1))
            funcs.add(cur)
            last_kind = None
            continue
        if cur is None:
            continue
        rm = reloc_re.search(line)
        if rm:
            if last_kind is not None:
                callee = norm(rm.group(1))
                edges.append((cur, callee, last_kind == "tail"))
                last_kind = None
            continue
        last_kind = None
        if arch == "x86_64":
            if re.search(r"\tcallq?\b", line):
                last_kind = "call"
            elif re.search(r"\tjmp\b", line):
                last_kind = "tail"
        else:
            if re.search(r"\tbl\b", line):
                last_kind = "call"
            elif re.search(r"\bb\t", line) or re.search(r"\bb\s+0x", line):
                last_kind = "tail"
    return funcs, edges


def analyze_worker_sccs(funcs, edges):
    """Return (multi_sccs, padded_sccs, demoted) for ordinary mlf.worker.*(.tail) functions."""
    workers = {
        f for f in funcs
        if f.startswith("mlf.worker.") and not f.endswith((".finish", ".start", ".partial", ".closed", ".layout"))
    }
    adj = {w: set() for w in workers}
    edge_kinds = {}
    for u, v, is_tail in edges:
        if u in workers and v in workers and u != v:
            adj[u].add(v)
            edge_kinds.setdefault((u, v), set()).add(is_tail)

    visited = set()
    order = []
    for start in sorted(workers):
        if start in visited:
            continue
        stack = [(start, False)]
        while stack:
            node, done = stack.pop()
            if done:
                order.append(node)
                continue
            if node in visited:
                continue
            visited.add(node)
            stack.append((node, True))
            for nxt in adj[node]:
                if nxt not in visited:
                    stack.append((nxt, False))
    rev = {w: set() for w in workers}
    for u, vs in adj.items():
        for v in vs:
            rev[v].add(u)
    assigned = {}
    sccs = []
    for start in reversed(order):
        if start in assigned:
            continue
        comp = []
        stack = [start]
        while stack:
            node = stack.pop()
            if node in assigned:
                continue
            assigned[node] = len(sccs)
            comp.append(node)
            for nxt in rev[node]:
                if nxt not in assigned:
                    stack.append(nxt)
        sccs.append(comp)

    multi_sccs = []
    padded_sccs = []
    demoted = []
    for comp in sccs:
        if len(comp) < 2:
            continue
        scomp = sorted(comp)
        multi_sccs.append(scomp)
        if any(m.endswith(".tail") for m in scomp):
            padded_sccs.append(scomp)
        cset = set(comp)
        bad_edges = []
        tail_edges = []
        for u in comp:
            for v in adj[u]:
                if v in cset:
                    kinds = edge_kinds.get((u, v), set())
                    if False in kinds:
                        bad_edges.append((u, v))
                    if True in kinds:
                        tail_edges.append((u, v))
        if bad_edges:
            demoted.append((scomp, bad_edges, tail_edges))
    return multi_sccs, padded_sccs, demoted, adj, edge_kinds


def check_object_cycles(objdump: str, obj: Path, fmt: str):
    verify_object_header(obj, fmt)
    disasm = subprocess.check_output([objdump, "-dr", str(obj)], text=True)
    funcs, edges = parse_call_graph(disasm, fmt)
    tail_syms = sorted(f for f in funcs if f.endswith(".tail"))
    # Main.hs defines exactly 7 narrower workers across 5 mixed-arity SCCs:
    # cycle4 (4<->8), narrow4 (4<->19), alias5 (5<->11), over3 (3<->10),
    # and resume9 + start9 + visitTerm11 (9/9/11<->12).
    if len(tail_syms) != 7:
        raise ValueError(f"{fmt}: expected exactly 7 .tail padded worker symbols, got {len(tail_syms)} ({tail_syms})")
    multi_sccs, padded_sccs, demoted, adj, edge_kinds = analyze_worker_sccs(funcs, edges)
    if demoted:
        raise ValueError(f"{fmt}: found demoted mutual worker cycles: {demoted}")
    scc_shapes = sorted(
        (len(comp), sum(1 for u in comp for v in adj[u] if v in set(comp)))
        for comp in padded_sccs
    )
    # 4 two-node cycles (2 mutual tail edges each) + 1 four-node finalGeometryWalkUsing cycle (6 mutual tail edges:
    # resume9 -> start9/visit12/visitTerm11 and each of those 3 -> resume9).
    expected_shapes = [(2, 2), (2, 2), (2, 2), (2, 2), (4, 6)]
    if scc_shapes != expected_shapes:
        raise ValueError(f"{fmt}: unexpected padded SCC shapes {scc_shapes}, expected {expected_shapes} ({padded_sccs})")
    for comp in padded_sccs:
        cset = set(comp)
        for u in comp:
            for v in adj[u]:
                if v in cset and edge_kinds.get((u, v)) != {True}:
                    raise ValueError(f"{fmt}: non-tail edge inside padded SCC: {u} -> {v} ({edge_kinds.get((u, v))})")
    return len(tail_syms), len(padded_sccs)


def analyze_all_private_sccs(funcs, edges):
    """Analyze multi-node SCCs AND self-edges across mlf.worker.* and mlf.parts.*."""
    workers = {
        f for f in funcs
        if (f.startswith("mlf.worker.") or f.startswith("mlf.parts."))
        and not f.endswith((".finish", ".start", ".partial", ".closed", ".layout"))
    }
    adj = {w: set() for w in workers}
    edge_kinds = {}
    self_edges = {}
    for u, v, is_tail in edges:
        if u in workers and v in workers:
            if u == v:
                self_edges.setdefault(u, set()).add(is_tail)
            else:
                adj[u].add(v)
                edge_kinds.setdefault((u, v), set()).add(is_tail)

    visited = set()
    order = []
    for start in sorted(workers):
        if start in visited:
            continue
        stack = [(start, False)]
        while stack:
            node, done = stack.pop()
            if done:
                order.append(node)
                continue
            if node in visited:
                continue
            visited.add(node)
            stack.append((node, True))
            for nxt in adj[node]:
                if nxt not in visited:
                    stack.append((nxt, False))
    rev = {w: set() for w in workers}
    for u, vs in adj.items():
        for v in vs:
            rev[v].add(u)
    assigned = {}
    sccs = []
    for start in reversed(order):
        if start in assigned:
            continue
        comp = []
        stack = [start]
        while stack:
            node = stack.pop()
            if node in assigned:
                continue
            assigned[node] = len(sccs)
            comp.append(node)
            for nxt in rev[node]:
                if nxt not in assigned:
                    stack.append(nxt)
        if len(comp) >= 2:
            sccs.append(sorted(comp))

    demoted = []
    for comp in sccs:
        cset = set(comp)
        bad = [(u, v) for u in comp for v in adj[u] if v in cset and False in edge_kinds.get((u, v), set())]
        if bad:
            demoted.append((comp, bad))
    return sccs, self_edges, demoted, adj, edge_kinds


def collect_self_loops(disasm: str, fmt: str):
    """Find functions whose self-recursion lowered to an in-function backward jump (b/jmp) without relocation."""
    arch, _ = FORMAT_SPECS[fmt]
    fn_re = re.compile(r"^([0-9a-f]+) <([^>]+)>:$")
    insn_re = re.compile(r"^\s*([0-9a-f]+):")
    target_re = re.compile(r"\b(?:b|jmp)\s+0x([0-9a-f]+)\s+<([^>+]+)(?:\+0x([0-9a-f]+))?>")

    def norm(sym: str) -> str:
        return sym[1:] if fmt == "macho-arm64" and sym.startswith("_") else sym

    loops = set()
    cur = None
    for line in disasm.splitlines():
        m = fn_re.match(line)
        if m:
            cur = norm(m.group(2))
            continue
        if cur is None:
            continue
        im = insn_re.match(line)
        if not im:
            continue
        pc = int(im.group(1), 16)
        tm = target_re.search(line)
        if tm:
            dst = int(tm.group(1), 16)
            dst_sym = norm(tm.group(2))
            if dst_sym == cur and dst < pc:
                loops.add(cur)
    return loops


def check_mixed_abi_cycles(objdump: str, obj: Path, fmt: str):
    verify_object_header(obj, fmt)
    disasm = subprocess.check_output([objdump, "-dr", str(obj)], text=True)
    funcs, edges = parse_call_graph(disasm, fmt)
    sccs, self_edges, demoted, adj, edge_kinds = analyze_all_private_sccs(funcs, edges)
    if demoted:
        raise ValueError(f"{fmt} MixedABI: demoted mutual private SCCs: {demoted}")
    # MixedABI.hs object-level machine check (each single-host run emits host + cross-ISA Linux + Win64,
    # i.e. 3 targets per host, covering all 4 ABIs combined across Darwin arm64 and Linux x86_64 hosts;
    # single-run 4-ABI LowIR and machine-edge coverage is verified in NativePrepare Test 9):
    # asserts symbol-category SCC & self-tail lower bounds with zero demoted edges:
    #   - >=2 mlf.parts.* mutual SCCs (prodA5<->prodB11, sumA5<->sumB11)
    #   - >=2 padded .ww.tail mutual SCCs with >=1 dual-padded (.ww.tail <-> .ww.tail) SCC
    #     (gp7fp1<->gp2fp9 cross-class (7,1)<->(2,9), plus boxed-Double rdStrictA3<->rdStrictB9)
    #   - >=1 unpadded .ww mutual SCC (nopad40<->nopad04, max(g+f) <= 4)
    #   - >=3 self-recursive mlf.parts.*/.ww tail/loop workers with zero bl/callq self-calls.
    # Direct named-worker [LF64] RetDouble return signatures are verified in NativePrepare Test 9;
    # 2 MiB-stack 100k execution runs on the host-linked binary below.
    parts_sccs = [c for c in sccs if all(m.startswith("mlf.parts.") for m in c)]
    ww_tail_sccs = [c for c in sccs if any(m.endswith(".ww.tail") for m in c)]
    both_ww_tail_sccs = [c for c in ww_tail_sccs if all(m.endswith(".ww.tail") for m in c)]
    unpadded_ww_sccs = [
        c for c in sccs
        if any(m.endswith(".ww") for m in c) and not any(m.endswith(".tail") for m in c)
    ]
    if (
        len(parts_sccs) < 2
        or len(ww_tail_sccs) < 2
        or len(both_ww_tail_sccs) < 1
        or len(unpadded_ww_sccs) < 1
        or len(sccs) < 5
    ):
        raise ValueError(
            f"{fmt} MixedABI: unexpected SCC breakdown parts={parts_sccs} "
            f"ww_tail={ww_tail_sccs} both_ww_tail={both_ww_tail_sccs} "
            f"unpadded_ww={unpadded_ww_sccs} all={sccs}"
        )
    for comp in sccs:
        cset = set(comp)
        for u in comp:
            for v in adj[u]:
                if v in cset and edge_kinds.get((u, v)) != {True}:
                    raise ValueError(f"{fmt} MixedABI: non-tail edge in mutual SCC: {u} -> {v}")
    # Self-recursive mlf.parts.* / .ww workers must lower to tail-jumps or in-function backward loops, NEVER bl/callq.
    def is_unboxed_private(sym: str) -> bool:
        return sym.startswith("mlf.parts.") or sym.endswith(".ww") or sym.endswith(".ww.tail")

    in_fn_loops = {f for f in collect_self_loops(disasm, fmt) if is_unboxed_private(f)}
    reloc_tail_self = {u for u, ks in self_edges.items() if is_unboxed_private(u) and ks == {True}}
    tail_self = sorted(in_fn_loops | reloc_tail_self)
    bad_self = [(u, ks) for u, ks in self_edges.items() if is_unboxed_private(u) and False in ks]
    if bad_self or len(tail_self) < 3:
        raise ValueError(f"{fmt} MixedABI: self-tail check failed tail_self={tail_self} bad_self={bad_self}")
    return (len(parts_sccs), len(ww_tail_sccs), len(unpadded_ww_sccs), len(tail_self))


def mixed_abi_oracle(n: int):
    """Independent deterministic Python reference oracle for MixedABI.hs."""
    def i64(x: int) -> int:
        return ((x + (1 << 63)) & ((1 << 64) - 1)) - (1 << 63)

    def dbits(x: float) -> str:
        return str(struct.unpack("<q", struct.pack("<d", x))[0])

    # 1. gp7fp1(n, 1..6, 0.5) <-> gp2fp9
    cur_n, g1, g2, g3, g4, g5, g6, f1 = n, 1, 2, 3, 4, 5, 6, 0.5
    while True:
        f1a = f1 + 0.0
        if cur_n <= 0:
            r1 = f1a + float(i64(g1 + i64(g2 + i64(g3 + i64(g4 + i64(g5 + g6))))))
            break
        s = i64(g1 + i64(g2 + i64(g3 + i64(g4 + i64(g5 + g6)))))
        cur_n -= 1
        fs = (((f1a + (f1a + 1.0)) + ((f1a + 2.0) + (f1a + 3.0))) +
              (((f1a + 4.0) + (f1a + 5.0)) + (((f1a + 6.0) + (f1a + 7.0)) + (f1a + 8.0))))
        if cur_n <= 0:
            r1 = float(s) + fs
            break
        cur_n -= 1
        f1 = fs - (f1a * 8.0)
        g1, g2, g3, g4, g5, g6 = s, i64(s + 1), i64(s + 2), i64(s + 3), i64(s + 4), i64(s + 5)

    # 2. nopad40(min(n, 4), 1, 2, 3) <-> nopad04
    m2, a2, b2, c2 = min(n, 4), 1, 2, 3
    while True:
        if m2 <= 0:
            r2 = float(i64(a2 + i64(b2 + c2)))
            break
        dn, d1, d2, d3 = float(m2 - 1), float(a2), float(b2), float(c2)
        ds = d1 + (d2 + d3)
        if not (0.5 < dn):
            r2 = ds
            break
        m2, a2, b2, c2 = (1 if 1.5 < dn else 0), 1, 2, 3

    # 3. prodA5(n, 1, 2, 3, 4) <-> prodB11
    m3, a3, b3, c3, d3 = n, 1, 2, 3, 4
    while True:
        if m3 <= 0:
            r3 = i64(i64(a3 + b3) + i64(c3 + d3))
            break
        s3 = i64(a3 + b3)
        m3 -= 1
        e3, f3, g3p, h3, i3, j3 = 1, 2, 3, 4, 5, s3
        if m3 <= 0:
            x3 = i64(a3 + i64(b3 + i64(c3 + i64(d3 + e3))))
            y3 = i64(f3 + i64(g3p + i64(h3 + i64(i3 + j3))))
            r3 = i64(x3 + y3)
            break
        m3 -= 1
        a3, b3, c3, d3 = i64(a3 + 1), i64(b3 + e3), i64(c3 + i64(g3p - f3)), i64(d3 + i64(h3 + i64(j3 - i3)))

    # 4. sumA5(n, 1, 2, 3, 4) <-> sumB11
    m4, a4, b4, c4, d4 = n, 1, 2, 3, 4
    while True:
        if m4 <= 0:
            r4 = i64(a4 + b4) if a4 < 0 else i64(c4 + d4)
            break
        s4 = i64(a4 + b4)
        m4 -= 1
        e4, f4, g4p, h4, i4, j4 = 1, 2, 3, 4, 5, s4
        if m4 <= 0:
            r4 = i64(a4 + i64(b4 + e4)) if a4 < 0 else i64(f4 + i64(g4p + i64(h4 + i64(i4 + j4))))
            break
        m4 -= 1
        a4, b4, c4, d4 = i64(a4 + 1), i64(b4 + e4), i64(c4 + i64(g4p - f4)), i64(d4 + i64(h4 + i64(j4 - i4)))

    # 5. selfLoop(n, 0.0, PairD 1.0 2.0)
    r5 = (0.5 * n) + ((1.0 + 0.25 * n) + (2.0 - 0.25 * n))
    # 6. mkPairD(min(n, 10), 1.5)
    x6 = 1.5 + 0.25 * min(n, 10)
    r6 = x6 + (x6 + 1.0)
    # 7. rdStrictSelf(n, 0.5)
    r7 = 0.5 + 0.25 * n
    # 8. rdStrictA3(n, 1.0, 7) <-> rdStrictB9
    k8, rem8 = divmod(n, 2)
    acc8 = 1.0 + 0.75 * k8 + (0.5 if rem8 else 0.0)
    r8 = acc8 + (float(7 + 1 + 2 + 3 + 4 + 5 + 6) if rem8 else float(7))
    return [dbits(r1), dbits(r2), str(r3), str(r4), dbits(r5), dbits(r6), dbits(r7), dbits(r8)]


def run_with_2mib_stack(cmd, cwd, env):
    def set_stack():
        limit = 2 * 1024 * 1024
        soft, hard = resource.getrlimit(resource.RLIMIT_STACK)
        if hard != resource.RLIM_INFINITY and hard < limit:
            limit = hard
        resource.setrlimit(resource.RLIMIT_STACK, (limit, hard))

    return subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, timeout=60, preexec_fn=set_stack)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("emlf")
    parser.add_argument("runtime")
    args = parser.parse_args()

    emlf = str(Path(args.emlf).resolve())
    runtime = str(Path(args.runtime).resolve())
    source = Path(__file__).resolve().with_name("Main.hs")
    objdump = find_llvm_objdump()
    is_linux = platform.system() == "Linux"
    host_arch = "x86_64" if platform.machine().lower() in ("x86_64", "amd64") else "arm64"
    host_fmt = "elf-x86_64" if (is_linux and host_arch == "x86_64") else ("elf-arm64" if is_linux else "macho-arm64")
    target_args = host_target_args()

    clang = shutil.which("clang") or "/usr/bin/clang"
    cflags = shlex.split(subprocess.check_output(["pkg-config", "--cflags", "gmp"], text=True))
    libs = shlex.split(subprocess.check_output(["pkg-config", "--libs", "gmp"], text=True))
    extra_libs = ["-lm"] if is_linux else []

    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        host_obj = work / "tail_pad_host.o"
        x64_obj = work / "tail_pad_x64.o"
        arm64_obj = work / "tail_pad_arm64.o"
        win64_obj = work / "tail_pad_win64.obj"
        program = work / "tail_pad"

        # Emit host object and verify header + format-specific relocations + exact 7 .tail / 5 SCCs / 0 demoted
        subprocess.run(
            [emlf, "--no-prelude", "--emit-object", *target_args, "--object", host_obj, source],
            cwd=work, check=True,
        )
        host_tails = check_object_cycles(objdump, host_obj, host_fmt)

        # Cross-emit Linux x86_64 (on arm64 hosts) or Linux arm64 (on x86_64 hosts)
        if host_arch != "x86_64":
            subprocess.run(
                [emlf, "--no-prelude", "--emit-object", "--target", "x86_64-unknown-linux-gnu", "--object", x64_obj, source],
                cwd=work, check=True,
            )
            x64_tails = check_object_cycles(objdump, x64_obj, "elf-x86_64")
            arm64_tails = host_tails
            elf_x64_for_neg = x64_obj
        else:
            x64_tails = host_tails
            subprocess.run(
                [emlf, "--no-prelude", "--emit-object", "--target", "aarch64-unknown-linux-gnu", "--object", arm64_obj, source],
                cwd=work, check=True,
            )
            arm64_tails = check_object_cycles(objdump, arm64_obj, "elf-arm64")
            elf_x64_for_neg = host_obj

        # Cross-emit Windows x86_64 COFF64 and verify COFF64 header + IMAGE_REL_AMD64_REL32 + 7 .tail / 5 SCCs
        subprocess.run(
            [emlf, "--no-prelude", "--emit-object", "--target", "x86_64-pc-windows-gnu", "--object", win64_obj, source],
            cwd=work, check=True,
        )
        win64_tails = check_object_cycles(objdump, win64_obj, "coff-x86_64")

        # Negative format checks: independently verify (1) header magic/machine rejection AND
        # (2) format-specific relocation parser rejects cross-format edges.
        for bad_obj, bad_fmt in ((elf_x64_for_neg, "coff-x86_64"), (win64_obj, "elf-x86_64")):
            try:
                verify_object_header(bad_obj, bad_fmt)
            except ValueError:
                pass
            else:
                raise AssertionError(f"verify_object_header failed to reject {bad_obj} as {bad_fmt}")
            bad_disasm = subprocess.check_output([objdump, "-dr", str(bad_obj)], text=True)
            _, bad_edges = parse_call_graph(bad_disasm, bad_fmt)
            if bad_edges:
                raise AssertionError(f"relocation parser accepted cross-format edges for {bad_obj} as {bad_fmt}: {bad_edges[:5]}")

        # Link and execute under 2 MiB C stack + MLF_GC_VERIFY=2
        subprocess.run([clang, *cflags, host_obj, runtime, *libs, *extra_libs, "-o", program], cwd=work, check=True)

        # Verify against interpreter for small n
        for small_n in (0, 1, 7, 25):
            ref = subprocess.run([emlf, "--no-prelude", "--run", source, "--", str(small_n)],
                                 cwd=work, capture_output=True, timeout=60)
            if ref.returncode != 0:
                raise ValueError((small_n, "interpreter", ref.returncode, ref.stderr))
            out = run_with_2mib_stack([program, str(small_n)], work, dict(os.environ, MLF_GC_VERIFY="2"))
            if out.returncode != 0 or out.stdout != ref.stdout or out.stderr:
                raise ValueError((small_n, "native", out.returncode, out.stdout, ref.stdout, out.stderr))

        # 100,000-iteration stress test under 2 MiB C stack across explicit nursery on/off modes
        expected_100k = None
        clean_base_env = {
            k: v
            for k, v in os.environ.items()
            if k not in ("MLF_NURSERY", "MLF_NURSERY_MB", "MLF_NURSERY_KB", "MLF_NURSERY_DISABLE")
        }
        for extra_env in (
            {"MLF_GC_VERIFY": "2", "MLF_NURSERY": "1", "MLF_NURSERY_MB": "1"},
            {"MLF_GC_VERIFY": "2", "MLF_NURSERY": "0"},
        ):
            env = dict(clean_base_env, **extra_env)
            out = run_with_2mib_stack([program, "100000"], work, env)
            if out.returncode != 0 or out.stderr:
                raise ValueError(("100000", extra_env, out.returncode, out.stdout, out.stderr))
            lines = out.stdout.decode().splitlines()
            if len(lines) != 8:
                raise ValueError(("expected 8 output lines", lines))
            # Independent analytical checks for k = 50,000 mutual pairs:
            # alias5/alias11 -> k^2 + 4k + 10 = 2500200010; over3/over10 -> 28k + 102 = 1400102.
            if lines[3] != "2500200010" or lines[7] != "1400102":
                raise ValueError(("analytical 100k value mismatch", lines[3], lines[7]))
            # r1 == r5 == r6 (direct, escaping closure, partial remaining=1), r2 == r7 (direct, partial remaining>1)
            if not (lines[0] == lines[4] == lines[5] and lines[1] == lines[6]):
                raise ValueError(("entry parity mismatch", lines))
            if expected_100k is None:
                expected_100k = lines
            elif lines != expected_100k:
                raise ValueError(("nursery parity mismatch", lines, expected_100k))

        # Verify MixedABI.hs (4-ABI interleaved GP/FP (7,1)<->(2,9), (4,0)<->(0,4) no-pad,
        # mutual CPR RetProd/RetSum SCCs, self-recursive WW+CPR, and Double-in-PairD fallback)
        mixed_src = Path(__file__).resolve().with_name("MixedABI.hs")
        mixed_host_obj = work / "mixed_host.o"
        mixed_x64_obj = work / "mixed_x64.o"
        mixed_arm64_obj = work / "mixed_arm64.o"
        mixed_win64_obj = work / "mixed_win64.obj"
        mixed_prog = work / "mixed_abi"
        subprocess.run(
            [emlf, "--no-prelude", "--emit-object", *target_args, "--object", mixed_host_obj, mixed_src],
            cwd=work, check=True,
        )
        mixed_host_res = check_mixed_abi_cycles(objdump, mixed_host_obj, host_fmt)
        if host_arch != "x86_64":
            subprocess.run(
                [emlf, "--no-prelude", "--emit-object", "--target", "x86_64-unknown-linux-gnu", "--object", mixed_x64_obj, mixed_src],
                cwd=work, check=True,
            )
            mixed_x64_res = check_mixed_abi_cycles(objdump, mixed_x64_obj, "elf-x86_64")
            mixed_arm64_res = mixed_host_res
        else:
            mixed_x64_res = mixed_host_res
            subprocess.run(
                [emlf, "--no-prelude", "--emit-object", "--target", "aarch64-unknown-linux-gnu", "--object", mixed_arm64_obj, mixed_src],
                cwd=work, check=True,
            )
            mixed_arm64_res = check_mixed_abi_cycles(objdump, mixed_arm64_obj, "elf-arm64")
        subprocess.run(
            [emlf, "--no-prelude", "--emit-object", "--target", "x86_64-pc-windows-gnu", "--object", mixed_win64_obj, mixed_src],
            cwd=work, check=True,
        )
        mixed_win64_res = check_mixed_abi_cycles(objdump, mixed_win64_obj, "coff-x86_64")
        subprocess.run([clang, *cflags, mixed_host_obj, runtime, *libs, *extra_libs, "-o", mixed_prog], cwd=work, check=True)
        for small_n in (0, 1, 7, 25):
            ref = subprocess.run([emlf, "--no-prelude", "--run", mixed_src, "--", str(small_n)],
                                 cwd=work, capture_output=True, timeout=60)
            if ref.returncode != 0:
                raise ValueError(("MixedABI", small_n, "interpreter", ref.returncode, ref.stderr))
            out = run_with_2mib_stack([mixed_prog, str(small_n)], work, dict(os.environ, MLF_GC_VERIFY="2"))
            if out.returncode != 0 or out.stdout != ref.stdout or out.stderr:
                raise ValueError(("MixedABI", small_n, "native", out.returncode, out.stdout, ref.stdout, out.stderr))
        mixed_100k_expected = mixed_abi_oracle(100000)
        for extra_env in (
            {"MLF_GC_VERIFY": "2", "MLF_NURSERY": "1", "MLF_NURSERY_MB": "1"},
            {"MLF_GC_VERIFY": "2", "MLF_NURSERY": "0"},
        ):
            env = dict(clean_base_env, **extra_env)
            out = run_with_2mib_stack([mixed_prog, "100000"], work, env)
            if out.returncode != 0 or out.stderr:
                raise ValueError(("MixedABI 100k", extra_env, out.returncode, out.stdout, out.stderr))
            lines = out.stdout.decode().splitlines()
            if lines != mixed_100k_expected:
                raise ValueError(("MixedABI 100k oracle mismatch", extra_env, lines, mixed_100k_expected))

        print(
            f"PASS ncg-tail-padding arm64_tails={arm64_tails} x64_tails={x64_tails} "
            f"win64_tails={win64_tails} 100k_lines={expected_100k} "
            f"mixed_abi=(arm64={mixed_arm64_res}, x64={mixed_x64_res}, win64={mixed_win64_res})"
        )


if __name__ == "__main__":
    main()
