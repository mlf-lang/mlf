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

        print(
            f"PASS ncg-tail-padding arm64_tails={arm64_tails} x64_tails={x64_tails} "
            f"win64_tails={win64_tails} 100k_lines={expected_100k}"
        )


if __name__ == "__main__":
    main()
