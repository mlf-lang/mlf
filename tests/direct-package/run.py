#!/usr/bin/env python3
"""Exercise direct package compilation through the actual compiler, manager and build runner."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import tomllib

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'tools/shared'))
import manifest_toml


ROOT = Path(__file__).resolve().parents[2]
DIRECT = "mlf-ncg"
LIBRARY = "helper/0.1.0/library"
ROOT_ID = "example/0.1.0/target-demo"


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def same_path(left, right):
    return Path(left).resolve() == Path(right).resolve()


def check_object(path, fmt=None):
    data = path.read_bytes()
    if fmt is None:
        sys_name = platform.system()
        if sys_name == "Linux":
            arch = platform.machine().lower()
            fmt = "elf64-x86_64" if arch in ("x86_64", "amd64") else "elf64-arm64"
        elif sys_name == "Windows":
            fmt = "coff64-x86_64"
        else:
            fmt = "macho"
    if fmt == "coff64-x86_64":
        require(len(data) >= 20, f"truncated COFF64 object in {path}")
        machine, nsecs = struct.unpack_from("<HH", data, 0)
        opt_sz = struct.unpack_from("<H", data, 16)[0]
        require(machine == 0x8664 and nsecs > 0 and opt_sz == 0, f"wrong COFF64 target or type in {path}")
        return
    if fmt in ("elf64-arm64", "elf64-x86_64"):
        expected_machine = 62 if fmt == "elf64-x86_64" else 183
        require(len(data) >= 64, f"truncated ELF64 object in {path}")
        require(data[:7] == b"\x7fELF\x02\x01\x01", f"wrong ELF64 ident in {path}")
        e_type, e_machine, e_version = struct.unpack_from("<HHI", data, 16)
        require((e_type, e_machine, e_version) == (1, expected_machine, 1), f"wrong ELF64 target or type in {path}")
        return
    require(len(data) >= 32, f"truncated Mach-O object in {path}")
    magic, cpu, _, kind = struct.unpack_from("<4I", data, 0)
    require((magic, cpu, kind) == (0xfeedfacf, 0x100000c, 1), f"wrong target or object type in {path}")


def object_defined_symbols(data):
    """Return [(name, is_local, is_code)] for defined symbols in ELF64, Mach-O64, or COFF64."""
    def cstr(buf, off):
        end = buf.find(b"\0", off)
        return (buf[off:] if end < 0 else buf[off:end]).decode("utf-8", errors="replace")

    if data[:4] == b"\x7fELF":
        e_shoff = struct.unpack_from("<Q", data, 40)[0]
        e_shentsize, e_shnum = struct.unpack_from("<HH", data, 58)
        if e_shnum == 0:
            e_shnum = struct.unpack_from("<Q", data, e_shoff + 32)[0]
        sections = []
        for i in range(e_shnum):
            p = e_shoff + i * e_shentsize
            sh_type = struct.unpack_from("<I", data, p + 4)[0]
            sh_flags = struct.unpack_from("<Q", data, p + 8)[0]
            sh_offset, sh_size = struct.unpack_from("<QQ", data, p + 24)
            sh_link = struct.unpack_from("<I", data, p + 40)[0]
            sh_entsize = struct.unpack_from("<Q", data, p + 56)[0]
            sections.append((sh_type, sh_flags, sh_offset, sh_size, sh_link, sh_entsize))
        exec_secs = {i for i, sec in enumerate(sections) if i > 0 and (sec[1] & 0x4) != 0}
        out = []
        for sh_type, _, sh_offset, sh_size, sh_link, sh_entsize in sections:
            if sh_type != 2 or sh_entsize == 0:
                continue
            str_off = sections[sh_link][2]
            for off in range(sh_offset, sh_offset + sh_size, sh_entsize):
                st_name, st_info, _, st_shndx = struct.unpack_from("<IBBH", data, off)
                if st_shndx == 0 or st_shndx >= 0xff00:
                    continue
                out.append((cstr(data, str_off + st_name), (st_info >> 4) == 0, st_shndx in exec_secs))
        return out

    if data[:4] == b"\xcf\xfa\xed\xfe":
        ncmds = struct.unpack_from("<I", data, 16)[0]
        off = 32
        sec_idx = 0
        exec_secs = set()
        symtab = None
        for _ in range(ncmds):
            cmd, cmdsize = struct.unpack_from("<II", data, off)
            if cmd == 0x19:
                nsects = struct.unpack_from("<I", data, off + 64)[0]
                for i in range(nsects):
                    sec_idx += 1
                    s = off + 72 + i * 80
                    sectname = data[s : s + 16].rstrip(b"\0")
                    flags = struct.unpack_from("<I", data, s + 64)[0]
                    if sectname == b"__text" or (flags & 0x80000000) != 0:
                        exec_secs.add(sec_idx)
            elif cmd == 0x2:
                symtab = struct.unpack_from("<IIII", data, off + 8)
            off += cmdsize
        out = []
        if symtab is not None:
            symoff, nsyms, stroff, _ = symtab
            for i in range(nsyms):
                n_strx, n_type, n_sect = struct.unpack_from("<IBB", data, symoff + i * 16)
                if (n_type & 0xe0) != 0 or (n_type & 0x0e) != 0x0e:
                    continue
                out.append((cstr(data, stroff + n_strx), (n_type & 0x01) == 0, n_sect in exec_secs))
        return out

    machine, nsecs = struct.unpack_from("<HH", data, 0)
    require(machine == 0x8664, f"unsupported object format magic={data[:4]!r}")
    sym_off, nsyms = struct.unpack_from("<II", data, 8)
    opt_sz = struct.unpack_from("<H", data, 16)[0]
    exec_secs = set()
    for i in range(nsecs):
        chars = struct.unpack_from("<I", data, 20 + opt_sz + i * 40 + 36)[0]
        if (chars & 0x20000020) != 0:
            exec_secs.add(i + 1)
    str_off = sym_off + nsyms * 18
    out = []
    i = 0
    while i < nsyms:
        p = sym_off + i * 18
        zero, name_off = struct.unpack_from("<II", data, p)
        name = cstr(data, str_off + name_off) if zero == 0 else data[p : p + 8].rstrip(b"\0").decode("utf-8", errors="replace")
        sec_num, _, sclass, naux = struct.unpack_from("<hHBB", data, p + 12)
        if sec_num > 0:
            out.append((name, sclass == 3, sec_num in exec_secs))
        i += 1 + naux
    return out


def mutate_coff64_machine(valid_coff, machine):
    buf = bytearray(valid_coff)
    struct.pack_into("<H", buf, 0, machine)
    return bytes(buf)


def mutate_coff64_section_chars(valid_coff, section_index, or_mask):
    buf = bytearray(valid_coff)
    p = 20 + section_index * 40 + 36
    chars = struct.unpack_from("<I", buf, p)[0]
    struct.pack_into("<I", buf, p, chars | or_mask)
    return bytes(buf)


def mutate_coff64_zero_sym_nonzero_ptr(valid_coff):
    buf = bytearray(valid_coff)
    struct.pack_into("<II", buf, 8, 20, 0)
    return bytes(buf)


def mutate_coff64_first_reloc_va(valid_coff, delta_from_exact_end):
    """Mutate the first relocation VA in section 0 (.text) to
    `(rawSize - 4) + delta_from_exact_end`:
      delta == 0 -> 4-byte REL32 ends at exact section end (valid);
      delta == 1 -> 4-byte REL32 extends 1 byte past section end (invalid)."""
    buf = bytearray(valid_coff)
    sec0_name = bytes(buf[20:28])
    raw_size, _raw_off, rel_off, _ln, nrel, _nln, chars = struct.unpack_from("<IIIIHHI", buf, 20 + 16)
    require(sec0_name == b".text\0\0\0", f"expected section 0 to be .text, got {sec0_name!r}")
    require((chars & 0x01000000) == 0, "expected non-overflow .text relocation table in COFF64 fixture")
    require(raw_size >= 4 and nrel > 0 and rel_off > 0, "expected non-empty .text relocations in COFF64 fixture")
    rel_type = struct.unpack_from("<H", buf, rel_off + 8)[0]
    require(rel_type == 4, f"expected first .text relocation to be IMAGE_REL_AMD64_REL32 (4), got {rel_type}")
    struct.pack_into("<I", buf, rel_off, (raw_size - 4) + delta_from_exact_end)
    return bytes(buf)


def mutate_macho_cpu(valid_macho, cpu):
    buf = bytearray(valid_macho)
    struct.pack_into("<I", buf, 4, cpu)
    return bytes(buf)


def mutate_elf64_machine(valid_elf, machine):
    buf = bytearray(valid_elf)
    struct.pack_into("<H", buf, 18, machine)
    return bytes(buf)


def mutate_elf64_shstrndx(valid_elf, shstrndx):
    buf = bytearray(valid_elf)
    struct.pack_into("<H", buf, 62, shstrndx)
    return bytes(buf)


def mutate_elf64_section_field(valid_elf, target_sh_type, field_offset, new_value):
    buf = bytearray(valid_elf)
    e_shoff = struct.unpack_from("<Q", buf, 40)[0]
    e_shentsize, e_shnum = struct.unpack_from("<HH", buf, 58)
    for i in range(e_shnum):
        p = e_shoff + i * e_shentsize
        sh_type = struct.unpack_from("<I", buf, p + 4)[0]
        if sh_type == target_sh_type:
            struct.pack_into("<I", buf, p + field_offset, new_value)
            return bytes(buf)
    raise AssertionError(f"section type {target_sh_type} not found in ELF64 fixture")


def manifest(directory, name, **fields):
    directory.mkdir()
    path = directory / "mlf.toml"
    manifest_toml.write(path, dict(format=1, name=name, version="0.1.0", **fields))
    return path


def exercise_module_checks(run, emlf, manager, clang, work, env):
    root, store, cache = work / "modules", work / "store", work / "module-cache"
    store.mkdir(mode=0o700)
    env = dict(env, MLF_CHECKED_STORE=store.resolve().as_posix(), MLF_INCREMENTAL="1")
    spec = manifest(root, "checks", **{
        "source-syntax": "haskell2010", "cpp-defines": {"VALUE": "10"},
        "library": {"modules": {m: m + ".hs" for m in ("One", "Two", "Free")}},
        "executables": {"demo": {"main": "Main.hs"}},
    })
    (root / "One.hs").write_text("module One (x) where\nimport Two (y)\nx :: Int\nx = y + 1\n")
    two = root / "Two.hs"
    two.write_text("{-# LANGUAGE CPP #-}\nmodule Two (y) where\nimport One (x)\ny :: Int\ny = VALUE\n")
    (root / "Free.hs").write_text("module Free (z) where\nz :: Int\nz = 99\n")
    (root / "Main.hs").write_text("module Main where\nimport One\nimport Free\nmain = printInt (x + z)\n")
    cli = [manager, "--compiler", emlf, "--manifest", spec, "--runtime", env["MLF_RUNTIME"], "--clang", clang]
    plan = work / "module-plan.json"
    planned = [emlf, "build", "--check-modules", "--plan", plan]

    def check(label, schedule=None, *flags):
        directory = work / ("check-" + label)
        paths = ["--cache-dir", cache, "--build-dir", directory]
        if schedule:
            plan.write_bytes(run(*cli, "plan", env_override=env))
            command = [*planned, "--schedule", schedule, *paths]
        else:
            command = [*cli, *paths, "check"]
        stdout = run(*command, *flags, "--target", "demo", env_override=env)
        report = directory / "build-report.json"
        expected = report.resolve().as_posix().encode("utf-8")
        require(stdout in (expected + b"\n", expected + b"\r\n"), (command, stdout))
        result = json.loads(report.read_bytes())
        rows = result["module_checks"]
        require(result["complete"] and len(rows) == 2, rows)
        for row in rows:
            path = Path(row["artifact"])
            require(row["objects_verified"], row)
            require((path / "unit.queries").exists() == row["incremental"], row)
            if row["status"] == "compiled":
                require(row["report"]["format"] == "MLF-MODULE-REPORT-1", row)
                require(json.loads((path / "unit.queries").read_bytes()) == row["report"], row)
            else:
                require("report" not in row, row)
        return rows

    cold = check("cold")
    require(all(r["report"]["reason"] == "no-exact-generation" for r in cold), cold)
    hot = check("hot")
    require(all(r["status"] == "outer-hit" for r in hot), hot)

    # A matching file inventory alone cannot prove the single-module report.
    artifact = Path(cold[1]["artifact"])
    path, pin, stamp = (artifact / f for f in ("unit.queries", "unit.pin", "artifact.json"))
    ci, request, old_report = pin.read_bytes().splitlines()
    require(old_report == sha(path).encode("ascii"), old_report)

    def replay_report(label, report):
        path.write_bytes(json.dumps(report).encode("utf-8") + b"\n")
        pin.write_bytes(b"\n".join([ci, request, sha(path).encode("ascii"), b""]))
        meta = json.loads(stamp.read_bytes())
        meta["files"].update({p.name: sha(p) for p in (pin, path)})
        stamp.write_bytes(json.dumps(meta).encode("utf-8") + b"\n")
        return check(label)

    repaired = replay_report("repair", dict(cold[1]["report"], reason="partial"))
    require(repaired[0]["status"] == "outer-hit" and repaired[1]["report"]["reason"] == "exact", repaired)

    # Test the consumer independently of the compiler's route selection.
    # Use the checked object's group count and recompute every report pin.
    total = cold[1]["report"]["work"]["accepted"]
    require(total > 0, cold)
    empty = dict(inference_calls=0, accepted=0, reused=0, rejected_trials=0)
    whole = dict(repaired[1]["report"], reason="resealed", interface_file="written", object_file="written")
    reused = dict(empty, reused=total)
    trial = dict(reused, inference_calls=1, rejected_trials=1)
    replay = dict(whole, repinned=True, work=trial, discarded=empty)
    for label, report in [("header", whole), ("groups", dict(replay, work=reused)), ("trial", replay)]:
        rows = replay_report(label, report)
        require(all(r["status"] == "outer-hit" for r in rows), rows)

    for label, change in [
        ("unbound", dict(repinned=False)),
        ("incomplete", dict(work=dict(trial, reused=total - 1))),
        ("accepted", dict(work=dict(trial, accepted=1, reused=total - 1, rejected_trials=0))),
        ("missing-call", dict(work=dict(trial, inference_calls=0))),
        ("discarded", dict(discarded=trial)),
        ("exact-work", dict(reason="exact", interface_file="retained", object_file="retained")),
    ]:
        rows = replay_report(label, dict(replay, **change))
        require(rows[0]["status"] == "outer-hit" and rows[1]["report"]["reason"] == "exact", rows)

    # Invalid UTF-8 with an unchanged stamp is a miss, even on a plain check.
    for damaged in (path, pin):
        damaged.write_bytes(damaged.read_bytes()[:-1] + b"\xff")
        rows = check("repair-" + damaged.name)
        require([r["status"] for r in rows] == ["outer-hit", "compiled"], rows)
        require(sha(damaged) == json.loads(stamp.read_bytes())["files"][damaged.name], rows)
        rows = check("reuse-" + damaged.name)
        require(all(r["status"] == "outer-hit" for r in rows), rows)

    # The manager is part of the outer key. Changing it moves the library
    # interface, so the executable cannot reuse the old provider path.
    switched = check("switch", "split")
    require(switched[0]["artifact"] != repaired[0]["artifact"], switched)
    require([r["report"]["reason"] for r in switched] == ["exact", "no-exact-generation"], switched)
    # Force the compiler to read its generations across fresh build dirs.
    for row in switched:
        shutil.rmtree(row["artifact"])
    again = check("inner", "fused")
    require(all(r["report"]["reason"] == "exact" for r in again), again)
    two.write_text(two.read_text().replace("= VALUE", "= 1 + VALUE"))
    run(*planned, "--build-dir", work / "check-stale", "--cache-dir", cache,
        env_override=env, error=b"stale package snapshot")
    lib, target = check("edit", "fused")
    actions = {m["module"]: m["action"] for m in lib["report"]["modules"]}
    require(lib["report"]["reason"] == "partial" and
            actions == {"One": "check", "Two": "check", "Free": "reuse"}, lib)
    require(target["report"]["reason"] == "no-exact-generation", target)

    def generations():
        return {p: sha(p) for p in store.rglob("*") if p.is_file()}

    before = generations()
    off = check("off", "split", "--no-incremental")
    require(before and generations() == before and all(r["status"] == "disabled" for r in off), off)


def exercise_cross_manifest_module_checks(run, emlf, manager, clang, work, env):
    root = work / "cross-manifest-checks"
    root.mkdir(parents=True, exist_ok=True)
    base_dir = root / "shared-base"
    consumer_dir = root / "consumer"
    cache = root / "shared-cache"
    cache_rev = root / "shared-cache-rev"

    def write_base_manifest(syntax="haskell2010", base_val="10"):
        base_dir.mkdir(parents=True, exist_ok=True)
        path = base_dir / "mlf.toml"
        doc = {
            "format": 1,
            "name": "shared-base",
            "version": "0.1.0",
            "source-syntax": syntax,
            "cpp-defines": {"BASE_VAL": base_val},
            "library": {"modules": {"BaseOne": "BaseOne.hs", "BaseTwo": "BaseTwo.emlf"}},
        }
        manifest_toml.write(path, doc)
        return path

    base_spec = write_base_manifest()
    base_one = base_dir / "BaseOne.hs"
    base_two = base_dir / "BaseTwo.emlf"
    base_one.write_text("{-# LANGUAGE CPP #-}\nmodule BaseOne (baseVal) where\nbaseVal :: Int\nbaseVal = BASE_VAL\n")
    orig_base_two = "module BaseTwo (baseTwo) where\nimport BaseOne (baseVal)\nbaseTwo :: Int\nbaseTwo = baseVal + 5\n"
    base_two.write_text(orig_base_two)

    consumer_spec = manifest(
        consumer_dir,
        "consumer",
        dependencies={"shared-base": {"path": "../shared-base"}},
        library={"modules": {"UseBase": "UseBase.emlf"}},
        executables={"demo": {"main": "Main.emlf"}},
    )
    (consumer_dir / "UseBase.emlf").write_text("module UseBase (useIt) where\nimport BaseTwo (baseTwo)\nuseIt :: Int\nuseIt = baseTwo + 1\n")
    (consumer_dir / "Main.emlf").write_text("module Main where\nimport UseBase (useIt)\nmain = printInt useIt\n")

    store = root / "checked-store"
    store.mkdir(mode=0o700)
    managed_env = dict(env, MLF_CHECKED_STORE=store.resolve().as_posix(), MLF_INCREMENTAL="1")
    plain_env = dict(env)
    plain_env.pop("MLF_CHECKED_STORE", None)

    def run_check(label, spec, cache_dir, target=None, comp=None, cc=None, managed=True):
        bdir = root / ("check-" + label)
        cmd = [
            manager,
            "--compiler",
            comp or emlf,
            "--manifest",
            spec,
            "--runtime",
            env["MLF_RUNTIME"],
            "--clang",
            cc or clang,
            "--cache-dir",
            cache_dir,
            "--build-dir",
            bdir,
            "check",
        ]
        if target:
            cmd.extend(["--target", target])
        run(*cmd, env_override=managed_env if managed else plain_env)
        rep = json.loads((bdir / "build-report.json").read_bytes())
        require(rep["complete"], (label, rep))
        return rep

    def crate_row(rep, crate_id):
        matches = [r for r in rep["module_checks"] if r["crate"] == crate_id]
        require(len(matches) == 1, (crate_id, rep["module_checks"]))
        return matches[0]

    def scope_of(row):
        stamp = json.loads((Path(row["artifact"]) / "artifact.json").read_bytes())
        return stamp["inputs"]["module_request"]["scope"]

    base_id = "shared-base/0.1.0/library"

    # 1. Forward reuse: check shared-base standalone, then check consumer depending on shared-base.
    rep_base = run_check("fwd-base", base_spec, cache)
    row_base = crate_row(rep_base, base_id)
    require(row_base["status"] == "compiled" and row_base["report"]["reason"] == "no-exact-generation", row_base)
    base_art = Path(row_base["artifact"])
    base_scope = scope_of(row_base)
    ci_sha = sha(base_art / "unit.mlfci")
    co_sha = sha(base_art / "unit.mlfco")

    rep_cons = run_check("fwd-consumer", consumer_spec, cache, target="demo")
    row_cons_base = crate_row(rep_cons, base_id)
    require(row_cons_base["status"] == "outer-hit" and "report" not in row_cons_base, row_cons_base)
    require(same_path(row_cons_base["artifact"], base_art), (row_cons_base, base_art))
    require(sha(Path(row_cons_base["artifact"]) / "unit.mlfci") == ci_sha, row_cons_base)
    require(sha(Path(row_cons_base["artifact"]) / "unit.mlfco") == co_sha, row_cons_base)
    # Only consumer library + consumer target should invoke checked-modules; shared-base must not re-run emlf.
    emit_cmds = [c for c in rep_cons["commands"] if "checked-modules" in c.get("argv", [])]
    require(len(emit_cmds) == 2, emit_cmds)
    require(all(base_scope not in " ".join(c.get("argv", [])) for c in emit_cmds), (base_scope, emit_cmds))

    # 2. Reverse reuse (plain default mode without MLF_CHECKED_STORE): check consumer first, then shared-base standalone.
    rep_rev_cons = run_check("rev-consumer", consumer_spec, cache_rev, target="demo", managed=False)
    row_rev_base = crate_row(rep_rev_cons, base_id)
    require(row_rev_base["status"] == "compiled" and row_rev_base["report"]["reason"] == "unmanaged", row_rev_base)
    rev_art = Path(row_rev_base["artifact"])
    rev_ci, rev_co = sha(rev_art / "unit.mlfci"), sha(rev_art / "unit.mlfco")

    rep_rev_only = run_check("rev-base", base_spec, cache_rev, managed=False)
    row_rev_only = crate_row(rep_rev_only, base_id)
    require(row_rev_only["status"] == "outer-hit" and "report" not in row_rev_only, row_rev_only)
    require(same_path(row_rev_only["artifact"], rev_art), (row_rev_only, rev_art))
    require(sha(Path(row_rev_only["artifact"]) / "unit.mlfci") == rev_ci, row_rev_only)
    require(sha(Path(row_rev_only["artifact"]) / "unit.mlfco") == rev_co, row_rev_only)
    require(not [c for c in rep_rev_only["commands"] if "checked-modules" in c.get("argv", [])], rep_rev_only)

    # 3. Symlink path alias converges canonically; distinct directory copy isolates cleanly.
    if os.name == "posix":
        alias_link = root / "alias-base"
        alias_link.symlink_to(base_dir)
        alias_cons_dir = root / "alias-consumer"
        alias_cons_spec = manifest(
            alias_cons_dir,
            "alias-consumer",
            dependencies={"shared-base": {"path": "../alias-base"}},
            library={"modules": {"UseAlias": "UseAlias.emlf"}},
        )
        (alias_cons_dir / "UseAlias.emlf").write_text("module UseAlias (u) where\nimport BaseTwo (baseTwo)\nu :: Int\nu = baseTwo\n")
        rep_alias = run_check("alias-consumer", alias_cons_spec, cache)
        row_alias = crate_row(rep_alias, base_id)
        require(row_alias["status"] == "outer-hit" and same_path(row_alias["artifact"], base_art), row_alias)

    copy_base_dir = root / "copy-base"
    shutil.copytree(base_dir, copy_base_dir)
    copy_cons_dir = root / "copy-consumer"
    copy_cons_spec = manifest(
        copy_cons_dir,
        "copy-consumer",
        dependencies={"shared-base": {"path": "../copy-base"}},
        library={"modules": {"UseCopy": "UseCopy.emlf"}},
    )
    (copy_cons_dir / "UseCopy.emlf").write_text("module UseCopy (u) where\nimport BaseTwo (baseTwo)\nu :: Int\nu = baseTwo\n")
    rep_copy = run_check("copy-consumer", copy_cons_spec, cache)
    row_copy = crate_row(rep_copy, base_id)
    require(row_copy["status"] == "compiled" and not same_path(row_copy["artifact"], base_art), row_copy)
    require(scope_of(row_copy) != base_scope, (scope_of(row_copy), base_scope))

    # 4. Negative invalidations: source edit, macro change, profile change, compiler change, clang change, tamper.
    # 4a. Source edit -> incremental miss on shared-base.
    base_two.write_text(orig_base_two.replace("+ 5", "+ 6"))
    rep_src = run_check("neg-source", consumer_spec, cache, target="demo")
    row_src = crate_row(rep_src, base_id)
    require(row_src["status"] == "compiled" and row_src["report"]["reason"] == "partial", row_src)
    actions = {m["module"]: m["action"] for m in row_src["report"]["modules"]}
    require(actions == {"BaseOne": "reuse", "BaseTwo": "check"}, actions)
    require(not same_path(row_src["artifact"], base_art), row_src)
    base_two.write_text(orig_base_two)

    # 4b. Macro change (cpp-defines) -> different scope & outer miss.
    write_base_manifest(syntax="haskell2010", base_val="20")
    rep_macro = run_check("neg-macro", consumer_spec, cache, target="demo")
    row_macro = crate_row(rep_macro, base_id)
    require(row_macro["status"] == "compiled" and scope_of(row_macro) != base_scope, row_macro)
    require(not same_path(row_macro["artifact"], base_art), row_macro)

    # 4c. Source profile change (haskell2010 -> mlf-haskell-v1) -> different scope & outer miss.
    write_base_manifest(syntax="mlf-haskell-v1", base_val="10")
    rep_prof = run_check("neg-profile", consumer_spec, cache, target="demo")
    row_prof = crate_row(rep_prof, base_id)
    require(row_prof["status"] == "compiled" and scope_of(row_prof) != base_scope, row_prof)
    require(not same_path(row_prof["artifact"], base_art), row_prof)
    write_base_manifest(syntax="haskell2010", base_val="10")

    # 4d. Restoring original manifest hits original base_art again.
    rep_restore = run_check("neg-restore", consumer_spec, cache, target="demo")
    row_restore = crate_row(rep_restore, base_id)
    require(row_restore["status"] == "outer-hit" and same_path(row_restore["artifact"], base_art), row_restore)

    # 4e. Alternate compiler path -> different scope & outer miss.
    alt_emlf = root / ("alt-emlf" + (".exe" if os.name == "nt" else ""))
    shutil.copy2(emlf, alt_emlf)
    rep_comp = run_check("neg-compiler", consumer_spec, cache, target="demo", comp=alt_emlf)
    row_comp = crate_row(rep_comp, base_id)
    require(row_comp["status"] == "compiled" and scope_of(row_comp) != base_scope, row_comp)
    require(not same_path(row_comp["artifact"], base_art), row_comp)

    # 4f. Alternate clang wrapper (POSIX) -> different scope & outer miss.
    if os.name == "posix":
        alt_clang = root / "alt-clang.sh"
        alt_clang.write_text(f'#!/bin/sh\nexec "{clang}" "$@"\n')
        alt_clang.chmod(0o755)
        rep_cc = run_check("neg-clang", consumer_spec, cache, target="demo", cc=alt_clang)
        row_cc = crate_row(rep_cc, base_id)
        require(row_cc["status"] == "compiled" and scope_of(row_cc) != base_scope, row_cc)
        require(not same_path(row_cc["artifact"], base_art), row_cc)

    # 4g. Tampered unit.pin / missing unit.mlfco rejected and rebuilt.
    (base_art / "unit.mlfco").unlink()
    rep_missing_co = run_check("neg-missing-co", consumer_spec, cache, target="demo")
    row_missing_co = crate_row(rep_missing_co, base_id)
    require(row_missing_co["status"] == "compiled" and same_path(row_missing_co["artifact"], base_art), row_missing_co)
    require((base_art / "unit.mlfco").is_file(), base_art)

    # 5. Installed release isolation (P1-1): mlfpkg release DIR --link-mode installed must stay root-scoped
    # and never reuse standalone mlfpkg check's local-library-v2 scope or share scope across release roots.
    rel_cache = root / "release-isolation-cache"
    rel_root = root / "release-isolation"
    rel_root.mkdir(parents=True, exist_ok=True)
    rel_hdr = "-- mlf:syntax mlf-haskell-v1\n"

    def make_rel_lib(name, deps, expr):
        d = rel_root / name
        sp = manifest(
            d,
            name,
            library={"modules": {name.capitalize(): name.capitalize() + ".emlf"}},
            dependencies={dep: {"path": "../" + dep} for dep in deps},
        )
        imps = "".join(f"import qualified {dep.capitalize()}\n" for dep in deps)
        (d / (name.capitalize() + ".emlf")).write_text(
            rel_hdr + f"module {name.capitalize()} (v) where\n{imps}v :: Int\nv = {expr}\n"
        )
        return sp

    rel_leaf = make_rel_lib("rleaf", [], "20")
    make_rel_lib("rblue", ["rleaf"], "Rleaf.v + 1")
    make_rel_lib("rgold", ["rleaf"], "Rleaf.v + 2")
    rel_top1 = make_rel_lib("rtopa", ["rblue", "rgold"], "Rblue.v + Rgold.v")
    rel_top2 = make_rel_lib("rtopb", ["rblue", "rgold"], "Rblue.v + Rgold.v + 1")

    rep_leaf_check = run_check("rel-leaf-check", rel_leaf, rel_cache, managed=False)
    row_leaf_check = crate_row(rep_leaf_check, "rleaf/0.1.0/library")
    leaf_check_scope = scope_of(row_leaf_check)
    leaf_check_art = Path(row_leaf_check["artifact"])

    def run_installed_release(label, spec):
        bdir = rel_root / ("build-" + label)
        out = rel_root / ("out-" + label)
        run(
            manager,
            "--compiler",
            emlf,
            "--manifest",
            spec,
            "--runtime",
            env["MLF_RUNTIME"],
            "--clang",
            clang,
            "--cache-dir",
            rel_cache,
            "--build-dir",
            bdir,
            "release",
            out,
            "--link-mode",
            "installed",
            env_override=plain_env,
        )
        rep = json.loads((bdir / "build-report.json").read_bytes())
        require(rep["complete"], (label, rep))
        return rep

    rep_rel1 = run_installed_release("topa", rel_top1)
    row_rel1_leaf = crate_row(rep_rel1, "rleaf/0.1.0/library")
    scope_rel1_leaf = scope_of(row_rel1_leaf)
    require(row_rel1_leaf["status"] == "compiled", row_rel1_leaf)
    require(scope_rel1_leaf != leaf_check_scope and not same_path(row_rel1_leaf["artifact"], leaf_check_art),
            (row_rel1_leaf, leaf_check_scope))

    rep_rel2 = run_installed_release("topb", rel_top2)
    row_rel2_leaf = crate_row(rep_rel2, "rleaf/0.1.0/library")
    scope_rel2_leaf = scope_of(row_rel2_leaf)
    require(row_rel2_leaf["status"] == "compiled", row_rel2_leaf)
    require(scope_rel2_leaf not in (leaf_check_scope, scope_rel1_leaf),
            (scope_rel2_leaf, scope_rel1_leaf, leaf_check_scope))

    # 6. Transitive dependency canonical manifest path regression (M -> D -> L):
    # Two roots sharing M -> D -> L reuse M via outer-hit; switching only L to an identical-content
    # copy at another path must change scope_of(M) directly (not merely provider digests).
    chain_root = root / "transitive-chain"
    chain_root.mkdir(parents=True, exist_ok=True)
    chain_cache = root / "transitive-cache"
    chain_l = chain_root / "chain-l"
    chain_d = chain_root / "chain-d"
    chain_m = chain_root / "chain-m"
    chain_r1 = chain_root / "chain-r1"
    chain_r2 = chain_root / "chain-r2"

    manifest(chain_l, "chain-l", library={"modules": {"ChainL": "ChainL.emlf"}})
    (chain_l / "ChainL.emlf").write_text("module ChainL (lv) where\nlv :: Int\nlv = 5\n")
    def write_chain_d(leaf_rel):
        chain_d.mkdir(parents=True, exist_ok=True)
        manifest_toml.write(chain_d / "mlf.toml", {
            "format": 1, "name": "chain-d", "version": "0.1.0",
            "dependencies": {"chain-l": {"path": leaf_rel}},
            "library": {"modules": {"ChainD": "ChainD.emlf"}},
        })
    write_chain_d("../chain-l")
    (chain_d / "ChainD.emlf").write_text("module ChainD (dv) where\nimport ChainL (lv)\ndv :: Int\ndv = lv + 2\n")
    manifest(chain_m, "chain-m", dependencies={"chain-d": {"path": "../chain-d"}},
             library={"modules": {"ChainM": "ChainM.emlf"}})
    (chain_m / "ChainM.emlf").write_text("module ChainM (mv) where\nimport ChainD (dv)\nmv :: Int\nmv = dv + 3\n")
    spec_r1 = manifest(chain_r1, "chain-r1", dependencies={"chain-m": {"path": "../chain-m"}},
                       library={"modules": {"UseR1": "UseR1.emlf"}})
    (chain_r1 / "UseR1.emlf").write_text("module UseR1 (r1) where\nimport ChainM (mv)\nr1 :: Int\nr1 = mv\n")
    spec_r2 = manifest(chain_r2, "chain-r2", dependencies={"chain-m": {"path": "../chain-m"}},
                       library={"modules": {"UseR2": "UseR2.emlf"}})
    (chain_r2 / "UseR2.emlf").write_text("module UseR2 (r2) where\nimport ChainM (mv)\nr2 :: Int\nr2 = mv + 1\n")

    rep_cr1 = run_check("chain-r1", spec_r1, chain_cache, managed=False)
    row_m1 = crate_row(rep_cr1, "chain-m/0.1.0/library")
    m_scope_before = scope_of(row_m1)
    m_art_before = Path(row_m1["artifact"])

    rep_cr2 = run_check("chain-r2", spec_r2, chain_cache, managed=False)
    row_m2 = crate_row(rep_cr2, "chain-m/0.1.0/library")
    require(row_m2["status"] == "outer-hit" and same_path(row_m2["artifact"], m_art_before), row_m2)
    require(scope_of(row_m2) == m_scope_before, (scope_of(row_m2), m_scope_before))

    chain_l_copy = chain_root / "chain-l-copy"
    shutil.copytree(chain_l, chain_l_copy)
    write_chain_d("../chain-l-copy")
    rep_cr2_copy = run_check("chain-r2-lcopy", spec_r2, chain_cache, managed=False)
    row_m_after = crate_row(rep_cr2_copy, "chain-m/0.1.0/library")
    m_scope_after = scope_of(row_m_after)
    require(row_m_after["status"] == "compiled" and m_scope_after != m_scope_before,
            (row_m_after, m_scope_after, m_scope_before))
    require(not same_path(row_m_after["artifact"], m_art_before), (row_m_after, m_art_before))


def exercise_cpp_dedup(run, emlf, manager, clang, work, env):
    if os.name != "posix":
        return
    root = work / "cpp-dedup"
    pkg_dir = root / "pkg"
    log_path = root / "cpp-invocations.log"
    wrapper = root / "counting-clang.sh"
    root.mkdir(parents=True, exist_ok=True)
    wrapper.write_text(
        "#!/bin/sh\n"
        'for arg in "$@"; do\n'
        '  if [ "$arg" = "-E" ]; then\n'
        f'    printf "%s\\n" "$*" >> "{log_path}"\n'
        "    break\n"
        "  fi\n"
        "done\n"
        f'exec "{clang}" "$@"\n'
    )
    wrapper.chmod(0o755)

    spec = manifest(
        pkg_dir,
        "cpp-dedup-pkg",
        **{
            "source-syntax": "haskell2010",
            "cpp-defines": {"LIB_VAL": "7"},
            "library": {"modules": {"LibA": "LibA.hs", "LibB": "LibB.hs"}},
            "executables": {
                "demo": {"main": "Main.hs", "cpp-defines": {"TAG_VAL": "10"}},
                "demo-a": {"main": "SharedMain.hs", "cpp-defines": {"TAG_VAL": "100"}},
                "demo-b": {"main": "SharedMain.hs", "cpp-defines": {"TAG_VAL": "200"}},
                "prof-a": {"main": "ProfMain.hs", "source-syntax": "haskell2010"},
                "prof-b": {"main": "ProfMain.hs", "source-syntax": "mlf-haskell-v1"},
            },
        },
    )
    (pkg_dir / "LibA.hs").write_text("{-# LANGUAGE CPP #-}\nmodule LibA (valA) where\nvalA :: Int\nvalA = LIB_VAL\n")
    (pkg_dir / "LibB.hs").write_text("{-# LANGUAGE CPP #-}\nmodule LibB (valB) where\nimport LibA (valA)\nvalB :: Int\nvalB = valA + 10\n")
    (pkg_dir / "Main.hs").write_text("{-# LANGUAGE CPP #-}\nmodule Main where\nimport LibB (valB)\nmain = printInt (valB + TAG_VAL)\n")
    (pkg_dir / "SharedMain.hs").write_text("{-# LANGUAGE CPP #-}\nmodule Main where\nimport LibB (valB)\nmain = printInt (valB + TAG_VAL)\n")
    (pkg_dir / "ProfMain.hs").write_text("{-# LANGUAGE CPP #-}\nmodule Main where\nimport LibB (valB)\nmain = printInt (valB + LIB_VAL)\n")

    # Note: manifest loadWithMode validates ALL declared targets (5 executables: demo, demo-a, demo-b, prof-a, prof-b)
    # plus 2 library modules (LibA, LibB) = 7 unique (file, profile, defines) CPP entries!
    # Without in-memory single-Builder deduplication, `loadWithMode` + `targetCrateModules` + `Builder`
    # would invoke CPP >= 2x per file (14+ times). With single-Builder dedup, each unique
    # (canonical path, raw digest, profile, defines, clang, env) invokes CPP EXACTLY ONCE per process!
    def read_cpp_lines():
        return [l for l in log_path.read_text().splitlines() if l.strip()] if log_path.exists() else []

    def clear_log():
        if log_path.exists():
            log_path.unlink()

    base_cli = [
        manager,
        "--compiler",
        emlf,
        "--manifest",
        spec,
        "--runtime",
        env["MLF_RUNTIME"],
        "--clang",
        wrapper,
    ]

    # 1. Single-invocation mlfpkg check --target demo: exactly 7 unique CPP entries (2 lib + 5 distinct target specs),
    # ZERO duplicate pass in targetCrateModulesWith or Builder.prepareCrateSource!
    clear_log()
    cache1 = root / "cache-check"
    b1 = root / "build-check-1"
    run(*base_cli, "--cache-dir", cache1, "--build-dir", b1, "check", "--target", "demo")
    lines1 = read_cpp_lines()
    require(len(lines1) == 7, ("expected 7 deduplicated CPP calls in check", len(lines1), lines1))

    # 2. Cross-process non-persistence: warm check in a NEW process MUST still run CPP (count == 7, never 0),
    # even though both checked-modules artifacts are outer-hit!
    clear_log()
    b2 = root / "build-check-2"
    run(*base_cli, "--cache-dir", cache1, "--build-dir", b2, "check", "--target", "demo")
    rep2 = json.loads((b2 / "build-report.json").read_bytes())
    require(all(r["status"] == "outer-hit" for r in rep2["module_checks"]), rep2["module_checks"])
    lines2 = read_cpp_lines()
    require(len(lines2) == 7, ("expected fresh CPP calls in new process (no disk persistence)", len(lines2), lines2))

    # 3. Single-invocation multi-crate native build with two targets sharing SharedMain.hs under distinct cpp-defines:
    # must invoke CPP once per unique (file, defines) (total 7, NOT 11+) and preserve distinct outputs (117 vs 217)!
    clear_log()
    cache2 = root / "cache-build"
    b3 = root / "build-multi-defines"
    run(
        *base_cli,
        "--cache-dir",
        cache2,
        "--build-dir",
        b3,
        "--jobs",
        "1",
        "build",
        "--target",
        "demo-a",
        "--target",
        "demo-b",
        "--crate-layout",
        "multi",
        "--schedule",
        "split",
        "--link-mode",
        "native",
    )
    lines3 = read_cpp_lines()
    require(len(lines3) == 7, ("expected 7 deduplicated CPP calls in multi-target build", len(lines3), lines3))
    require(sum(1 for l in lines3 if "-DTAG_VAL=100" in l) == 1, lines3)
    require(sum(1 for l in lines3 if "-DTAG_VAL=200" in l) == 1, lines3)
    require(run(b3 / "bin/demo-a") == b"117\n", "demo-a macro output mismatch")
    require(run(b3 / "bin/demo-b") == b"217\n", "demo-b macro output mismatch")

    # 4. Distinct source-syntax profiles on ProfMain.hs (haskell2010 vs mlf-haskell-v1) stay separated in cache keys:
    # single-package manifest with ONLY ProfMain.hs under two profiles must invoke CPP exactly 2 times (not 1, not 4!).
    prof_dir = root / "prof-only"
    prof_spec = manifest(
        prof_dir,
        "prof-only-pkg",
        **{
            "library": {"modules": {"Plain": "Plain.emlf"}},
            "executables": {
                "p-h2010": {"main": "ProfOnly.hs", "source-syntax": "haskell2010"},
                "p-mlf": {"main": "ProfOnly.hs", "source-syntax": "mlf-haskell-v1"},
            },
        },
    )
    (prof_dir / "Plain.emlf").write_text("module Plain (baseNum) where\nbaseNum :: Int\nbaseNum = 33\n")
    (prof_dir / "ProfOnly.hs").write_text("{-# LANGUAGE CPP #-}\nmodule Main where\nimport Plain (baseNum)\nmain = printInt baseNum\n")
    clear_log()
    run(
        manager,
        "--compiler",
        emlf,
        "--manifest",
        prof_spec,
        "--runtime",
        env["MLF_RUNTIME"],
        "--clang",
        wrapper,
        "--cache-dir",
        root / "cache-prof",
        "--build-dir",
        root / "build-prof",
        "check",
        "--target",
        "p-h2010",
        "--target",
        "p-mlf",
    )
    lines4 = read_cpp_lines()
    require(len(lines4) == 2, ("expected 2 distinct profile CPP calls (not 1, not 4+)", len(lines4), lines4))

    # 5. Mid-CPP clang binary drift fails closed (never caches or publishes an output produced by a mutated tool).
    drift_wrapper = root / "drift-clang.sh"
    drift_wrapper.write_text(
        "#!/bin/sh\n"
        'for arg in "$@"; do\n'
        '  if [ "$arg" = "-E" ]; then\n'
        f'    printf "# mutated-during-cpp\\n" >> "{drift_wrapper}"\n'
        "    break\n"
        "  fi\n"
        "done\n"
        f'exec "{clang}" "$@"\n'
    )
    drift_wrapper.chmod(0o755)
    run(
        manager,
        "--compiler",
        emlf,
        "--manifest",
        prof_spec,
        "--runtime",
        env["MLF_RUNTIME"],
        "--clang",
        drift_wrapper,
        "--cache-dir",
        root / "cache-drift",
        "--build-dir",
        root / "build-drift",
        "check",
        "--target",
        "p-h2010",
        error=b"clang changed during CPP preprocessing",
    )


def exercise_installed_build(run, emlf, manager, clang, work, env):
    require(b"--timeout limits each entire executable target" in run(manager, "--help", env_override=env),
            "installed plan timeout missing from package help")
    root = work / "installed"
    path = manifest(root, "pairdemo", library={"modules": {"Api": "Api.emlf"}},
                    executables={"demo": {"main": "Main.emlf"}})
    header = "-- mlf:syntax mlf-haskell-v1\n"
    (root / "Main.emlf").write_text(header + "module Main where\nimport Api (seed)\nmain = printInt seed\n")
    api = root / "Api.emlf"
    store = work / "installed-store"
    store.mkdir(mode=0o700)
    env = dict(env, MLF_CHECKED_STORE=store.resolve().as_posix(), MLF_INCREMENTAL="1")
    env.pop("MLF_CRATE_PROFILE", None)
    env.pop("MLF_DISK_AUDIT", None)
    owner = "pairdemo/0.1.0/library"

    def build(backend, label, body, value, source, count, planned=False, delegate=None):
        api.write_text(header + "module Api (seed) where\nhidden :: Int -> Int\nhidden x = " + body +
                       "\nseed :: Int\nseed = hidden 42\n")
        cache = work / ("installed-cache-" + backend)
        directory = work / ("installed-" + backend + "-" + label)
        prefix = [manager, "--backend=" + backend, "--compiler", emlf, "--manifest", path,
                  "--runtime", env["MLF_RUNTIME"], "--clang", clang]
        locations = ["--cache-dir", cache, "--build-dir", directory]
        flags = ["--target", "demo", "--link-mode", "installed", "--crate-layout", "multi"]
        exe = "demo.exe" if os.name == "nt" else "demo"
        if planned:
            plan, binary = work / "installed-plan.json", work / ("installed-" + label + "-" + exe)
            plan.write_bytes(run(*prefix, "plan", env_override=env))
            run(emlf, "build", "--plan", plan, *locations, *flags, "--schedule", "fused",
                "-o", binary, env_override=env)
        else:
            binary = directory / "bin" / exe
            timeout = ["--timeout", "120"] if label == "cold" else []
            run(*prefix, *locations, "--jobs", "1", *timeout, "build", *flags, "--schedule", "split", env_override=env)
        report = json.loads((directory / "build-report.json").read_bytes())
        require(report["complete"] and run(binary, env_override=env).splitlines() == [value], label)
        if label == "cold":
            scheduler, = report["scheduler"]
            job, = scheduler["jobs"]
            require(scheduler["execution"] == "external-runner" and job["kind"] == "build-plan"
                    and scheduler["requested_schedule"] == "split", scheduler)
        if delegate is not None:
            plans = [r for r in report["commands"] if r["argv"][1:3] == ["build", "--plan"]]
            require(len(plans) == int(delegate), (label, plans))
            if not delegate:
                require(all(r["cached"] for r in report["builds"]) and not report["commands"], label)
        checks = report["module_checks"]
        require(len(checks) == 2 and all(row["objects_verified"] for row in checks), checks)
        queries, = [r["queries"] for r in report["codegen"] if "queries" in r]
        calls = [r for r in report["commands"] if "--installed" in r["argv"]]
        require(queries["cache_source"] == source and len(calls) == count, (queries, calls))
        require(all(bool(c.get("in_session")) == planned for c in calls), calls)
        stages = {r["kind"]: cache / r["key"] for r in report["builds"]}
        provider = stages["native crate library"]
        final = stages["executable pairdemo:demo"]
        contract = provider / "contract.json"
        require(json.loads(contract.read_bytes())["export_abi"] == "mlf-crate-boxed/3"
                and not (provider / "unfoldings.mlfu").exists(), provider)
        selected, = json.loads((final / "native-dependencies.json").read_bytes())["objects"]
        require(selected["dependency"] == owner and same_path(selected["path"], provider / "unit.o")
                and selected["sha256"] == sha(provider / "unit.o")
                and selected["contract_sha256"] == sha(contract), selected)
        return (sha(final / "unit.mlfco"), sha(final / ("program.o" if backend == DIRECT else "program.ll")),
                sha(contract), sha(provider / "unit.o"), provider)

    # Keep the same private signature and public exports throughout. Changing
    # the constant preserves the factory. Removing the addition drops an import.
    first = build(DIRECT, "cold", "x + 0", b"42", "installed", 2)
    def private_pins():
        return {p for p in store.glob("target-v1-*") if "." not in p.name}

    supervised = private_pins()
    require(build(DIRECT, "warm", "x + 0", b"42", "emission-artifact", 0) == first, first)
    if os.name == "posix" and not (emlf.parent.parent / "lib/mlf-runtime").exists():
        # The supervised request and the serial request have different plan keys.
        control, = private_pins() - supervised
        payload = control.with_name(control.name + "." + control.read_text())
        require(sha(payload) == control.read_text(), control)

        def repeat(label, delegate):
            require(build(DIRECT, label, "x + 0", b"42", "emission-artifact", 0, delegate=delegate) == first, label)

        repeat("local", False)
        # An audit must reach the compiler even with a good private
        # target receipt. Leave that receipt usable by the next build.
        env["MLF_DISK_AUDIT"] = "1"
        try:
            repeat("audit", True)
        finally:
            del env["MLF_DISK_AUDIT"]
        repeat("after-audit", False)
        previous = env["MLF_BUILD_RUNNER"]
        helper = work / "alternate-runner"
        shutil.copy2(previous, helper)
        try:
            env["MLF_BUILD_RUNNER"] = str(helper)
            repeat("runner-path", True)
            repeat("runner-warm", False)
        finally:
            env["MLF_BUILD_RUNNER"] = previous
        repeat("original-runner", False)
        control.write_bytes(control.read_bytes()[:24])
        repeat("short-control", True)
        # A payload that still parses, at the original path, must miss.
        payload = control.with_name(control.name + "." + control.read_text())
        payload.write_bytes(payload.read_bytes() + b" ")
        repeat("changed-payload", True)
        # Keep the ordinary stamp readable but change its actual bytes.
        stamp = first[4] / "artifact.json"
        before = stamp.read_bytes()
        stamp.write_bytes(before + b" ")
        repeat("changed-stamp", True)
        stamp.write_bytes(before)
        repeat("restored", False)

    # The default method and its instance span a module cycle. Lowering
    # separates bounce from the recursive bindings in one source fragment.
    # This library has seven source fragments and ten object groups.
    split = work / "split-groups"
    modules = {name: name + ".emlf" for name in ("Api", "Provider", "Client")}
    spec = manifest(split, "pairdemo", library={"modules": modules}, executables={"demo": {"main": "Main.emlf"}})
    (split / "Api.emlf").write_text(header + """module Api (seed, K(..)) where
import Provider (helper)
class K a where
  minus :: a -> a
instance K Bool where
  minus x = x
hidden :: Int -> Int
hidden x = if helper True then x else 0
seed :: Int
seed = hidden 42
""")
    (split / "Provider.emlf").write_text(header + """module Provider (R(..), helper) where
import Api (K(..))
import Client (bounce)
helper :: Bool -> Bool
helper x = minus (bounce x)
class R a where
  readOne :: a -> Bool
  readTwo :: a -> Bool
  readTwo x = helper (readOne x)
""")
    (split / "Client.emlf").write_text(header + """module Client (bounce) where
import Provider (R(..), helper)
data Box = Box Bool
instance R Box where
  readOne (Box x) = helper x
bounce :: Bool -> Bool
bounce x = x
""")
    main = split / "Main.emlf"
    source = (root / "Main.emlf").read_bytes()
    main.write_bytes(source)
    # Compare two clean builds at identical physical paths. The library
    # needs its private binding to emit the factory, but consumers must
    # still see only the published name.
    local = env.copy()
    del local["MLF_CHECKED_STORE"]
    cache = work / "fused-pair-cache"
    plan = work / "fused-pair.json"

    def fused(directory, binary, error=None):
        plan.write_bytes(run(manager, "--backend=" + DIRECT, "--compiler", emlf, "--manifest", spec,
                             "--runtime", env["MLF_RUNTIME"], "--clang", clang, "plan", env_override=local))
        run(emlf, "build", "--plan", plan, "--cache-dir", cache, "--build-dir", directory,
            "--target", "demo", "--link-mode", "installed", "--crate-layout", "multi", "--schedule", "fused",
            "-o", binary, error=error, env_override=local)

    pairs = []
    for label in ("local", "audit"):
        if label == "audit":
            local["MLF_DISK_AUDIT"] = "1"
        directory = work / ("fused-pair-" + label)
        binary = work / ("pair-" + label + (".exe" if os.name == "nt" else ""))
        fused(directory, binary)
        require(run(binary, env_override=local).splitlines() == [b"42"], label)
        report = json.loads((directory / "build-report.json").read_bytes())
        checks = report["module_checks"]
        require(report["complete"] and len(checks) == 2 and all(c["objects_verified"] for c in checks), checks)
        pairs.append([sha(Path(c["artifact"]) / f) for c in checks for f in ("unit.mlfci", "unit.mlfco")])
        cache.rename(work / ("fused-good-" + label))
        main.write_text(header + "module Main where\nimport qualified Api\nmain = printInt (Api.hidden 42)\n")
        rejected = work / ("rejected-" + label + (".exe" if os.name == "nt" else ""))
        try:
            fused(work / ("invalid-pair-" + label), rejected, error=b"name is not in scope: Api.hidden")
            require(not rejected.exists(), rejected)
        finally:
            main.write_bytes(source)
        cache.rename(work / ("fused-bad-" + label))
    require(pairs[0] == pairs[1], pairs)

    edited = build(DIRECT, "private", "x + 1", b"43", "installed-contracts", 1)
    require(first[:3] == edited[:3] and first[3] != edited[3], (first, edited))
    changed = build(DIRECT, "imports", "x", b"42", "installed", 2)
    require(edited[0] == changed[0] and edited[1] != changed[1] and edited[2] != changed[2], changed)
    (changed[4] / "unfoldings.mlfu").write_bytes(b"unexpected")
    require(build(DIRECT, "repair", "x", b"42", "emission-artifact", 1) == changed, changed)
    build("llvm", "llvm", "x + 0", b"42", "installed", 2, planned=True)

    # A private leaf edit changes both paths in the dependent library's
    # checked closure. Validate its new receipt and keep its code.
    app = work / "client"
    client = manifest(app, "client", dependencies={"pairdemo": {"path": "../installed"}},
                      library={"modules": {"Middle": "Middle.emlf"}},
                      executables={"demo": {"main": "Main.emlf"}})
    (app / "Middle.emlf").write_text(header + "module Middle (n) where\nimport Api (seed)\nn :: Int\nn = seed\n")
    (app / "Main.emlf").write_text(header + "module Main where\nimport Middle (n)\nmain = printInt n\n")
    cache = work / "client-cache"
    for index in (0, 1):
        api.write_text(header + "module Api (seed) where\nhidden :: Int -> Int\nhidden x = x + " +
                       str(index) + "\nseed :: Int\nseed = hidden 42\n")
        dest = work / ("client-" + str(index))
        run(manager, "--backend=" + DIRECT, "--compiler", emlf, "--manifest", client,
            "--runtime", env["MLF_RUNTIME"], "--clang", clang, "--cache-dir", cache,
            "--build-dir", dest, "build", "--target", "demo", "--link-mode", "installed",
            "--schedule", "split", env_override=env)
        report = json.loads((dest / "build-report.json").read_bytes())
        exe = dest / "bin" / ("demo.exe" if os.name == "nt" else "demo")
        require(report["complete"] and run(exe, env_override=env).splitlines() == [str(42 + index).encode()], report)
        leaf, middle, _ = report["module_checks"]
        _, key = [row["key"] for row in report["builds"] if row["kind"] == "native crate library"]
        product = cache / key
        closure = json.loads((product / "native.json").read_bytes())["inputs"]["checked_closure"]
        for item in (leaf, middle):
            for file in ("unit.mlfci", "unit.mlfco"):
                path_in_cache = (Path(item["artifact"]) / file).resolve()
                pin, = [v for p, v in closure.items() if same_path(p, path_in_cache)]
                require(pin == sha(path_in_cache), closure)
        if index == 0:
            first_key, first_code = key, sha(product / "unit.o")
        else:
            require(key != first_key and first_code == sha(product / "unit.o"), key)
            reuse, = report["library_reuse"]
            require(reuse == {"crate": middle["crate"], "key": key, "job_id": middle["job_id"]}, reuse)
            calls = [r for r in report["commands"] if "--installed" in r["argv"]]
            require(len(calls) == 1 and "library-object" in calls[0]["argv"], calls)

    # A checked dependency with no value exports needs no native factory. In particular
    # the direct compiler cannot emit a machine object for an empty export list.
    api.write_text(header + "module Api () where\nhidden :: Int\nhidden = 7\n")
    (root / "Main.emlf").write_text(header + "module Main where\nimport Api ()\nmain = printInt 42\n")
    directory = work / "installed-no-values"
    run(manager, "--backend=" + DIRECT, "--compiler", emlf, "--manifest", path,
        "--runtime", env["MLF_RUNTIME"], "--clang", clang, "--cache-dir", work / "installed-cache-empty",
        "--build-dir", directory, "build", "--target", "demo", "--link-mode", "installed",
        "--schedule", "split", env_override=env)
    result = json.loads((directory / "build-report.json").read_bytes())
    exe = directory / "bin" / ("demo.exe" if os.name == "nt" else "demo")
    require(result["complete"] and run(exe, env_override=env).splitlines() == [b"42"], result)
    require([x["mode"] for x in result["dependency_modes"] if x["dependency"] == owner] == ["unused"],
            result["dependency_modes"])
    require(not any(item["kind"] == "native crate library" for item in result["builds"]), result["builds"])

    # Isolated boxed/3 libraries still lift anonymous multi-arg export leaves
    # into local workers (including imported-factory shared-root captures)
    # while publishing zero direct workers on both backends.
    lift_base_root = work / "isolated-lift-base"
    manifest(lift_base_root, "liftbase", library={"modules": {"Base": "Base.emlf"}})
    (lift_base_root / "Base.emlf").write_text(
        header + "module Base (step) where\nstep :: Int -> Int\nstep x = x + 1\n"
    )
    lift_root = work / "isolated-lift"
    lift_manifest = manifest(
        lift_root,
        "liftdemo",
        dependencies={"liftbase": {"path": "../isolated-lift-base"}},
        library={"modules": {"Api": "Api.emlf"}},
        executables={"demo": {"main": "Main.emlf"}},
    )
    (lift_root / "Api.emlf").write_text(
        header
        + "module Api (combine5) where\n"
        + "import Base (step)\n"
        + "bias :: Int\n"
        + "bias = step 99\n"
        + "combine5 :: Int -> Int -> Int -> Int -> Int -> Int\n"
        + "combine5 a b c d e = bias + a + b + c + d + e\n"
    )
    (lift_root / "Main.emlf").write_text(
        header + "module Main where\nimport Api (combine5)\nmain = printInt (combine5 1 2 3 4 5)\n"
    )
    worker_re = re.compile(r"^_?mlf\.worker\.\d+$")
    for backend in (DIRECT, "llvm"):
        lift_cache = work / ("isolated-lift-cache-" + backend)
        lift_dir = work / ("isolated-lift-build-" + backend)
        run(
            manager,
            "--backend=" + backend,
            "--compiler",
            emlf,
            "--manifest",
            lift_manifest,
            "--runtime",
            env["MLF_RUNTIME"],
            "--clang",
            clang,
            "--cache-dir",
            lift_cache,
            "--build-dir",
            lift_dir,
            "build",
            "--target",
            "demo",
            "--link-mode",
            "installed",
            "--crate-layout",
            "multi",
            "--schedule",
            "split",
            env_override=env,
        )
        lift_report = json.loads((lift_dir / "build-report.json").read_bytes())
        lift_exe = lift_dir / "bin" / ("demo.exe" if os.name == "nt" else "demo")
        require(lift_report["complete"] and run(lift_exe, env_override=env).splitlines() == [b"115"], (backend, lift_report))
        lift_final = next(lift_cache / r["key"] for r in lift_report["builds"] if r["kind"] == "executable liftdemo:demo")
        lift_lib_rows = [r for r in lift_report["builds"] if r["kind"] == "native crate library"]
        require(len(lift_lib_rows) == 2, (backend, lift_lib_rows))
        lift_providers = {
            json.loads((lift_cache / r["key"] / "contract.json").read_bytes())["crate_id"]: lift_cache / r["key"]
            for r in lift_lib_rows
        }
        require(set(lift_providers) == {"liftbase/0.1.0/library", "liftdemo/0.1.0/library"}, (backend, lift_providers))
        linked_objs = json.loads((lift_final / "native-dependencies.json").read_bytes())["objects"]
        linked_by_dep = {item["dependency"]: item for item in linked_objs}
        require(
            len(linked_objs) == len(linked_by_dep) == 2 and set(linked_by_dep) == set(lift_providers),
            (backend, linked_objs),
        )
        for dep_id, lift_provider in lift_providers.items():
            lift_contract_path = lift_provider / "contract.json"
            lift_obj_path = lift_provider / "unit.o"
            selected = linked_by_dep[dep_id]
            require(
                same_path(selected["path"], lift_obj_path)
                and selected["sha256"] == sha(lift_obj_path)
                and selected["contract_sha256"] == sha(lift_contract_path),
                (backend, dep_id, selected),
            )
            lift_contract = json.loads(lift_contract_path.read_bytes())
            require(
                lift_contract["export_abi"] == "mlf-crate-boxed/3"
                and "direct_workers" not in lift_contract
                and "direct_imports" not in lift_contract
                and not (lift_provider / "unfoldings.mlfu").exists(),
                (backend, dep_id, lift_contract),
            )
            obj_bytes = lift_obj_path.read_bytes()
            direct_prefix = "mlf_crate_" + lift_contract["identity"] + "_w_"
            require(direct_prefix.encode() not in obj_bytes, (backend, dep_id, direct_prefix))
            syms = object_defined_symbols(obj_bytes)
            require(not any(direct_prefix in name for name, _, _ in syms), (backend, dep_id, syms))
            if backend == DIRECT:
                local_workers = [name for name, is_local, is_code in syms if is_local and is_code and worker_re.match(name)]
                require(len(local_workers) == 1, (backend, dep_id, local_workers, syms))


def exercise_module_release(run, emlf, manager, clang, work, env):
    producer, store = work / "producer", work / "release-store"
    producer.mkdir()
    store.mkdir(mode=0o700)
    env = dict(env, MLF_CHECKED_STORE=store.resolve().as_posix(), MLF_INCREMENTAL="1")
    header = "-- mlf:syntax mlf-haskell-v1\n"
    tools = [manager, "--compiler", emlf, "--runtime", env["MLF_RUNTIME"], "--clang", clang]

    def library(name, imports, expression):
        root = producer / name.lower()
        source = name + ".emlf"
        spec = manifest(root, name.lower(), library={"modules": {name: source}},
                        dependencies={i.lower(): {"path": "../" + i.lower()} for i in imports})
        lines = "".join("import qualified " + i + "\n" for i in imports)
        (root / source).write_text(header + f"module {name} (n) where\n{lines}n :: Int\nn = {expression}\n")
        return spec

    library("Leaf", [], "20")
    library("Blue", ["Leaf"], "Leaf.n + 1")
    library("Gold", ["Leaf"], "Leaf.n + 1")
    spec = library("Top", ["Blue", "Gold"], "Blue.n + Gold.n")
    bundle, moved = producer / "out", work / "relocated package"
    export = [*tools, "--manifest", spec, "--build-dir", producer / "build",
              "--cache-dir", producer / "cache", "release", bundle, "--link-mode", "installed"]
    run(*export, env_override=env)
    pin = sha(bundle / "release.json")
    run(*export, error=b"occupied module release destination", env_override=env)
    shutil.copytree(bundle, moved)
    shutil.rmtree(producer)
    release = json.loads((moved / "release.json").read_bytes())
    require(release["format"] == 2 and release["compiler_sha256"] == sha(emlf), release)
    rows = release["crates"]
    require(len(rows) == 5 and release["root"] == rows[-1]["key"], rows)
    names = {}
    for row in rows:
        key = row["key"]
        prefix = moved / "crates" / key
        require(key == sha(prefix / "unit.mlfci") + sha(prefix / "unit.mlfco"), row)
        require(all(k in names for k in row["direct"]), row)
        require(row["builtin"] == (rows[0]["key"] if names else ""), row)
        names[key] = row["identity"].split("/")[0]
    require([names[k] for k in rows[-1]["direct"]] == ["blue", "gold"], names)

    # These declarations have the same deduplicated graph as the original.
    # Packing must check the declared roles before merging any visits.
    document = moved / "release.json"
    original = document.read_bytes()
    builtin = rows[0]["key"]
    imports = rows[-1]["direct"]
    for index, direct, implicit, error in [
        (1, [builtin], "", b"artifact implicit builtin"),
        (1, [builtin], builtin, b"invalid direct module providers"),
        (-1, imports + imports[:1], builtin, b"invalid direct module providers"),
    ]:
        changed = json.loads(original)
        changed["crates"][index].update(direct=direct, builtin=implicit)
        document.write_text(json.dumps(changed) + "\n")
        rejected = work / "invalid.mlfr"
        run(manager, "pack", moved, rejected, error=error, env_override=env)
        require(not rejected.exists(), "invalid release was packed")
    document.write_bytes(original)

    # Even a lock or a newly created parent would invalidate this bundle.
    for output in (moved / "top.mlfr", moved / "new" / "dir" / "top.mlfr"):
        run(manager, "pack", moved, output, error=b"outside the module bundle", env_override=env)
        require({p.name for p in moved.iterdir()} == {"crates", "release.json"}, output)

    app = work / "consumer"
    dependency = {"release": "../" + moved.name, "sha256": pin}
    request = manifest(app, "client", dependencies={"top": dependency},
                       executables={"demo": {"main": "Main.emlf"},
                                    "alone": {"main": "Alone.emlf", "dependencies": []}})
    (app / "Main.emlf").write_text(header + "module Main where\nimport Top (n)\nmain = printInt n\n")
    (app / "Alone.emlf").write_text(header + "module Main where\nmain = printInt 42\n")

    # Plain checks still require sources, but only for the selected target.
    checked = work / "check-alone"
    check = [*tools, "--manifest", request, "--cache-dir", work / "check-cache"]
    run(*check, "--build-dir", checked, "check", "--target", "alone", env_override=env)
    result = json.loads((checked / "build-report.json").read_bytes())
    require(result["complete"] and [r["crate"] for r in result["module_checks"]] ==
            ["client/0.1.0/target-e-alone"], result)
    run(*check, "--build-dir", work / "check-selected", "check", "--target", "demo",
        error=b"module checks require source dependencies", env_override=env)

    def consume(label, cache, schedule, *options, error=None):
        dest = work / label
        run(*tools, "--manifest", request, "--jobs", "1", "--backend=" + DIRECT,
            "--build-dir", dest, "--cache-dir", cache, *options, "build", "--target", "demo",
            "--link-mode", "installed", "--schedule", schedule, error=error, env_override=env)
        exe = dest / "bin" / ("demo.exe" if os.name == "nt" else "demo")
        if error is not None:
            require(not exe.exists(), label)
            return
        report = json.loads((dest / "build-report.json").read_bytes())
        require(report["complete"] and run(exe, env_override=env).splitlines() == [b"42"], label)
        require([r["release"] for r in report["releases"]] == [pin], report["releases"])
        require(len(report["module_checks"]) == 1, report["module_checks"])
        require(sum(r["kind"] == "native crate library" for r in report["builds"]) == 4, label)

    cache = work / "consumer-cache"
    consume("relocated", cache, "split")
    interface = moved / "crates" / rows[1]["key"] / "unit.mlfci"
    original = interface.read_bytes()
    interface.write_bytes(original[:-1])
    consume("invalid-interface", cache, "split", error=b"installed artifact pin")
    interface.write_bytes(original)
    consume("recovered", cache, "fused")

    asset = work / "top.mlfr"
    pins = json.loads(run(manager, "pack", moved, asset, env_override=env))
    require(pins == {"sha256": pin, "asset_sha256": sha(asset)}, pins)
    offline = work / "offline-cache"
    download = offline / ".downloads" / pins["asset_sha256"]
    download.mkdir(parents=True)
    shutil.copyfile(asset, download / "package.mlfr")
    shutil.rmtree(moved)
    spec = tomllib.loads(request.read_text(encoding="utf-8"))
    source = {"repository": "example/fixture", "tag": "v0.1.0", "asset": asset.name}
    spec["dependencies"]["top"] = dict(github=source, **pins)
    manifest_toml.write(request, spec)
    consume("extracted", offline, "split", "--offline")
    require(sha(download / "bundle" / "release.json") == pin, pins)
    require(not list(store.iterdir()), "module releases must leave the private store empty")


def check_scheduled_source(run, emlf, manager, clang, work, env):
    # Change a later input while the first library checks, then restore it
    # in the executable job. A final workspace check alone would miss this.
    work.mkdir()
    leaf, middle, app = work / "leaf", work / "middle", work / "caller"
    manifest(leaf, "leaf", library={"modules": {"Leaf": "Leaf.emlf"}})
    (leaf / "Leaf.emlf").write_text("module Leaf (n) where\nn :: Int\nn = 42\n")
    manifest(middle, "middle", dependencies={"leaf": {"path": "../leaf"}},
             library={"modules": {"Middle": "Middle.emlf"}})
    source = middle / "Middle.emlf"
    good = work / "good"
    bad = work / "bad"
    prefix = "module Middle (n) where\nimport qualified Leaf\nn :: Int\nn = "
    good.write_text(prefix + "(Leaf.n )\n")
    bad.write_text(prefix + "(\\x -> x)\n")
    shutil.copyfile(bad, source)
    spec = manifest(app, "caller", dependencies={"middle": {"path": "../middle"}},
                    executables={"demo": {"main": "Main.emlf", "dependencies": ["middle"]}})
    (app / "Main.emlf").write_text("module Main where\nimport qualified Middle\nmain = printInt Middle.n\n")
    compiler = work / "swap-source"
    compiler.write_text(
        '#!/bin/sh\nset -e\n'
        'case " $* " in *" --print-module-pins "*)\n'
        '  case "$PWD" in\n'
        '    */leaf) cp "$GOOD" "$SOURCE" ;;\n'
        '    */caller) cp "$BAD" "$SOURCE" ;;\n'
        '  esac ;;\n'
        'esac\nexec "$REAL_COMPILER" "$@"\n')
    compiler.chmod(0o755)
    build = work / "scheduled"
    run(manager, "--compiler", compiler, "--runtime", env["MLF_RUNTIME"], "--clang", clang,
        "--manifest", spec, "--cache-dir", work / "scheduled-cache", "--build-dir", build,
        "check", "--target", "demo", error=b"changed scheduled module source: middle/0.1.0/library",
        env_override=dict(env, GOOD=good, BAD=bad, SOURCE=source, REAL_COMPILER=emlf, MLF_INCREMENTAL="1"))
    result = json.loads((build / "build-report.json").read_bytes())
    require(not result["complete"] and [r["crate"] for r in result["module_checks"]] ==
            ["leaf/0.1.0/library"], result)
    require(source.read_bytes() == good.read_bytes(), "caller ran after a scheduled source changed")


def exercise(tools, work):
    emlf, manager = tools.emlf.resolve(strict=True), tools.mlfpkg.resolve(strict=True)
    clang = Path(shutil.which(tools.clang) or tools.clang).resolve(strict=True)
    runner = tools.runner.resolve(strict=True)
    env = dict(os.environ, MLF_RUNTIME=str(ROOT / "runtime/mlf_runtime.c"),
               MLF_BUILD_RUNNER=str(runner), CC=str(clang))
    env.pop("MLF_RUNTIME_LIBS_DIR", None)

    def run(*args, error=None, env_override=None):
        result = subprocess.run(args, cwd=work, env=env_override or env, capture_output=True, timeout=300)
        if error is not None:
            require(result.returncode > 0 and error in result.stderr, (args, result.stderr))
        else:
            require(result.returncode == 0, (args, result.stderr))
        return result.stdout

    exercise_module_checks(run, emlf, manager, clang, work, env)
    exercise_cross_manifest_module_checks(run, emlf, manager, clang, work, env)
    exercise_cpp_dedup(run, emlf, manager, clang, work, env)
    exercise_installed_build(run, emlf, manager, clang, work, env)
    exercise_module_release(run, emlf, manager, clang, work, env)
    if os.name == "posix":
        check_scheduled_source(run, emlf, manager, clang, work / "scheduled-inputs", env)

    # Exercise direct emission for all supported targets and reject bad triples.
    source = work / "Tiny.emlf"
    source.write_text("module Main where\nmain = printInt (addInt 7 20)\n")
    output = work / "tiny.o"
    run(emlf, "--emit-object", "--object", output, source)
    check_object(output, "macho")
    cross_darwin = work / "tiny-darwin.o"
    cross_linux = work / "tiny-linux.o"
    cross_x86_64 = work / "tiny-x86_64.o"
    cross_win64 = work / "tiny-win64.obj"
    run(emlf, "--emit-object", "--object", cross_darwin, "--target", "arm64-apple-macos", source)
    check_object(cross_darwin, "macho")
    run(emlf, "--emit-object", "--object", cross_linux, "--target", "aarch64-unknown-linux-gnu", source)
    check_object(cross_linux, "elf64-arm64")
    run(emlf, "--emit-object", "--object", cross_x86_64, "--target", "x86_64-unknown-linux-gnu", source)
    check_object(cross_x86_64, "elf64-x86_64")
    run(emlf, "--emit-object", "--object", cross_win64, "--target", "x86_64-pc-windows-gnu", source)
    check_object(cross_win64, "coff64-x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "riscv64-unknown-linux-gnu", source, error=b"Windows x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "aarch64-unknown-linux-gnuBAD", source, error=b"Windows x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "x86_64-pc-linux-gnuBAD", source, error=b"Windows x86_64")
    run(emlf, "--emit-object", "--object", output, "--target", "x86_64-pc-windows-msvc", source, error=b"Windows x86_64")
    # A minimal script uses no checked Prelude. In a split LLVM-built
    # compiler this can leave the imported empty-map slot pointing to an
    # updated thunk when the object writer inserts the first symbol.
    probe = work / "expression.o"
    seen = set()
    for nursery in (None, 1, 2, 4, 8, 32, 64):
        if nursery is not None:
            env.update(MLF_NURSERY_MB=str(nursery), MLF_GC_VERIFY="2")
        run(emlf, "--emit-object", "--object", probe, "--expr", "printInt 42")
        check_object(probe, "macho")
        seen.add(sha(probe))
    require(len(seen) == 1, "object bytes depend on collection timing")
    for name in ("MLF_NURSERY_MB", "MLF_GC_VERIFY"):
        env.pop(name, None)
        if name in os.environ:
            env[name] = os.environ[name]
    before = sha(output), sha(source)
    run(emlf, "--emit-object", "--object", source, source, error=b"replace")
    run(emlf, "--emit-object", "--object", output, "--expr", "42", error=b"IO ()")
    run(emlf, "build", "--emit", "object", "--object", output, "--object", source, error=b"duplicate")
    scratch = Path(str(output) + ".new")
    scratch.write_bytes(b"unrelated")
    run(emlf, "--emit-object", "--object", output, source, error=b"scratch")
    require(scratch.read_bytes() == b"unrelated", "scratch publication overwrote an existing file")
    scratch.unlink()
    require((sha(output), sha(source)) == before, "rejected emission modified a source or prior object")

    lib, app = work / "lib", work / "app"
    manifest(lib, "helper", library={"modules": {"Helper": "Helper.emlf"}})
    helper = lib / "Helper.emlf"
    helper.write_text("module Helper (count) where\ncount n = addInt n 40\n")
    path = manifest(app, "example", dependencies={"helper": {"path": "../lib"}},
                    executables={"demo": {"main": "Main.emlf"}},
                    tests={"echo": {"main": "Main.emlf", "stdout": "42\n"}})
    main = app / "Main.emlf"
    main.write_text("module Main where\nimport qualified Helper\nmain = printInt (Helper.count 2)\n")
    build, cache = work / "build", work / "cache"
    options = [manager, "--compiler", emlf, "--manifest", path, "--runtime", env["MLF_RUNTIME"],
               "--clang", clang, "--build-dir", build, "--cache-dir", cache, "--jobs", "1"]
    stages = ["build", "--target", "demo", "--crate-layout", "multi", "--link-mode", "native"]
    run(*options, "--backend=mlf-ncg", "--ncg", clang, *stages, error=b"conflict")
    run(*options, "--backend=mlf-ncg", "--pgo-generate", "demo", *stages, error=b"PGO")
    run(*options, "--backend=bad", *stages, error=b"unknown backend")
    host_key = (platform.system(), platform.machine())
    if host_key == ("Darwin", "arm64"):
        host_fmt = "macho"
        host_triple = "arm64-apple-macos"
        other_triple = "aarch64-unknown-linux-gnu"
        host_desc = b"Darwin arm64"
        other_desc = b"Linux arm64"
    elif host_key == ("Linux", "aarch64") or host_key == ("Linux", "arm64"):
        host_fmt = "elf64-arm64"
        host_triple = "aarch64-unknown-linux-gnu"
        other_triple = "arm64-apple-macos"
        host_desc = b"Linux arm64"
        other_desc = b"Darwin arm64"
    elif host_key == ("Linux", "x86_64") or host_key == ("Linux", "amd64"):
        host_fmt = "elf64-x86_64"
        host_triple = "x86_64-unknown-linux-gnu"
        other_triple = "arm64-apple-macos"
        host_desc = b"Linux x86_64"
        other_desc = b"Darwin arm64"
    elif host_key[0] == "Windows" and host_key[1].lower() in ("x86_64", "amd64"):
        host_fmt = "coff64-x86_64"
        host_triple = "x86_64-pc-windows-gnu"
        other_triple = "x86_64-unknown-linux-gnu"
        host_desc = b"Windows x86_64"
        other_desc = b"Linux x86_64"
    else:
        run(*options, "--backend=mlf-ncg", *stages, error=b"Darwin arm64")
        run(*options, "--backend=llvm", *stages)
        require(run(build / "bin/demo") == b"42\n", "LLVM control result")
        print("PASS direct cross-emission, unsupported package host rejection and LLVM control")
        return
    is_elf = host_fmt.startswith("elf64-")
    is_coff = host_fmt.startswith("coff64-")
    exe_ext = ".exe" if is_coff else ""

    for backend in (DIRECT, "llvm"):
        target, folder = work / ("standalone-" + backend + exe_ext), work / ("stage-" + backend)
        run(emlf, "build", "--backend=" + backend, source, "-o", target, "--build-dir", folder)
        require(run(target) == b"27\n", "standalone result")
        receipt = json.loads((folder / "receipt.json").read_text())
        require(receipt["complete"] and receipt["user_object_sha256"] == sha(folder / "program.o"),
                "invalid user object receipt")
        if backend == DIRECT:
            require(receipt["backend"] == DIRECT and receipt["llvm_jobs"] == 0 and receipt["object_jobs"] == 1
                    and receipt["producer"]["sha256"] == sha(emlf) and "llvm_sha256" not in receipt,
                    "unexpected standalone producer")
            require(not list(folder.glob("*.ll")) and not list(folder.glob("llvm.*")), "LLVM intermediate or log")
        else:
            require(receipt["llvm_sha256"] == sha(folder / "program.ll"), "missing LLVM record")

    # Standalone direct builds must reject a CC -dumpmachine result that disagrees with the host.
    # Compile a tiny native probe executable (works identically on POSIX and Windows without
    # batch-file CreateProcessW or CRLF quirks) and verify receipt.json recorded exit 0 + exact stdout.
    fake_cc_log = work / "fake-cc.log"
    fake_cc_src = work / "fake_cc.c"
    fake_cc = work / ("fake-cc" + exe_ext)
    c_log = str(fake_cc_log).replace("\\", "\\\\").replace('"', '\\"')
    fake_cc_src.write_text(
        "#include <stdio.h>\n"
        "int main(int argc, char **argv) {\n"
        f'    FILE *f = fopen("{c_log}", "ab");\n'
        '    if (f) { for (int i = 1; i < argc; ++i) fprintf(f, "%s\\n", argv[i]); fclose(f); }\n'
        f'    puts("{other_triple}");\n'
        "    return 0;\n"
        "}\n",
        encoding="utf-8",
    )
    run(clang, "-O0", fake_cc_src, "-o", fake_cc)
    bad_cc_dir = work / "stage-bad-cc"
    run(emlf, "build", "--backend=" + DIRECT, source, "-o", work / ("bad-cc-out" + exe_ext),
        "--build-dir", bad_cc_dir, error=b"mlf-ncg requires",
        env_override=dict(env, CC=str(fake_cc)))
    require(fake_cc_log.is_file() and "-dumpmachine" in fake_cc_log.read_text(encoding="utf-8"),
            "fake CC did not execute -dumpmachine before target rejection")
    bad_cc_receipt = json.loads((bad_cc_dir / "receipt.json").read_text(encoding="utf-8"))
    target_cmds = [c for c in bad_cc_receipt["commands"] if c["phase"] == "target"]
    require(len(target_cmds) == 1 and target_cmds[0]["exit_code"] == 0,
            ("expected target probe exit 0 in receipt", target_cmds))
    require(Path(target_cmds[0]["stdout"]).read_text(encoding="utf-8").strip() == other_triple,
            ("target probe stdout did not match other_triple", target_cmds))

    run(*options, "--backend=llvm", "--backend-crate", "bad=mlf-ncg", *stages, error=b"selected crate")

    def package(backend, schedule="split", override=None):
        args = ["--backend=" + backend]
        if override:
            args += ["--backend-crate", LIBRARY + "=" + override]
        run(*options, *args, *stages, "--schedule", schedule)
        report = json.loads((build / "build-report.json").read_text())
        require(report["complete"] and report["toolchain"]["backend"] == backend, "wrong package backend")
        require(run(build / ("bin/demo" + exe_ext)) == b"42\n", "package result")
        units = {r["crate_id"]: r for r in report["codegen"]}
        require(len(report["codegen"]) == 2 and set(units) == {ROOT_ID, LIBRARY}, "wrong codegen inventory")
        for identity, expected in ((LIBRARY, override or backend), (ROOT_ID, backend)):
            row = units[identity]
            require(row["backend"] == expected, (identity, row["backend"], expected))
            obj = Path(row["object"]["path"])
            require(obj.parent == cache / row["key"] and row["object"]["sha256"] == sha(obj), "wrong cache entry")
            require(row["producer"]["sha256"] == sha(emlf), "wrong producer")
            check_object(obj, host_fmt)
        return report, units

    cold, units = package(DIRECT)
    require(not list(cache.rglob("*.ll")), "LLVM intermediate on direct path")
    commands = [r["argv"] for r in cold["commands"] if same_path(r["argv"][0], emlf)]
    require(len(commands) == 2, "expected one compiler action per crate")
    for unit in units.values():
        require(
            any(
                argv[1:5] == ["build", "--emit", unit["kind"], "--object"]
                and same_path(argv[5], unit["emitted_path"])
                for argv in commands
            ),
            "object command does not match report",
        )
    warm, hits = package(DIRECT, "fused")
    require(not warm["commands"] and all(row["cached"] for row in hits.values()), "expected cross-schedule hits")

    # Change a byte without truncating the Mach-O header. Both the immutable
    # publication and the independently regenerated provider must be checked.
    for owner in (ROOT_ID, LIBRARY):
        record = units[owner]["object"]
        obj = Path(record["path"])
        data = obj.read_bytes()
        obj.write_bytes(data[:-1] + bytes([data[-1] ^ 1]))
        _, repaired = package(DIRECT)
        require(repaired[owner]["object"] == record and sha(obj) == record["sha256"], "damaged object reused")

    # A stamp with a recomputed file checksum still disagrees with the
    # compiler's publication evidence and must also miss the object cache.
    root_object = Path(units[ROOT_ID]["object"]["path"])
    stamp_path = root_object.parent / "artifact.json"
    stamp = json.loads(stamp_path.read_text())
    root_object.write_bytes(root_object.read_bytes() + b"X")
    stamp["files"]["program.o"] = sha(root_object)
    stamp_path.write_text(json.dumps(stamp))
    _, restored = package(DIRECT)
    require(restored[ROOT_ID]["object"] == units[ROOT_ID]["object"], "forged object checksum reused")

    # Reject forged objects via single-field mutations on a real emitted object
    # (plus non-object bytes, cross-format real object, and truncated ELF64 header)
    # even when digests match.
    query_path = root_object.parent / "codegen-query.json"
    orig_root = root_object.read_bytes()
    forged_cases = [
        ("non-object", b"not-an-object" * 6),
        ("cross-format", cross_darwin.read_bytes() if (is_elf or is_coff) else cross_linux.read_bytes()),
        (
            "wrong-arch",
            mutate_coff64_machine(orig_root, 0xAA64)
            if is_coff
            else (
                mutate_elf64_machine(orig_root, 183 if host_fmt == "elf64-x86_64" else 62)
                if is_elf
                else mutate_macho_cpu(orig_root, 0x01000007)
            ),
        ),
        ("truncated-elf", b"\x7fELF\x02\x01\x01" + bytes(20)),
    ]
    if is_elf:
        forged_cases.extend([
            ("bad-shstrndx", mutate_elf64_shstrndx(orig_root, 0)),
            ("bad-symtab-link", mutate_elf64_section_field(orig_root, 2, 40, 1)),
            ("bad-symtab-info", mutate_elf64_section_field(orig_root, 2, 44, 0)),
            ("bad-rela-link", mutate_elf64_section_field(orig_root, 4, 40, 9)),
            ("bad-rela-info-self", mutate_elf64_section_field(orig_root, 4, 44, 5)),
            ("bad-rela-info-empty", mutate_elf64_section_field(orig_root, 4, 44, 4)),
        ])
        if host_fmt == "elf64-x86_64":
            forged_cases.append(("cross-format-coff-x86_64", cross_win64.read_bytes()))
    if is_coff:
        forged_cases.extend([
            ("cross-format-elf-x86_64", cross_x86_64.read_bytes()),
            ("truncated-coff-140", orig_root[:140]),
            ("coff-text-uninit-flag", mutate_coff64_section_chars(orig_root, 0, 0x80)),
            ("coff-empty-sym-nonzero-ptr", mutate_coff64_zero_sym_nonzero_ptr(orig_root)),
            ("coff-reloc-field-oob-1b", mutate_coff64_first_reloc_va(orig_root, 1)),
        ])
    for label, payload in forged_cases:
        query_doc = json.loads(query_path.read_text())
        stamp = json.loads(stamp_path.read_text())
        root_object.write_bytes(payload)
        forged_digest = sha(root_object)
        query_doc["object_sha256"] = forged_digest
        query_path.write_text(json.dumps(query_doc))
        stamp["files"]["program.o"] = forged_digest
        stamp["files"]["codegen-query.json"] = sha(query_path)
        stamp_path.write_text(json.dumps(stamp))
        _, repaired_header = package(DIRECT)
        require(repaired_header[ROOT_ID]["object"] == units[ROOT_ID]["object"], f"forged {label} header reused")

    # Same header check for forged cached library unit.o + native.json (including
    # truncated COFF64 and cross-format same-ISA payloads with synchronized digests).
    lib_object = Path(units[LIBRARY]["object"]["path"])
    lib_native_path = lib_object.parent / "native.json"
    lib_stamp_path = lib_object.parent / "artifact.json"
    orig_lib_bytes = lib_object.read_bytes()
    lib_forged_cases = [("non-object", b"not-a-mach-o-object" * 4)]
    if is_coff:
        lib_forged_cases.extend([
            ("truncated-coff-140", orig_lib_bytes[:140]),
            ("cross-format-elf-x86_64", cross_x86_64.read_bytes()),
            ("coff-reloc-field-oob-1b", mutate_coff64_first_reloc_va(orig_lib_bytes, 1)),
        ])
    elif host_fmt == "elf64-x86_64":
        lib_forged_cases.append(("cross-format-coff-x86_64", cross_win64.read_bytes()))
    for label, payload in lib_forged_cases:
        lib_native = json.loads(lib_native_path.read_text())
        lib_stamp = json.loads(lib_stamp_path.read_text())
        lib_object.write_bytes(payload)
        forged_lib_digest = sha(lib_object)
        lib_native["sha256"] = forged_lib_digest
        lib_native_path.write_text(json.dumps(lib_native))
        lib_stamp["files"]["unit.o"] = forged_lib_digest
        lib_stamp["files"]["native.json"] = sha(lib_native_path)
        lib_stamp_path.write_text(json.dumps(lib_stamp))
        _, repaired_lib_header = package(DIRECT)
        require(repaired_lib_header[LIBRARY]["object"] == units[LIBRARY]["object"], f"forged library {label} reused")

    llvm_lib_object = None
    for backend, other in (("llvm", DIRECT), (DIRECT, "llvm")):
        _, mixed = package(backend, override=other)
        if other == "llvm":
            llvm_lib_object = Path(mixed[LIBRARY]["object"]["path"]).resolve()
        for owner in (ROOT_ID, LIBRARY):
            for field in ("exports_sha256", "imports_sha256", "constructor_tags_sha256",
                          "runtime_abi", "export_abi", "data_layout"):
                require(mixed[owner][field] == units[owner][field], f"{field} mismatch for {owner}")
            if mixed[owner]["backend"] == "llvm":
                require(mixed[owner]["key"] != units[owner]["key"], "LLVM and direct object cache collision")

    for backend in (DIRECT, "llvm"):
        run(*options, "--backend=mlf-ncg", "--backend-crate", "example/0.1.0/target-test-echo=" + backend,
            "test", "--target", "echo")
        report = json.loads((build / "build-report.json").read_text())
        test, = report["tests"]
        require(test["passed"] and test["backends"] == ["interpreter", backend], "mislabelled test producer")
        require(test["stdout_sha256"] == sha(build / "tests/echo" / (backend + ".stdout")), "wrong test log")

    # Switching the leaf backend changes the path of its checked unfoldings.
    # An identical table can serve an already-built intermediate library, but
    # the new provider must still be admitted before the final link.
    sample = work / "packages"
    for relative in ("", "message", "greeting"):
        directory = ROOT / "examples/packages" / relative
        target = sample / relative
        target.mkdir()
        for item in [directory / "mlf.toml", *directory.glob("*.emlf")]:
            shutil.copyfile(item, target / item.name)
    leaf, consumer = "message/0.1.0/library", "greeting/0.1.0/library"

    def chain(override):
        args = ["--backend-crate", leaf + "=llvm"] if override else []
        run(manager, "--compiler", emlf, "--manifest", sample / "mlf.toml", "--runtime", env["MLF_RUNTIME"],
            "--clang", clang, "--build-dir", build, "--cache-dir", cache, "--jobs", "1", "--backend=mlf-ncg",
            *args, "build", "--target", "hello", "--crate-layout", "multi", "--schedule", "split",
            "--link-mode", "native")
        require(run(build / ("bin/hello" + exe_ext)) == b"Hello, local packages!\n", "transitive link result")
        return {r["crate_id"]: r for r in json.loads((build / "build-report.json").read_text())["codegen"]}

    initial = chain(False)
    switched = chain(True)
    require(switched[leaf]["key"] != initial[leaf]["key"] and not switched[leaf]["cached"], "stale leaf producer")
    require(switched[consumer]["cached"] and switched[consumer]["object"] == initial[consumer]["object"],
            "relocating identical provider bytes recompiled a consumer")
    table = Path(switched[leaf]["object"]["path"]).with_name("unfoldings.mlfu")
    original = table.read_bytes()
    table.write_bytes(original + b"damage")
    repaired = chain(True)
    require(not repaired[leaf]["cached"] and table.read_bytes() == original, "corrupt unfolding table reused")

    # Split a multi-module executable on a fresh cache. Its late object must
    # retain the serial key, and neither direction may recompile on a warm hit.
    multi = work / "multi"
    multi_manifest = manifest(multi, "multi", dependencies={"helper": {"path": "../lib"}},
                              executables={"demo": {"main": "Main.emlf", "modules": {"Extra": "Extra.emlf"}}})
    (multi / "Extra.emlf").write_text("module Extra (value) where\nimport qualified Helper\nvalue = Helper.count 2\n")
    (multi / "Main.emlf").write_text("module Main where\nimport Extra (value)\nmain = printInt value\n")
    fresh = work / "multi-cache"
    products = work / "multi-build"
    local = dict(env)
    local.pop("MLF_BUILD_RUNNER", None)
    # Implicit discovery uses the running executable's directory. A symlink
    # to the manager can resolve back to its original installation.
    split_manager = manager
    helper_name = f"mlf-build-runner{exe_ext}"
    if not same_path(manager.with_name(helper_name), runner):
        pair = work / "split-tools"
        pair.mkdir()
        split_manager = pair / f"mlfpkg{exe_ext}"
        shutil.copy2(manager, split_manager)
        shutil.copy2(runner, pair / helper_name)

    def split(jobs, *backend_options, project=multi_manifest):
        run(split_manager, "--manifest", project, "--compiler", emlf, "--runtime", env["MLF_RUNTIME"],
            "--clang", clang, "--backend=mlf-ncg", *backend_options, "--build-dir", products, "--cache-dir", fresh,
            "--jobs", str(jobs), "--timeout", "120", "build", "--schedule", "split", "--link-mode", "native",
            env_override=local)
        return json.loads((products / "build-report.json").read_text())

    def outputs():
        program = products / f"bin/demo{exe_ext}"
        require(run(program) == b"42\n", "wrong split root output")
        return sha(program), {p.relative_to(fresh): sha(p) for p in fresh.rglob("*.o")}

    first = split(8)
    require(first["scheduler"][0]["helper"]["sha256"] == sha(runner),
            "split scheduler helper does not match --runner")
    dag = {job["id"]: job["dependencies"] for job in first["scheduler"][0]["jobs"]}
    require(dag["check-target-e-demo"] == ["library-prelude-helper"]
            and dag["target-e-demo"] == ["check-target-e-demo", "library-prelude-helper", "native-prelude-helper"],
            "target check must consume only checked providers and join before emission")
    require(len(first["crates"]) == 2 and len(first["target_checks"]) == 1, "duplicate root query accounting")
    require(any(c["job_id"] == "target-e-demo" and "--interface" in c["argv"]
                and "--native-request" in c["argv"] for c in first["commands"]), "missing late native emission")
    def check_accounting(report, check_hit, object_hit):
        check, = report["target_checks"]
        root, = [r for r in report["crates"] if r["job_id"] == "target-e-demo"]
        jobs = Path(report["scheduler"][0]["plan"]).parent / "jobs"
        for row, hit in ((check, check_hit), (root, object_hit)):
            job = jobs / row["job_id"]
            receipt = json.loads((job / "result.json").read_text())
            raw = json.loads((job / "build-report.json").read_text())
            require(receipt["report"] == raw and receipt["result"]["cached"] is hit
                    and row["outer_cached"] is hit and row["validation"]["outer_cached"] is hit,
                    ("lost action cache provenance", row))
            action, = raw["crates"]
            require(action["queries"]["outer_cached"] is hit, "worker query provenance changed")
            if row is root:
                require(action["queries"]["inferred_groups"] == 0, "interface emission reported inference")
        q = root["queries"]
        require(q == check["queries"] and root["query_report"] == check["query_report"]
                and q["outer_cached"] is check_hit and q["group_count"] > 0
                and q["inferred_groups"] == (0 if check_hit else q["group_count"])
                and q["reused_groups"] + q["inferred_groups"] == q["group_count"],
                ("incorrect current root check accounting", check, root))

    check_accounting(first, False, False)
    original = outputs()
    require(not split(1)["commands"], "serial could not reuse late object")
    # Retain artifact entries but force a fresh query plan. Switching the
    # provider backend changes the retained target key, not its checked key.
    shutil.rmtree(fresh / ".queries")
    switched = split(8, "--backend-crate", LIBRARY + "=llvm")
    check_accounting(switched, True, False)
    require(switched["target_checks"][0]["metadata"] == first["target_checks"][0]["metadata"],
            "switching the provider replaced the checked root")
    fresh.rename(work / "first-multi-cache")
    split(1)
    require(outputs() == original, "scheduler changed object keys, object bytes or binary bytes")
    require(not split(8)["commands"], "parallel build recompiled a warm serial root")
    # The serial producer populates the retained object but no check entry.
    shutil.rmtree(fresh / ".queries")
    checked = split(8)
    check_accounting(checked, False, True)
    require(outputs() == original, "checking a retained hit changed outputs")

    # A type-only LLVM provider has no native exports. The direct root must
    # still emit from the checked interface, with the serial artifact key.
    fresh.rename(work / "serial-multi-cache")
    marker = work / "marker"
    manifest(marker, "marker", library={"modules": {"Marker": "Marker.emlf"}})
    (marker / "Marker.emlf").write_text("module Marker (Box(..)) where\ndata Box = Box Int\n")
    mixed = work / "mixed"
    mixed_manifest = manifest(mixed, "mixed", dependencies={"marker": {"path": "../marker"}},
                              executables={"demo": {"main": "Main.emlf", "modules": {"Extra": "Extra.emlf"}}})
    (mixed / "Extra.emlf").write_text("module Extra (value) where\nimport Marker (Box(..))\n"
                                      "unpack (Box x) = x\nvalue = unpack (Box 42)\n")
    (mixed / "Main.emlf").write_text((multi / "Main.emlf").read_text())
    override = ["--backend-crate", "marker/0.1.0/library=llvm"]
    fallback = split(8, *override, project=mixed_manifest)
    check_accounting(fallback, False, False)
    jobs = Path(fallback["scheduler"][0]["plan"]).parent / "jobs"
    provider = json.loads((jobs / "native-prelude-marker/result.json").read_text())["result"]
    require(provider["status"] == "unsupported", "type-only provider unexpectedly emitted native code")
    source, = [c["argv"] for c in fallback["commands"] if c["job_id"] == "check-target-e-demo"]
    late, = [c["argv"] for c in fallback["commands"] if c["job_id"] == "target-e-demo"]
    require(source[1:4] == ["build", "--emit", "checked"] and any(a.endswith("crate.spec") for a in source)
            and all(flag in late for flag in ("--interface", "--cache", "--query-report"))
            and "--native-request" not in late and not any(a.endswith("crate.spec") for a in late),
            ("empty native selection recompiled the root", source, late))
    mixed_outputs = outputs()
    fresh.rename(work / "mixed-multi-cache")
    serial = split(1, *override, project=mixed_manifest)
    require(outputs() == mixed_outputs, "empty native selection changed object keys, objects or binary")
    require(next(b["key"] for b in serial["builds"] if b["job_id"] == "target-e-demo") ==
            next(b["key"] for b in fallback["builds"] if b["job_id"] == "target-e-demo"),
            "empty native selection changed the retained target key")

    # Re-emission from a checked root must work without the source tree. A
    # warm object cache never grants admission to a corrupted checked input.
    helper.unlink()
    main.unlink()
    metadata = Path(units[ROOT_ID]["metadata"])
    query = work / "object-query.json"
    obj_cache = work / "object-cache"

    def emit_cached(triple, fmt):
        cmd = [emlf, "build", "--emit", "object", "--object", output, "--target", triple, "--interface", metadata,
               "--cache", obj_cache, "--query-report", query]
        run(*cmd)
        check_object(output, fmt)
        return json.loads(query.read_text()), sha(output), cmd

    # Verify target-isolated object caching across all four targets (Darwin -> Linux ARM64 ->
    # Linux x86_64 -> Windows x86_64 -> Darwin -> active host) on the same metadata & cache dir.
    q_d1, darwin_digest, _ = emit_cached("arm64-apple-macos", "macho")
    require(not q_d1["input_reused"], "unexpected cold Darwin cache hit")
    q_d2, darwin_digest_2, _ = emit_cached("arm64-apple-macos", "macho")
    require(q_d2["input_reused"] and darwin_digest_2 == darwin_digest, "Darwin object input cache miss")
    q_l1, linux_digest, _ = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
    require(not q_l1["input_reused"] and linux_digest != darwin_digest, "Linux cache collided with Darwin")
    q_l2, linux_digest_2, _ = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
    require(q_l2["input_reused"] and linux_digest_2 == linux_digest, "Linux object input cache miss")
    q_x1, x86_digest, _ = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
    require(not q_x1["input_reused"] and x86_digest not in (darwin_digest, linux_digest), "Linux x86_64 cache collided")
    q_x2, x86_digest_2, _ = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
    require(q_x2["input_reused"] and x86_digest_2 == x86_digest, "Linux x86_64 object input cache miss")
    q_w1, win64_digest, _ = emit_cached("x86_64-pc-windows-gnu", "coff64-x86_64")
    require(not q_w1["input_reused"] and win64_digest not in (darwin_digest, linux_digest, x86_digest),
            "Windows x86_64 cache collided")
    q_w2, win64_digest_2, _ = emit_cached("x86_64-pc-windows-gnu", "coff64-x86_64")
    require(q_w2["input_reused"] and win64_digest_2 == win64_digest, "Windows x86_64 object input cache miss")
    q_d3, darwin_digest_3, _ = emit_cached("arm64-apple-macos", "macho")
    require(q_d3["input_reused"] and darwin_digest_3 == darwin_digest, "Darwin cache evicted by cross-target emission")
    if host_fmt == "elf64-arm64":
        q_l3, digest, command = emit_cached("aarch64-unknown-linux-gnu", "elf64-arm64")
        require(q_l3["input_reused"] and digest == linux_digest, "Linux cache evicted by roundtrip")
    elif host_fmt == "elf64-x86_64":
        q_x3, digest, command = emit_cached("x86_64-unknown-linux-gnu", "elf64-x86_64")
        require(q_x3["input_reused"] and digest == x86_digest, "Linux x86_64 cache evicted by roundtrip")
    elif host_fmt == "coff64-x86_64":
        q_w3, digest, command = emit_cached("x86_64-pc-windows-gnu", "coff64-x86_64")
        require(q_w3["input_reused"] and digest == win64_digest, "Windows x86_64 cache evicted by roundtrip")
    else:
        digest = darwin_digest
        command = [emlf, "build", "--emit", "object", "--object", output, "--target", host_triple, "--interface", metadata,
                   "--cache", obj_cache, "--query-report", query]
    target, plan, request = work / "target.json", work / "plan.json", work / "request.json"

    def rejected_plan(snapshot, providers, expected, emit_target=host_triple):
        target.write_text(json.dumps(snapshot))
        plan.write_text(json.dumps({"format": "MLF-PINNED-NATIVE-DEPENDENCIES-1", "target_sha256": sha(target),
                                    "dependencies": providers}))
        request.write_text(json.dumps({"format": "mlf-native-request-v1", "kind": "program", "target": str(target),
                                       "dependencies": str(plan), "sha256": sha(plan), "report": str(work / "modes.json")}))
        run(emlf, "build", "--emit", "object", "--object", output, "--target", emit_target, "--interface", metadata,
            "--native-request", request, error=expected)
        require(sha(output) == digest, "rejected native request replaced an output")

    snapshot = cold["toolchain"]["native-crate-target"]
    rejected_plan(dict(snapshot, target_triple="x86_64-apple-macos"), [], host_desc)
    rejected_plan(dict(snapshot, target_triple="aarch64-apple-darwinBAD"), [], host_desc)
    rejected_plan(dict(snapshot, target_triple=other_triple), [], host_desc)
    other_layout = "e-m:e-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128" if host_fmt == "macho" else "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32"
    rejected_plan(dict(snapshot, target_triple=other_triple, data_layout=other_layout), [], host_desc)
    rejected_plan(snapshot, [], other_desc, emit_target=other_triple)
    if host_fmt == "elf64-x86_64":
        rejected_plan(dict(snapshot, target_triple="x86_64-pc-windows-gnu"), [], host_desc)
        rejected_plan(snapshot, [], b"Windows x86_64", emit_target="x86_64-pc-windows-gnu")
    elif host_fmt == "coff64-x86_64":
        rejected_plan(dict(snapshot, target_triple="arm64-apple-macos"), [], host_desc)
        rejected_plan(snapshot, [], b"Darwin arm64", emit_target="arm64-apple-macos")
    rejected_plan(dict(snapshot, profile={"mode": "generate"}), [], b"LLVM PGO")
    rejected_plan(snapshot, [{"crate_id": LIBRARY, "object": {"path": str(output), "sha256": digest}}], b"replace")

    # Verify a real non-empty pinned provider is admitted as native for the matching target
    # (both direct and LLVM-emitted) and rejected from native mode when swapped to another
    # target (including same-ISA COFF <-> ELF) or truncated with synchronized SHA-256.
    lib_obj = Path(units[LIBRARY]["object"]["path"]).resolve()
    saved_plan = json.loads((Path(units[ROOT_ID]["object"]["path"]).parent / "native-plan.json").read_text())
    provider_row = next(r for r in saved_plan["dependencies"] if r["crate_id"] == LIBRARY)
    require(same_path(provider_row["object"]["path"], lib_obj), ("unexpected provider object", provider_row))

    def run_pinned(row, out_path, modes_path):
        target.write_text(json.dumps(snapshot))
        plan.write_text(json.dumps({"format": "MLF-PINNED-NATIVE-DEPENDENCIES-1", "target_sha256": sha(target),
                                    "dependencies": [row]}))
        request.write_text(json.dumps({"format": "mlf-native-request-v1", "kind": "program", "target": str(target),
                                       "dependencies": str(plan), "sha256": sha(plan), "report": str(modes_path)}))
        run(emlf, "build", "--emit", "object", "--object", out_path, "--target", host_triple, "--interface", metadata,
            "--native-request", request)
        return json.loads(modes_path.read_text())

    ctrl_modes = run_pinned(provider_row, work / "pinned-control.o", work / "modes-control.json")
    ctrl_dep = {d["dependency"]: d for d in ctrl_modes["dependency_modes"]}[LIBRARY]
    ctrl_obj_paths = [o["path"] for o in ctrl_modes["objects"]]
    require(
        ctrl_dep["mode"] == "native"
        and LIBRARY in ctrl_modes["selected"]
        and any(same_path(p, lib_obj) for p in ctrl_obj_paths),
        ("expected native provider", ctrl_modes),
    )

    if llvm_lib_object is not None:
        llvm_row = dict(provider_row, object={"path": str(llvm_lib_object), "sha256": sha(llvm_lib_object)})
        llvm_modes = run_pinned(llvm_row, work / "pinned-llvm.o", work / "modes-llvm.json")
        llvm_dep = {d["dependency"]: d for d in llvm_modes["dependency_modes"]}[LIBRARY]
        llvm_obj_paths = [o["path"] for o in llvm_modes["objects"]]
        require(
            llvm_dep["mode"] == "native"
            and LIBRARY in llvm_modes["selected"]
            and any(same_path(p, llvm_lib_object) for p in llvm_obj_paths),
            ("same-target LLVM provider rejected", llvm_modes),
        )

    bad_providers = [("cross-target", (cross_darwin if is_elf else (cross_x86_64 if is_coff else cross_linux)).resolve())]
    if host_fmt == "elf64-x86_64":
        bad_providers.append(("coff-x86_64", cross_win64.resolve()))
    elif host_fmt == "coff64-x86_64":
        # Paired exact-end (admitted) vs +1B past section end (rejected) synchronized-digest provider controls.
        exact_end_provider = work / "exact-end-reloc-provider.obj"
        exact_end_provider.write_bytes(mutate_coff64_first_reloc_va(lib_obj.read_bytes(), 0))
        exact_row = dict(provider_row, object={"path": str(exact_end_provider.resolve()), "sha256": sha(exact_end_provider)})
        exact_modes = run_pinned(exact_row, work / "pinned-exact-end.o", work / "modes-exact-end.json")
        exact_dep = {d["dependency"]: d for d in exact_modes["dependency_modes"]}[LIBRARY]
        exact_obj_paths = [o["path"] for o in exact_modes["objects"]]
        require(
            exact_dep["mode"] == "native"
            and LIBRARY in exact_modes["selected"]
            and any(same_path(p, exact_end_provider) for p in exact_obj_paths),
            ("exact-end COFF64 reloc provider rejected", exact_modes),
        )
        bad_providers.append(("macho-arm64", cross_darwin.resolve()))
        trunc_provider = work / "truncated-provider-140.obj"
        trunc_provider.write_bytes(lib_obj.read_bytes()[:140])
        bad_providers.append(("truncated-coff-140", trunc_provider.resolve()))
        oob_reloc_provider = work / "oob-reloc-provider-1b.obj"
        oob_reloc_provider.write_bytes(mutate_coff64_first_reloc_va(lib_obj.read_bytes(), 1))
        bad_providers.append(("coff-reloc-field-oob-1b", oob_reloc_provider.resolve()))
    elif host_fmt == "macho":
        bad_providers.append(("coff-x86_64", cross_win64.resolve()))
    for tag, other_obj in bad_providers:
        bad_row = dict(provider_row, object={"path": str(other_obj), "sha256": sha(other_obj)})
        bad_modes = run_pinned(bad_row, work / f"pinned-wrong-{tag}.o", work / f"modes-wrong-{tag}.json")
        bad_dep = {d["dependency"]: d for d in bad_modes["dependency_modes"]}[LIBRARY]
        bad_obj_paths = [o["path"] for o in bad_modes["objects"]]
        require(
            bad_dep["mode"] != "native"
            and LIBRARY not in bad_modes["selected"]
            and "target mismatch" in bad_dep["reason"],
            (f"wrong-target/corrupt provider ({tag}) accepted as native", bad_modes),
        )
        require(all(not same_path(p, other_obj) for p in bad_obj_paths), (f"wrong object ({tag}) listed", bad_modes))
    for victim in (metadata, Path(units[LIBRARY]["metadata"]).with_suffix(".mlfco")):
        saved = victim.read_bytes()
        victim.write_bytes(saved[:-1])
        try:
            run(*command, error=b"")
            require(sha(output) == digest, "damaged metadata published an object")
        finally:
            victim.write_bytes(saved)
    print("PASS standalone, split, cross-schedule reuse, object repair, mixed links and source-free admission")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emlf", type=Path, required=True)
    parser.add_argument("--mlfpkg", type=Path, required=True)
    parser.add_argument("--runner", type=Path, required=True)
    parser.add_argument("--clang", default="clang")
    with tempfile.TemporaryDirectory(prefix="mlf-direct-package-") as directory:
        exercise(parser.parse_args(), Path(directory).resolve())
