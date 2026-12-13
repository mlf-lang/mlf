#!/usr/bin/env python3
"""Ordinary boxed worker tail returns, demand boundaries and GC survival.

Checks independent literal/formula outputs at O0/O2, including deep mutual
recursion, captured values, escaping closures and lazy pattern defaults.
This is a focused gate, not native self-bootstrap or whole-corpus qualification.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path
import re
import shlex
import subprocess
import sys

try:
    import resource
except ImportError:
    resource = None

from test_direct import CommandRunner, authenticate_build, sha
from test_native_string_index import local_c_closure, require, resolve_tool

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tools/shared/fixtures/native/OrdinaryTail.emlf'
PADDED = FIXTURE.with_name('PaddedTail.emlf')
CONTINUATION = FIXTURE.with_name('ContinuationTail.emlf')
JOIN_POINTS = FIXTURE.with_name('JoinPointsTail.emlf')
MULTI_STACK = FIXTURE.with_name('StackArg.emlf')
CAPTURED_STEP = FIXTURE.with_name('captured-step.emlf')
GC_DRIVER = ROOT / 'tools/shared/fixtures/native/ordinary_tail_gc.c'
FORCE_DRIVER = GC_DRIVER.with_name('force_worker_gc.c')
NONRETURNING = 'let rec { loop x = loop x } in do { putStrLn "forcing"; printInt (loop 0) }'
MULTI_DEMAND = """data Box = Box (Int -> Int -> Int)

applyOne box a b =
  case box of {
    Box f ->
      let partial = f a in
      partial b
  }

applyTwo box a b =
  case box of {
    Box f -> f a b
  }

loop box mode n acc =
  if eqInt n 0 then acc
  else
    let delta = if eqString mode "partial" then applyOne box n 1 else applyTwo box n 1 in
    let next = addInt acc delta in
    seq next (loop box mode (subInt n 1) next)

make0 dummy =
  let f = \\x y -> addInt (mulInt x 2) y in
  Box f

make1 cap =
  let f = \\x y -> addInt cap (addInt (mulInt x 2) y) in
  Box f

main = ioBind (getArg 0) (\\kind ->
       ioBind (getArg 1) (\\mode ->
       ioBind (getArg 2) (\\count ->
       ioBind (getArg 3) (\\cap ->
         let box = if eqString kind "zero" then make0 0 else make1 (readInt cap) in
         printInt (loop box mode (readInt count) 0)))))
"""
EIGHT_MIB = 8 * 1024 * 1024


def cases():
    result = []
    for n in [0, 1, 65536, 262144]:
        values = [('mutual', n), ('case', n * (n + 1) // 2),
                  ('capture', n + 17), ('escape', 2 * (n + 17) + 8),
                  ('default-unused', n), ('default-bound', n * (n + 1) // 2)]
        for mode, value in values:
            result.append((f'{mode}-{n}', [mode, str(n), '17'], f'{value}\n'.encode()))
    # The two logical arities share a private physical ABI around their tail cycle.
    for n in [0, 1, 1024, 262144]:
        result.append((f'abi-{n}', ['abi', str(n), '17'], b'41\n'))
    for n in [0, 1, 65536]:
        value = sum(1 + len(str(i)) for i in range(1, n + 1))
        result.append((f'gc-{n}', ['gc', str(n), '17'], f'{value}\n'.encode()))
    return result


def worker_edges(llvm):
    workers = {
        match[1]: (len(re.findall(r'ptr %', match[2])), match[3])
        for match in re.finditer(
            r'^define private ptr @(mlf\.worker\.\d+)\(([^\n]*)\)(?: (?:noinline|optnone))* \{\n(.*?)^\}',
            llvm, re.M | re.S)
    }
    edges = []
    for caller, (arity, body) in workers.items():
        for call in re.finditer(
                r'(?m)^  (%\w+) = (musttail )?call ptr @(mlf\.worker\.\d+)\(([^\n]*)\)\n', body):
            callee, tail = call[3], bool(call[2])
            require(callee in workers, 'worker call lacks definition')
            target_arity = workers[callee][0]
            if tail:
                require(arity == target_arity, 'musttail changes the pointer ABI')
                require(body[call.end():].startswith('  ret ptr ' + call[1] + '\n'),
                        'musttail does not immediately return its result')
            edges.append({'caller': caller, 'callee': callee,
                          'caller_arity': arity, 'callee_arity': target_arity,
                          'musttail': tail})
    require(any(x['musttail'] and x['caller'] == x['callee'] for x in edges),
            'missing recursive tail control')
    require(any(x['musttail'] and x['caller'] != x['callee'] for x in edges),
            'missing cross-worker tail control')
    return edges


def check_win64_multi_transfer(runner, compiler, clang, fixture):
    # Keep all five worker operands live so -O2 cannot discard the stack argument.
    ir = runner.run('emit-' + fixture.stem, [compiler, '--emit-llvm-gc', fixture]).stdout.decode()
    entries = re.findall(r'^define private ptr @(mlf\.multi\.\d+)\(([^)]+)\)[^\n]*\n(.*?)^\}',
                         ir, re.M | re.S)
    targets = [(entry, re.search(r'call ptr @(mlf\.worker\.\d+)\(', body))
               for entry, params, body in entries
               if params.count('ptr ') == 5 and '@mlf.force(ptr %a3)' in body]
    require(len(targets) == 1 and targets[0][1], 'missing fourth-argument demand in multi entry')
    entry, transfer = targets[0]
    worker = transfer[1]
    llvm = runner.output / (fixture.stem + '.ll')
    llvm.write_text(ir)
    runner.receipt['artifacts'][str(llvm)] = sha(llvm)
    for level in ('0', '2'):
        assembly = runner.run(fixture.stem + '-win64-O' + level,
                              [clang, '--target=x86_64-w64-windows-gnu', '-Wno-override-module',
                               '-S', '-O' + level, llvm, '-o', '-']).stdout.decode()
        block = re.search(r'^\.L' + re.escape(entry) + r':[^\n]*\n(.*?)^[ \t]*# -- End function',
                          assembly, re.M | re.S)
        require(block is not None, 'missing Win64 multi entry at O' + level)
        instructions = [line.split('#')[0].strip() for line in block[1].splitlines()
                        if re.match(r'^[ \t]+[a-z]', line)]
        target = r'\s+\.L' + re.escape(worker)
        require(instructions and
                any(re.fullmatch(r'jmpq?' + target, ins) for ins in instructions) and
                not any(re.fullmatch(r'callq?' + target, ins) for ins in instructions) and
                not any(re.fullmatch(r'retq?', ins) for ins in instructions),
                'Win64 multi entry must tail-jump to its worker without calling or returning at O' + level)


def check_padded_workers(llvm):
    definitions = dict(re.findall(r'^define private ptr (@mlf\.worker\.\d+)\(([^\n)]*)\)', llvm, re.M))
    padded = {name: args.count('%pad') for name, args in definitions.items() if '%pad' in args}
    require(bool(padded), 'mixed-arity tail cycle needs a padded worker')
    ordinary = tail = 0
    for line in llvm.splitlines():
        for name, width in padded.items():
            if not re.search(re.escape(name) + r'(?![\w.])', line):
                continue
            if line.startswith('define private ptr ' + name + '('):
                continue
            require('call ptr ' + name + '(' in line, 'padded worker escaped its direct-call ABI')
            args = line.split(name + '(', 1)[1].rstrip(')').split(', ptr ')
            require(len(args) == definitions[name].count('ptr %'), 'incorrect private call width')
            require(args[-width:] == ['null'] * width, 'private padding must be a null pointer')
            if 'musttail call' in line:
                tail += 1
            else:
                ordinary += 1
    require(tail > 0 and ordinary > 0, 'expected both tail and non-tail calls to the padded worker')


def observe_nonreturning(runner, binary):
    seconds = 2
    try:
        completed = subprocess.run([binary], cwd=runner.root, capture_output=True, timeout=seconds)
        code, stdout, stderr = completed.returncode, completed.stdout, completed.stderr
    except subprocess.TimeoutExpired as expired:
        code, stdout, stderr = None, expired.stdout or b'', expired.stderr or b''
    captures = {}
    for suffix, data in [('stdout', stdout), ('stderr', stderr)]:
        path = runner.output / (binary.name + '.' + suffix)
        path.write_bytes(data)
        captures[suffix] = {'path': str(path), 'sha256': sha(path)}
    runner.receipt['nonreturning_cases'].append(
        {'binary': str(binary), 'exit_code': code, 'timeout_seconds': seconds, **captures})
    runner.save()
    require(code is None and stdout == b'forcing\n' and stderr == b'',
            binary.name + ' did not remain live after reaching the recursive demand')


def check_multi_closure_ir(ir):
    require(re.search(r'@mlf\.closure\.const\.\d+ = private local_unnamed_addr constant \{ i32, i32, ptr, ptr, ptr \} \{ i32 41, i32 0, ptr @mlf\.code\.\d+, ptr null, ptr @mlf\.multi\.desc\.\d+ \}, align 16', ir),
            'missing 0-capture static .rodata CLOSURE_MULTI constant')
    require(re.search(r'call ptr @(?:mlf_closure_multi|mlf\.closure\.multi\.inline)\(ptr @mlf\.code\.\d+, ptr %\w+, ptr @mlf\.multi\.desc\.\d+\)', ir),
            'missing 1-capture direct-env CLOSURE_MULTI allocation')
    require('call ptr @mlf_env_new(i64 1)' not in ir,
            'unexpected mlf_env_new(1) when single-capture closures use direct %env')
    require('call ptr @mlf_apply1(' in ir and 'call ptr @mlf_apply2(' in ir,
            'missing demanded single-arg and saturated multi-closure calls')
    entries = re.findall(r'^define private ptr @(mlf\.multi\.\d+)\(([^)]+)\)[^\n]*\n(.*?)^\}',
                         ir, re.M | re.S)
    require(any('musttail call ptr @mlf.code.' in body for _, _, body in entries),
            'missing musttail multi entry for 1-capture anonymous CLOSURE_MULTI')


def _parse_llvm_functions(ir):
    return re.findall(r'^define [^\n]*@([^\s(]+)\([^)]*\)[^\n]*\{\n(.*?)^\}', ir, re.M | re.S)


def _parse_cfg(body):
    """Parse basic blocks, successors, predecessors, and entry-reachable set from an LLVM function body."""
    blocks = {}
    order = []
    cur = None
    for raw_line in body.splitlines():
        line = raw_line.split(';', 1)[0]
        m = re.match(r'^([A-Za-z0-9._-]+):\s*$', line)
        if m:
            cur = m.group(1)
            if cur not in blocks:
                blocks[cur] = []
                order.append(cur)
        else:
            if cur is None:
                cur = 'entry'
                blocks[cur] = []
                order.append(cur)
            blocks[cur].append(line)
    succs = {}
    preds = {lbl: set() for lbl in blocks}
    for lbl, lines in blocks.items():
        targets = []
        for line in lines:
            targets.extend(re.findall(r'\blabel %([A-Za-z0-9._-]+)', line))
        succs[lbl] = targets
        for tgt in targets:
            preds.setdefault(tgt, set()).add(lbl)
    reachable = set()
    if order:
        stack = [order[0]]
        while stack:
            node = stack.pop()
            if node not in reachable:
                reachable.add(node)
                stack.extend(succs.get(node, ()))
    return blocks, succs, preds, reachable


def _find_joinrec_cycles(body, label_re):
    """Return (multi_edge_headers, cycle_headers, reach_from) for matching joinrec labels.
    Every cycle_header is entry-reachable, on a real CFG cycle, and carries a phi ptr
    whose every incoming pred is a real CFG predecessor (with at least one incoming pred
    on the cycle). multi_edge_headers additionally require >=2 incoming phi edges."""
    blocks, succs, preds, reachable = _parse_cfg(body)
    multi_hdrs = []
    cycle_hdrs = []
    reach_from = {}
    for lbl, lines in blocks.items():
        if lbl not in reachable or not label_re.fullmatch(lbl):
            continue
        seen = set()
        stack = list(succs.get(lbl, ()))
        while stack:
            node = stack.pop()
            if node not in seen:
                seen.add(node)
                stack.extend(succs.get(node, ()))
        if lbl not in seen:
            continue
        real_preds = preds.get(lbl, set())
        phi_preds = [
            re.findall(r'\[\s*[^,\]]+,\s*%([A-Za-z0-9._-]+)\s*\]', line)
            for line in lines
            if ' = phi ptr ' in line
        ]
        if not phi_preds:
            continue
        if all(
            bool(in_preds) and all(p in real_preds for p in in_preds) and any(p in seen for p in in_preds)
            for in_preds in phi_preds
        ):
            cycle_hdrs.append(lbl)
            reach_from[lbl] = seen
            if all(len(in_preds) >= 2 for in_preds in phi_preds):
                multi_hdrs.append(lbl)
    return multi_hdrs, cycle_hdrs, reach_from


def _decode_mlf_string_globals(ir):
    """Decode @mlf.bytes.<N> private constant hex strings back to UTF-8 text."""
    out = {}
    for m in re.finditer(r'^(@mlf\.bytes\.\d+)\s*=\s*private unnamed_addr constant \[\d+ x i8\] c"([^"]*)"', ir, re.M):
        sym, raw = m.group(1), m.group(2)
        buf = bytearray()
        i = 0
        while i < len(raw):
            if raw[i] == '\\' and i + 2 < len(raw):
                buf.append(int(raw[i + 1:i + 3], 16))
                i += 3
            else:
                buf.append(ord(raw[i]))
                i += 1
        out[sym] = bytes(buf).rstrip(b'\x00').decode('utf-8', errors='replace')
    return out


def _map_join_point_modes(ir):
    """Map each JoinPointsTail.emlf dispatch mode to its reachable defined LLVM functions."""
    funcs = dict(_parse_llvm_functions(ir))
    str_by_sym = _decode_mlf_string_globals(ir)
    sym_by_str = {text: sym for sym, text in str_by_sym.items()}
    required_modes = (
        'either-foldm', 'st-mapm', 'io-mapm', 'tail-join-arg',
        'p0-6-small', 'p0-6-big', 'bind-sink-st', 'bind-sink-io', 'bind-if-st',
    )
    for mode in required_modes:
        require(mode in sym_by_str, f'missing @mlf.bytes.* global for mode {mode!r}')

    # Locate the dispatch function `run` referencing all required mode string constants.
    sym_pats = {m: re.compile(rf'{re.escape(sym_by_str[m])}(?:\.value)?(?![0-9])') for m in required_modes}
    dispatch_fn = None
    for fn, body in funcs.items():
        if all(sym_pats[m].search(body) for m in required_modes):
            dispatch_fn = fn
            break
    require(dispatch_fn is not None, 'could not locate JoinPointsTail run dispatch function in IR')

    blocks, succs, _, _ = _parse_cfg(funcs[dispatch_fn])

    # Precompute inter-function + static-closure global reference edges.
    global_refs = {}
    for m in re.finditer(r'^@([A-Za-z0-9._-]+)\s*=\s*([^\n]+)$', ir, re.M):
        gsym, rhs = m.group(1), m.group(2)
        gtargets = {ref for ref in re.findall(r'@([A-Za-z0-9._-]+)', rhs) if ref in funcs}
        if gtargets:
            global_refs[gsym] = gtargets

    fn_refs = {}
    for fn, body in funcs.items():
        refs = set()
        for ref in re.findall(r'@([A-Za-z0-9._-]+)', body):
            if ref in funcs and ref != fn:
                refs.add(ref)
            elif ref in global_refs:
                refs.update(global_refs[ref])
        fn_refs[fn] = refs

    def collect_branch_fns(start_lbl, stop_lbl=None):
        seen_blks = set()
        bstack = [start_lbl]
        direct = set()
        while bstack:
            b = bstack.pop()
            if b in seen_blks or b == stop_lbl or b not in blocks:
                continue
            seen_blks.add(b)
            for line in blocks[b]:
                for ref in re.findall(r'@([A-Za-z0-9._-]+)', line):
                    if ref in funcs:
                        direct.add(ref)
                    elif ref in global_refs:
                        direct.update(global_refs[ref])
            for nxt in succs.get(b, ()):
                if nxt != stop_lbl and nxt not in seen_blks:
                    bstack.append(nxt)
        reach = set()
        fstack = list(direct)
        while fstack:
            f = fstack.pop()
            if f in reach:
                continue
            reach.add(f)
            fstack.extend(fn_refs.get(f, ()))
        return reach

    mode_fns = {}
    last_else_lbl = None
    for mode in required_modes:
        pat = sym_pats[mode]
        hit_lbl = None
        for lbl, lines in blocks.items():
            if any(pat.search(ln) for ln in lines):
                hit_lbl = lbl
                break
        require(hit_lbl is not None, f'could not locate dispatch block for mode {mode!r}')
        branch_match = None
        for ln in reversed(blocks[hit_lbl]):
            m = re.search(r'\bbr i1 [^,]+,\s*label %([A-Za-z0-9._-]+),\s*label %([A-Za-z0-9._-]+)', ln)
            if m:
                branch_match = (m.group(1), m.group(2))
                break
        require(branch_match is not None, f'dispatch block {hit_lbl} for mode {mode!r} has no conditional branch')
        yes_lbl, no_lbl = branch_match
        mode_fns[mode] = collect_branch_fns(yes_lbl, stop_lbl=no_lbl)
        if mode == 'bind-if-st':
            last_else_lbl = no_lbl
    require(last_else_lbl is not None, 'could not locate final else branch for mutual3')
    mode_fns['mutual3'] = collect_branch_fns(last_else_lbl)
    return funcs, mode_fns


def _verify_join_points_targets(ir):
    """Verify every JoinPointsTail target mode individually and return verified target map."""
    funcs, mode_fns = _map_join_point_modes(ir)
    pure_re = re.compile(r'joinrec\.\d+')
    st_re = re.compile(r'joinrec\.st\.\d+')
    io_re = re.compile(r'joinrec\.io\.\d+')
    targets = {}

    def verify_single_kind(mode, label_re, require_io_fn=False, min_scc=1):
        hits = []
        for fn in sorted(mode_fns[mode]):
            if require_io_fn and not fn.startswith('mlf.io.'):
                continue
            body = funcs[fn]
            multi_hdrs, cycle_hdrs, reach_from = _find_joinrec_cycles(body, label_re)
            if not multi_hdrs:
                continue
            require('@mlf.application.inline(' not in body,
                    f'mode {mode!r} joinrec function @{fn} must not allocate @mlf.application.inline')
            if min_scc > 1:
                # Require a mutually reachable SCC of >= min_scc distinct joinrec headers
                # containing at least one >=2-edge entry header.
                multi_set = set(multi_hdrs)
                best_scc = []
                for h in cycle_hdrs:
                    scc = [
                        other for other in cycle_hdrs
                        if other == h or (other in reach_from[h] and h in reach_from[other])
                    ]
                    if len(scc) >= min_scc and any(x in multi_set for x in scc):
                        best_scc = scc
                        break
                if len(best_scc) < min_scc:
                    continue
                hdrs = best_scc
            else:
                hdrs = multi_hdrs
            hits.append((fn, hdrs))
        require(bool(hits), f'mode {mode!r} has no verified target function matching {label_re.pattern} (min_scc={min_scc})')
        targets[mode] = hits[0]

    verify_single_kind('either-foldm', pure_re)
    verify_single_kind('st-mapm', st_re)
    verify_single_kind('io-mapm', io_re, require_io_fn=True)
    verify_single_kind('mutual3', pure_re, min_scc=3)
    verify_single_kind('p0-6-small', io_re, require_io_fn=True)
    verify_single_kind('p0-6-big', io_re, require_io_fn=True)
    verify_single_kind('bind-sink-st', st_re)
    verify_single_kind('bind-sink-io', io_re, require_io_fn=True)
    verify_single_kind('bind-if-st', st_re)

    # Verify P1-1 specifically on tail-join-arg's own self-musttail worker carrying a local pure joinrec.
    tail_hits = []
    for fn in sorted(mode_fns['tail-join-arg']):
        if not fn.startswith('mlf.worker.'):
            continue
        body = funcs[fn]
        hdrs, _, _ = _find_joinrec_cycles(body, pure_re)
        if hdrs and re.search(rf'\bmusttail call ptr @{re.escape(fn)}\(', body):
            require('@mlf.application.inline(' not in body,
                    f'tail-join-arg worker @{fn} must not allocate @mlf.application.inline')
            tail_hits.append((fn, hdrs))
    require(bool(tail_hits),
            'mode tail-join-arg missing self-musttail @mlf.worker.* with verified local pure joinrec.<N> (P1-1)')
    targets['tail-join-arg'] = tail_hits[0]

    # Check global invariants on IO joinrec placement and no %pad in mutual3.
    for fn, body in funcs.items():
        _, io_hdrs, _ = _find_joinrec_cycles(body, io_re)
        if io_hdrs:
            require(fn.startswith('mlf.io.'),
                    f'IO joinrec must be inside @mlf.io.* continuation, found in @{fn}')
    mutual_fn, _ = targets['mutual3']
    require('%pad' not in funcs[mutual_fn],
            f'local 3-way mutual joinrec in @{mutual_fn} must compile via br+phi without worker %pad')
    return targets


def check_join_points_ir(ir):
    _verify_join_points_targets(ir)


def check_join_points_ir_negative_control(ir):
    """Per-target negative self-controls: breaking ANY single target mode (one header,
    one self-musttail, or one phi predecessor) while leaving all other targets intact
    must fail check_join_points_ir."""
    targets = _verify_join_points_targets(ir)

    def patch_fn(src_ir, fn_name, transform):
        pat = re.compile(rf'(^define [^\n]*@{re.escape(fn_name)}\([^)]*\)[^\n]*\{{\n)(.*?)(^\}})', re.M | re.S)
        m = pat.search(src_ir)
        require(m is not None, f'negative control could not locate @{fn_name}')
        new_body = transform(m.group(2))
        require(new_body != m.group(2), f'negative control transform was a no-op on @{fn_name}')
        return src_ir[:m.start(2)] + new_body + src_ir[m.end(2):]

    def must_reject(label, bad_ir):
        try:
            check_join_points_ir(bad_ir)
        except ValueError:
            return
        raise ValueError(f'negative control failed: check_join_points_ir accepted {label}')

    # 1) Strip a SINGLE joinrec header in each mode individually (for mutual3, test each of its 3 headers).
    for mode, (fn_name, hdrs) in targets.items():
        probe_hdrs = hdrs if mode == 'mutual3' else hdrs[:1]
        for one_hdr in probe_hdrs:
            bad_ir = patch_fn(
                ir,
                fn_name,
                lambda b, h=one_hdr: re.sub(
                    rf'(?m)^{re.escape(h)}:', 'stripped.hdr:',
                    re.sub(rf'%{re.escape(h)}\b', '%stripped.hdr', b),
                ),
            )
            must_reject(f'single-target header removal on {mode} (@{fn_name} {one_hdr})', bad_ir)

    # 2) Drop ONLY self-musttail on tail-join-arg while keeping its joinrec intact.
    tail_fn, _ = targets['tail-join-arg']
    bad_tail = patch_fn(
        ir,
        tail_fn,
        lambda b, f=tail_fn: re.sub(rf'\bmusttail call ptr @{re.escape(f)}\(', f'call ptr @{f}(', b),
    )
    must_reject(f'dropped self-musttail on tail-join-arg (@{tail_fn})', bad_tail)

    # 3) Forge a non-predecessor label in a phi ptr on either-foldm while keeping header + cycle intact.
    ef_fn, ef_hdrs = targets['either-foldm']
    bad_phi = patch_fn(
        ir,
        ef_fn,
        lambda b: re.sub(r'( = phi ptr [^\n]*,\s*%)[A-Za-z0-9._-]+(\s*\])', r'\1fake.nonpred\2', b, count=1),
    )
    must_reject(f'non-predecessor phi edge on either-foldm (@{ef_fn} {ef_hdrs[0]})', bad_phi)


def run_bounded_stack(runner, name, command, expected):
    # This single-threaded driver launches one command at a time. Read back the
    # soft limit inherited across exec, then restore it before the next tool.
    restore = None
    limit = None
    try:
        if resource is not None and hasattr(resource, 'RLIMIT_STACK'):
            soft, hard = resource.getrlimit(resource.RLIMIT_STACK)
            if soft == resource.RLIM_INFINITY or soft > EIGHT_MIB:
                resource.setrlimit(resource.RLIMIT_STACK, (EIGHT_MIB, hard))
                restore = (soft, hard)
            limit, _ = resource.getrlimit(resource.RLIMIT_STACK)
            require(0 < limit <= EIGHT_MIB, f'{name}: invalid stack limit {limit}')
        else:
            require(sys.platform != 'linux', 'Linux stack controls require RLIMIT_STACK')
        runner.receipt['stack_limits_bytes'][name] = limit
        runner.run(name, command, expected=expected, timeout=120)
    finally:
        if restore is not None:
            resource.setrlimit(resource.RLIMIT_STACK, restore)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', required=True)
    parser.add_argument('--producer-receipt', type=Path)
    parser.add_argument('--clang', default='clang')
    parser.add_argument('--gc-prefix', required=True, type=Path)
    parser.add_argument('--output', required=True, type=Path)
    args = parser.parse_args()
    output = args.output.resolve()
    require(output != ROOT and not ROOT.is_relative_to(output), 'output cannot contain checkout')
    output.mkdir(parents=True, exist_ok=False)
    record = {'complete': False, 'status': 'running', 'commands': [], 'inputs': {},
              'artifacts': {}, 'cases': [], 'gc_cases': [], 'nonreturning_cases': [], 'force_cases': [],
              'scope': 'ordinary boxed worker tail returns and retained heap graphs',
              'continuation_cases': [], 'join_point_cases': [], 'multi_closure_cases': [], 'stack_limits_bytes': {},
              'full_corpus_qualification': False, 'native_toolchain_closure_complete': False,
              'compiler_source_provenance_authenticated': False}

    def save():
        (output / 'receipt.json').write_text(json.dumps(record, indent=2, sort_keys=True) + '\n')

    runner = CommandRunner(ROOT, output, record, save)
    save()
    try:
        compiler = resolve_tool(args.compiler)
        clang, pkg = resolve_tool(args.clang), resolve_tool('pkg-config')
        gc = args.gc_prefix.resolve(strict=True)
        archive = gc / 'lib/libgc.a'
        sources = local_c_closure((ROOT / 'runtime/mlf_runtime.c').resolve())
        inputs = [compiler, clang, pkg, archive, FIXTURE, PADDED, CONTINUATION, JOIN_POINTS, MULTI_STACK, CAPTURED_STEP, GC_DRIVER, FORCE_DRIVER, Path(__file__).resolve(),
                  ROOT / 'tools/shared/test_direct.py',
                  ROOT / 'tools/shared/test_native_string_index.py',
                  *sources, *sorted((gc / 'include').rglob('*.h'))]
        if args.producer_receipt:
            receipt = args.producer_receipt.resolve(strict=True)
            authenticate_build(receipt, compiler.parent)
            inputs.append(receipt)
            record['compiler_source_provenance_authenticated'] = True
        record['inputs'] = {str(path): sha(path) for path in inputs}
        cflags = shlex.split(runner.run('gmp-cflags', [pkg, '--cflags', 'gmp']).stdout.decode())
        libraries = shlex.split(runner.run('gmp-libs', [pkg, '--libs', 'gmp']).stdout.decode())
        record['gmp_flags'] = {'cflags': cflags, 'libraries': libraries}
        result = runner.run('emit', [compiler, '--no-prelude', '--emit-llvm-gc', FIXTURE], timeout=240)
        llvm = output / 'program.ll'
        llvm.write_bytes(result.stdout)
        record['worker_edges'] = worker_edges(result.stdout.decode())
        for fixture in (MULTI_STACK, CAPTURED_STEP):
            check_win64_multi_transfer(runner, compiler, clang, fixture)
        gc_text, count = re.subn(r'(?m)^define i32 @main\(',
                                 'define i32 @tail_program_main(', result.stdout.decode())
        require(count == 1, 'GC harness could not isolate the native main symbol')
        gc_llvm = output / 'gc.ll'
        gc_llvm.write_text(gc_text)
        force = re.search(r'^define private ptr @mlf\.force\.worker\([^\n]*\n(.*?)^\}', gc_text, re.M | re.S)
        require(force and 'call ptr @mlf.force.deferred(' in force[1],
                'worker demand must share the checked deferred path')
        force_llvm = output / 'force.ll'
        force_llvm.write_text(gc_text + """
define ptr @audit_force(ptr %operand) {
  %result = call ptr @mlf.force.worker(ptr %operand)
  ret ptr %result
}
""")
        runtime = output / 'runtime.o'
        runner.run('runtime', [clang, '-O2', '-std=c11', '-I' + str(gc / 'include'),
                   *cflags, '-c', ROOT / 'runtime/mlf_runtime.c', '-o', runtime], timeout=120)
        padded = output / 'mixed-gc.ll'
        mixed = runner.run('emit-padded', [compiler, '--no-prelude', '--emit-llvm-gc', PADDED],
                           timeout=240).stdout.decode()
        check_padded_workers(mixed)
        mixed, found = re.subn(r'(?m)^define i32 @main\(', 'define i32 @tail_program_main(', mixed)
        require(found == 1, 'mixed-arity program main')
        padded.write_text(mixed)
        divergent = output / 'nonreturning.ll'
        divergent.write_bytes(runner.run('emit-nonreturning',
            [compiler, '--emit-llvm', '--expr', NONRETURNING], timeout=120).stdout)
        record['artifacts'][str(divergent)] = sha(divergent)
        continuation_ir = output / 'continuation.ll'
        continuation_ir.write_bytes(runner.run('emit-continuation',
            [compiler, '--no-prelude', '--emit-llvm-gc', CONTINUATION], timeout=240).stdout)
        join_points_ir_text = runner.run('emit-join-points',
            [compiler, '--no-prelude', '--emit-llvm-gc', JOIN_POINTS], timeout=240).stdout.decode()
        check_join_points_ir(join_points_ir_text)
        check_join_points_ir_negative_control(join_points_ir_text)
        join_points_ir = output / 'join-points.ll'
        join_points_ir.write_text(join_points_ir_text)
        multi_source = output / 'multi-demand.emlf'
        multi_source.write_text(MULTI_DEMAND)
        multi_ir_text = runner.run('emit-multi-demand',
            [compiler, '--no-prelude', '--emit-llvm-gc', multi_source], timeout=240).stdout.decode()
        check_multi_closure_ir(multi_ir_text)
        multi_ir = output / 'multi-demand.ll'
        multi_ir.write_text(multi_ir_text)
        record['checked_optimizations'] = []
        for level in ['0', '2']:
            binary = output / ('native-O' + level)
            runner.run('link-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       llvm, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl', '-o', binary], timeout=120)
            for name, arguments, expected in cases():
                runner.run(name + '-O' + level, [binary, *arguments], expected=expected, timeout=120)
                record['cases'].append(name + '-O' + level)
            continuation = output / ('continuation-O' + level)
            runner.run('link-continuation-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       continuation_ir, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl',
                       '-o', continuation], timeout=120)
            for mode in ('first', 'again'):
                for count, stop, expected in [(0, 0, 701), (100000, 0, 701), (100000, 123, -123)]:
                    name = f'continuation-{mode}-{count}-{stop}-O{level}'
                    run_bounded_stack(runner, name, [continuation, mode, str(count), str(stop)],
                                      f'{expected}\n'.encode())
                    record['continuation_cases'].append(name)
            record['artifacts'][str(continuation)] = sha(continuation)
            join_points = output / ('join-points-O' + level)
            runner.run('link-join-points-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       join_points_ir, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl',
                       '-o', join_points], timeout=120)
            depth = 262144
            join_checks = [
                ('either-foldm', depth, -1, depth * (depth + 1) // 2),
                ('either-foldm', depth, 123, -123),
                ('st-mapm', depth, 3, depth * 3),
                ('io-mapm', depth, 3, 2 * ((depth // 2 * 3) % 251)),
                ('mutual3', depth, 7, (depth // 3) * 6 + 1 + 7),
                ('tail-join-arg', depth, 0, 7),
            ]
            for mode, count, salt, expected in join_checks:
                name = f'join-{mode}-{count}-{salt}-O{level}'
                run_bounded_stack(runner, name, [join_points, mode, str(count), str(salt)],
                                  f'{expected}\n'.encode())
                record['join_point_cases'].append(name)
            p0_ok_checks = [
                ('p0-2-lazy', 10, 0, '42\n'),
                ('p0-3-seq', 1, 0, '7\n'),
                ('p0-4-unrun', 10, 0, '9\n'),
                ('p0-4-runst', 10, 0, '1\n'),
                ('p0-6-small', 6, 0, '7\n'),
                ('p0-6-big', 6, 0, '7\n'),
                ('bind-sink-st', 2, 0, '7\n'),
                ('bind-sink-io', 2, 0, '7\n'),
                ('bind-if-st', 2, 0, '7\n'),
            ]
            for mode, count, salt, expected in p0_ok_checks:
                name = f'join-{mode}-{count}-O{level}'
                runner.run(name, [join_points, mode, str(count), str(salt)],
                           expected=expected.encode(), timeout=30)
                record['join_point_cases'].append(name)
            p0_err_checks = [
                ('p0-1-lr', 0, 0, 'LEFT'),
                ('p0-1-rl', 0, 0, 'LEFT'),
                ('p0-1-ok-right', 3, 0, 'RIGHT'),
                ('p0-1-diverge', 0, 0, 'LEFT'),
                ('p0-2-force', 10, 0, 'ST'),
                ('p0-3-seq', 0, 0, 'IO'),
                ('p0-5-newarr', 1, 0, 'invalid array length'),
                ('p0-5-putbytes', 1, 0, 'byte slice out of bounds'),
            ]
            for mode, count, salt, expected_err in p0_err_checks:
                name = f'join-{mode}-{count}-O{level}'
                obs = runner.run(name, [join_points, mode, str(count), str(salt)],
                                 status=1, expected=b'', timeout=30)
                require(expected_err.encode() in obs.stderr,
                        f'{name}: expected {expected_err!r} in stderr, got {obs.stderr!r}')
                record['join_point_cases'].append(name)
            record['artifacts'][str(join_points)] = sha(join_points)
            multi_binary = output / ('multi-demand-O' + level)
            runner.run('link-multi-demand-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       multi_ir, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl',
                       '-o', multi_binary], timeout=120)
            for kind, cap, expected in [('zero', 0, 100000 * 100002), ('one', 7, 100000 * 100009)]:
                for mode in ('partial', 'saturated'):
                    name = f'multi-{kind}-{mode}-100000-O{level}'
                    run_bounded_stack(runner, name,
                                      [multi_binary, kind, mode, '100000', str(cap)],
                                      f'{expected}\n'.encode())
                    record['multi_closure_cases'].append(name)
            record['artifacts'][str(multi_binary)] = sha(multi_binary)
            gc_binary = output / ('gc-O' + level)
            runner.run('link-gc-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       '-I' + str(gc / 'include'), gc_llvm, GC_DRIVER, runtime, archive,
                       *libraries, '-lm', '-lpthread', '-ldl', '-o', gc_binary], timeout=120)
            result = runner.run('collect-O' + level, [gc_binary, 'gc', '65536', '17'],
                                timeout=120, overrides={'MLF_NURSERY': '0',
                                                       'GC_INITIAL_HEAP_SIZE': '16777216',
                                                       'GC_FREE_SPACE_DIVISOR': '64'})
            match = re.fullmatch(rb'382110\ncollections=(\d+)\n', result.stdout)
            require(match is not None and int(match[1]) > 0,
                    'GC control has wrong value or no observed collection')
            nursery_gc = runner.run('collect-nursery-O' + level, [gc_binary, 'gc', '65536', '17'],
                                    timeout=120, overrides={'MLF_GC_VERIFY': '2'})
            require(re.fullmatch(rb'382110\ncollections=\d+\n', nursery_gc.stdout) is not None,
                    'nursery GC control produced wrong value')
            record['gc_cases'].append({'optimization': level, 'collections': int(match[1]),
                                       'interior_pointers': False})
            mixed_binary = output / ('mixed-O' + level)
            runner.run('link-mixed-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       '-I' + str(gc / 'include'), padded, GC_DRIVER, runtime, archive,
                       *libraries, '-lm', '-lpthread', '-ldl', '-o', mixed_binary], timeout=120)
            for steps, expected in [('65536', '11'), ('65537', '13')]:
                name = 'mixed-' + steps + '-O' + level
                obs = runner.run(name, [mixed_binary, steps, 'xyz'], timeout=120,
                                 overrides={'MLF_NURSERY': '0',
                                            'GC_INITIAL_HEAP_SIZE': '1048576',
                                            'GC_FREE_SPACE_DIVISOR': '64'})
                result = re.fullmatch(rb'(\d+)\ncollections=(\d+)\n', obs.stdout)
                require(result and result[1].decode() == expected and int(result[2]) > 0,
                        'mixed-arity tail transfer lost a live value or failed to collect')
                obs_n = runner.run(name + '-nursery', [mixed_binary, steps, 'xyz'], timeout=120,
                                   overrides={'MLF_GC_VERIFY': '2'})
                res_n = re.fullmatch(rb'(\d+)\ncollections=\d+\n', obs_n.stdout)
                require(res_n and res_n[1].decode() == expected,
                        'mixed-arity tail transfer lost a live value under nursery VERIFY=2')
                record['cases'].append(name)
            record['artifacts'][str(mixed_binary)] = sha(mixed_binary)
            divergent_binary = output / ('nonreturning-O' + level)
            runner.run('link-nonreturning-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       divergent, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl',
                       '-o', divergent_binary], timeout=120)
            observe_nonreturning(runner, divergent_binary)
            force_binary = output / ('force-O' + level)
            runner.run('link-force-O' + level, [clang, '-O' + level, '-Wno-override-module',
                       '-I' + str(ROOT / 'runtime'), '-I' + str(gc / 'include'), force_llvm,
                       FORCE_DRIVER, runtime, archive, *libraries, '-lm', '-lpthread', '-ldl',
                       '-o', force_binary], timeout=120)
            failures = [('null', b'Runtime: missing runtime value\n'),
                        ('hole', b'Runtime: cyclic evaluation of a recursive binding\n'),
                        ('cycle', b'Runtime: cyclic evaluation of a recursive binding\n')]
            for mode, diagnostic in [('check', b''), *failures]:
                name = 'force-' + mode + '-O' + level
                result = runner.run(name, [force_binary, mode], status=1 if diagnostic else 0,
                                    expected=b'' if diagnostic else b'ok\n', timeout=30)
                require(result.stderr == diagnostic, 'worker force changed its diagnostic')
                record['force_cases'].append(name)
            record['artifacts'][str(force_binary)] = sha(force_binary)
            record['checked_optimizations'].append('native-o' + level)
            for path in [binary, gc_binary, divergent_binary]:
                record['artifacts'][str(path)] = sha(path)
        for path in [llvm, gc_llvm, force_llvm, padded, continuation_ir, join_points_ir, multi_source, multi_ir, runtime]:
            record['artifacts'][str(path)] = sha(path)
        require(len(record['cases']) == 66 and len(record['gc_cases']) == 2 and
                len(record['nonreturning_cases']) == 2 and len(record['force_cases']) == 8 and
                len(record['continuation_cases']) == 12 and len(record['join_point_cases']) == 46 and
                len(record['multi_closure_cases']) == 8 and
                len(record['stack_limits_bytes']) == 32,
                'execution inventory differs')
        record.update(complete=True, status='passed')
    except BaseException as error:
        record.update(complete=False, status='failed', error=type(error).__name__ + ': ' + str(error))
        raise
    finally:
        for path, digest in {**record['inputs'], **record['artifacts']}.items():
            require(sha(path) == digest, 'input/artifact changed: ' + path)
        save()
    print(str(output / 'receipt.json') + ': passed (66 native results, 2 GC, 2 nonreturning, 8 force, 12 continuation, 46 join-point and 8 multi-closure controls)')


if __name__ == '__main__':
    main()
