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


def _find_joinrec_cycles(body, label_re):
    """Return matching joinrec labels that form a real CFG cycle and carry a >=2-edge phi ptr."""
    blocks = {}
    cur = 'entry'
    blocks[cur] = []
    for line in body.splitlines():
        m = re.match(r'^([A-Za-z0-9._-]+):\s*(?:;.*)?$', line)
        if m:
            cur = m.group(1)
            blocks.setdefault(cur, [])
        else:
            blocks.setdefault(cur, []).append(line)
    succs = {}
    for lbl, lines in blocks.items():
        targets = []
        for line in lines:
            targets.extend(re.findall(r'\blabel %([A-Za-z0-9._-]+)', line))
        succs[lbl] = targets
    verified = []
    for lbl, lines in blocks.items():
        if not label_re.fullmatch(lbl):
            continue
        # Verify real cycle: lbl is reachable from at least one successor of lbl.
        seen = set()
        stack = list(succs.get(lbl, []))
        has_cycle = False
        while stack:
            node = stack.pop()
            if node == lbl:
                has_cycle = True
                break
            if node not in seen:
                seen.add(node)
                stack.extend(succs.get(node, []))
        if not has_cycle:
            continue
        # Verify SSA phi ptr in this loop header with >= 2 incoming edges.
        has_phi = any(
            ' = phi ptr ' in line and len(re.findall(r'\[\s*[^,\]]+,\s*%[A-Za-z0-9._-]+\s*\]', line)) >= 2
            for line in lines
        )
        if has_phi:
            verified.append(lbl)
    return verified


def check_join_points_ir(ir):
    funcs = _parse_llvm_functions(ir)
    pure_re = re.compile(r'joinrec\.\d+')
    st_re = re.compile(r'joinrec\.st\.\d+')
    io_re = re.compile(r'joinrec\.io\.\d+')
    pure_hits, st_hits, io_hits, tail_join_musttail = [], [], [], []
    for fn, body in funcs:
        p = _find_joinrec_cycles(body, pure_re)
        s = _find_joinrec_cycles(body, st_re)
        io = _find_joinrec_cycles(body, io_re)
        if p:
            pure_hits.append((fn, p))
            require('@mlf.application.inline(' not in body,
                    f'pure joinrec function @{fn} must not allocate @mlf.application.inline')
            if 'musttail call ptr @mlf.worker.' in body:
                tail_join_musttail.append(fn)
        if s:
            st_hits.append((fn, s))
            require('@mlf.application.inline(' not in body,
                    f'ST joinrec function @{fn} must not allocate @mlf.application.inline')
        if io:
            require(fn.startswith('mlf.io.'),
                    f'IO joinrec must be inside @mlf.io.* continuation, found in @{fn}')
            io_hits.append((fn, io))
            require('@mlf.application.inline(' not in body,
                    f'IO joinrec function @{fn} must not allocate @mlf.application.inline')
    require(len(pure_hits) >= 2, 'missing pure/Either/mutual3 joinrec.<N> cycle + 2-edge phi ptr')
    require(len(st_hits) >= 1, 'missing JoinST joinrec.st.<N> cycle + 2-edge phi ptr')
    require(len(io_hits) >= 1, 'missing JoinIO joinrec.io.<N> cycle + 2-edge phi ptr inside @mlf.io.*')
    require(len(tail_join_musttail) >= 1,
            'missing musttail call ptr @mlf.worker.* for recursive worker with local JoinRec arg (P1-1)')
    require('%pad' not in ir,
            'local 3-way mutual joinrec must compile via br+phi without worker %pad')


def check_join_points_ir_negative_control(ir):
    """Negative self-control: removing pure joinrec.<N> while keeping ST/IO must fail check_join_points_ir."""
    stripped = re.sub(r'(?m)^joinrec\.(\d+):', r'stripped.pure.\1:', ir)
    stripped = re.sub(r'%joinrec\.(\d+)\b', r'%stripped.pure.\1', stripped)
    try:
        check_join_points_ir(stripped)
    except ValueError:
        return
    raise ValueError('negative control failed: check_join_points_ir accepted IR with no pure joinrec.<N>')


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
                len(record['continuation_cases']) == 12 and len(record['join_point_cases']) == 40 and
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
    print(str(output / 'receipt.json') + ': passed (66 native results, 2 GC, 2 nonreturning, 8 force, 12 continuation, 40 join-point and 8 multi-closure controls)')


if __name__ == '__main__':
    main()
