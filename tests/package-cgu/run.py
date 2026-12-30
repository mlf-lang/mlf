#!/usr/bin/env python3
"""Linux x86-64 integration suite for the standalone Package.Cgu* modules.

Run --prepare once, then use separate --output directories for each producer
and stack size.  The fixture uses ordinary C objects, not the 7A partitioner.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import contextlib
import fcntl
import hashlib
import json
import os
from pathlib import Path
import resource
import shlex
import shutil
import signal
import struct
import subprocess
import time


LINUX = 'x86_64-unknown-linux-gnu'
TARGETS = [LINUX, 'aarch64-unknown-linux-gnu', 'arm64-apple-macos', 'arm64-apple-darwin',
           'x86_64-pc-windows-msvc', 'x86_64-pc-windows-gnu']
COUNT = 512
HERE = Path(__file__).resolve().parent


def require(condition, detail):
    if not condition:
        raise RuntimeError(detail)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def digest(path):
    return sha(path.read_bytes())


def frame(*fields):
    # Independent encoder, including UTF-8, nested vectors and natural ordinals.
    def word(n):
        return struct.pack('>I', n)
    def encode(x):
        if isinstance(x, bytes):
            return x
        if isinstance(x, int):
            return word(x)
        if isinstance(x, str):
            return x.encode('utf-8')
        return frame(*x)
    return word(len(fields)) + b''.join(word(len(b)) + b for b in map(encode, fields))


def helper_key(roots):
    fields = ['v1', 'a' * 64, 'checker1', 'ncg1', LINUX, 'ELF', 'layout', 'le',
              ['sse2'], 'pic', ['-g'], 'v10', 'MSM1']
    witness = sha(frame('mlf.helper-producer/v1', fields))
    return sha(frame('mlf.helpers/v1', witness, sorted(set(roots))))


def keys():
    stamp = 'a' * 64

    def port(k):
        return [k, 'g.' + k, 'Int', 'value', [], 'exposed', ['grant'], [], [], 'miss', ['getter']]

    def product(mode, helpers, a='a', b='b', win=False):
        env = ['v1', stamp, 'checker1', 'ncg1', TARGETS[-1] if win else LINUX,
               'COFF' if win else 'ELF', 'layout', 'le', ['sse2'], 'pic', ['-g'],
               'v10', 'MSM1', helpers + 'Helpers', mode,
               'M2-k1-3' if win else 'M2-k1-4']
        local = ['demo', ['scc'], stamp, ['closed'],
                 [[0, port(a)], [1, port(b)]], [[0, port('x'), [0, 1]]]]
        return sha(frame('mlf.wp/v1', env, stamp, [local], [port('a'), port('b')]))

    return [product(m, 'Local') for m in ['M1', 'M2', 'M3']] + [
        product('M2', 'Shared'), product('M2', 'Shared', 'b', 'a'),
        product('M2', 'Shared', win=True),
        helper_key(['a', 'b']),
        sha(frame('雪', 'x\0y', b'\1', 300, ['', 'abc']))]


def object_name(i):
    return f"unit {i:03d} # ' \" \\ 雪 " + 'x' * 82 + '.o'


def prepare(root, clang):
    root.mkdir()
    def compile_one(name, source):
        subprocess.run([clang, '-O2', '-ffunction-sections', '-x', 'c', '-', '-c', '-o', root / name],
                       input=source.encode(), check=True)
    def init_name(i):
        return f'mlf_u_{i:064d}_init'

    def emit(i, name=None, delta=0):
        prior = f'extern int part{i-1}(void);\n' if i else ''
        previous = f'part{i-1}()+' if i else ''
        compile_one(name or object_name(i), prior +
                    f'int part{i}(void) {{return {previous}{i+delta};}}\n'
                    f'void *{init_name(i)}(void) {{return (void *)(long)part{i}();}}\n')
    with ThreadPoolExecutor(max_workers=4) as pool:
        list(pool.map(emit, range(COUNT)))
    emit(13, 'new.o', 1000)
    compile_one('runtime.o', 'extern int tail(void); int support(void) {return tail();}\n')
    compile_one('runtime-v2.o', 'extern int tail(void); int support(void) {return tail()+7;}\n')
    compile_one('core.o', 'extern int sys(void); int support(void) {return sys();}\n')
    compile_one('core-v2.o', 'extern int sys(void); int support(void) {return sys()+7;}\n')
    compile_one('sys.o', 'extern int tail(void); int sys(void) {return tail();}\n')
    compile_one('sys-v2.o', 'extern int tail(void); int sys(void) {return tail()+3;}\n')
    compile_one('tail.o', 'int tail(void) {return 2;}\n')
    compile_one('tail-v2.o', 'int tail(void) {return 6;}\n')
    for unit in ['tail', 'tail-v2', 'sys', 'sys-v2', 'core', 'core-v2']:
        subprocess.run(['ar', 'rcsD', root / (unit + '.a'), root / (unit + '.o')], check=True)
    compile_one('mlf_helpers.o', 'int helper(void) {return 1;}\n')
    decls = ''.join(f'extern void *{init_name(i)}(void);\n' for i in range(COUNT))
    inits = ''.join(f'value = {init_name(i)}();\n' for i in range(COUNT))
    compile_one('glue.o', '#include <stdio.h>\n' + decls +
                'extern int support(void), helper(void);\n'
                'void *mlf_entry(void){void *value;\n' + inits + 'return value;}\n'
                'int main(int argc, char **argv){int total=helper()+support()+(int)(long)mlf_entry();\n'
                'printf("%d\\n",total);return 0;}\n')


def win_tokens(line):
    # Independent Microsoft CRT decoder. All test paths are one token per line.
    out, quoted, slash = '', False, 0
    for c in line:
        if c == '\\':
            slash += 1
            continue
        if c == '"':
            out += '\\' * (slash // 2)
            if slash % 2:
                out += '"'
            else:
                quoted = not quoted
        else:
            require(quoted or not c.isspace(), line)
            out += '\\' * slash + c
        slash = 0
    require(not quoted, line)
    return out + '\\' * slash


def check_rsp(grammar, paths, blob):
    text = blob.decode()
    if grammar == 'windows':
        golden = ''.join(subprocess.list2cmdline([s]) + '\n' for s in paths)
        actual = [win_tokens(line) for line in text.splitlines()]
    else:
        golden = ''.join('"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"\n' for s in paths)
        actual = shlex.split(text, comments=False)
    require(golden == text and paths == actual and len(blob) > 42000, (grammar, len(blob)))


def limited_file():
    signal.signal(signal.SIGXFSZ, signal.SIG_IGN)
    resource.setrlimit(resource.RLIMIT_FSIZE, (128, 128))


def flip(path):
    old = path.stat()
    data = bytearray(path.read_bytes())
    data[-1] ^= 1
    path.write_bytes(data)
    os.utime(path, ns=(old.st_atime_ns, old.st_mtime_ns))
    require((path.stat().st_size, path.stat().st_mtime_ns) == (old.st_size, old.st_mtime_ns), path)


class Test:
    def __init__(self, args):
        self.probe = args.probe.resolve(strict=True)
        self.root = args.output.resolve()
        self.root.mkdir()
        self.fixture = args.fixture.resolve(strict=True)
        self.clang = args.clang
        self.log = self.root / 'cases.jsonl'
        self.stack = resource.getrlimit(resource.RLIMIT_STACK)
        require(self.stack == (args.stack * 1024,) * 2, self.stack)

    def record(self, case, **data):
        with self.log.open('a') as log:
            print(json.dumps(dict(case=case, **data), sort_keys=True), file=log)

    def run(self, *args, bad=False, env=None, limit=False):
        p = subprocess.run([self.probe, *map(str, args)], env=env, capture_output=True,
                           timeout=900 if args[0] == 'self' else 120,
                           preexec_fn=limited_file if limit else None)
        trace = dict(command=list(map(str, args)), exit=p.returncode, limit=limit,
                     stderr=p.stderr.decode(errors='replace')[-600:], stdout=sha(p.stdout))
        with (self.root / 'commands.jsonl').open('a') as log:
            print(json.dumps(trace, sort_keys=True), file=log)
        require(p.returncode == int(bad), (args, p.returncode, p.stderr[-600:], p.stdout[:90]))
        return p.stderr.decode() if bad else p.stdout.decode().rstrip('\n')

    def contracts(self):
        factory = self.run('installed', self.root / 'factory').splitlines()
        require(factory == ['reject ' + case for case in (
            'logical-symbol', 'boxed-v2', 'direct-workers', 'direct-imports',
            'empty-factory', 'producer-abi', 'double-hash', 'stray-unfoldings',
        )] + ['installed boxed/3'], factory)
        result = self.run('self')
        require(result.count('preflight ') == 5 and 'self 26000' in result, result)
        require(result.splitlines().count('reject win64-origin') == 1, 'Win64 probe origin')
        deep = '雪'
        for _ in range(63):
            deep = [deep]
        nested = frame([], deep, 0xffffffff, b'\0')
        require(f'nested {len(nested)} {sha(nested)}' in result.splitlines()
                and 'reject nested-budget' in result.splitlines(), 'nested frame bytes and budget')
        for phase in ('simulate', 'serial', 'parallel'):
            require(f'{phase} CGU[25999]: last' in result, phase)
        for label in ('one-short', 'empty-header', 'site-short', 'helper-image', 'helper-flags', 'helper-gc',
                      'init-dead', 'init-hidden', 'init-direct', 'init-pin', 'init-call',
                      'glue-main-abi', 'glue-entry-abi', 'helper-init', 'helper-getter', 'helper-main',
                      'helper-entry', 'helper-runtime-abi',
                      'glue-business', 'arity-zero', 'arity-five', 'mixed-args', 'scalar', 'scalar-result',
                      'multi-result', 'runtime-init', 'init-repeat', 'init-reverse', 'init-absent', 'init-missing'):
            require(result.splitlines().count('reject ' + label) == 5, label)
        require(result.splitlines().count('reject helper-nonwin-probe') == 4, 'non-Win64 helper probe')
        for label in ('helper-win64-origin', 'win64-cap', 'slot-as-body', 'missing-worker', 'negative-worker-arity',
                      'caller-grant', 'empty-wp-helpers', 'empty-helpers', 'local-helpers'):
            require(result.splitlines().count('reject ' + label) == 1, label)
        _, key, actual = next(line.split() for line in result.splitlines() if line.startswith('manifest '))
        receipt = frame('mlf.object/v1', 'mlf.wp/v1', key, 'a' * 64, 'a' * 64, 4096,
                        [['Public', ['test', 'test', [], ['i32']]], ['Local', ['local', 'local', [], ['i32']]]],
                        [['run', 'origin', ['LGc', 'i64'], ['LGc']]], ['call'], ['local'], 3, 168, ['test'],
                        ['getter'], ['init'], ['mlf_nursery_base'], [['37', 'owner']], LINUX, 'MSM1', 'v10')
        require(sha(receipt) == actual and 'reject helper-receipt' in result, 'full receipt')
        (self.root / 'golden.manifest').write_bytes(receipt)
        observed = self.run('keys').splitlines()
        require(observed == keys() and len(set(observed)) == len(observed), observed)
        self.record('contracts', self_test=result.splitlines(), keys=observed, stack=self.stack)
        for index, (profile, disabled, env, target, grant) in enumerate([
                ('release', 0, '1', LINUX, 1), ('dev', 1, '1', LINUX, 1),
                ('dev', 0, '0', LINUX, 1), ('dev', 0, '1', LINUX, 0),
                ('dev', 0, '1', 'unsupported', 1), ('dev', 0, '1', TARGETS[-2], 1),
                ('dev', 0, '1', LINUX, 1), ('dev', 0, '', 'arm64-apple-macos', 1),
                ('dev', 0, '1', 'aarch64-apple-darwin21.4', 1), ('dev', 0, '1', TARGETS[-1], 1)]):
            path = self.root / f'track{index}'
            line = self.run('track', profile, disabled, target, grant, path, env=dict(os.environ, MLF_INCREMENTAL=env))
            require(line == ('dev' if index >= 6 else 'whole') and path.exists() == (index >= 6), line)
            self.record('track', index=index, outcome=line, created=path.exists())
        for value in ['2', 'false']:
            path = self.root / f'bad-env-{value}'
            error = self.run('track', 'dev', 0, LINUX, 1, path, bad=True, env=dict(os.environ, MLF_INCREMENTAL=value))
            require(error.strip() == 'invalid MLF_INCREMENTAL value (expected 0 or 1): ' + value and not path.exists(), error)
            self.record('invalid-env', value=value, diagnostic=error)

    def responses(self):
        for target, expected in zip(TARGETS, [
                '-Wl,--gc-sections -Wl,@objects.rsp', '-Wl,--gc-sections -Wl,@objects.rsp',
                '-Wl,-dead_strip @objects.rsp', '-Wl,-dead_strip @objects.rsp',
                '-fuse-ld=lld -Wl,/timestamp:0 -Wl,@objects.rsp',
                '-fuse-ld=lld -Wl,--no-insert-timestamp -Wl,@objects.rsp']):
            flags = self.run('flags', target)
            require(flags == expected, flags)
            self.record('flags', target=target, flags=flags)
        for grammar in ['gnu', 'windows']:
            # One argv token, passed intact. In particular no lines() adapter.
            path = 'dir name/\n#雪/"x\\end\\'
            data = self.run('one', grammar, path)
            if grammar == 'windows':
                require(data == subprocess.list2cmdline([path]) and win_tokens(data) == path, data)
            else:
                require(data == '"' + path.replace('\\', '\\\\').replace('"', '\\"') + '"' and
                        shlex.split(data, comments=False) == [path], data)
            self.record('newline', grammar=grammar, path=path, encoded=data)
        # Both host grammars for MinGW. The MSVC row exercises encoding only.
        for i, target in enumerate(TARGETS + [TARGETS[-1]]):
            grammar = 'windows' if i in (4, 5) else 'gnu'
            prefix = r'\\server\share\path with space' if i == 4 else r'C:\long path\src' if i >= 5 else '/long path'
            paths = [prefix + '/' + object_name(n) for n in range(COUNT)]
            paths += [prefix + '/a\\\\\\"b', prefix + '/end\\\\', prefix + '/' + 'x' * 249, prefix + "/#'雪"]
            file = self.root / f'paths-{i}'
            file.write_text('\n'.join(paths) + '\n')
            data = (self.run('rsp', grammar, file) + '\n').encode()
            check_rsp(grammar, paths, data)
            (self.root / f'{i}.rsp').write_bytes(data)
            self.record('rsp', target=target, grammar=grammar, size=len(data), count=len(paths), sha=sha(data))

    def contention(self, lock, args):
        with contextlib.ExitStack() as owned:
            with lock.open('r+b') as held:
                fcntl.lockf(held, fcntl.LOCK_EX)
                children = [owned.enter_context(subprocess.Popen(
                    [self.probe, *args], stdout=subprocess.PIPE, stderr=subprocess.PIPE)) for _ in range(2)]
                # Require two distinct live waiters. No fixed-delay guess.
                deadline = time.monotonic() + 25
                while True:
                    rows = Path('/proc/locks').read_text().splitlines()
                    blocked = {int(r.split()[5]) for r in rows if ' -> POSIX ' in r
                               and r.split()[6].endswith(':' + str(lock.stat().st_ino))}
                    if all(p.pid in blocked for p in children):
                        break
                    require(all(p.poll() is None for p in children) and time.monotonic() < deadline, rows[-8:])
                    time.sleep(.01)
            for p in children:
                out, err = p.communicate(timeout=30)
                require(p.returncode == 0, (p.returncode, out, err))
            self.record('contention', waiters=[p.pid for p in children],
                        locks=[r for r in rows if any(str(p.pid) in r for p in children)])

    def cache(self, pool):
        root = self.root / 'cache'
        # Each mode gets a private copy for hardlink tests.
        source = self.root / (pool + '.source')
        shutil.copyfile(self.fixture / ('mlf_helpers.o' if pool == 'helpers' else 'new.o'), source)
        original = digest(source)

        def use(action, **kwargs):
            return self.run('cache', action, root, source, pool, **kwargs)

        def hit(state='hit'):
            require(use('get') == state, (state, pool))

        hit('miss')
        path = Path(use('put'))
        slot = path.parent
        lock, record = slot / '.lock', slot / 'manifest'
        inode = lock.stat().st_ino
        require(path.name == ('mlf_helpers.o' if pool == 'helpers' else 'unit.o'), path)
        require(digest(path) == original and use('drift') == 'miss', 'record mismatch')
        hit()
        manifest = record.read_bytes()
        defs = [['Public', ['helper', 'helper', [], ['i32']]]] if pool == 'helpers' else []
        domain = ['mlf.helpers/v1', ['helper']] if pool == 'helpers' else 'mlf.wp/v1'
        expected = frame('mlf.object/v1', domain, slot.name, 'a' * 64, original,
                         source.stat().st_size, defs, [], [], [], 0, 0, [], [], [], [], [],
                         LINUX, 'MSM1', 'v10')
        require(expected == manifest, 'noncanonical or incomplete receipt')
        (self.root / f'{pool}.manifest').write_bytes(manifest)
        checks = []
        for label, target, change in [
                ('same-size-mtime', path, flip), ('oversize', path, lambda p: p.write_bytes(p.read_bytes() + b'!')),
                ('no-object', path, Path.unlink), ('no-manifest', record, Path.unlink),
                ('truncated', record, lambda p: p.write_bytes(b'!')), ('flip-manifest', record, flip)]:
            change(target)
            hit('miss')
            use('put')
            hit()
            checks.append(label)
        dirty = slot / '.stage-0123456789ab'
        dirty.mkdir()
        unexpected = dirty / 'not-a-stage-file'
        unexpected.write_bytes(b'must survive')
        use('put', bad=True)
        require(unexpected.read_bytes() == b'must survive', dirty)
        unexpected.unlink()
        stage_file = dirty / path.name
        os.link(source, stage_file)
        use('gc', bad=True)
        require(stage_file.samefile(source) and digest(source) == original, 'staging alias')
        stage_file.unlink()
        stage_file.write_bytes(b'partial')
        checks.extend(['unknown-stage', 'protected-stage', 'owned-stage'])
        hit()
        require(not dirty.exists(), dirty)
        use('bad')
        hit()
        fault = use('put', bad=True, limit=True)
        require('CGU write failed' in fault, fault)
        hit()
        require(not list(slot.glob('.stage-*')), slot)
        for label, target, peer, symlink in [
                ('object-symlink', path, source, True), ('object-hardlink', path, source, False),
                ('pair-hardlink', record, path, False), ('lock-link', lock, source, True),
                ('manifest-lock', record, lock, False)]:
            backup = target.with_suffix('.saved')
            target.rename(backup)
            try:
                if symlink:
                    target.symlink_to(peer)
                else:
                    os.link(peer, target)
                use('put', bad=True)
                use('get', bad=True)
                require(digest(source) == original, 'damaged input')
            finally:
                target.unlink()
                backup.rename(target)
            hit()
            checks.append(label)
        ancestor = self.root / f'{pool}-alias'
        ancestor.symlink_to(root, target_is_directory=True)
        self.run('cache', 'put', ancestor / 'new', source, pool, bad=True)
        require(not (root / 'new').exists(), 'created through a parent alias')
        checks.append('parent-alias')
        self.contention(lock, ['cache', 'put', root, source, pool])
        hit()
        use('live')
        hit()
        use('gc')
        hit('miss')
        require(not path.exists() and not record.exists() and lock.stat().st_ino == inode, 'gc')
        use('put')
        hit()
        require(record.read_bytes() == manifest and lock.stat().st_ino == inode, 'unstable slot')
        self.record('cache', pool=pool, key=slot.name, object=original, manifest=sha(manifest), fault=fault,
                    size=source.stat().st_size, lock=inode, checks=checks, gc='live-dead-rebuild')

    def scheduler(self):
        for j, cap, failures in [(1, 64, ''), (2, 64, ''), (4, 64, ''), (8, 64, ''),
                                 (8, 8, ''), (1, 64, '1,14'), (2, 64, '1,14,15'),
                                 (4, 64, '1,12,14,15'), (8, 64, '1,9,15')]:
            path = self.root / f'j{j}-{cap}-{failures or "success"}'
            path.mkdir()
            width = min(j, cap // 4)
            (path / 'width').write_text(str(width))
            result = self.run('schedule', HERE / 'worker.py', path, j, cap, failures, bad=bool(failures))
            if failures:
                require('CGU[1]: ' + ('inline' if j == 1 else 'exit 11, cleanup 0') in result, result)
            else:
                require(result == ','.join(map(str, range(16))), result)
            for tmp in path.glob('.*.tmp'):
                # A worker cancelled before publishing its start still has
                # to be reaped. Its unique temporary name records the PID.
                pid = int(tmp.name.split('.')[2])
                require(failures and not Path(f'/proc/{pid}').exists(), tmp)
                tmp.unlink()
            observations = []
            for start in path.glob('*.start'):
                pid, begin, stack = json.loads(start.read_text())
                end = start.with_suffix('.end')
                finish = int(end.read_text()) if end.exists() else None
                require(not Path(f'/proc/{pid}').exists(), f'child {pid} still alive')
                observations.append([int(start.stem), pid, begin, finish, stack])
            if j == 1:
                require(not observations and not list(path.glob('*.out')), path)
            elif not failures:
                require(len(observations) == 16 and all(r[3] for r in observations), observations)
                live = max(sum(a <= t < b for _, _, a, b, _ in observations)
                           for _, _, t, _, _ in observations)
                require(live == width and min(observations, key=lambda r: r[3])[0] == 15, observations)
                require(set(range(16-width, 16)) == {r[0] for r in sorted(observations, key=lambda r: r[2])[:width]}, 'LPT')
            if failures == '1,9,15':
                require(any(i == 14 and end is None for i, _, _, end, _ in observations), 'in-flight cancellation')
                require(any(i == 9 and end is not None for i, _, _, end, _ in observations), 'higher failure')
            require(all(tuple(stack) == self.stack for *_, stack in observations), 'worker stack')
            self.record('schedule', j=j, cap=cap, failures=failures, result=result, workers=sorted(observations))

    def real_links(self):
        files = [self.fixture / object_name(i) for i in range(COUNT)]
        files[13] = self.root / object_name(13)
        shutil.copyfile(self.fixture / object_name(13), files[13])
        glue, runtime, shared = [self.fixture / name for name in ['glue.o', 'runtime.o', 'mlf_helpers.o']]
        runtime_copy = self.root / 'runtime.o'
        tail, core, sys = [self.root / name for name in ['libtail.a', 'core.a', 'sys.a']]
        inputs = self.root / 'inputs'
        slot = self.root / 'link'
        published = [slot / name for name in ['program', 'objects.rsp', 'link.json']]
        program, rsp, receipt = published

        def select(provider, objects):
            inputs.write_text('\n'.join(map(str, [provider, glue, shared, *objects])) + '\n')

        def snapshot():
            return {p.name: [digest(p), p.stat().st_mtime_ns] for p in published}

        for linker in ['bfd', 'lld']:
            llvm = Path(shutil.which('ld.' + linker)).resolve()
            identity = sha(frame(digest(self.clang), digest(llvm)))
            shutil.copyfile(self.fixture / object_name(13), files[13])
            shutil.copyfile(runtime, runtime_copy)
            for name, dest in [('tail', tail), ('core', core), ('sys', sys)]:
                shutil.copyfile(self.fixture / (name + '.a'), dest)
            select(runtime_copy, files)
            paths = [*files, shared, glue, runtime_copy]
            before = [(digest(p), p.stat().st_mtime_ns) for p in paths]
            versions, faults = [], {}

            def link(expected, delta=0, driver=None, placement='post', error=None, operands=()):
                old = snapshot() if error or expected == 'retained' else None
                started = time.monotonic_ns()
                value = self.run('link', slot, inputs, driver or self.clang, linker, identity,
                                 placement, *operands, bad=bool(error))
                elapsed = time.monotonic_ns() - started
                require(not list(slot.glob('.stage-*')), slot)
                if error:
                    require(error in value, (expected, error, value))
                    faults[expected] = dict(before=old, after=snapshot(), diagnostic=value)
                else:
                    require(expected == value, (expected, value))
                if old:
                    require(old == snapshot(), (expected, 'publication changed'))
                answer = subprocess.check_output([program], text=True, timeout=10).strip()
                require(answer == str(sum(range(COUNT)) + 3 + delta), (expected, answer))
                versions.append([expected, digest(program), program.stat().st_mtime_ns, answer, elapsed])

            link('relinked')
            link('retained')
            shutil.copyfile(self.fixture / 'new.o', files[13])
            after = [(digest(p), p.stat().st_mtime_ns) for p in paths]
            require([i for i, pair in enumerate(zip(before, after)) if pair[0] != pair[1]] == [13], 'edit')
            link('relinked', 1000)
            link('retained', 1000)
            require(versions[0][1] != versions[2][1], 'stale program')
            flip(program)
            link('relinked', 1000)
            # Both failures must leave *all three* old files alone even
            # though the new list would have different response bytes.
            other = self.root / 'other.o'
            shutil.copyfile(files[13], other)
            changed = files.copy()
            changed[13] = other
            select(runtime_copy, changed)
            require(str(other) in inputs.read_text() and str(other) not in rsp.read_text(), other)
            link('failed', 1000, '/bin/false', error='CGU link failed')
            link('missing', 1000, '/bin/true', error='missing CGU file')
            select(runtime_copy, files)
            link('retained', 1000)
            flip(rsp)
            link('relinked', 1000)
            flip(receipt)
            link('relinked', 1000)
            genuine_identity = identity
            identity = sha(frame('changed-driver-version', genuine_identity))
            link('relinked', 1000)
            identity = genuine_identity
            link('relinked', 1000)
            shutil.copyfile(self.fixture / 'runtime-v2.o', runtime_copy)
            link('relinked', 1007)
            link('retained', 1007)
            link('early-archive', 1007, placement='pre', error='CGU link failed')
            require('tail' in faults['early-archive']['diagnostic'], faults['early-archive'])
            link('bad-driver', 1007, driver='C:/clang', error='invalid CGU driver')
            for label in ['bad-object', 'bad-runtime']:
                link(label, 1007, placement=label, error='invalid CGU link path for host')
            for label, placement, operand in [
                    ('bare-o', 'pre', runtime_copy), ('bare-obj', 'post', self.root / 'x.obj'),
                    ('relative', 'pre', 'libtail.a'), ('untracked', 'post', self.root / 'unknown'),
                    ('drive', 'post', 'C:/libtail.a'), ('backslash', 'pre', r'\libtail.a'),
                    ('at-drive', 'post', '@:/x.a'), ('unc', 'pre', r'\\server\share\libtail.a'),
                    ('response', 'post', '@extra.rsp'), ('stdin', 'pre', '-'), ('end-options', 'post', '--')]:
                link(label, 1007, placement=placement, operands=[operand], error='invalid CGU driver operand:')
            # Uppercase operands must pass through the same slot and digest checks.
            alias = self.root / 'alias.LIB'
            os.link(rsp, alias)
            link('driver-alias', 1007, placement='pre', operands=[alias], error='CGU file collision')
            alias.unlink()
            bad_archive = self.root / 'bad.A'
            bad_archive.write_bytes(b'not an archive')
            link('driver-magic', 1007, operands=[bad_archive], error='invalid CGU archive:')
            mixed = self.root / 'tail.LiB'
            shutil.copyfile(tail, mixed)
            link('relinked', 1007, operands=[mixed])
            link('retained', 1007, operands=[mixed])
            shutil.copyfile(self.fixture / 'tail-v2.a', mixed)
            link('relinked', 1011, operands=[mixed])
            link('retained', 1011, operands=[mixed])
            # Both post archives supply tail. Only their order changes.
            pair = (self.fixture / 'tail.a', self.fixture / 'tail-v2.a')
            link('relinked', 1007, operands=pair)
            link('retained', 1007, operands=pair)
            first_key = json.loads(receipt.read_bytes())['key']
            link('relinked', 1011, operands=pair[::-1])
            require(json.loads(receipt.read_bytes())['key'] != first_key, 'post archive order missing from key')
            link('retained', 1011, operands=pair[::-1])
            link('relinked', 1007)
            shutil.copyfile(self.fixture / 'tail-v2.a', tail)
            link('relinked', 1011)
            link('retained', 1011)

            def save(label, expected_paths):
                check_rsp('gnu', list(map(str, expected_paths)), rsp.read_bytes())
                for src, suffix in [(program, 'program'), (receipt, 'json'), (rsp, 'rsp')]:
                    shutil.copyfile(src, self.root / f'{linker}-{label}.{suffix}')
                return digest(rsp)
            single = save('single', paths)
            select(core, files)
            link('wrong-order', 1011, placement='wrong-order', error='invalid runtime archive order')
            link('relinked', 1004)
            link('retained', 1004)
            shutil.copyfile(self.fixture / 'core-v2.a', core)
            link('relinked', 1011)
            shutil.copyfile(self.fixture / 'sys-v2.a', sys)
            link('relinked', 1014)
            link('retained', 1014)
            for label, data, error in [('magic', b'not an archive', 'invalid CGU archive'),
                                       ('empty', b'!<arch>\n', 'empty CGU archive')]:
                sys.write_bytes(data)
                link(label, 1014, error=error)
            sys.unlink()
            os.link(rsp, sys)
            link('alias', 1014, error='CGU file collision')
            sys.unlink()
            shutil.copyfile(self.fixture / 'sys-v2.a', sys)
            # Successful driver exit followed by an inconsistent snapshot.
            wrapper = self.root / 'change-after-link'
            for label, target, reason in [('sys', shlex.quote(str(sys)), 'archive changed'),
                                          ('tail', shlex.quote(str(tail)), 'archive changed'),
                                          ('rsp', '.stage-*/objects.rsp', 'response changed')]:
                wrapper.write_text('#!/bin/bash\nset -e\n' + shlex.quote(str(self.clang)) +
                                   ' "$@"\nprintf x >> ' + target + '\n')
                wrapper.chmod(0o700)
                link('stale-' + label, 1014, wrapper, error=reason)
                if label != 'rsp':
                    shutil.copyfile(self.fixture / (label + '-v2.a'), sys if label == 'sys' else tail)
            link('retained', 1014)
            split = save('split', [*files, shared, glue, core, sys, core])
            self.record('link', linker=linker, versions=versions, faults=faults,
                        runtime=digest(runtime_copy), toolchain=identity, clang=str(self.clang),
                        single=single, split=split, size=rsp.stat().st_size, before=before, after=after)

    def all(self):
        self.contracts()
        self.responses()
        self.scheduler()
        require(self.run('full') == 'reject full', '/dev/full')
        self.record('dev-full')
        for pool in ['unit', 'helpers']:
            self.cache(pool)
        self.real_links()
        self.record('complete', probe=digest(self.probe))
        print('PASS', self.probe, self.stack, self.log)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--fixture', required=True, type=Path)
    parser.add_argument('--clang', type=Path, default=Path('/usr/bin/clang'))
    parser.add_argument('--prepare', action='store_true')
    parser.add_argument('--probe', type=Path)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--stack', type=int, choices=[2048, 8192])
    args = parser.parse_args()
    if args.prepare:
        prepare(args.fixture, args.clang)
    elif args.output and args.stack and args.probe:
        Test(args).all()
    else:
        parser.error('supply --prepare or --probe, --stack and --output')


if __name__ == '__main__':
    main()
