#!/usr/bin/env python3
"""Check generation storage and recovery under real, independent processes.

The production CLI covers cold, warm and recovery paths. A temporary
driver exercises private storage operations. No production module
exports a pin constructor, a testing switch or a control-file writer.
"""
import argparse
from contextlib import contextmanager
import fcntl
from hashlib import sha256
import json
import os
from pathlib import Path
import select
import shutil
import signal
import subprocess
import tempfile

from test_artifact_terms import compile_host, require, sha
from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
LIB = ROOT / 'libraries/mlf-sessions/Bootstrap'
CS = LIB / 'CrateSession.hs'
OT = LIB / 'OutputTransaction.hs'
DRIVER = ROOT / 'tools/shared/fixtures/item4/CheckedGeneration.inc'
BREAK = 'MLF_TEST_GENERATION_STOP'
LIMIT = 268435456


def once(source, old, new):
    require(source.count(old) == 1, 'missing or ambiguous test boundary ' + old)
    return source.replace(old, new)


def pauses(source, points):
    for name, line in points.items():
        indent = ' ' * (len(line) - len(line.lstrip()))
        source = once(source, line + '\n', line + '\n' + indent + f'fixtureCut "{name}"\n')
    return source


def compile_driver(work, receipt, producer):
    # Only the private copies have interruption points. Pause immediately
    # after each real operation. The parent either resumes or kills us.
    ot = OT.read_text()
    ot = once(ot, 'module Bootstrap.OutputTransaction\n  (', 'module TestTransaction\n  ( fixtureCut,')
    ot = once(ot, 'import MLF.Primitive', 'import MLF.Primitive\nimport qualified System.IO as StdIO')
    ot = pauses(ot, {
        'ticket': '  move "/ticket" marker',
        'backup': '    if haveCO then move "/old" backup else ioReturn ()',
        'next': '    move "/ci" next',
        'co': '    move "/co" finalCO',
        'settled': '  if moved then ioReturn () else retire staging "/unused"',
        'retired': '  retire marker "/finished"',
    })
    ot = once(ot, '    replace next finalCI)', '    replace next finalCI\n    fixtureCut "ci")')
    helper = work / 'TestTransaction.hs'
    helper.write_text(ot + r'''
fixtureCut name = do
  setting <- getEnv "MLF_TEST_GENERATION_STOP"
  if eqString setting name
    then do
      putStrLn ("paused " ++ name)
      StdIO.hFlush StdIO.stdout
      answer <- getLine
      check (eqString answer "continue") ("fixture fault " ++ name)
    else ioReturn ()
''')
    cs = CS.read_text()
    imports = cs.index('import qualified Bootstrap.ArtifactAdmission')
    cs = cs[:cs.index('module Bootstrap.CrateSession')] + 'module Main (main) where\n' + cs[imports:]
    cs = once(cs, 'import qualified Bootstrap.OutputTransaction as Transaction',
              'import qualified TestTransaction as Transaction\nimport TestTransaction (fixtureCut)')
    cs = pauses(cs, {
        'await-q': '  parent <- canonicalPath directory\n  windows <- guardWindows guard',
        'slot': '  replaceSnapshot file image',
        'fence': '  fence intent',
        'pair': '  Transaction.install prefix ci co',
        'report': '  replaceSnapshot reportPath text',
        'commit': '    replaceSnapshot commit record',
        'restore': '  replaceSnapshot path bytes',
    })
    # Inject failures only after closing the real handles. A failing
    # release must not result in a successful publication in this run.
    cs = once(cs, 'ioBind (releaseFileLock lock) (\\_ -> ioReturn Nothing)',
              'ioBind (releaseFileLock lock) (\\_ -> ioBind (fixtureCut "unlock") (\\_ -> ioReturn Nothing))')
    cs = once(cs, '  Transaction.check (eqString problem "" && eqString closed "")',
              '  if stringLength path >= 6 && eqString (stringSlice path (stringLength path - 6) 6) ".mlfco"\n'
              '    then fixtureCut "read-co" else ioReturn ()\n'
              '  Transaction.check (eqString problem "" && eqString closed "")')
    main = work / 'Main.hs'
    main.write_text(cs + '\n' + DRIVER.read_text())
    return compile_host(work, receipt, producer, main, (helper,))


def pack(fields):
    return ''.join(f'{len(str(value))}:{value}' for value in fields)


def digest(data):
    return sha256(data).hexdigest()


def source(n):
    return f'module A where\nseed :: Int\nseed = {n}\n'


def clean_environment():
    return {k: v for k, v in os.environ.items() if not k.startswith('MLF_')}


def fields(data):
    result = []
    while data:
        count, data = data.split(b':', 1)
        n = int(count)
        require(str(n).encode() == count and n <= len(data), 'invalid field')
        result.append(data[:n])
        data = data[n:]
    return result


def frames(data):
    pos = 0
    while pos < len(data):
        size = shift = 0
        while True:
            byte = data[pos]
            pos += 1
            size += (byte & 127) << shift
            if byte < 128:
                break
            shift += 7
            require(shift < 35, 'invalid frame length')
        require(0 < size <= len(data) - pos, 'invalid frame boundary')
        yield data[pos:pos + size]
        pos += size


def pair(prefix):
    return tuple(prefix.with_suffix(x) for x in ('.mlfci', '.mlfco'))


def snapshot(paths):
    return tuple(p.read_bytes() if p.exists() else None for p in paths)


def corrupt(path):
    before = path.stat()
    data = path.read_bytes()
    path.write_bytes(data[:-1] + bytes([data[-1] ^ 1]))
    os.utime(path, ns=(before.st_atime_ns, before.st_mtime_ns))
    return data


class Trial:
    def __init__(self, work, driver, emlf, external):
        self.work, self.driver, self.emlf, self.external = work, driver, emlf, external
        self.p, self.q, self.root = (work / x for x in ('a', 'q', 'trust'))
        self.q.mkdir()
        self.root.mkdir()
        self.env = dict(clean_environment(), MLF_CHECKED_STORE=str(self.root))
        self.src, self.spec = work / 'A.emlf', work / 'a.spec'
        self.src.write_text(source(1))
        self.files = (*pair(self.p), self.p.with_suffix('.queries'))
        base = 'checked-' + digest(os.fsencode(self.p))
        self.commit = self.root / (base + '.commit')
        self.intent = self.root / (base + '.intent')
        self.slots = [self.q / f'{base}.{i}.mlfgen' for i in (0, 1)]
        self.journal = [self.p.with_suffix('.mlf-' + s) for s in ('txn', 'previous', 'next')]
        self.events = []
        module = pack([pack(['A', self.src])])
        for imports in ('', pack([work / 'builtin.mlfci'])):
            self.spec.write_text(pack(['MLF-CRATE-1', 'fixture-a/0.1.0/library', '', 'false',
                                       module, imports, self.q, work / 'builtin']))
            if not imports:
                self.cli('checked', work / 'init', '--no-incremental')
        require(not list(self.root.iterdir()), 'bootstrap touched the private store')

    def cli(self, mode, prefix, *flags, error=None):
        env = self.env.copy()
        if mode == 'checked' and not flags:
            # The unflagged writer in the interruption test runs outside the store.
            env.pop('MLF_CHECKED_STORE')
        result = subprocess.run([self.emlf, 'build', '--emit', mode, *flags, self.spec, '-o', prefix],
                                capture_output=True, env=env, timeout=60)
        self.check('emlf ' + mode + ' ' + ' '.join(flags), result.returncode,
                   result.stdout, result.stderr, error)

    def check(self, name, code, out, err, error=None):
        self.events.append([name, code, out.decode().strip(), digest(err)])
        if error is None:
            require(code == 0 and not err, (name, code, err, out))
        else:
            require(code == 1 and error.encode() in err and not out, (name, code, err, out))
        return out.decode().strip()

    def request(self, op, p=None, q=None, pin=''):
        if op == 'graphs':
            return ('graphs\n' + str(self.work) + '\n').encode()
        lines = (op, p or self.p) if op == 'recover' else (op, self.spec, p or self.p, q or self.q, pin)
        return ('\n'.join(map(str, lines)) + '\n').encode()

    def run(self, op, *, error=None, env=None, **args):
        result = subprocess.run([self.driver], input=self.request(op, **args),
                                env=self.env if env is None else env, capture_output=True, timeout=60)
        return self.check(op, result.returncode, result.stdout, result.stderr, error)

    @contextmanager
    def pause(self, op, point, **args):
        with subprocess.Popen([self.driver], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, env=dict(self.env, **{BREAK: point})) as child:
            try:
                child.stdin.write(self.request(op, **args))
                child.stdin.flush()
                require(select.select([child.stdout], [], [], 60)[0], 'did not reach ' + point)
                line = child.stdout.readline()
                if line != f'paused {point}\n'.encode():
                    raise AssertionError((op, point, line, child.communicate(timeout=10)))
                yield child
            finally:
                if child.poll() is None:
                    child.kill()
                    child.wait(timeout=10)

    def finish(self, child, name, error=None, *, inject=False):
        out, err = child.communicate(b'fail\n' if inject else b'continue\n', timeout=60)
        return self.check(name, child.returncode, out, err, error)

    def interrupt(self, op, point):
        with self.pause(op, point) as child:
            child.kill()
            out, err = child.communicate(timeout=10)
            require(child.returncode == -signal.SIGKILL and not out and not err, (op, point, out, err))
            self.events.append([op, point, child.returncode])

    def clean(self):
        require(not any(p.exists() for p in self.journal), 'unretired P journal')

    def save(self, **kwargs):
        answer = self.run('save', **kwargs)
        pin = answer.removeprefix('saved ')
        require(answer.startswith('saved ') and len(pin) == 64, answer)
        if not kwargs:
            self.clean()
            self.inspect(pin)
        return pin

    def inspect(self, pin):
        require(self.intent.read_text() == pin == sha(self.commit), 'commit binding')
        record = self.commit.read_bytes()
        require(record.endswith(b'A'), 'source hint')
        descriptor, = fields(record[:-1])
        tag, owner, address, slot, epoch, local, expected, stamp = fields(descriptor)
        require(tag == b'MLF-CHECKED-1' and owner.decode() == digest(os.fsencode(self.p))
                and address.decode() == digest(os.fsencode(self.q)) and slot in (b'0', b'1')
                and {len(epoch), len(local), len(expected)} == {64}, 'bad descriptor')
        raw = self.slots[int(slot)].read_bytes()
        require(stamp.decode() == f'{len(raw)}:{digest(raw)}', 'bad image stamp')
        binding, ci, co, row, report, graph = frames(raw)
        require(fields(binding) == [tag, owner, address, slot, epoch, local, expected, b''], 'wrong image')
        require(snapshot(self.files) == (ci, co, report), 'different public bytes')
        receipt = fields(row)
        require(receipt[3:6] == [os.fsencode(self.files[0]), str(len(ci)).encode(), digest(ci).encode()],
                'bad interface row')
        blocks = list(frames(graph))
        require(len(blocks) > 1 and len({digest(b) for b in blocks}) == len(blocks), 'graph or payloads')
        self.events.append(['slot', int(slot), digest(ci), digest(co), digest(report), len(blocks)])
        return int(slot)

    def expect(self, answer, **kw):
        got = self.run('open', **kw)
        require(got == answer or (answer == 'damaged' and got.startswith('damaged ')), (answer, got))


def external_tempdir(out, producer_dir):
    # Keep chmod(0) fixtures outside the guarded output tree so resource_watchdog
    # output_bytes() does not hit EACCES while walking --output or its guard parent.
    resolved_out = out.resolve()
    resolved_producer = producer_dir.resolve()
    candidates = [Path(tempfile.gettempdir()), Path('/tmp'), Path('/var/tmp')]
    for guarded in ((resolved_out, resolved_out.parent, resolved_producer),
                    (resolved_out, resolved_producer)):
        for base in candidates:
            try:
                root = base.resolve(strict=True)
            except OSError:
                continue
            if not root.is_dir() or any(root == g or root.is_relative_to(g) for g in guarded):
                continue
            try:
                return tempfile.TemporaryDirectory(prefix='mlf-checked-gen-old-', dir=root)
            except OSError:
                continue
    raise RuntimeError('no writable temporary directory outside output')


def production(t):
    """Use the unmodified CLI for candidate selection and implicit installation."""
    work = t.work / 'production'
    root, old, pre = work / 'trust', t.external / 'old', work / 'builtin'
    root.mkdir(parents=True)
    old.mkdir()
    a, b, c = work / 'a', work / 'b', old / 'c'

    def crate(name, body, deps=(), cache=None, builtin=pre):
        src, spec = work / (name + '.emlf'), work / (name + '.spec')
        src.write_text(f'module {name} where\n' + body)
        spec.write_text(pack(['MLF-CRATE-1', 'fixture-' + name + '/0.1.0/library', '', 'false',
                              pack([pack([name, src])]), pack([pair(p)[0] for p in deps]),
                              cache or work / ('q' + name), builtin]))
        return spec

    def run(label, spec, prefix, *flags, error=None, managed=True):
        env = clean_environment()
        if managed:
            env['MLF_CHECKED_STORE'] = str(root)
        r = subprocess.run([t.emlf, 'build', '--emit', 'checked', *flags, spec, '-o', prefix],
                           capture_output=True, env=env, timeout=60)
        t.check(label, r.returncode, r.stdout, r.stderr, error)
        return r.stderr

    def pin(prefix):
        base = 'checked-' + digest(os.fsencode(prefix))
        value = sha(root / (base + '.commit'))
        require((root / (base + '.intent')).read_text() == value, 'wrong fence')
        return value

    leaf = crate('C', 'seed :: Int\nseed = 1\n')
    products = (*pair(c), c.with_suffix('.queries'))
    run('production cold', leaf, c)
    initial = pin(c)
    require(json.loads(products[-1].read_bytes())['inferred_groups'] > 0, 'missing cold work')
    run('production warm', leaf, c)
    warm = snapshot(products)
    report = json.loads(warm[-1])
    require(pin(c) == initial and report['inferred_groups'] == 0 and report['reused_groups'] > 0,
            'no production hit')
    for path in products:
        path.unlink()
    run('production restore', leaf, c)
    require(pin(c) == initial and snapshot(products) == warm, 'wrong restored generation')

    # A separate output shares the implicit installation with the live C slot.
    slot, = (work / 'qC').glob('*.mlfgen')
    sealed, stamp = slot.read_bytes(), sha(slot)
    ci, co = pair(pre)
    images = snapshot((ci, co))
    for image in (ci, co):
        link = Path(str(image) + '.new')
        os.link(slot, link)
        for missing in ((ci, co), (image,)):
            for path in missing:
                path.unlink()
            run(f'alias {image.suffix} missing {len(missing)}', leaf, work / 'repair')
            require(link.samefile(slot) and slot.read_bytes() == sealed and sha(slot) == stamp
                    and pin(c) == initial and snapshot((ci, co)) == images, 'changed live slot or images')
        link.unlink()
    require(not list(work.glob('.mlf-prelude-*')), 'unretired installation staging directory')

    top = crate('A', 'import B\nfinalSeed = nextSeed\n', [b])
    plan = work / 'plan'
    # A can have yesterday's B both across commands and after today's
    # B was a plan hit. In neither case is the stale C still an input.
    for mode in ('red', 'standalone', 'warm'):
        middle = crate('B', 'import C\nnextSeed = seed\n', [c])
        plan.write_text(pack(['MLF-CRATE-PLAN-1', pack([pack([middle, b])])]))
        run('seal A-B-C ' + mode, top, a, '--steps', plan)
        before = (pin(a), pin(b))
        old.chmod(0)
        try:
            # Privileged builders can still search a mode-000 directory.
            if mode == 'red' and not os.access(old, os.X_OK):
                run('live inaccessible C', top, a, error='unsafe checked generation path')
                require((pin(a), pin(b)) == before, 'published despite inaccessible input')
            crate('B', 'nextSeed :: Int\nnextSeed = 2\n')
            if mode != 'red':
                run('rebuild B ' + mode, middle, b)
                rebuilt = pin(b)
                require(rebuilt != before[1] and pin(a) == before[0], 'wrong standalone B head')
            if mode == 'standalone':
                run('drop inaccessible C standalone', top, a)
            else:
                run('drop inaccessible C ' + mode, top, a, '--steps', plan)
            if mode == 'warm':
                report = json.loads(b.with_suffix('.queries').read_bytes())
                require(pin(b) == rebuilt and report['inferred_groups'] == 0
                        and report['reused_groups'] > 0, 'expected warm B')
            require(pin(a) != before[0] and pin(b) != before[1], 'stale plan head')
        finally:
            old.chmod(0o700)

    # B records the regular file's name. Seal A after that name becomes
    # a symlink, then change only its target, keeping both interfaces intact.
    dep = work / 'deps' / 'c'
    edge, target, moved = pair(dep)[0], pair(c)[0], work / 'new' / 'c.mlfci'
    edge.parent.mkdir()
    moved.parent.mkdir()
    shutil.move(str(target), str(edge))
    middle = crate('B', 'import C\nnextSeed = seed\n', [dep])
    run('record edge in B', middle, b)
    parent = snapshot(pair(b))
    shutil.move(str(edge), str(target))
    edge.symlink_to(target)
    run('seal A via symlink', top, a)
    before = pin(a)
    moved.write_bytes(target.read_bytes())
    old.chmod(0)
    try:
        if not os.access(old, os.X_OK):
            run('live inaccessible symlink', top, a, error='unsafe checked generation path')
            require(pin(a) == before, 'published with unreadable symlink target')
        edge.unlink()
        edge.symlink_to(moved)
        run('retarget symlink', top, a)
        after = pin(a)
        require(after != before, 'accepted stale symlink target')
        run('warm retargeted symlink', top, a)
        report = json.loads(a.with_suffix('.queries').read_bytes())
        require(pin(a) == after and report['inferred_groups'] == 0 and report['reused_groups'] > 0
                and snapshot(pair(b)) == parent, 'expected warm A with unchanged B')
    finally:
        old.chmod(0o700)

    for managed in (False, True):
        lane = 'managed' if managed else 'ordinary'
        directory = work / lane
        directory.mkdir()
        prefix = directory / 'builtin'
        spec = crate('E', 'seed = 1\n', builtin=prefix)
        for image in pair(prefix):
            for kind in ('directory', 'symlink'):
                if kind == 'symlink':
                    image.symlink_to(old, target_is_directory=True)
                else:
                    image.mkdir()
                identity = image.lstat()
                run(f'{lane} {kind} {image.suffix}', spec, directory / 'out',
                    error='artifact destination is a directory', managed=managed)
                require(image.is_dir() and os.path.samestat(identity, image.lstat())
                        and all(not p.exists() for p in pair(prefix) if p != image),
                        'changed a directory destination or its peer')
                if kind == 'symlink':
                    require(image.is_symlink() and image.samefile(old), 'replaced directory link')
                    image.unlink()
                else:
                    image.rmdir()
        if os.name == 'posix':
            decoy = directory / 'raw'
            decoy.mkdir(mode=0o500)
            try:
                prefix = directory / r'raw\name'
                spec = crate('E', 'seed = 1\n', builtin=prefix)
                run(lane + ' backslash leaf', spec, directory / 'out', managed=managed)
                require(snapshot(pair(prefix)) == images and not list(decoy.iterdir()),
                        'wrong installation parent')
            finally:
                decoy.chmod(0o700)
        require(not list(directory.rglob('.mlf-prelude-*')), 'leaked installation staging')

    for bad in (False, True):
        spec = crate('D', 'seed = 1\n', cache=str(work / 'qD') + '\0bad')
        if bad:
            (work / 'D.emlf').write_text(source(1))
        error = 'crate source declares A, expected D' if bad else 'file path contains NUL'
        ordinary = run('ordinary ' + error, spec, work / 'd', error=error, managed=False)
        require(run('managed ' + error, spec, work / 'd', error=error) == ordinary, 'error precedence')
    src = work / 'C.emlf'
    src.rename(root / 'inside')
    src.symlink_to(root / 'inside')
    run('source alias into store', leaf, c, error='dedicated directory')
    require(pin(c) == initial and sha(slot) == stamp, 'wrote through store alias')



def rotation(t):
    require(t.run('graphs') == 'graph budgets, final nodes and closures', 'graph coverage')
    require(t.run('open', env=clean_environment()) == 'disabled', 'missing opt-in')
    t.expect('miss', q=t.work / 'uncreated')
    require(not (t.work / 'uncreated').exists(), 'candidate created Q')
    t.expect('miss')
    _, _, _, _, _, graph = frames((t.work / 'mixed.image').read_bytes())
    index, payload = frames(graph)
    require(index and payload == (t.work / 'mixed.body').read_bytes(), 'shared graph payload')
    untrusted = t.q / 'query-graph-v3'
    untrusted.mkdir()
    legacy = untrusted / 'CURRENT'
    legacy.write_bytes(b'invalid')
    initial = t.save()
    require(legacy.read_bytes() == b'invalid', 'overwrote legacy graph')
    legacy.unlink()
    require(t.inspect(initial) == 0, 'first slot')
    originals = snapshot(t.files)
    for mask in range(8):
        for i, path in enumerate(t.files):
            if mask & (1 << i):
                path.unlink()
        missing = (mask & 3).bit_count()
        t.expect(f'hit {initial} {2 - missing} {missing}')
        require(snapshot(t.files) == originals, 'wrong restored bytes')
    with t.pause('open', 'candidate') as waiter:
        second = t.save()
        require(t.inspect(second) == 1, 'second slot')
        third = t.save()
        require(t.inspect(third) == 0 and len({initial, second, third}) == 3, 'slot reuse')
        require(t.finish(waiter, 'delayed reader') == 'miss', 'accepted stale candidate')
    t.expect('miss', pin=second)
    t.expect(f'hit {third} 2 0')
    other = t.work / 'b'
    independent = t.save(p=other)
    t.expect(f'hit {independent} 2 0', p=other)
    t.expect(f'hit {third} 2 0')
    q = t.work / 'alternate'
    q.mkdir()
    t.expect('miss', q=q)
    moved = t.save(q=q)
    t.expect('miss')
    t.expect(f'hit {moved} 2 0', q=q)
    t.save()
    t.expect('miss', q=q)
    t.clean()


def recovery(t):
    ci, co, report = t.files
    t.src.write_text(source(2))
    t.save()
    after = snapshot(t.files[:2])
    t.src.write_text(source(1))
    t.save()
    before = snapshot(t.files[:2])
    require(all(x != y for x, y in zip(before, after)), 'need distinct CI and CO')
    # Before the intent, a slot write alone does not invalidate the old
    # head. After intent but before commit, neither version can authorize.
    early = ('slot', 'fence', 'ticket', 'backup', 'next', 'co')
    for point in (*early, 'ci', 'settled', 'retired', 'pair', 'report', 'commit'):
        t.src.write_text(source(1))
        old = t.save()
        t.src.write_text(source(2))
        t.interrupt('save', point)
        if point == 'co':
            require(snapshot((ci, co)) == (before[0], after[1]), 'missed partial installation')
        require(t.run('recover') == 'recovered', 'P recovery')
        t.clean()
        require(snapshot((ci, co)) == (before if point in early else after), 'wrong pair at ' + point)
        if point == 'commit':
            t.expect(f'hit {sha(t.commit)} 2 0')
        else:
            t.expect('miss')
            t.src.write_text(source(1))
            t.expect(f'hit {old} 2 0' if point == 'slot' else 'miss')
    # Restoration is a writer too. A second interruption may happen
    # while the first recovery retires the staging file.
    t.src.write_text(source(1))
    pin = t.save()
    for point in ('ticket', 'next', 'co', 'ci', 'settled', 'retired', 'restore'):
        for path in t.files:
            path.unlink()
        t.interrupt('open', point)
        if point == 'co':
            t.interrupt('recover', 'settled')
        filled = 2 if point in ('ticket', 'next', 'co') else 0
        t.expect(f'hit {pin} {2 - filled} {filled}')
        t.clean()
        require(snapshot((ci, co)) == before and report.is_file(), 'interrupted restore')
    # A read candidate is never enough to overwrite intervening changes.
    with t.pause('open', 'verified') as child:
        co.write_bytes(after[1])
        t.finish(child, 'restore conflict', 'generation file changed')
    require(co.read_bytes() == after[1], 'overwrote a changed mirror')
    t.expect('damaged')
    co.write_bytes(before[1])
    t.expect(f'hit {pin} 2 0')
    # The same P can be acquired by a completely ordinary writer.
    for same, missing, mode, flags in (
        (False, False, 'checked', ()),
        (True, False, 'checked', ('--no-incremental',)),
        (False, True, 'checked-artifacts', ('--no-incremental', '--verify-artifacts')),
        (True, True, 'checked-artifacts', ('--no-incremental',)),
    ):
        t.src.write_text(source(1))
        t.save()
        if missing:
            co.unlink()
        if not same:
            t.src.write_text(source(2))
        t.interrupt('save', 'co')
        require(ci.read_bytes() == before[0] and t.journal[2].exists(), 'expected pending CI')
        stale = snapshot([t.commit, t.intent])
        t.src.write_text(source(3))
        t.cli(mode, t.p, *flags)
        t.clean()
        final = snapshot((ci, co))
        require(all(final) and final not in (before, after), 'ordinary write missing')
        require(snapshot([t.commit, t.intent]) == stale, 'bypass touched trusted records')
        t.src.write_text(source(1))
        t.expect('miss')
        t.run('recover')
        require(snapshot((ci, co)) == final, 'replayed stale rollback over later output')
    # A different CO without a journal transition is ambiguous.
    t.save()
    t.src.write_text(source(2))
    t.interrupt('save', 'co')
    unknown = corrupt(co)
    conflict = snapshot(t.files + tuple(t.journal))
    t.run('recover', error='inconsistent output transaction')
    require(conflict == snapshot(t.files + tuple(t.journal)), 'modified a conflict')
    co.write_bytes(unknown)
    t.run('recover')
    t.clean()
    require(snapshot((ci, co)) == before, 'rollback lost old pair')
    t.src.write_text(source(1))
    for path in t.journal[1:]:
        path.write_bytes(b'foreign')
        t.cli('checked', t.p, '--no-incremental', error='unowned output transaction')
        t.cli('checked-artifacts', t.p, '--no-incremental', error='unowned output transaction')
        require(path.read_bytes() == b'foreign', 'adopted unowned file')
        path.unlink()


def damage(t):
    pin = t.save()
    image = t.slots[t.inspect(pin)]
    # The image commitment includes the last payload, not just the index.
    for path in (t.files[0], t.files[1], image):
        raw = corrupt(path)
        changed = snapshot(t.files)
        t.expect('damaged')
        require(changed == snapshot(t.files), 'overwrote a changed mirror')
        path.write_bytes(raw)
        t.expect(f'hit {pin} 2 0')
    for op in ('missing', 'empty', 'oversize'):
        pin = t.save()
        path = t.slots[t.inspect(pin)]
        path.unlink()
        if op != 'missing':
            with path.open('wb') as stream:
                stream.truncate(LIMIT + 1 if op == 'oversize' else 0)
        t.expect('damaged')
        require(t.save() != pin, 'reused invalid image')
    for path, limit in ((t.intent, 64), (t.commit, 8388608)):
        for data in (None, b'', b'\xff', b'bad'):
            path.unlink()
            if data is not None:
                path.write_bytes(data)
            if path == t.commit and data is not None:
                # Even a matching fence cannot bless invalid record contents.
                t.intent.write_text(sha(path))
            t.expect('miss' if data is None else 'damaged')
            pin = t.save()
            t.expect(f'hit {pin} 2 0')
        with path.open('wb') as stream:
            stream.truncate(limit + 1)
        t.expect('damaged')
        t.save()
    for path in t.files[:2]:
        raw = path.read_bytes()
        previous = snapshot([t.commit, t.intent, *t.slots])
        with path.open('wb') as stream:
            stream.truncate(LIMIT + 1)
        t.expect('damaged')
        t.run('save', error='cannot snapshot checked output')
        require(previous == snapshot([t.commit, t.intent, *t.slots]), 'oversize output advanced state')
        with path.open('wb') as stream:
            stream.truncate(LIMIT)
        t.interrupt('save', 'slot')
        require(previous[:2] == snapshot([t.commit, t.intent]), 'fence changed at preflight')
        path.write_bytes(raw)
    # If publication cannot finish after a fence, the old pin is stale.
    for point in ('slot', 'pair', 'report', 'commit'):
        old = t.save()
        with t.pause('save', point) as child:
            t.finish(child, 'output fault ' + point, 'fixture fault ' + point, inject=True)
        new = sha(t.commit)
        require((old == new) == (point != 'commit'), 'wrong head after failure')
        t.expect(f'hit {new} 2 0' if point in ('slot', 'commit') else 'miss')
    # A report failure during restoration is also terminal.
    with t.pause('open', 'restore') as child:
        t.finish(child, 'restore fault', 'fixture fault restore', inject=True)
    t.expect(f'hit {new} 2 0')
    t.clean()


def paths(t):
    old = t.save()
    lock = t.p.with_suffix('.lock')
    qlock = t.q / '.lock'
    alias = t.work / 'alias'
    alias.symlink_to(t.q, target_is_directory=True)
    trusted = t.q / 'nested'
    trusted.mkdir()
    nested = dict(t.env, MLF_CHECKED_STORE=str(trusted))
    t.run('open', q=alias, env=nested, error='dedicated directory')
    require(not list(trusted.iterdir()), 'used nested root')
    t.run('open', env=dict(t.env, MLF_CHECKED_STORE='/'), error='output')
    # Change the directory name after resolving the lock parent.
    other = t.work / 'new-q'
    other.mkdir()
    with t.pause('save', 'await-q', q=alias) as child:
        alias.unlink()
        alias.symlink_to(other, target_is_directory=True)
        t.finish(child, 'moved Q', 'cannot acquire query cache lock')
    require(not list(other.iterdir()), 'used moved Q')
    for leaf, target in ((t.commit, lock), (t.intent, qlock), (t.commit, t.src),
                         (t.slots[0], t.intent), (t.slots[1], t.files[0])):
        saved, = snapshot([leaf])
        original = target.read_bytes()
        leaf.unlink(missing_ok=True)
        os.link(target, leaf)
        for op in ('open', 'save'):
            t.run(op, error='unsafe checked generation path')
        require(target.read_bytes() == original, 'wrote through alias')
        leaf.unlink()
        if saved is not None:
            leaf.write_bytes(saved)
    for path in t.journal:
        os.link(lock, path)
        t.run('recover', error='unsafe crate output path')
        require(lock.stat().st_size == 0, 'damaged lock')
        path.unlink()
    t.expect(f'hit {old} 2 0')


def held(path):
    with path.open('r+b') as stream:
        try:
            fcntl.lockf(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return True
        return False


def competition(t):
    lock = t.p.with_suffix('.lock')
    query_lock = t.q / '.lock'
    pin = t.save()
    # A second P may be held while its owner waits on the shared Q.
    # No writer may change that Q until the first transaction releases.
    other = t.work / 'second'
    with t.pause('save', 'slot') as first:
        require(held(lock) and held(query_lock), 'lost P or Q')
        with t.pause('save', 'await-q', p=other) as second:
            require(held(other.with_suffix('.lock')), 'took Q before P')
            second.stdin.write(b'continue\n')
            second.stdin.flush()
            require(held(query_lock) and not pair(other)[0].exists(), 'shared Q was unlocked')
            newest = t.finish(first, 'first P').removeprefix('saved ')
            out, err = second.communicate(timeout=60)
            second_pin = t.check('second P', second.returncode, out, err).removeprefix('saved ')
    require(not held(lock) and not held(query_lock), 'locks retained')
    t.expect('miss', pin=pin)
    t.expect(f'hit {newest} 2 0')
    t.expect(f'hit {second_pin} 2 0', p=other)
    # Recheck inputs before invalidating the old commit and once more
    # after writing the report. No pin is returned on either failure.
    for point in ('slot', 'report'):
        with t.pause('save', point) as writer:
            t.src.write_text(source(9))
            t.finish(writer, 'source drift ' + point, 'checked inputs changed')
        t.src.write_text(source(1))
        t.expect(f'hit {newest} 2 0' if point == 'slot' else 'miss')
    pin = t.save()
    with t.pause('open', 'candidate') as reader:
        t.src.write_text(source(9))
        require(t.finish(reader, 'source drift before verify') == 'miss', 'used stale source')
    t.src.write_text(source(1))
    raw = corrupt(t.files[0])
    with t.pause('open', 'read-co') as reader:
        t.finish(reader, 'damaged CI plus CO error', 'fixture fault read-co', inject=True)
    t.files[0].write_bytes(raw)
    t.expect(f'hit {pin} 2 0')
    for op in ('save', 'open'):
        for action, answer in (('Q', b'fail\ncontinue\n'), ('P', b'continue\nfail\n')):
            with t.pause(op, 'unlock') as child:
                out, err = child.communicate(answer, timeout=60)
                require(out == b'paused unlock\n', 'skipped second release')
                t.check(op + ' unlock ' + action, child.returncode, b'', err, 'fixture fault unlock')
            require(not held(lock) and not held(query_lock), 'release failure leaked a lock')
            t.expect(f'hit {sha(t.commit)} 2 0')
    t.clean()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--build-receipt', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    receipt = args.build_receipt.resolve(strict=True)
    out = args.output.resolve()
    require(not out.is_relative_to(receipt.parent), 'output overlaps producer')
    out.mkdir()
    paths_to_check = (receipt, CS, OT, LIB / 'GenerationImage.hs', DRIVER, Path(__file__),
                      ROOT / 'tools/shared/test_artifact_terms.py')
    inputs = {str(p): sha(p) for p in paths_to_check}
    producer = authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    with tempfile.TemporaryDirectory(dir=out) as tmp, external_tempdir(out, receipt.parent) as external:
        work = Path(tmp)
        binary = compile_driver(work, receipt, producer)
        copies = {name: sha(work / name) for name in ('Main.hs', 'TestTransaction.hs', binary.name)}
        test = Trial(work, binary, receipt.parent / 'bin/emlf', Path(external).resolve())
        groups = {}
        for suite in (production, rotation, recovery, damage, paths, competition):
            start = len(test.events)
            suite(test)
            groups[suite.__name__] = test.events[start:]
            print('PASS', suite.__name__, len(groups[suite.__name__]), 'events', flush=True)
        require(all(sha(work / k) == v for k, v in copies.items()), 'changed driver')
    authenticate_build(receipt, receipt.parent / 'bin', ROOT)
    require(all(sha(Path(p)) == value for p, value in inputs.items()), 'changed input')
    results = dict(complete=True, inputs=inputs, copies=copies, groups=groups)
    (out / 'receipt.json').write_text(json.dumps(results, indent=2) + '\n')
    print('PASS checked-generations/recovery')


if __name__ == '__main__':
    main()
