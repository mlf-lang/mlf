"""Exercise the public compiler against independent types, effects and cache expectations."""
import hashlib
import json
import os
import re
from contextlib import ExitStack, contextmanager
from pathlib import Path

from artifact_binary_reference import read_document
from artifact_binary_typed import unpack
from query_generation import Generation, digest
from test_direct import CommandRunner, dependency_diagnostics, sha

UNIFIED_SOURCE = ('data Box a = Box a\n'
                  'identity value = value\n'
                  'project (Box value) = value\n'
                  'main = printInt (if identity True then project (Box (identity 42)) else 0)\n')


def require(condition, message):
    if not condition:
        raise ValueError(message)


@contextmanager
def unavailable_native_file(path, corrupt=False):
    """Retain the exact original while mutating a disposable CI installation."""
    path = Path(path)
    backup = path.with_name(path.name + '.unification-backup')
    require(not backup.exists(), 'native mutation backup already exists: ' + str(backup))
    path.rename(backup)
    try:
        if corrupt:
            path.write_bytes(backup.read_bytes() + b'\nunified-provider-corruption\n')
        yield
    finally:
        if path.exists():
            path.unlink()
        backup.rename(path)


def modes(runner, name):
    raw = (runner.output / (name + '.stderr')).read_bytes()
    decisions, diagnostics = dependency_diagnostics(raw)
    require(decisions and not diagnostics, name + ' must write only dependency decisions to stderr')
    return decisions


def require_source(runner, name, *dependencies):
    rows = modes(runner, name)
    sources = {row['dependency'] for row in rows if row['mode'] == 'source'}
    require(set(dependencies) <= sources and any(row['reason'] == 'root input' for row in rows),
            name + ' omitted the source input or a compiled dependency')
    return rows


def published_queries(cache):
    return {path.relative_to(cache): path.read_bytes() for path in cache.rglob('CURRENT')}


def headerless_inference(cache):
    pointers = list(cache.rglob('CURRENT'))
    require(len(pointers) == 1, 'headerless file should have one published root')
    directory = pointers[0].parent
    current = digest(read_document(pointers[0].read_bytes(), 6).values()[0])
    raw = (directory / 'generations' / (current + '.mlfqg')).read_bytes()
    generation = Generation(raw, expected_hash=current)
    result = {}
    for key, node in generation.nodes.items():
        kind, identity = unpack(key)
        if kind != 'InferScc':
            continue
        members = unpack(identity)
        for binding in ('quietcell', 'loudcell'):
            if any(binding in name for name in members):
                require(len(members) == 1 and binding not in result,
                        binding + ' must own a distinct inference group')
                address = node['payload']
                require(address, binding + ' has no durable checked query')
                payload = (directory / 'results' / (address + '.mlfqr')).read_bytes()
                require(hashlib.sha256(payload).hexdigest() == address, binding + ' query address mismatch')
                result[binding] = address
    require(set(result) == {'quietcell', 'loudcell'}, 'headerless declarations collapsed into one entry query')
    return result


def check_headerless_groups(runner, compiler):
    work = runner.root
    entry = work / 'Headerless.emlf'
    body = ('import MLF.Primitive (addInt, printInt)\n'
            'quietcell n = addInt n 40\n'
            'loudcell n = addInt n 1\n'
            'main = printInt (quietcell (loudcell 1))\n')
    entry.write_text(body)
    cache = work / 'headerless-cache'
    env = {'MLF_SOURCE_CACHE_DIR': str(cache)}
    argv = [compiler, '--no-prelude', '--run', entry]
    runner.run('headerless-cold', argv, overrides=env, expected=b'42\n')
    before = headerless_inference(cache)
    # Interrupt the first generation after writing its staging files. A retry
    # must never expose an unrelated file left by an abandoned attempt.
    abandoned = work / 'abandoned-cache'
    retry = {'MLF_SOURCE_CACHE_DIR': str(abandoned)}
    failure = runner.run('initial-interrupted', argv, status=1, expected=b'',
                         overrides={**retry, 'MLF_QUERY_FAILPOINT': 'after-result-staging'})
    require(b'interrupted after result staging' in failure.stderr and not published_queries(abandoned),
            'interrupted initial publication changed CURRENT')
    graph, = abandoned.rglob('query-graph-v3')
    staged = graph / 'staging'
    require(any(staged.glob('*.mlfqr')), 'no results were staged')
    (graph / 'results').rmdir()
    marker = staged / 'unrelated'
    marker.write_bytes(b'keep')
    runner.run('initial-retry', argv, overrides=retry, expected=b'42\n')
    require(marker.read_bytes() == b'keep' and not (graph / 'results' / marker.name).exists(),
            'an old staging directory was published as a unit')
    require(headerless_inference(abandoned) == before, 'retry changed the published payloads')

    # The publication failpoint fires only when a new generation must be written.
    runner.run('headerless-warm', argv, overrides={**env, 'MLF_QUERY_FAILPOINT': 'before-index'},
               expected=b'42\n')
    entry.write_text(body.replace('addInt n 1', 'addInt n 2'))
    runner.run('headerless-edit', argv, overrides=env, expected=b'43\n')
    after = headerless_inference(cache)
    require(after['quietcell'] == before['quietcell'] and after['loudcell'] != before['loudcell'],
            'headerless edit must retain the independent query and replace the changed one')


def check_script_instances(runner, compiler):
    # The final expression must solve its imported and local dictionaries as
    # a use site, after each real source declaration has been generalized.
    body = 'do { value <- pure 41; printInt (addInt value 1) }'
    runner.run('script-instance-expr-type', [compiler, '--type', '--expr', body],
               expected=b'IO ()\n')
    qualified = r'(\x -> x == x) :: forall a. Eq a => a -> Bool'
    inferred = runner.run('qualified-expr-type', [compiler, '--type', '--expr', qualified]).stdout
    require(re.fullmatch(rb'forall (a\d+)\. (?:MLF\.Primitive\.)?Eq \1 => \1 -> Bool\n', inferred),
            'expression query did not retain its quantified Eq constraint')
    (runner.root / 'Qualified.emlf').write_text('module Qualified (same) where\nsame = ' + qualified + '\n')
    client = ('module Main where\nimport Qualified\n'
              'main = printInt (if same 1 && same True then 42 else 0)\n')
    runner.run('qualified-module-run', [compiler, '-i', runner.root, '--run', '--expr', client],
               expected=b'42\n')
    runner.run('script-instance-expr-run', [compiler, '--run', '--expr', body],
               expected=b'42\n')
    runner.run('script-instance-stdin-run', [compiler, '--run', '-'],
               stdin=('main = ' + body).encode(), expected=b'42\n')
    for label, args in (('dash', ['-']), ('implicit', [])):
        rejected = runner.run('bare-stdin-' + label, [compiler, '--run', *args],
                              stdin=body.encode(), status=1, expected=b'')
        require(rejected.stderr.startswith(b'Parsing:') and b'declarations only' in rejected.stderr,
                'stdin accepted an expression or rejected it after parsing')
    rejected = runner.run('named-expr-tail', [compiler, '--type', '--expr',
                          'module Main where\nf = 42\nf'], status=1, expected=b'')
    require(rejected.stderr.startswith(b'Parsing:') and b'declarations only' in rejected.stderr,
            'a named inline module must contain only declarations')
    entry = runner.root / 'BareTail.emlf'
    entry.write_text('f = 42\nf\n')
    rejected = runner.run('bare-file-tail', [compiler, '--type', entry], status=1, expected=b'')
    require(rejected.stderr.startswith(b'Parsing:') and b'declarations only' in rejected.stderr,
            'a file must not acquire inline syntax')
    own_class = ('class Bump a where { bump :: a -> Int }\n'
                 'instance Bump Int where { bump value = addInt (helper value) 1 }\n'
                 'helper value = value\n'
                 'main = printInt (bump 41)\n')
    runner.run('script-instance-own-expr', [compiler, '--run', '--expr', own_class],
               expected=b'42\n')
    runner.run('script-instance-own-no-prelude',
               [compiler, '--no-prelude', '--run', '--expr',
                'import MLF.Primitive (Int, addInt, printInt)\n' + own_class], expected=b'42\n')
    runner.run('script-instance-own-stdin', [compiler, '--run', '-'],
               stdin=own_class.encode(), expected=b'42\n')
    runner.run('script-instance-local-eq', [compiler, '--run', '--expr',
               'data Box = Box Int\n'
               'instance Eq Box where { (==) (Box a) (Box b) = eqInt a b }\n'
               'main = printInt (if Box 1 == Box 1 then 42 else 0)\n'], expected=b'42\n')
    cache = runner.root / 'script-instance-cache'
    for label, text in (('imported', 'main = ' + body + '\n'), ('own', own_class)):
        entry = runner.root / ('ScriptInstances-' + label + '.emlf')
        entry.write_text(text)
        argv = [compiler, '--run', entry]
        runner.run('script-instance-file-' + label + '-cold', argv,
                   overrides={'MLF_SOURCE_CACHE_DIR': str(cache)}, expected=b'42\n')
        runner.run('script-instance-file-' + label + '-warm', argv,
                   overrides={'MLF_SOURCE_CACHE_DIR': str(cache), 'MLF_QUERY_FAILPOINT': 'before-index'},
                   expected=b'42\n')
        if label == 'own':
            entry.write_text(text.replace('addInt (helper value) 1', 'addInt (helper value) 2'))
            runner.run('script-instance-file-own-edited', argv,
                       overrides={'MLF_SOURCE_CACHE_DIR': str(cache)}, expected=b'43\n')

    # The entry boundary must enclose the complete final expression. Hoisting
    # either of its local lets would merge distinct lexical identities.
    runner.run('script-nested-shadow-type', [compiler, '--no-prelude', '--type', '--expr',
               'import MLF.Primitive (Bool(..))\nlet value = 1 in let value = True in value'], expected=b'Bool\n')
    for label, text in (
        ('nested-shadow', 'let value = 1 in let value = True in printInt (if value then 42 else 0)'),
        ('declaration-shadow', 'value = 1\nlet value = True in printInt (if value then 42 else 0)'),
        ('local-polymorphism', 'let identity = \\value -> value in '
         'printInt (if identity True then identity 42 else 0)'),
        ('unused-let', 'let unused = panic "not demanded" in printInt 42'),
        ('signed-use', 'same :: forall a. Eq a => a -> Bool\nsame value = value == value\n'
         'main = printInt (if same 1 then 42 else 0)\n'),
    ):
        runner.run('script-' + label, [compiler, '--run', '--expr', text], expected=b'42\n')

    qualified = runner.run('script-qualified-type', [compiler, '--type', '--expr',
        'class Bump a where { bump :: a -> Int }\n'
        '(\\value -> bump value) :: forall a. Bump a => a -> Int'])
    require(re.fullmatch(rb'forall (\w+)\. Bump \1 => \1 -> Int\n', qualified.stdout),
            'script entry lost its explicitly qualified source type')
    missing = runner.run('script-missing-instance', [compiler, '--no-prelude', '--run', '--expr',
        'class Bump a where { bump :: a -> a }\nmain = bump 41\n'], status=1, expected=b'')
    require(missing.stderr.startswith(b'Resolution:') and b'Bump Int' in missing.stderr,
            'script entry did not reject the missing local instance during resolution')
    no_prelude = runner.run('script-no-prelude', [compiler, '--no-prelude', '--run', '--expr', body],
                            status=1, expected=b'')
    require(no_prelude.stderr.startswith(b'ModuleResolution:'),
            'script instance recovery silently introduced an implicit Prelude')


def check_executable_entry(runner, argv, modes):
    entry = runner.root / 'InvalidEntry.emlf'
    for label, declaration in (('pure', r'main = \x -> x'),
                               ('non-unit', 'main = ioBind (printInt 99) (\\_ -> ioReturn 42)')):
        entry.write_text('module Main where\n' + declaration + '\n')
        for mode in modes:
            result = runner.run(f'entry-{label}-{mode[2:]}', [*argv, mode, entry],
                                status=1, expected=b'')
            require(b'program must have type IO () to run' in result.stderr,
                    f'{mode} did not reject the entry before running it or emitting LLVM')


def check_emission_cache(parent, compiler, mode):
    # Give each emitter its own cwd, source and cache. In particular, the
    # Windows seed must be able to populate the cache with just --emit-object.
    work = parent.root / mode[2:]
    work.mkdir()
    runner = CommandRunner(work, parent.output, parent.receipt, parent.save)
    (work / 'Local.emlf').write_text(
        'module Local (answer) where\nimport MLF.Primitive (addInt)\nanswer = addInt 40 2\n')
    entry = work / 'Main.emlf'
    entry.write_text('module Main where\nimport Local (answer)\n'
                     'import MLF.Primitive (printInt)\nmain = printInt answer\n')
    cache = work / 'explicit cache'
    default = work / '.mlf-build'
    blocked = work / 'blocked'
    blocked.write_text('regular file\n')
    obj = mode == '--emit-object'

    def emit(label, directory='', setting='', *, error=None, failpoint=''):
        name = mode[2:] + '-' + label
        output = work / (label + '.obj')
        target = ['--target', 'x86_64-pc-windows-gnu', '--object', output] if obj else []
        command = [compiler, '--no-prelude', '-i', work, mode, *target, entry]
        env = {'MLF_SOURCE_CACHE_DIR': str(directory), 'MLF_INCREMENTAL': setting,
               'MLF_QUERY_FAILPOINT': failpoint}
        if error:
            rejected = runner.run(name, command, overrides=env, status=1, expected=b'')
            require(b'Verification: ' + error in rejected.stderr and not output.exists(),
                    name + ' did not reject an invalid source cache')
            return
        result = runner.run(name, command, overrides=env)
        require_source(runner, name, 'Local', 'Main')
        if obj:
            require(result.stdout == b'' and output.stat().st_size > 0, name + ' missing object')
            return output.read_bytes()
        require(b'define dso_local i32 @main(' in result.stdout, name + ' missing LLVM entry')
        return result.stdout

    direct = emit('direct')
    require(not default.exists(), mode + ' created a default cache')
    require(emit('cold', cache) == direct, mode + ' cached output differs')
    generation = published_queries(cache)
    require(len(generation) == 1 and any(cache.rglob('*.mlfqr')), mode + ' cold cache is empty')
    require(emit('warm', cache, failpoint='before-index') == direct
            and published_queries(cache) == generation, mode + ' failed to reuse the generation')
    require(emit('explicit-on', cache, '1') == direct, mode + ' explicit override failed')
    emit('bad-directory', blocked, error=b'cannot create source query cache')
    graph, = cache.rglob('query-graph-v3')
    scope = graph.parent
    lock = scope / '.lock'
    lock.unlink(missing_ok=True)
    if os.name == 'posix' and os.geteuid() != 0:
        permissions = scope.stat().st_mode & 0o777
        scope.chmod(0o555)
        try:
            emit('read-only', cache, error=b'cannot acquire source query cache lock')
            require(not lock.exists(), mode + ' created a lock in a read-only cache')
        finally:
            scope.chmod(permissions)
    else:
        lock.mkdir()
        emit('bad-lock', cache, error=b'cannot acquire source query cache lock')
    require(emit('off', setting='0') == direct and not default.exists(), mode + ' cached with 0')
    emit('conflict', cache, '0', error=b'MLF_INCREMENTAL=0 cannot be combined with MLF_SOURCE_CACHE_DIR')
    for value in ('false', '2'):
        emit('invalid-' + value, setting=value, error=b'invalid MLF_INCREMENTAL')
    require(not default.exists(), mode + ' published a rejected input')
    require(emit('on', setting='1') == direct and published_queries(default / 'cache/source-roots'),
            mode + ' did not restore the default cache')
    default.rename(work / 'saved-default')
    default.write_text('regular file\n')
    require(emit('fallback', setting='1') == direct, mode + ' failed to fall back to memory')


def check_transient_emission(runner, compiler, unusable):
    source = 'main = printInt 42'
    for label, args, stdin in (('expr', ['--expr', source], None), ('stdin', ['-'], source.encode())):
        command = [compiler, '--emit-llvm', *args]
        env = {'MLF_SOURCE_CACHE_DIR': str(unusable), 'MLF_INCREMENTAL': '0'}
        result = runner.run(label + '-emit', command, stdin=stdin, overrides=env)
        require(b'define dso_local i32 @main(' in result.stdout, label + ' missed LLVM output')
        invalid = runner.run(label + '-emit-invalid', command, stdin=stdin, status=1, expected=b'',
                             overrides={**env, 'MLF_INCREMENTAL': 'false'})
        require(b'Verification: invalid MLF_INCREMENTAL' in invalid.stderr,
                label + ' ignored invalid MLF_INCREMENTAL')


def check_source_root(runner, compiler):
    work = runner.root
    for mode in ('--emit-llvm', '--emit-llvm-gc', '--emit-object'):
        check_emission_cache(runner, compiler, mode)
    # The same independent program is also built through the package and
    # installed-native entry adapters. Its local identity is used at two types.
    common = work / 'Unified.emlf'
    common.write_text(UNIFIED_SOURCE)
    runner.run('unified-file', [compiler, '--run', common],
               overrides={'MLF_SOURCE_CACHE_DIR': str(work / 'unified-cache')}, expected=b'42\n')
    runner.run('unified-expr', [compiler, '--run', '--expr', UNIFIED_SOURCE], expected=b'42\n')
    runner.run('unified-stdin', [compiler, '--run', '-'], stdin=UNIFIED_SOURCE.encode(), expected=b'42\n')
    modules = work / 'modules'
    modules.mkdir()
    # The import cycle contains a mutually recursive pair and a separately
    # generalized identity used at Int and Bool in the same root.
    (modules / 'Even.emlf').write_text(
        'module Even (even, identity) where\nimport qualified Odd\n'
        'even n = if n == 0 then True else Odd.odd (n-1)\nidentity x = x\n')
    odd = modules / 'Odd.emlf'
    odd_source = ('module Odd (odd) where\nimport qualified Even\n'
                  'odd n = if n == 0 then False else Even.even (n-1)\n')
    odd.write_text(odd_source)
    source = ('import qualified Even\nmain = printInt (if Even.identity (Even.even 3) '
              'then 7 else Even.identity 42)\n')
    entry = work / 'Main.emlf'
    entry.write_text(source)
    argv = [compiler, '-i', modules]
    cache = work / 'selected source cache'

    def file_run(name, args, **expectations):
        return runner.run(name, [*argv, *args], overrides={'MLF_SOURCE_CACHE_DIR': str(cache)}, **expectations)

    unusable = work / 'regular-file'
    unusable.write_text('not a cache directory\n')
    no_storage = {'MLF_SOURCE_CACHE_DIR': str(unusable)}
    check_transient_emission(runner, compiler, unusable)

    runner.run('literal-type', [compiler, '--no-prelude', '--type', '--expr', '5'],
               overrides=no_storage, expected=b'Int\n')
    literal = require_source(runner, 'literal-type')
    require(len(literal) == 1, 'a primitive expression should report its single source root')
    runner.run('expr-run', [*argv, '--run', '--expr', source], overrides=no_storage, expected=b'42\n')
    runner.run('stdin-type', [*argv, '--type'], stdin=source.encode(), overrides=no_storage, expected=b'IO ()\n')
    runner.run('stdin-run', [*argv, '--run', '-'], stdin=source.encode(), overrides=no_storage, expected=b'42\n')
    for name in ('expr-run', 'stdin-type', 'stdin-run'):
        require_source(runner, name, 'Even', 'Odd')
    default_build = work / '.mlf-build'
    require(not default_build.exists(), 'expression or stdin created a default cache')
    if os.name == 'posix':
        # An old graph may have a valid generations/ but no usable place for
        # results. A broken symlink is neither a regular file nor a directory.
        implicit = {'MLF_SOURCE_CACHE_DIR': ''}
        runner.run('default-first', [*argv, '--run', entry], overrides=implicit, expected=b'42\n')
        graph, = default_build.rglob('query-graph-v3')
        # Keep a complete, traversable graph. Only listing the scope and
        # creating its lock are forbidden. Both policies use the same scope.
        if os.geteuid() != 0:
            scope = graph.parent
            lock = scope / '.lock'
            lock.unlink()
            for name in ('results', 'generations', 'staging'):
                (graph / name).mkdir(exist_ok=True)
            mode = scope.stat().st_mode & 0o777
            scope.chmod(0o111)
            try:
                require(not os.access(scope, os.R_OK) and not os.access(scope, os.W_OK) and os.access(scope, os.X_OK),
                        'source cache fixture must only allow traversal')
                runner.run('default-search-only', [*argv, '--run', entry], overrides=implicit, expected=b'42\n')
                error = runner.run('explicit-search-only', [*argv, '--run', entry], status=1, expected=b'',
                                   overrides={'MLF_SOURCE_CACHE_DIR': str(scope.parent)})
                require(b'cannot acquire source query cache lock' in error.stderr and not lock.exists(),
                        'explicit source cache silently fell back or created a lock')
            finally:
                scope.chmod(mode)
        graph.rename(work / 'saved-graph')
        (graph / 'generations').mkdir(parents=True)
        blocked = graph / 'staging'
        blocked.symlink_to('missing-directory')
        try:
            runner.run('default-broken-staging', [*argv, '--run', entry],
                       overrides=implicit, expected=b'42\n')
            require(not published_queries(default_build), 'published to an unavailable default cache')
        finally:
            blocked.unlink()
        default_build.rename(work / 'blocked-default-cache')
    # An inaccessible implicit cache must still allow checking a read-only project.
    # A regular file in the way gives the same failure even for privileged CI users.
    default_build.write_text('not a directory\n')
    runner.run('uncachable-default', [*argv, '--type', entry],
               overrides={'MLF_SOURCE_CACHE_DIR': ''}, expected=b'IO ()\n')
    file_error = runner.run('unusable-file-cache', [*argv, '--type', entry],
                            overrides=no_storage, status=1, expected=b'')
    require(file_error.stderr, 'explicit unusable file cache was silently ignored')

    target = work / 'root.xmlf'
    target.write_bytes(file_run('file-target', [entry]).stdout)
    require_source(runner, 'file-target', 'Even', 'Odd')
    runner.run('check-target', [compiler, '--check', target], expected=b'IO ()\n')
    runner.run('run-target', [compiler, '--run-xmlf', target], expected=b'42\n')
    llvm = file_run('file-llvm', ['--emit-llvm', entry]).stdout
    require_source(runner, 'file-llvm', 'Even', 'Odd')
    require(b'define dso_local i32 @main(' in llvm and b'dependency ' not in llvm, 'expected standalone LLVM on stdout')
    file_run('file-llvm-warm', ['--emit-llvm-gc', entry], expected=llvm)
    require_source(runner, 'file-llvm-warm', 'Even', 'Odd')
    cold = published_queries(cache)
    require(cold and any(cache.rglob('*.mlfqr')), 'file root did not publish checked queries')
    file_run('file-warm', ['--run', entry], expected=b'42\n')
    require(published_queries(cache) == cold, 'warm file produced a different query generation')

    odd.write_text(odd_source.replace('then False', 'then True'))
    file_run('dependency-changed', ['--run', entry], expected=b'7\n')
    require(file_run('dependency-changed-llvm', ['--emit-llvm', entry]).stdout != llvm,
            'editing an imported function reused obsolete LLVM')
    changed = published_queries(cache)
    require(changed != cold, 'editing an imported definition reused the old generation')

    for label, text, phase in (
        ('infer', 'main = putStrLn 1\n', b'Inference:'),
        ('resolve', 'import MissingRootModule\nmain = printInt 1\n', b'ModuleResolution:'),
        ('parse', 'main = (\n', b'Parsing:'),
    ):
        entry.write_text(text)
        error = file_run('rejected-' + label, ['--run', entry], status=1, expected=b'')
        require(error.stderr.startswith(phase), label + ' reported the wrong compilation phase')
        require(published_queries(cache) == changed, label + ' published a failed file root')
    entry.write_text(source)
    odd.write_text(odd_source)
    file_run('restored-run', ['--run', entry], expected=b'42\n')
    check_headerless_groups(runner, compiler)
    check_script_instances(runner, compiler)
    check_executable_entry(runner, [compiler], ('--run', '--emit-llvm', '--emit-llvm-gc'))


def check_installed_root(runner, compiler):
    work = runner.root
    entry = work / 'NativeMain.emlf'
    # Bootstrap.Std.length crosses the installed object boundary. A local-only
    # program could return the same value after entirely bypassing that object.
    (work / 'Local.emlf').write_text('module Local (items) where\nitems = [3, 4]\n')
    entry.write_text('module Main where\nimport qualified Bootstrap.Std as S\nimport qualified Local\n'
                     'main = printInt (S.length Local.items)\n')
    executable = work / 'native-main'
    receipt = work / 'native-build/receipt.json'
    installation = json.loads(runner.run('installed-info', [compiler, '--native-install-info']).stdout)
    require(installation['format'] == 'MLF-NATIVE-INSTALLATION-1'
            and installation['export_abi'] == 'mlf-crate-boxed/2',
            'installation does not use the generic native crate contract')
    runtime = installation['runtime']
    argv = [compiler, '-i', work]
    check_executable_entry(runner, argv, ('--emit-native-llvm',))
    includes = [arg for path in installation['source_roots'] for arg in ('-i', path)]
    checked = runner.run('installed-standalone-llvm', [*argv, *includes, '--emit-llvm', entry]).stdout
    checked_rows = require_source(runner, 'installed-standalone-llvm', 'Main', 'Local')
    require(b'define dso_local i32 @main(' in checked and b'dependency ' not in checked,
            'standalone LLVM includes invalid text or has no entry')
    runner.run('build-installed-file', [*argv, entry, '-o', executable, '--build-dir', 'native-build'],
               overrides={'MLF_SOURCE_CACHE_DIR': ''}, expected=(str(receipt) + '\n').encode())
    runner.run('execute-installed-file', [executable], expected=b'2\n')
    report = json.loads(receipt.read_text())
    selected = require_source(runner, 'build-installed-file', 'Main', 'Local')
    require(selected == report.get('dependency_modes'), 'stderr disagrees with the executable receipt')
    runner.run('installed-native-llvm', [*argv, '--emit-native-llvm', entry],
               expected=(receipt.parent / 'program.ll').read_bytes())
    emitted = require_source(runner, 'installed-native-llvm', 'Main', 'Local')
    require(emitted == [row for row in selected if row['dependency'] != 'runtime'],
            'native LLVM and executable compilation selected different dependencies')
    owners = {row['dependency'] for row in selected if row['mode'] == 'native' and row['dependency'] != 'runtime'}
    require(owners and owners <= {row['dependency'] for row in checked_rows if row['mode'] == 'ir'},
            'standalone IR and native linking did not consume the same installed dependencies')

    # Only obstruct the admitted scope. The parent stays writable, so an
    # erroneous retry without the prepared library could create a second one.
    cache = work / 'installed-source-cache'
    cache.mkdir()
    env = {'MLF_SOURCE_CACHE_DIR': str(cache), 'MLF_INCREMENTAL': ''}
    emit = [*argv, *includes, '--emit-llvm', entry]
    runner.run('installed-cache-cold', emit, overrides=env, expected=checked)
    require(modes(runner, 'installed-cache-cold') == checked_rows,
            'explicit cache changed the prepared IR dependency selection')
    scope, = cache.iterdir()
    generation = published_queries(scope)
    require(len(generation) == 1, 'installed emission did not publish one generation')
    lock = scope / '.lock'
    lock.unlink(missing_ok=True)
    lock.mkdir()
    try:
        output = work / 'blocked.obj'
        for mode in ('--emit-llvm', '--emit-llvm-gc', '--emit-object'):
            target = ['--target', 'x86_64-pc-windows-gnu', '--object', output] if mode == '--emit-object' else []
            error = runner.run('installed-locked-' + mode[2:], [*argv, *includes, mode, *target, entry],
                               overrides=env, status=1, expected=b'')
            require(b'Verification: cannot acquire source query cache lock' in error.stderr
                    and not output.exists() and list(cache.iterdir()) == [scope],
                    mode + ' bypassed the explicit cache lock or emitted an object')
    finally:
        lock.rmdir()
    error = runner.run('installed-cache-publish', emit, status=1, expected=b'',
                       overrides={**env, 'MLF_QUERY_FAILPOINT': 'before-results'})
    require(b'Verification: query publication interrupted before results' in error.stderr
            and list(cache.iterdir()) == [scope], 'publication failure retried another scope')
    runner.run('installed-cache-restored', emit, overrides=env, expected=checked)
    require(modes(runner, 'installed-cache-restored') == checked_rows and list(cache.iterdir()) == [scope]
            and published_queries(scope) == generation, 'restored lock changed the prepared cache scope')

    linked = report['link_objects']
    link = next(row for row in report['commands'] if row['phase'] == 'link')['command']
    require(len(linked) >= 2 and all(row['path'] in link and sha(row['path']) == row['sha256'] for row in linked),
            'link did not receive both the recorded native library object and runtime')
    providers = report['native_providers']
    require(report.get('complete') and report.get('runtime_reused')
            and report.get('format') == 'MLF-NATIVE-PROGRAM-BUILD-3'
            and len(providers) == len(owners)
            and {row['dependency'] for row in providers} == owners,
            'executable did not record its selected native crate providers')
    installed = {row['contract']['crate_id']: row for row in installation['providers']}
    require(all(installed[row['dependency']]['contract']['format'] == 'MLF-NATIVE-CRATE-1'
                and installed[row['dependency']]['object'] ==
                    {'path': row['path'], 'sha256': row['sha256']} for row in providers),
            'selected objects differ from their installed crate contracts')
    require({row['path'] for row in linked} == {row['path'] for row in providers} | {runtime['path']}
            and runtime in linked,
            'native link inventory differs from the selected providers and runtime')
    require(published_queries(work / '.mlf-build/cache/source-roots'),
            'executable preparation skipped file-root query publication')
    require(not list(work.rglob('*.mlfci')) and not list(work.rglob('*.mlfco')),
            'direct executable compilation published package crate artifacts')

    invalid = work / 'InvalidNativeMain.emlf'
    invalid.write_text(entry.read_text().replace('printInt (S.length Local.items)',
        'ioBind (printInt (S.length Local.items)) (\\_ -> ioReturn 42)'))
    rejected = work / 'invalid-native-main'
    error = runner.run('reject-native-non-unit', [*argv, '--compile', invalid, '-o', rejected],
                       status=1, expected=b'')
    require(b'program must have type IO () to run' in error.stderr and not rejected.exists(),
            'native executable compilation accepted an IO Int entry')

    # Missing or damaged optional provider objects must use the checked bodies
    # through the same plan runner as package dependencies. The original native
    # boundary program still has the independently known result 2.
    for label, corrupt in (('missing-provider', False), ('damaged-provider', True)):
        with ExitStack() as mutations:
            for provider in providers:
                mutations.enter_context(unavailable_native_file(provider['path'], corrupt))
            fallback_exe = work / label
            fallback_receipt = work / (label + '-build/receipt.json')
            runner.run('build-' + label,
                       [*argv, entry, '-o', fallback_exe, '--build-dir', label + '-build'],
                       expected=(str(fallback_receipt) + '\n').encode())
            fallback = json.loads(fallback_receipt.read_text())
            decisions = require_source(runner, 'build-' + label, 'Main', 'Local')
            fallback_owners = {row['dependency']: row['mode'] for row in decisions}
            require(decisions == fallback['dependency_modes'] and fallback['complete']
                    and fallback['runtime_reused'] and fallback['fallback_reason']
                    and any(fallback_owners.get(owner) == 'ir' for owner in owners)
                    and all(fallback_owners.get(owner) in ('ir', 'unused') for owner in owners),
                    label + ' did not fall back to checked crate implementations')
            require(not owners.intersection(row['dependency'] for row in fallback['native_providers'])
                    and not {row['path'] for row in providers}.intersection(
                        row['path'] for row in fallback['link_objects'])
                    and runtime in fallback['link_objects'],
                    label + ' linked an unavailable object or omitted the runtime')
            runner.run('execute-' + label, [fallback_exe], expected=b'2\n')

    # The runtime has no checked-library fallback. Reject corruption before
    # publishing either a completed receipt or an executable.
    runtime_exe = work / 'damaged-runtime'
    with unavailable_native_file(runtime['path'], corrupt=True):
        rejected = runner.run('reject-damaged-runtime',
                              [*argv, entry, '-o', runtime_exe, '--build-dir', 'damaged-runtime-build'],
                              status=1, expected=b'')
        require(str(runtime['path']).encode() in rejected.stderr and not runtime_exe.exists()
                and not (work / 'damaged-runtime-build/receipt.json').exists(),
                'damaged runtime was accepted or published a build')

    restored_exe = work / 'restored-native'
    runner.run('build-restored-native', [*argv, entry, '-o', restored_exe, '--build-dir', 'restored-build'],
               expected=(str(work / 'restored-build/receipt.json') + '\n').encode())
    restored = json.loads((work / 'restored-build/receipt.json').read_text())
    require(restored['native_providers'] == providers and restored['link_objects'] == linked,
            'restoring installation bytes did not restore native selection')
    runner.run('execute-restored-native', [restored_exe], expected=b'2\n')

    common = work / 'Unified.emlf'
    common.write_text(UNIFIED_SOURCE)
    unified_exe = work / 'unified-native'
    runner.run('build-unified-installed', [compiler, common, '-o', unified_exe, '--build-dir', 'unified-build'],
               expected=(str(work / 'unified-build/receipt.json') + '\n').encode())
    runner.run('execute-unified-installed', [unified_exe], expected=b'42\n')

    # An explicit local module with the same public name has different semantics.
    override = work / 'override'
    (override / 'Bootstrap').mkdir(parents=True)
    (override / 'Bootstrap/Std.emlf').write_text('module Bootstrap.Std (length) where\nlength xs = 19\n')
    shadow_exe = work / 'shadowed-main'
    shadow_receipt = work / 'shadow-build/receipt.json'
    runner.run('build-shadowed-source', [compiler, '-i', override, '-i', work, entry, '-o', shadow_exe,
                                        '--build-dir', 'shadow-build'],
               expected=(str(shadow_receipt) + '\n').encode())
    shadow = json.loads(shadow_receipt.read_text())
    shadow_rows = require_source(runner, 'build-shadowed-source', 'Main', 'Local', 'Bootstrap.Std')
    require(shadow_rows == shadow['dependency_modes'] and not shadow['native_providers']
            and shadow['runtime_reused'] and shadow['link_objects'] == [runtime],
            'the shadowed standard-library object still entered the native link')
    runner.run('execute-shadowed-source', [shadow_exe], expected=b'19\n')

    # Missing imported sources attempt the ordinary fallback and keep their
    # module-resolution diagnostic. Malformed source fails before admission.
    for label, source, phases in (
        ('native-missing-import', 'import MissingInstalledModule\nmain = 1\n',
         (b'native library fallback: ModuleResolution:', b'ModuleResolution:')),
        ('native-parse-error', 'main = (\n', (b'Parsing:',)),
    ):
        result = runner.run(label, [compiler, '--emit-native-llvm', '--expr', source],
                            status=1, expected=b'')
        diagnostics = result.stderr.splitlines()
        require(diagnostics and diagnostics[0].startswith(phases[0]), label + ': wrong initial diagnostic')
        if len(phases) == 2:
            require(any(line.startswith(phases[1]) for line in diagnostics[1:]),
                    label + ': fallback lost the module-resolution error')
