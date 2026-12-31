"""Build and run the three independent named-query control programs."""
import argparse
from contextlib import contextmanager
import os
from pathlib import Path
import shutil
import sys
import tomllib

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE.parent / 'a1-private-index'))
sys.path.insert(0, str(ROOT / 'tools/testing'))
import helper as guard
from receipt_selection import select

LEVELS = ('0', '2')
GHC_JOBS_CHOICES = (1, 2, 4)
LIMITS = dict(address_space_per_process_bytes=6*1024**3, disk_free_floor_bytes=5*1024**3,
              host_available_floor_bytes=3*1024**3, process_tree_rss_bytes=5*1024**3,
              max_work_bytes=2*1024**3, wall_seconds=600)


def available_cpu_count():
    if hasattr(os, 'sched_getaffinity'):
        try:
            cpus = len(os.sched_getaffinity(0))
            if cpus >= 1:
                return cpus
        except OSError:
            pass
    return os.cpu_count() or 1


def default_ghc_jobs(cpu_count=None):
    cpus = cpu_count if cpu_count is not None else available_cpu_count()
    if cpus >= 4:
        return 4
    if cpus >= 2:
        return 2
    return 1


def module_pairs(directory):
    """Inventory only complete, non-entry module pairs from one fresh --make."""
    guard.require(directory.is_dir() and not directory.is_symlink(), 'missing object directory')
    files = {}
    for path in directory.rglob('*'):
        guard.require(not path.is_symlink(), 'linked context object')
        if path.is_dir() or path.stem == 'Main':
            continue
        guard.require(path.is_file() and path.suffix in ('.o', '.hi'), 'unexpected context object')
        files[str(path.relative_to(directory))] = guard.sha(path)
    interfaces = {name[:-3] for name in files if name.endswith('.hi')}
    objects = {name[:-2] for name in files if name.endswith('.o')}
    guard.require(objects and objects == interfaces, 'incomplete context module pairs')
    return files


def read_datatype(receipt, digest, record):
    path = guard.regular(receipt)
    guard.require(guard.sha(path) == digest, 'datatype receipt digest mismatch')
    prior = guard.load(path)
    guard.require(prior.get('complete') is True and 'error' not in prior and prior.get('suite') == 'datatype-context'
                  and [item['optimization'] for item in prior['checks']] == list(LEVELS),
                  'completed datatype controls required')
    for field in ('inputs', 'ordinary_object_producer', 'compilation'):
        guard.require(prior[field] == record[field], 'changed context ' + field)
    return path.parent, prior['module_pairs']


def import_pairs(base, pairs, label, destination):
    source = base / (label + '-objects')
    actual = module_pairs(source)
    guard.require(actual == pairs[label], 'datatype objects changed for ' + label)
    destination.mkdir()
    # Paths come from our walk, never from the receipt. GHC still checks the
    # dependency graph and compiles each program's Main in its own directory.
    for name in actual:
        target = destination / name
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source / name, target)
        guard.require(guard.sha(target) == actual[name], 'changed context object during copy')
    return len(actual) // 2


@contextmanager
def control_receipt(path, record):
    guard.save(path, record)
    try:
        yield
        # Publish success only after releasing the lock. A failed final write
        # must leave the in-progress record incomplete for the error handler.
        guard.save(path, dict(record, complete=True))
    except BaseException as error:
        guard.save(path, dict(record, complete=False, error=repr(error)))
        raise


def run(script, suite, banner, description):
    parser = argparse.ArgumentParser(description=description)
    parser.add_argument('--producer', type=Path, required=True)
    parser.add_argument('--source', type=Path, default=ROOT)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--ghc-jobs', type=int, choices=GHC_JOBS_CHOICES, default=None,
                        help='GHC module workers for --make (default: auto up to 4 within CPU count)')
    if suite != 'datatype-context':
        parser.add_argument('--reuse-datatype', nargs=2, metavar=('RECEIPT', 'SHA256'),
                            help='verified outputs of the preceding datatype step in this job')
    args = parser.parse_args()
    ghc_jobs = args.ghc_jobs if args.ghc_jobs is not None else default_ghc_jobs()
    chosen = select(suite + '/', LEVELS)
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    producer, source = args.producer.resolve(), args.source.resolve()
    direct_path = source / 'tools/shared/test_direct.py'
    direct = guard.module(direct_path, 'query_control_authentication')

    def authenticate():
        if suite == 'contract-context':
            return guard.authenticate(producer, source)
        return direct.authenticate_build(producer / 'receipt.json', producer / 'bin', root=source)

    manifest = ROOT / 'shared-sources.toml'
    roots = [HERE, *(ROOT / name for name in tomllib.loads(manifest.read_text(encoding='utf-8'))['source_roots'])]
    # Only Main is private to each program. Pass it explicitly and keep the
    # module search path identical for every build at a given optimization.
    flags = ['-fpedantic-bottoms', '-fno-state-hack', '-Werror=incomplete-patterns',
             '-Werror=incomplete-uni-patterns', '-package-env', '-', '-i', *['-i'+str(d) for d in roots]]
    files = {manifest, Path(__file__), Path(guard.__file__), direct_path}
    for directory in roots:
        files.update(directory.rglob('*.hs'))
    for program in ('datatype-context', 'contract-context', 'sparse-contracts'):
        files.update(HERE.parent / program / name for name in ('Main.hs', 'run_controls.py'))
    pins = {str(f): guard.sha(f) for f in files}
    environment = {name: os.environ.get(name) for name in
                   ('GITHUB_RUN_ID', 'GITHUB_RUN_ATTEMPT', 'GITHUB_JOB', 'RUNNER_NAME', 'GHC_PACKAGE_PATH')}
    record = dict(complete=False, performance_samples=0, suite=suite, inputs=pins, checks=[],
                  compilation=dict(flags=flags, environment=environment), module_pairs={})
    receipt = out / 'receipt.json'
    with control_receipt(receipt, record):
        build_dir = ROOT / '.mlf-build'
        build_dir.mkdir(exist_ok=True)
        with guard.SerialLock(build_dir):
            auth = authenticate()
            record['ordinary_object_producer'] = auth
            guard.save(receipt, record)
            for rel in ('host/ghc/cbits/host.c', 'runtime/mlf_process_supervisor.c'):
                guard.require(guard.sha(ROOT/rel) == guard.sha(source/rel), 'unchanged borrowed C object input')
            seed = None
            if getattr(args, 'reuse_datatype', None):
                seed = read_datatype(*args.reuse_datatype, record)
                record['datatype_receipt_sha256'] = args.reuse_datatype[1]
            runner = guard.Runner(out, LIMITS)
            for opt in LEVELS if chosen is None else (chosen,):
                label = 'O' + opt
                objects, binary = out / (label+'-objects'), out / (label+'-binary')
                imported = import_pairs(*seed, label, objects) if seed else 0
                argv = [auth['ghc']['path'], '--make', f'-j{ghc_jobs}', '-'+label, *flags,
                        '-odir', objects, '-hidir', objects, Path(script).resolve().with_name('Main.hs'),
                        producer/'host.o', producer/'supervisor.o', '-o', binary]
                runner.run(argv, ROOT, out / (label+'-build'))
                if suite == 'datatype-context':
                    record['module_pairs'][label] = module_pairs(objects)
                results = out / (label+'-run')
                runner.run([binary], ROOT, results)
                stdout = (results/'stdout').read_text()
                guard.require(stdout.startswith('PASS ' + banner + ': ') and not (results/'stderr').read_bytes(),
                              'complete independent control matrix')
                record['checks'].append(dict(optimization=opt, stdout=stdout, imported_modules=imported))
                guard.save(receipt, record)
                print(stdout.strip(), flush=True)
            guard.check_pins(pins)
            guard.require(authenticate() == auth, 'unchanged ordinary object producer')
