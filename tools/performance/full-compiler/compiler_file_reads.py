"""Attribute immutable split-cache reads to the compiler processes that consumed each crate."""
import argparse
from collections import Counter, defaultdict
from dataclasses import dataclass, field
import hashlib
import json
from pathlib import Path, PurePosixPath
import re
import tarfile

from manager_file_reads import BIRTH, OPEN, QUOTED, READ, read_calls, unescape


CACHE_KEY = r'[a-f0-9]{64}'
UNIT = re.compile(rf'({CACHE_KEY})\.work-[^/]+/crate\.spec')
ARTIFACT = re.compile(rf'({CACHE_KEY}|\.queries/builtin-prelude/{CACHE_KEY})/unit\.(mlfci|mlfco)')
FD_PATH = re.compile(r'-?\d+<(.*?)>,\s')
ARCHIVE_NAME = re.compile(r'([^/]+)\.(\d+)')


@dataclass
class Task:
    images: list = field(default_factory=list)
    children: set = field(default_factory=set)
    threads: set = field(default_factory=set)
    specs: set = field(default_factory=set)
    sources: set = field(default_factory=set)
    paths: dict = field(default_factory=lambda: defaultdict(Counter))


def absolute(value):
    path = PurePosixPath(value)
    if not path.is_absolute() or '..' in path.parts:
        raise ValueError(f'expected an absolute recorded POSIX path: {value}')
    return str(path)


def opened_path(args, suffix):
    operand = QUOTED.search(args)
    flags = args[operand.end():] if operand else ''
    if (re.search(r'\bO_(?:RDONLY|RDWR)\b', flags)
            and not re.search(r'\bO_(?:DIRECTORY|PATH)\b', flags)
            and suffix.startswith('<') and suffix.endswith('>')):
        return unescape(suffix[1:-1])
    return None


def read_task(stream, label, cache, target):
    task = Task()
    for name, args, result, suffix in read_calls(stream, label):
        if name in ('execve', 'execveat'):
            operand = QUOTED.search(args)
            if operand is None:
                raise ValueError(f'missing executable name in {label}')
            task.images.append(unescape(operand[1]))
            task.threads.clear()
            task.specs.clear()
            task.sources.clear()
            task.paths.clear()
            continue
        if name in BIRTH and result > 0:
            if result in task.children:
                raise ValueError(f'reused child task ID {result} in {label}')
            task.children.add(result)
            if name in ('clone', 'clone3') and re.search(r'\bCLONE_THREAD\b', args):
                task.threads.add(result)
            continue
        if name in OPEN:
            path = opened_path(args, suffix)
        elif name in READ and result > 0:
            descriptor = FD_PATH.match(args)
            path = unescape(descriptor[1]) if descriptor else None
        else:
            continue
        if path is None:
            continue
        if name in READ and path.startswith(target) and path.endswith('.hs'):
            task.sources.add(path[len(target):])
        if not path.startswith(cache):
            continue
        relative = path[len(cache):]
        unit = UNIT.fullmatch(relative)
        if unit:
            task.specs.add(unit[1])
        elif ARTIFACT.fullmatch(relative):
            row = task.paths[relative]
            if name in OPEN:
                row['opens'] += 1
            else:
                row['reads'] += 1
                row['bytes'] += result
    return task


def load_tasks(prefix, archive, cache, target):
    tasks = {}
    cache = absolute(cache).rstrip('/') + '/'
    target = absolute(target).rstrip('/') + '/'

    def add(pid, name, stream):
        if pid in tasks:
            raise ValueError(f'duplicate traced task {pid}')
        tasks[pid] = read_task(stream, name, cache, target)

    if archive is None:
        prefix = Path(prefix)
        tag = prefix.name + '.'
        for path in prefix.parent.iterdir():
            pid = path.name[len(tag):]
            if path.name.startswith(tag) and pid.isascii() and pid.isdigit() and path.is_file():
                with path.open(encoding='utf-8', errors='surrogateescape') as f:
                    add(int(pid), path.name, f)
    else:
        capture = None
        with tarfile.open(archive, 'r|*') as tar:
            for member in tar:
                if member.isdir():
                    continue
                name = member.name.removeprefix('./')
                match = ARCHIVE_NAME.fullmatch(name)
                if not member.isfile() or not match or (capture is not None and capture != match[1]):
                    raise ValueError(f'expected one flat archive of per-task trace files: {member.name}')
                capture = match[1]
                with tar.extractfile(member) as f:
                    add(int(match[2]), name, (line.decode('utf-8', 'surrogateescape') for line in f))
    if not tasks:
        raise ValueError('no per-task trace files')
    return tasks


def crate_members(workload):
    by_module = {r['module']: r['relative'] for r in workload['modules']}
    if len(by_module) != len(workload['modules']):
        raise ValueError('ambiguous module in frozen workload')
    labels = {}
    for row in workload['crates']:
        paths = frozenset(by_module[module] for module in row['modules'])
        if not paths or paths in labels:
            raise ValueError('ambiguous source closure in frozen workload')
        labels[paths] = row['crate']
    return labels


def summarize(tasks, manager, compiler, workload):
    manager, compiler = absolute(manager), absolute(compiler)
    children = [pid for task in tasks.values() for pid in task.children]
    if len(children) != len(set(children)) or not set(children) <= tasks.keys():
        raise ValueError('incomplete or multiply owned child task')
    roots = tasks.keys() - set(children)
    if len(roots) != 1 or tasks[next(iter(roots))].images != [manager]:
        raise ValueError('expected a single direct package-manager invocation')
    root = next(iter(roots))
    reachable = {root}
    pending = [root]
    while pending:
        new = tasks[pending.pop()].children - reachable
        reachable.update(new)
        pending.extend(new)
    if len(reachable) != len(tasks):
        raise ValueError('capture contains tasks outside the package-manager process tree')
    labels = crate_members(workload)
    owners = {}
    files = defaultdict(dict)
    covered = set()
    compiler_roots = []
    for pid, task in tasks.items():
        if compiler not in task.images:
            continue
        if task.images != [compiler]:
            raise ValueError('compiler task executed more than one image')
        compiler_roots.append(pid)
        pending = [pid]
        specs, sources = set(), set()
        counted = defaultdict(Counter)
        while pending:
            tid = pending.pop()
            current = tasks[tid]
            if tid in covered or (tid != pid and current.images):
                raise ValueError('ambiguous compiler thread ownership')
            covered.add(tid)
            pending.extend(current.threads)
            specs.update(current.specs)
            sources.update(current.sources)
            for path, row in current.paths.items():
                counted[path].update(row)
        if not specs and not counted:
            continue
        if len(specs) != 1 or frozenset(sources) not in labels:
            raise ValueError('compiler input does not match one frozen crate and one working crate.spec')
        key = specs.pop()
        owner = labels[frozenset(sources)]
        if key in owners or owner in owners.values():
            raise ValueError('crate compiled twice in the same capture')
        owners[key] = owner
        for path, row in counted.items():
            if row['bytes']:
                files[path][owner] = {k: row[k] for k in ('opens', 'reads', 'bytes')}

    groups = defaultdict(Counter)
    output = {}
    for path, readers in sorted(files.items()):
        key, extension = ARTIFACT.fullmatch(path).groups()
        builtin = key.startswith('.queries/')
        owner = 'builtin-prelude' if builtin else owners.get(key, key)
        label = ('builtin-' if builtin else 'library-') + extension
        counts = groups[label]
        sizes = [row['bytes'] for row in readers.values()]
        counts['paths'] += 1
        counts['paths_with_multiple_readers'] += len(sizes) > 1
        counts['process_path_pairs'] += len(sizes)
        counts['max_readers'] = max(counts['max_readers'], len(sizes))
        counts['bytes'] += sum(sizes)
        counts['bytes_beyond_largest_reader'] += sum(sizes) - max(sizes)
        counts['positive_reads'] += sum(row['reads'] for row in readers.values())
        output[path] = dict(owner=owner, readers=readers)
    return dict(root_pid=root, trace_tasks=len(tasks), compiler_processes=len(compiler_roots),
                compiler_tasks=len(covered), compiled_crates=owners, groups=groups, files=output)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument('--prefix', type=Path, help='the prefix passed to strace -ff -o')
    source.add_argument('--archive', type=Path, help='flat tar archive of files from one trace prefix')
    parser.add_argument('--manager', required=True, help='absolute package-manager executable in the trace')
    parser.add_argument('--compiler', required=True, help='absolute compiler executable in the trace')
    parser.add_argument('--cache', required=True, help='absolute package cache in the trace')
    parser.add_argument('--target', required=True, help='absolute frozen source root in the trace')
    parser.add_argument('--workload', required=True, type=Path, help='the corresponding frozen workload.json')
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    manifest = args.workload.read_bytes()
    tasks = load_tasks(args.prefix, args.archive, args.cache, args.target)
    result = summarize(tasks, args.manager, args.compiler, json.loads(manifest))
    result['workload_sha256'] = hashlib.sha256(manifest).hexdigest()
    text = json.dumps(result, indent=2, sort_keys=True) + '\n'
    if args.output:
        args.output.write_text(text, encoding='utf-8')
    else:
        print(text, end='')


if __name__ == '__main__':
    main()

