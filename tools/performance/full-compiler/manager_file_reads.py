"""Summarize read syscalls in the package manager and its threads from strace -ff -y."""
import argparse
from collections import Counter, defaultdict
import hashlib
import json
from pathlib import Path, PurePosixPath
import re

SYSCALLS = "open,openat,openat2,read,pread64,readv,preadv,preadv2,clone,clone3,fork,vfork,execve,execveat"
OPEN = {"open", "openat", "openat2"}
READ = {"read", "pread64", "readv", "preadv", "preadv2"}
BIRTH = {"clone", "clone3", "fork", "vfork"}
QUOTED = re.compile(r'"((?:\\.|[^"\\])*)"')
LINE = re.compile(r'^([a-z0-9_]+)\((.*)\)\s+=\s+(-?\d+)(.*)$')
AREA = re.compile(r'^[A-Za-z0-9_-]+$')
ESCAPE = re.compile(rb'\\([0-7]{1,3}|x[0-9a-fA-F]{2}|[\\">abfnrtv])')


def unescape(path):
    def decode(match):
        item = match[1]
        if item[:1] in b'01234567':
            return bytes([int(item, 8)])
        if item.startswith(b'x'):
            return bytes([int(item[1:], 16)])
        return {b'a': b'\a', b'b': b'\b', b'f': b'\f', b't': b'\t', b'n': b'\n',
                b'r': b'\r', b'v': b'\v'}.get(item, item)
    raw = ESCAPE.sub(decode, path.encode('utf-8', 'surrogateescape'))
    return raw.decode('utf-8', 'surrogateescape')


def read_calls(trace, label):
    for line in trace:
        line = line.rstrip('\n')
        if not line:
            continue
        match = LINE.match(line)
        if match:
            if int(match[3]) >= 0:
                yield match[1], match[2], int(match[3]), match[4]
        elif line.startswith(tuple(c+'(' for c in OPEN | READ | BIRTH | {'execve', 'execveat'})) or 'resumed>' in line:
            # strace prints "= ?" when a syscall is interrupted by exit.
            if not re.search(r'\)\s+=\s+\?(?:\s|$)', line):
                raise ValueError(f"unsupported syscall record in {label}: {line[:140]}")



def calls(path):
    with path.open(encoding='utf-8', errors='surrogateescape') as trace:
        yield from read_calls(trace, path.name)


def summarize(prefix, manager, areas):
    """Analyze one freshly captured command, excluding every child process."""
    prefix = Path(prefix)
    if not areas or len(set(areas.values())) != len(areas) or any(not AREA.fullmatch(k) or not PurePosixPath(v).is_absolute() for k, v in areas.items()):
        raise ValueError('supply distinct absolute path roots and simple area names')
    roots = sorted(((str(PurePosixPath(v)), k) for k, v in areas.items()), key=lambda x: -len(x[0]))
    files = {int(p.name[len(prefix.name)+1:]): p for p in prefix.parent.iterdir()
             if p.name.startswith(prefix.name+'.') and p.name[len(prefix.name)+1:].isascii() and p.name[len(prefix.name)+1:].isdigit() and p.is_file()}
    if not files:
        raise ValueError('no per-task trace files')

    execs = defaultdict(list)
    kids = defaultdict(set)
    children = set()
    for pid, path in files.items():
        for name, args, ret, unused in calls(path):
            if name in BIRTH and ret:
                children.add(ret)
                if name in {'clone','clone3'} and re.search(r'\bCLONE_THREAD\b', args):
                    kids[pid].add(ret)
            elif name in {'execve','execveat'}:
                quoted = QUOTED.search(args)
                execs[pid].append((name, unescape(quoted[1]) if quoted else None))
    heads = set(files) - children
    if len(heads) != 1:
        raise ValueError('expected one traced root process; use a fresh trace prefix')
    root = heads.pop()
    if execs[root] != [('execve', str(manager))]:
        raise ValueError('trace the absolute manager directly, without a launcher or a later exec')
    admitted = {root}
    queue = [root]
    while queue:
        for child in kids[queue.pop()] - admitted:
            if child not in files or execs[child]:
                raise ValueError('incomplete thread trace or a new executable in a manager thread')
            admitted.add(child)
            queue.append(child)

    def relative(path):
        if path is None:
            return None
        path = unescape(path)
        for base, label in roots:
            if path == base:
                return label
            start = base.rstrip('/')+'/'
            if path.startswith(start):
                return label+'/'+path[len(start):]
        return None

    counts = defaultdict(Counter)
    total = Counter()
    digest = hashlib.sha256()
    for pid in sorted(admitted):
        f = files[pid]
        with f.open('rb') as inp:
            part = hashlib.sha256()
            for chunk in iter(lambda: inp.read(1 << 20), b''):
                part.update(chunk)
            digest.update(f'{pid} {part.hexdigest()}\n'.encode())
        started = pid != root
        for name, args, ret, suffix in calls(f):
            if not started:
                started = name == 'execve'
                continue
            key = None
            if name in OPEN:
                path = QUOTED.search(args)
                flags = args[path.end():] if path else ''
                if not re.search(r'\bO_(?:RDONLY|RDWR)\b', flags) or re.search(r'\bO_(?:PATH|DIRECTORY)\b', flags):
                    continue
                total['opens'] += 1
                key = relative(suffix[1:-1] if suffix.startswith('<') and suffix.endswith('>') else None)
                if key is not None:
                    counts[key]['opens'] += 1
            elif name in READ:
                total['reads'] += 1
                total['bytes'] += ret
                fd = re.match(r'-?\d+<(.*?)>,\s', args)
                key = relative(fd[1] if fd else None)
                if key is not None:
                    counts[key]['reads'] += 1
                    counts[key]['bytes'] += ret
    groups = defaultdict(Counter)
    for key, c in counts.items():
        group = key.split('/', 1)[0] + ' / ' + (PurePosixPath(key).suffix or '(no extension)')
        groups[group].update(c)
        groups[group]['paths'] += 1
    return {
        'root_pid': root, 'manager_tids': sorted(admitted), 'traced_tasks': len(files),
        'trace_manifest_sha256': digest.hexdigest(),
        'all_read_opens': total['opens'], 'all_fd_reads': total['reads'], 'all_returned_bytes': total['bytes'],
        'project_paths': len(counts), 'project_reopened_paths': sum(v['opens'] > 1 for v in counts.values()),
        'project_bytes': sum(v['bytes'] for v in counts.values()),
        'groups': {k: {name: c[name] for name in ('paths','opens','reads','bytes')} for k, c in sorted(groups.items())},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--prefix', type=Path, required=True, help='the value passed to strace -o')
    parser.add_argument('--manager', required=True, help='the absolute executable passed directly to strace')
    parser.add_argument('--area', action='append', metavar='NAME=/absolute/path', required=True)
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    areas = {}
    for pair in args.area:
        k, sep, v = pair.partition('=')
        if not sep or k in areas:
            parser.error('expected a unique NAME=/absolute/path')
        areas[k] = v
    data = summarize(args.prefix, args.manager, areas)
    output = json.dumps(data, sort_keys=True, indent=2)+'\n'
    if args.output:
        args.output.write_text(output, encoding='utf-8')
    else:
        print(output, end='')


if __name__ == '__main__':
    main()
