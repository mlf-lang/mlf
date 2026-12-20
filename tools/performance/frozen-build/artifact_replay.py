"""Stream frozen cold products through the original report's checks, without extraction."""

import hashlib
import json
from pathlib import Path, PurePosixPath
import struct
import subprocess
import tarfile
import tempfile

import benchmark as bench


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def queries(data):
    rows = data['groups']
    require(data['format'] == 1 and data['reused_groups'] == 0 and data['inferred_groups'] == len(rows)
            and all(g['cached'] is False and g['members'] for g in rows)
            and len({g['id'] for g in rows}) == len(rows), 'inconsistent raw query evidence')
    return data['crate'], len(rows)


def members(path, receipt):
    require(path.stat().st_size == receipt['bytes'] and bench.sha256_file(path) == receipt['sha256'],
            'archive size or SHA-256 mismatch')
    seen = set()
    total = 0
    with tarfile.open(path, 'r:gz') as archive:
        for entry in archive:
            name = PurePosixPath(entry.name)
            require(not name.is_absolute() and '..' not in name.parts and str(name) == entry.name
                    and name not in seen, f'ambiguous archive path {entry.name}')
            seen.add(name)
            if entry.isdir():
                continue
            require(entry.isfile(), f'unsupported archive entry {name}')
            total += entry.size
            with archive.extractfile(entry) as stream:
                yield name, entry.size, stream
    require((len(seen), total) == (receipt['entries'], receipt['original_bytes']), 'archive census mismatch')


def raw(base, roots):
    for rel in roots:
        root = base / rel
        require(root.is_dir() and root.resolve() == root, f'missing or indirect cold directory {root}')
        for path in root.rglob('*'):
            require(not path.is_symlink(), f'indirect raw file {path}')
            if path.is_file():
                with path.open('rb') as stream:
                    yield PurePosixPath(path.relative_to(base)), path.stat().st_size, stream


def image(header, size, kind):
    if len(header) == 32:
        magic, cpu, _, filetype, ncmds, nbytes, _, _ = struct.unpack('<8I', header)
        if ((magic, cpu, filetype) == (0xfeedfacf, 0x100000c, kind) and ncmds
                and 8 * ncmds <= nbytes <= size - 32):
            return
    raise ValueError('invalid arm64 image header')


class Products:
    """Index receipts and boundary files only. No archive paths are written."""

    def __init__(self, runs, verify_signatures):
        self.files = {}
        self.data = {}
        self.signed = 0
        self.executables = {PurePosixPath(r['artifacts']['emlf']['path']) for r in runs}
        self.sign = verify_signatures

    def read(self, path, size, stream):
        if path.name in ('artifact.json', 'build-report.json', 'workload.json', 'unit.queries'):
            body = stream.read()
            self.data[path] = queries(json.loads(body)) if path.name == 'unit.queries' else json.loads(body)
            digest = hashlib.sha256(body).hexdigest()
        elif path in self.executables or path.suffix == '.o':
            header = stream.read(32)
            image(header, size, 2 if path in self.executables else 1)
            md = hashlib.sha256(header)
            if self.sign and path in self.executables:
                # Verify one linked file at a time under a generated name.
                # We never execute a program from the evidence bundle.
                with tempfile.TemporaryDirectory() as tmp:
                    exe = Path(tmp) / 'emlf'
                    with exe.open('xb') as file:
                        file.write(header)
                        for chunk in iter(lambda: stream.read(1024 * 1024), b''):
                            md.update(chunk)
                            file.write(chunk)
                    subprocess.run(['/usr/bin/codesign', '--verify', '--strict', exe], check=True)
                    self.signed += 1
            else:
                for chunk in iter(lambda: stream.read(1024 * 1024), b''):
                    md.update(chunk)
            digest = md.hexdigest()
        elif ('cache' in path.parts or 'source' in path.parts or
              path.suffix in ('.mlfci', '.mlfco', '.ll', '.bc', '.s', '.S')):
            digest = bench.round_archive.digest(stream)
        else:
            return
        self.files[path] = (size, digest)

    def file(self, path, digest=None, size=None):
        actual = self.files.get(path)
        require(actual and actual[0] > 0 and (digest is None or digest == actual[1])
                and (size is None or size == actual[0]), f'missing or mismatched artifact {path}')
        return actual[1]

    def split(self, run, root, runner):
        build = self.data[root / 'products/build-report.json']
        cache = root / 'cache'
        require(build['cache_directory'] == str(cache), 'mismatched package cache')
        evidence = bench.split_run.report_evidence(
            build, ['emlf'], 'cold', runner, 'native',
            wall_seconds=run['wall_seconds'], cpu_seconds=run['cpu_seconds'])
        require(evidence == run['package_evidence'], 'package scheduler or query totals changed')
        for job in build['builds']:
            unit = cache / job['key']
            receipt = self.data[unit / 'artifact.json']
            require(receipt['key'] == job['key'] and unit.parent == cache, 'different cache identity')
            for name, digest in receipt['files'].items():
                require(PurePosixPath(name).name == name, 'nonlocal artifact')
                self.file(unit / name, digest)
        publication, = build['pending-publications']
        require(publication['name'] == 'emlf' and publication['files']['program'] ==
                self.file(cache / publication['key'] / 'program', run['artifacts']['emlf']['sha256']),
                'package publication mismatch')
        if run['output_backend'] == bench.arm64.DIRECT:
            trace = run['object_actions']
            require(build['probes'] == trace['probes'] and all(
                [{k: row[k] for k in wanted} for row, wanted in zip(build[src], trace[dst], strict=True)]
                == trace[dst] for src, dst in [('commands', 'commands'), ('codegen', 'units')]),
                'different direct object or command trace')
            for row in build['codegen']:
                require(row['cached'] is False and row['producer'] == trace['producer'], 'cached direct unit')
                if row['kind'] == 'object':
                    bench.arm64._fresh_root(row)
        else:
            require(bench.matrix.object_actions(build, run['ncg'], build['toolchain']['clang']['path'], 1)
                    == run['object_actions'], 'different IR compiler trace')
        source = root / 'source'
        self.file(source / 'mlf-package.json', run['split_projection']['manifest_sha256'])
        for module in self.data[source / 'workload.json']['modules']:
            self.file(source / module['relative'], module['sha256'])
        return [PurePosixPath(row['query_report']) for row in build['crates']]

    def check(self, run, runner):
        root = PurePosixPath(run['cold_dir'])
        for key in ('build_report', 'workload'):
            if key in run:
                item = run[key]
                self.file(PurePosixPath(item['path']), item['sha256'], item['bytes'])
        for item in run['artifacts'].values():
            for row in item.get('files', [item]):
                for raw_path in row.get('paths', [row['path']]):
                    path = PurePosixPath(raw_path)
                    require(path.is_relative_to(root), 'artifact escapes cold root')
                    self.file(path, row['sha256'], row['bytes'])
        if 'crates' not in run:
            return 0
        if run['output_backend'] == bench.arm64.DIRECT:
            require(not any(p.is_relative_to(root) and p.suffix in ('.ll', '.bc', '.s', '.S')
                            for p in self.files), 'direct product includes IR or assembly')
        if 'build_report' in run:
            reports = self.split(run, root, runner)
        else:
            reports = [root / 'crates' / str(i) / 'unit.queries' for i in range(len(run['crates']) - 1)]
            reports.append(root / 'unit.queries')
        for path in reports:
            require(path.is_relative_to(root), 'query report outside the current leg')
            self.file(path.with_suffix('.mlfci'))
            self.file(path.with_suffix('.mlfco'))
        require(sorted(self.data[p] for p in reports) ==
                sorted((c['id'], c['fresh_groups']) for c in run['crates']), 'fresh inventory mismatch')
        return sum(self.data[p][1] for p in reports)


def verify(report, folder, verify_signatures=False):
    base = Path(folder).resolve()
    matrix = report['matrix']
    origin = PurePosixPath(matrix['rounds'][0]['ghc']['cold_dir']).parent
    cross = report.get('backend_matrix')
    runner = report['native_producer']['tools']['runner']['sha256']
    totals = []
    for i, row in enumerate(matrix['rounds']):
        groups = bench.backend_matrix.cells(report) if cross else {'AA': matrix}
        runs = [row['ghc']]
        for cell, table in groups.items():
            runs.extend(table['rounds'][i]['head'].values())
        trees = [PurePosixPath(run['cold_dir']).relative_to(origin) for run in runs]
        require(all(tree.parts and '..' not in tree.parts for tree in trees), 'invalid cold directory')
        products = Products(runs, verify_signatures)
        if cross and 'archives' in cross:
            archive = cross['archives'][i]
            require(archive['path'] == f'cold-round-{i + 1}.tar.gz', 'unexpected archive name')
            files = members(base / archive['path'], archive)
        else:
            files = raw(base, trees)
        for name, size, stream in files:
            products.read(origin / name, size, stream)
        fresh = sum(products.check(run, runner) for run in runs)
        totals.append(dict(round=i+1, legs=len(runs), signatures=products.signed, fresh_groups=fresh))
    return totals
