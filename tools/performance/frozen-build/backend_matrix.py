"""Matched C++-bridge / in-process arm64 experiments from a single checkout."""

from functools import partial
from statistics import median

SCHEMA = 'frozen-arm64-backends-v1'
CELLS = ('AA', 'AB', 'BA', 'BB')
METRICS = ('wall_seconds', 'cpu_seconds', 'peak_rss_bytes', 'sampled_process_tree_peak_rss_bytes')


def configure(args):
    if not args.backend_matrix:
        if args.archive_rounds:
            raise ValueError('--archive-rounds requires --backend-matrix')
        return
    if (args.mode != 'trend' or not args.ncg or args.seed_ncg
            or args.output_backend or args.seed_backend):
        raise ValueError('--backend-matrix requires --mode trend and --ncg TOOL as the only selection')
    args.full_matrix = True
    args.seed_ncg = args.ncg


def plan(matrix, repeats):
    # The top-level matrix remains the actual A/A sample for v1 consumers.
    return {'schema': SCHEMA, 'order': [[] for _ in range(repeats)],
            'additional_cells': {key: matrix.plan(False, repeats) for key in CELLS[1:]}}


def cells(report):
    return {'AA': report['matrix'], **report['backend_matrix']['additional_cells']}


def select(bench, setup, cell):
    """Switch only the output selector, leaving the compiler path and pins intact."""
    if cell[1] == 'A':
        return setup
    return {**setup, 'ncg': None, 'output_backend': bench.arm64.DIRECT}


def sequence(matrix, i):
    # A balanced Latin square puts each cell first/last once and each ordered
    # adjacent pair exactly once in four rounds. The lane order reverses too.
    row = [CELLS[(j + i) % 4] for j in (0, 1, 3, 2)]
    return [f'{cell}.{lane}' for lane in matrix.order(False, i)[1:] for cell in row]


def measure(bench, report, output, build, checkpoint):
    matrix = bench.matrix
    tables = cells(report)
    for i, reference in enumerate(tables['AA']['rounds']):
        root = output if not i else output / f'round-{i + 1}'
        order = report['backend_matrix']['order'][i]
        order.append('ghc')
        matrix.measure_one(bench, report, root, build, checkpoint, reference, i, 'ghc')
        for cell in CELLS[1:]:
            row = tables[cell]['rounds'][i]
            row['ghc'] = reference['ghc']
            row['order'].append('ghc')
        for item in sequence(matrix, i):
            cell, key = item.split('.', 1)
            order.append(item)
            print(f'Seed/output {cell[0]}/{cell[1]}', flush=True)
            matrix.measure_one(bench, report, root / cell, partial(build, cell=cell),
                               checkpoint, tables[cell]['rounds'][i], i, key, aliases=cell == 'AA')
        for table in tables.values():
            row = table['rounds'][i]
            row['wall_ratios'] = matrix.ratios(row)
        checkpoint()
        if 'archives' in report['backend_matrix']:
            bench.round_archive.store(output, i, report['backend_matrix']['archives'], checkpoint)
    for table in tables.values():
        table['median_wall_ratios'] = matrix.medians(table['rounds'])
    report['backend_matrix']['results'] = results(matrix, tables)


def results(matrix, tables):
    """Always take medians of within-round ratios, never a ratio of medians."""
    reference = tables['AA']['rounds']
    output = {}
    for cell, table in tables.items():
        output[cell] = {}
        for lane in matrix.LANES:
            runs = [row['head'][lane] for row in table['rounds']]
            values = {k: median(run[k] for run in runs) for k in METRICS}
            metrics = (('rts', 'bytes_allocated', 'gc_wall_seconds') if lane == 'hosted_fused' else
                       ('gc', 'observed_allocated_bytes_at_collections', 'complete_collection_seconds'))
            for dst, src in zip(('allocation_bytes', 'gc_seconds'), metrics[1:], strict=True):
                samples = [run.get(metrics[0], {}).get(src) for run in runs]
                values[dst] = median(samples) if None not in samples else None
            ratios = {k: median(round(run[k] / base['head'][lane][k], 6)
                                for run, base in zip(runs, reference, strict=True)) for k in METRICS}
            output[cell][lane] = {'medians': values, 'over_AA': ratios,
                                  'emlf_bytes': median(run['artifacts']['emlf']['bytes'] for run in runs)}
    return output


def validate(bench, report, config):
    """Reconstruct and revalidate every leg against its actual seed and selector."""
    matrix = bench.matrix
    data = report['backend_matrix']
    tables = cells(report)
    a = report['native_producer']
    b = data['direct_seed']
    ghc = report['head_producer']
    repeats = report['matrix']['repeats']
    if 'archives' in data:
        bench.round_archive.validate(data['archives'], repeats)
    if (report['mode'] != 'trend' or data['schema'] != SCHEMA
            or set(data['additional_cells']) != set(CELLS[1:])
            or data['order'] != [['ghc', *sequence(matrix, i)] for i in range(repeats)]
            or a['seed_backend'] != bench.arm64.CPP or not a['seed_ncg']
            or b['seed_backend'] != bench.arm64.DIRECT or b.get('seed_ncg') is not None
            or not all(item['ncg'] == a['seed_ncg'] and item['output_backend'] == bench.arm64.CPP
                       for item in (a, b, ghc))
            or any(a[k] != b[k] for k in ('hosted_compiler', 'runtime', 'clang', 'source_commit'))
            or a.get('seed_library_count') != b.get('seed_library_count')
            or any(a['input_sha256'][p] != b['input_sha256'][p]
                   for p in a['input_sha256'].keys() & b['input_sha256'].keys())
            or any(a['tools'][k]['path'] == b['tools'][k]['path'] for k in ('emlf', 'mlfpkg'))):
        raise ValueError('backend matrix has inconsistent setup, selection or order')
    seen = set()
    for cell, table in tables.items():
        seed = a if cell[0] == 'A' else b
        if table['repeats'] != repeats:
            raise ValueError(f'{cell} changed the repeat count')
        if cell != 'AA':
            view = dict(report, matrix=table, head_producer=select(bench, ghc, cell),
                        native_producer=select(bench, seed, cell))
            first = table['rounds'][0]
            for key, alias in matrix.ALIASES.items():
                if key.startswith('head.'):
                    view[alias] = first['head'][key.split('.')[1]]
            matrix.validate(bench, view, config)
        for row, base in zip(table['rounds'], tables['AA']['rounds'], strict=True):
            if row['ghc'] != base['ghc']:
                raise ValueError('mismatched GHC reference across backend cells')
            for run in ([row['ghc']] if cell == 'AA' else []) + list(row['head'].values()):
                if run['cold_dir'] in seen:
                    raise ValueError(f'{cell} reused a cold directory')
                seen.add(run['cold_dir'])
    if data['results'] != results(matrix, tables):
        raise ValueError('backend matrix median mismatch')


def summary(bench, report):
    rows = report['backend_matrix'].get('results', {})
    lines = ['### Seed / output backend matrix', '',
             'A uses the external C++ NCG. B uses in-process MLF object generation. '
             'Each round shares one GHC reference. The ordinary matrix below is A/A. '
             'Ratios use matched rounds, then the median. Hosted Fused uses GHC RTS statistics. '
             'Native allocation is a lower bound from collection logs. '
             'The hosted Split scheduler has no per-tool RTS log.', '',
             '| Cell | Producer / route | Wall s | CPU s | Tree RSS | Allocation GiB | GC s | emlf | Wall / AA | Tree / AA | '
             'Wall / GHC | Native / hosted |',
             '| --- | --- |' + ' ---: |' * 10]
    for cell, table in cells(report).items():
        if cell not in rows:
            continue
        matched = table['median_wall_ratios']['head']
        for lane in bench.matrix.LANES:
            result = rows[cell][lane]
            values, ratios = result['medians'], result['over_AA']
            route = lane.split('_')[1]
            hosted = f"{matched[route + '_native_over_hosted']:.3f}" if lane.startswith('native') else '—'
            tree = 'sampled_process_tree_peak_rss_bytes'
            alloc = values['allocation_bytes']
            allocated = '—' if alloc is None else f'{alloc / 2**30:.2f}'
            gc = '—' if values['gc_seconds'] is None else f"{values['gc_seconds']:.3f}"
            lines.append(f"| {cell[0]}/{cell[1]} | {lane.replace('_', ' / ')} | {values['wall_seconds']:.3f} "
                         f"| {values['cpu_seconds']:.3f} | {bench.fmt_mib(round(values[tree]))} "
                         f"| {allocated} | {gc} | {bench.fmt_mib(round(result['emlf_bytes']))} "
                         f"| {ratios['wall_seconds']:.3f} "
                         f"| {ratios[tree]:.3f} | {matched[lane + '_over_ghc']:.3f} | {hosted} |")
    return lines + ['']
