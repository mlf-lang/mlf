"""Forward a successful trend without sending logs, paths or command lines."""
import json
import os
from pathlib import Path

import benchmark


def take(item, fields):
    return {key: item[key] for key in fields.split() if key in item}


def metrics(run):
    result = take(run, 'status passed endpoint commit_sha cpu_pinned jobs reused_groups fresh_groups '
                  'producer_sha256 runtime_sha256 wall_seconds cpu_seconds user_seconds system_seconds '
                  'peak_rss_bytes emlf_peak_rss_bytes sampled_process_tree_peak_rss_bytes')
    result['stages'] = [take(s, 'name wall_seconds cpu_seconds') for s in run['stages']]
    result['artifacts'] = {name: take(art, 'bytes count sha256') for name, art in run['artifacts'].items()}
    if 'rts' in run:
        result['rts'] = take(run['rts'], 'bytes_allocated max_live_bytes')
    if 'gc' in run:
        result['gc'] = take(run['gc'], 'measurement allocation_is_lower_bound '
                            'observed_allocated_bytes_at_collections collection_count '
                            'complete_collection_seconds world_stopped_seconds peak_heap_bytes '
                            'stream_count compiler_stream_count manager_stream_count')
    if run.get('endpoint') in ('crate-plan-v1', 'production-split-native-v1'):
        result['cold_dir_bytes'] = sum(p.stat().st_size for p in Path(run['cold_dir']).rglob('*')
                                       if p.is_file() and not p.is_symlink())
    return result


def _legacy_llvm_provenance(report, cohort):
    host = report['host']
    if set(host) != {'cpu_pinned'} or not benchmark._is_nonneg_int(host['cpu_pinned']):
        raise ValueError('legacy trend dispatch requires Linux cpu_pinned host affinity')
    setup_argv = report['native_producer'].get('setup_measurement', {}).get('argv', [])
    if any(token.startswith('--backend=') or token in ('--ncg', '--backend') or token.startswith('--ncg=')
           for token in setup_argv):
        raise ValueError('legacy trend dispatch rejected non-LLVM seed command')
    for lane, run in cohort['head'].items():
        if any(any(token.startswith('--backend=') or token in ('--ncg', '--backend') or token.startswith('--ncg=')
                   for token in stage.get('argv', []))
               for stage in run['stages']):
            raise ValueError(f'legacy trend dispatch rejected non-LLVM {lane} command')
        if lane.endswith('_fused'):
            stage_names = [stage['name'].split(':')[-1] for stage in run['stages']]
            if (stage_names != ['source-to-llvm', 'llvm-to-object', 'native-link']
                    or 'program_ll' not in run.get('artifacts', {})):
                raise ValueError(f'legacy trend dispatch lacks positive LLVM evidence for {lane}')
            benchmark.matrix.validate_llvm_fused_argv(f'head.{lane}', run)
        else:
            artifacts = run.get('artifacts', {})
            if 'llvm' not in artifacts or 'objects' in artifacts:
                raise ValueError(f'legacy trend dispatch lacks positive LLVM evidence for {lane}')


def payload(report, sha, run_id):
    if (report['head_sha'] != sha or report['mode'] != 'trend' or report['matrix']['repeats'] != 1
            or not report['evaluation']['passed'] or not report['complete']):
        raise ValueError('only successful matched main trend reports can be dispatched')
    audit = benchmark.arm64
    host = report.get('host')
    if (report.get('backend_matrix_requested') or 'backend_matrix' in report
            or not isinstance(host, dict) or not benchmark._is_nonneg_int(host.get('cpu_pinned'))
            or 'cpu_model' in host
            or (isinstance(host.get('platform'), str)
                and any(tag in host['platform'].lower() for tag in ('darwin', 'macos')))):
        raise ValueError('only Linux LLVM trend reports can be dispatched')
    config = benchmark.load_json_unique(benchmark.HERE / 'config.json')
    cohort, = report['matrix']['rounds']
    projection = benchmark.matrix.split_projection(cohort)
    if projection != config['split_projection']:
        raise ValueError('unexpected frozen split projection')
    try:
        benchmark.matrix.validate(benchmark, report, config)
    except KeyError as exc:
        raise ValueError(f'missing report field required for trend dispatch: {exc}') from exc
    head_producer = report['head_producer']
    native_producer = report['native_producer']
    modern = (
        any(key in host for key in ('os', 'scheduling', 'machine', 'platform', 'node', 'python'))
        or any(key in item
               for item in (head_producer, native_producer, *cohort['head'].values())
               for key in ('output_backend', 'seed_backend', 'ncg', 'seed_ncg',
                           'seed_object_actions', 'object_actions'))
    )
    if modern:
        if host.get('os') != 'linux' or host.get('scheduling') != 'linux-affinity':
            raise ValueError('current trend dispatch requires explicit Linux affinity host metadata')
        if (head_producer.get('ncg') is not None
                or head_producer.get('output_backend') != audit.LLVM
                or native_producer.get('ncg') is not None
                or native_producer.get('seed_ncg') is not None
                or native_producer.get('seed_backend') != audit.LLVM
                or native_producer.get('output_backend') != audit.LLVM
                or any(run.get('ncg') is not None or run.get('output_backend') != audit.LLVM
                       for run in cohort['head'].values())):
            raise ValueError('legacy trend dispatch only accepts explicit LLVM seed and output reports')
    else:
        _legacy_llvm_provenance(report, cohort)
    ghc = metrics(cohort['ghc'])
    head = {key: metrics(run) for key, run in cohort['head'].items()}
    compact = take(report, 'schema mode complete head_sha timestamp_utc frozen_source ratios')
    compact.update(
        split_projection=projection,
        evaluation={'passed': True}, host=take(report['host'], 'cpu_pinned'),
        head_producer=take(report['head_producer'], 'ghc_version emlf_bytes'),
        native_producer=take(report['native_producer'], 'setup_wall_seconds'),
        cold_build_a_ghc=ghc, cold_build_head_hosted_mlf=head['hosted_fused'],
        cold_build_head_native_mlf=head['native_split'],
        matrix={'schema': report['matrix']['schema'], 'repeats': 1,
                'rounds': [{'order': cohort['order'], 'ghc': ghc, 'head': head}]})
    data = json.dumps({'event_type': 'mlf-main-push',
                       'client_payload': {'sha': sha, 'run_id': run_id, 'report': compact}},
                      separators=(',', ':'), allow_nan=False)
    if len(data.encode()) >= 65535:
        raise ValueError('trend payload exceeds the repository dispatch budget')
    return data


if __name__ == '__main__':
    source = Path('.mlf-build/frozen-build-benchmark/report.json')
    print(payload(benchmark.load_json_unique(source), os.environ['GITHUB_SHA'], os.environ['GITHUB_RUN_ID']))
