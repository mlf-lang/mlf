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


def payload(report, sha, run_id):
    if (report['head_sha'] != sha or report['mode'] != 'trend' or report['matrix']['repeats'] != 1
            or not report['evaluation']['passed'] or not report['complete']):
        raise ValueError('only successful matched main trend reports can be dispatched')
    cohort, = report['matrix']['rounds']
    projection = benchmark.matrix.split_projection(cohort)
    if projection != benchmark.load_json_unique(benchmark.HERE / 'config.json')['split_projection']:
        raise ValueError('unexpected frozen split projection')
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
