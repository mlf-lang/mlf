#!/usr/bin/env python3
"""Public shared compiler build: fixed standard-library installation defaults."""
from __future__ import annotations
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import tempfile
import tomllib


def configuration(clang='clang', backend=None):
    if backend not in (None, 'llvm', 'mlf-ncg'):
        raise ValueError(f'unsupported standard library backend: {backend}')
    executable = shutil.which(clang)
    if not executable:
        raise RuntimeError('Clang is required for the standard library installation')
    includes, libraries = [], []
    for package, stem, static in [('gmp', 'gmp', False)]:
        try:
            flags = shlex.split(subprocess.check_output(['pkg-config', '--cflags', package], text=True))
            directory = Path(subprocess.check_output(['pkg-config', '--variable=libdir', package], text=True).strip())
        except (FileNotFoundError, subprocess.CalledProcessError) as error:
            raise RuntimeError('install pkg-config and development packages for GMP, or pass --native-config') from error
        if not directory.is_absolute():
            raise RuntimeError('pkg-config must identify an absolute library directory')
        for flag in flags:
            if flag not in includes:
                includes.append(flag)
        suffixes = ['.a'] if static else (['.dylib', '.a'] if sys.platform == 'darwin' else ['.so', '.a'])
        candidates = [directory / ('lib' + stem + suffix) for suffix in suffixes]
        chosen = next((p for p in candidates if p.is_file()), None)
        if chosen is None:
            raise RuntimeError('missing fixed native dependency: ' + str(candidates))
        libraries.append(str(chosen.resolve(strict=True)))
    config = {'clang': str(Path(executable).resolve()), 'runtime_flags': includes, 'link_args': libraries + ['-lm']}
    if backend == 'mlf-ncg':
        config['backend'] = 'mlf-ncg'
    return config


def build(root, options):
    output = options.build_dir.resolve()
    if output.exists():
        raise RuntimeError('standard-library installation requires a fresh --build-dir; use --bootstrap-only for explicit low-level development builds')
    manifest = root / 'libraries/mlf-foundation/mlf.toml'
    modules = tomllib.loads(manifest.read_text(encoding='utf-8'))['library']['modules']
    if not modules:
        raise RuntimeError('standard library package has no explicit module inventory')
    command = [sys.executable, str(root / 'tools/shared/build_prepared.py'),
        '--library-manifest', str(manifest), '--standard-library',
        '--lexical-root', str(output / 'sources/libraries/mlf-foundation'),
        '--ghc', options.ghc, '--ghc-jobs', str(options.ghc_jobs), '--cc', options.cc,
        '--compiler-optimization', options.optimization,
        '--compiler-at-root', '--output', str(output)]
    object_cache = getattr(options, 'object_cache', None)
    if object_cache is not None:
        command += ['--object-cache', str(object_cache.resolve(strict=True))]
    backend = getattr(options, 'backend', None) or os.environ.get('MLF_STDLIB_BACKEND') or None
    if backend not in (None, 'llvm', 'mlf-ncg'):
        raise ValueError(f'unsupported standard library backend: {backend}')
    if backend is not None:
        command += ['--backend', backend]
    if options.native_config:
        subprocess.run(command + ['--native-config', str(options.native_config.resolve(strict=True))], check=True, cwd=root)
    else:
        with tempfile.TemporaryDirectory(prefix='mlf-native-config-') as temporary:
            config = Path(temporary) / 'config.json'
            config.write_text(json.dumps(configuration(options.clang, backend=backend), indent=2) + '\n')
            subprocess.run(command + ['--native-config', str(config)], check=True, cwd=root)
