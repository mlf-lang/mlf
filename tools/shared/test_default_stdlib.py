#!/usr/bin/env python3
"""Default-install dispatch preserves the public output and bootstrap boundary."""
import importlib.util
from pathlib import Path
import json
import tempfile
import types
import unittest
from unittest.mock import patch

import manifest_toml


HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('default_stdlib', HERE / 'default_stdlib.py')
D = importlib.util.module_from_spec(spec)
spec.loader.exec_module(D)

class Defaults(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name).resolve()
        manifest = self.root / 'libraries/mlf-foundation/mlf.toml'
        manifest.parent.mkdir(parents=True)
        manifest_toml.write(manifest, {'library':{'modules':{'Ordinary':'Ordinary.hs','Another':'Another.hs'}}})
        config = self.root / 'native.json'
        config.write_text('{}')
        self.options = types.SimpleNamespace(build_dir=self.root/'install',ghc='ghc',cc='cc',
                                             optimization='0',native_config=config,clang='clang',ghc_jobs=4)

    def test_full_inventory_dispatch_and_public_layout(self):
        with patch.object(D.subprocess,'run') as run:
            D.build(self.root,self.options)
        argv = run.call_args.args[0]
        self.assertIn('--standard-library',argv)
        self.assertNotIn('--module',argv)
        self.assertIn('--compiler-at-root',argv)
        self.assertEqual(argv[argv.index('--compiler-optimization')+1],'0')
        self.assertEqual(argv[argv.index('--ghc-jobs')+1],'4')
        self.assertEqual(argv[argv.index('--lexical-root')+1],str(self.options.build_dir/'sources/libraries/mlf-foundation'))
        self.assertEqual(argv[argv.index('--output')+1],str(self.options.build_dir))
        self.assertNotIn('--object-cache',argv)

    def test_object_cache_forwarded_to_prepared_build_and_rejected_with_typecheck(self):
        cache = self.root / 'shared-ghc'
        cache.mkdir()
        self.options.object_cache = cache
        with patch.object(D.subprocess,'run') as run:
            D.build(self.root,self.options)
        argv = run.call_args.args[0]
        self.assertEqual(argv[argv.index('--object-cache')+1],str(cache.resolve()))
        source=(HERE/'build.py').read_text()
        module=types.ModuleType('builder');module.__file__=str(HERE/'build.py')
        exec(compile(source,str(HERE/'build.py'),'exec'),module.__dict__)
        with patch('sys.argv',['build.py','--typecheck-only','--object-cache',str(cache),'--build-dir',str(self.root/'tc')]):
            with self.assertRaises(SystemExit) as ctx:
                module.main()
            self.assertEqual(ctx.exception.code,2)

    def test_existing_install_not_overwritten(self):
        self.options.build_dir.mkdir()
        marker = self.options.build_dir/'receipt.json'
        marker.write_text('old evidence')
        with patch.object(D.subprocess,'run') as run, self.assertRaises(RuntimeError):
            D.build(self.root,self.options)
        run.assert_not_called()
        self.assertEqual(marker.read_text(),'old evidence')

    def test_discovered_config_is_present_for_child_and_removed_after(self):
        self.options.native_config = None
        config = {'clang':'/clang','runtime_flags':[],'link_args':['/gmp','/gc','-lm']}
        def child(argv,**kwargs):
            path=Path(argv[argv.index('--native-config')+1])
            self.assertEqual(json.loads(path.read_text()),config)
            self.saved=path
        with patch.object(D,'configuration',return_value=config),patch.object(D.subprocess,'run',side_effect=child):
            D.build(self.root,self.options)
        self.assertFalse(self.saved.exists())

    def test_optimization_defaults_follow_build_route(self):
        source=(HERE/'build.py').read_text()
        for route,expected in [([], '2'),(['--bootstrap-only'],'0'),(['--typecheck-only'],'0')]:
            for explicit in [None,'0','2']:
                module=types.ModuleType('builder');module.__file__=str(HERE/'build.py')
                exec(compile(source,str(HERE/'build.py'),'exec'),module.__dict__)
                argv=['build.py',*route,'--build-dir',str(self.root/'route-build')]
                if explicit is not None:
                    argv += ['--optimization',explicit]
                captured=[]
                original=module.argparse.ArgumentParser.parse_args
                def parse(parser,*args,**kwargs):
                    options=original(parser,*args,**kwargs);captured.append(options);return options
                with patch('sys.argv',argv),patch.object(module.argparse.ArgumentParser,'parse_args',parse),patch.object(module.types,'ModuleType',side_effect=RuntimeError('route reached')),patch.object(module,'prepared_verifier',side_effect=RuntimeError('route reached')):
                    with self.assertRaisesRegex(RuntimeError,'route reached'):
                        module.main()
                self.assertEqual(captured[0].optimization,explicit or expected)

    def test_containing_output_requires_owned_authentication_before_writes(self):
        source=(HERE/'build.py').read_text()
        module=types.ModuleType('builder');module.__file__=str(HERE/'build.py')
        exec(compile(source,str(HERE/'build.py'),'exec'),module.__dict__)
        output=self.root/'owned'; owned=output/'sources'; owned.mkdir(parents=True)
        marker=output/'receipt.json';marker.write_text('preserve')
        verifier=types.SimpleNamespace(verify=lambda root: {'kind':'empty'})
        with patch.object(module,'ROOT',owned),patch.object(module,'prepared_verifier',return_value=verifier),patch('sys.argv',['build.py','--bootstrap-only','--build-dir',str(output)]):
            with self.assertRaisesRegex(RuntimeError,'authenticated owned'):
                module.main()
        self.assertEqual(marker.read_text(),'preserve')
        verifier.verify=lambda root: {'kind':'prepared'}
        with patch.object(module,'ROOT',owned),patch.object(module,'prepared_verifier',return_value=verifier),patch.object(module,'load_manifest',side_effect=RuntimeError('normal gates reached')),patch('sys.argv',['build.py','--bootstrap-only','--build-dir',str(output)]):
            with self.assertRaisesRegex(RuntimeError,'normal gates reached'):
                module.main()
        self.assertFalse(json.loads(marker.read_text())['complete'])
        with patch.object(module,'ROOT',owned),patch('sys.argv',['build.py','--bootstrap-only','--build-dir',str(self.root)]):
            with self.assertRaisesRegex(RuntimeError,'must not contain'):
                module.main()

    def test_bootstrap_and_typecheck_do_not_dispatch(self):
        source=(HERE/'build.py').read_text()
        module=types.ModuleType('builder');module.__file__=str(HERE/'build.py')
        exec(compile(source,str(HERE/'build.py'),'exec'),module.__dict__)
        for flag in ['--bootstrap-only','--typecheck-only']:
            with self.subTest(flag=flag),patch('sys.argv',['build.py',flag,'--build-dir',str(self.root/flag)]),patch.object(module,'prepared_verifier',side_effect=RuntimeError('reached low-level gate')):
                with self.assertRaisesRegex(RuntimeError,'reached low-level gate'):
                    module.main()

    def test_backend_configuration_and_env_forwarding(self):
        import os
        gmp_lib = self.root / 'libgmp.a'
        gmp_lib.write_bytes(b'fake')
        def fake_pkg_config(argv, text=True):
            if argv[1] == '--cflags':
                return '-I/opt/gmp/include\n'
            return str(self.root) + '\n'
        with patch.object(D.shutil, 'which', return_value='/usr/bin/clang'), \
             patch.object(D.subprocess, 'check_output', side_effect=fake_pkg_config):
            default_cfg = D.configuration('clang')
            llvm_cfg = D.configuration('clang', backend='llvm')
            ncg_cfg = D.configuration('clang', backend='mlf-ncg')
        self.assertNotIn('backend', default_cfg)
        self.assertNotIn('backend', llvm_cfg)
        self.assertEqual(ncg_cfg['backend'], 'mlf-ncg')
        with self.assertRaises(ValueError):
            D.configuration('clang', backend='invalid')

        self.options.native_config = None
        captured = {}
        def child(argv, **kwargs):
            captured['argv'] = argv
            path = Path(argv[argv.index('--native-config') + 1])
            captured['config'] = json.loads(path.read_text())
        with patch.dict(os.environ, {'MLF_STDLIB_BACKEND': 'mlf-ncg'}, clear=False), \
             patch.object(D.shutil, 'which', return_value='/usr/bin/clang'), \
             patch.object(D.subprocess, 'check_output', side_effect=fake_pkg_config), \
             patch.object(D.subprocess, 'run', side_effect=child):
            D.build(self.root, self.options)
        self.assertEqual(captured['config']['backend'], 'mlf-ncg')
        self.assertEqual(captured['argv'][captured['argv'].index('--backend') + 1], 'mlf-ncg')

        explicit = self.root / 'explicit.json'
        explicit.write_text('{}')
        self.options.native_config = explicit
        with patch.dict(os.environ, {'MLF_STDLIB_BACKEND': 'mlf-ncg'}, clear=False), \
             patch.object(D.subprocess, 'run') as run:
            D.build(self.root, self.options)
        argv = run.call_args.args[0]
        self.assertEqual(argv[argv.index('--backend') + 1], 'mlf-ncg')

        with patch.dict(os.environ, {'MLF_STDLIB_BACKEND': 'invalid'}, clear=False), \
             self.assertRaises(ValueError):
            D.build(self.root, self.options)

if __name__=='__main__':
    unittest.main()
