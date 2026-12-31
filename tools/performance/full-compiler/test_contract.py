#!/usr/bin/env python3
"""Independent arithmetic fixtures for the four-leg descriptive decision."""
from pathlib import Path
import contextlib,hashlib,importlib.util,io,json,os,sys,tempfile,types,unittest
from unittest.mock import patch
HERE=Path(__file__).resolve().parent
if str(HERE) not in sys.path:sys.path.insert(0,str(HERE))
import prepare_workload
import qualify
spec=importlib.util.spec_from_file_location('four_leg_analysis',HERE/'analyze.py')
A=importlib.util.module_from_spec(spec);spec.loader.exec_module(A)


def window(cases):
    blocks=[];rows=[]
    for index,(case,order,times) in enumerate(cases):
        blocks.append({'case':case,'order':order})
        for side,seconds in zip(order,times):
            rows.append({'block':index,'case':case,'side':side,'command':{'wall_seconds':seconds}})
    return {'blocks':blocks,'analysis':{'analyzer_sha256':A.R.sha(HERE/'analyze.py'),'validation_analyzer_sha256':A.R.sha(A.READER)}},rows


class DecisionFixtures(unittest.TestCase):
    def decision(self,primary,guards=None):
        with tempfile.TemporaryDirectory() as directory:
            output=Path(directory)/'result.json'
            argv=['analyze','--compiler','compiler','--output',str(output)]
            if guards is not None:argv+=['--guards','guards']
            def read(path):return primary if str(path)=='compiler' else guards
            with patch.object(A.R,'read_window',side_effect=read),patch('sys.argv',argv),contextlib.redirect_stdout(io.StringIO()):A.main()
            return json.loads(output.read_text())

    def test_known_three_quarters_ratio_in_both_execution_orders(self):
        for order,times in [('ABBA',[4,3,6,8]),('BAAB',[3,4,8,6])]:
            with self.subTest(order=order),patch.object(A.R,'read_window',return_value=window([('compiler',order,times)])):
                result=A.summarize(Path('compiler'))['compiler']
                self.assertAlmostEqual(result['ratio'],0.75)
                self.assertAlmostEqual(result['gain'],0.25)

    def test_positive_primary_requires_complete_guard_window(self):
        result=self.decision(window([('compiler','ABBA',[4,3,6,8])]))
        self.assertTrue(result['positive_primary'])
        self.assertFalse(result['timing_rule_passed'])

    def test_zero_is_not_strictly_positive(self):
        guards=window([('flat_functions-512','ABBA',[4]*4),('higher_order_chain-128','BAAB',[4]*4)])
        result=self.decision(window([('compiler','ABBA',[4]*4)]),guards)
        self.assertFalse(result['positive_primary'])
        self.assertFalse(result['timing_rule_passed'])

    def test_regression_needs_both_relative_and_absolute_thresholds(self):
        guards=window([('flat_functions-512','ABBA',[1,1.02,1.02,1]),('higher_order_chain-128','BAAB',[0.02,0.01,0.01,0.02])])
        result=self.decision(window([('compiler','ABBA',[4,3,6,8])]),guards)
        self.assertTrue(result['timing_rule_passed'])
        guards=window([('flat_functions-512','ABBA',[2,2.2,2.2,2]),('higher_order_chain-128','BAAB',[1]*4)])
        result=self.decision(window([('compiler','ABBA',[4,3,6,8])]),guards)
        self.assertTrue(result['guards']['flat_functions-512']['meaningful_regression'])
        self.assertFalse(result['timing_rule_passed'])

    def test_additional_primary_runs_fail_the_fixed_budget(self):
        with self.assertRaises(ValueError):
            self.decision(window([('compiler','ABBA',[4,3,6,8]),('compiler','BAAB',[3,4,8,6])]))


def load_helper():
    if os.name!='nt':
        return qualify.load_guard(qualify.ROOT/'tools/performance/a1-private-index/helper.py')

    def require(value,message):
        if not value:raise RuntimeError(message)

    def sha(path):
        return hashlib.sha256(Path(path).read_bytes()).hexdigest()

    def regular(path):
        path=Path(path)
        require(not path.is_symlink() and path.is_file(),'regular file required: '+str(path))
        return path.resolve()

    def check_pins(pins):
        for path,digest in pins.items():
            require(sha(regular(path))==digest,'immutable input changed: '+str(path))

    def load(path):
        return json.loads(Path(path).read_text(encoding='utf-8'))

    def save(path,value):
        Path(path).write_text(json.dumps(value,indent=2,sort_keys=True)+'\n',encoding='utf-8')

    return types.SimpleNamespace(require=require,sha=sha,regular=regular,check_pins=check_pins,load=load,save=save)


def make_target_checkout(root,version_text,*,historical=False):
    root=Path(root)
    entry=root/'bootstrap/MLF/Entry/Emlf.hs'
    entry.parent.mkdir(parents=True,exist_ok=True)
    entry.write_text('module MLF.Entry.Emlf where\nimport MLF.Primitive\n',encoding='utf-8')
    wrapper=root/'host/ghc/app/emlf/Main.hs'
    wrapper.parent.mkdir(parents=True,exist_ok=True)
    wrapper.write_text('module Main where\nmain = pure ()\n',encoding='utf-8')
    if historical:
        label='12661950e73943b1272188d3e59683650ea42fb6'
        (root/'shared-sources.json').write_text(
            json.dumps({'source_roots':['bootstrap'],'modules':[{'module':'MLF.Entry.Emlf','path':'bootstrap/MLF/Entry/Emlf.hs'}]}),
            encoding='utf-8')
    else:
        label='current-target'
        (root/'shared-sources.toml').write_text(
            'source_roots = ["bootstrap"]\n\n[[modules]]\nmodule = "MLF.Entry.Emlf"\npath = "bootstrap/MLF/Entry/Emlf.hs"\n',
            encoding='utf-8')
    if version_text is not None:
        (root/'VERSION').write_text(version_text,encoding='utf-8')
    return prepare_workload.freeze(root,label)


def stub_runner_helper(base_helper,outputs):
    class StubRunner:
        def __init__(self,out,limits):
            self.out=out
            self.limits=limits

        def run(self,argv,cwd,destination):
            destination=Path(destination)
            destination.mkdir(parents=True,exist_ok=True)
            key=argv[-1]
            (destination/'stdout').write_bytes(outputs[key])
            return {'argv':[str(part) for part in argv],'cwd':str(cwd),'exit_code':0}

    return types.SimpleNamespace(require=base_helper.require,regular=base_helper.regular,
                                 check_pins=base_helper.check_pins,sha=base_helper.sha,Runner=StubRunner)


class QualifyTargetVersionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.H=load_helper()

    def test_target_version_resolves_historical_030_and_current_040_independently(self):
        with tempfile.TemporaryDirectory() as directory:
            base=Path(directory).resolve()
            old_root=base/'target-030'
            new_root=base/'target-040'
            old_workload=make_target_checkout(old_root,'0.3.0\n',historical=True)
            new_workload=make_target_checkout(new_root,'0.4.0\n',historical=False)

            old_source,_,_,_=qualify.target_inventory(old_workload,self.H)
            old_path,old_version,old_sha=qualify.target_version_info(old_source,self.H)
            self.assertEqual(old_path,(old_root/'VERSION').resolve())
            self.assertEqual(old_version,'0.3.0')
            self.assertEqual(old_sha,hashlib.sha256(b'0.3.0\n').hexdigest())

            new_source,_,_,_=qualify.target_inventory(new_workload,self.H)
            new_path,new_version,new_sha=qualify.target_version_info(new_source,self.H)
            self.assertEqual(new_path,(new_root/'VERSION').resolve())
            self.assertEqual(new_version,'0.4.0')
            self.assertEqual(new_sha,hashlib.sha256(b'0.4.0\n').hexdigest())

            for label,raw in [('lf',b'0.4.0\n'),('crlf',b'0.4.0\r\n'),('none',b'0.4.0')]:
                root=base/('ending-'+label)
                root.mkdir()
                (root/'VERSION').write_bytes(raw)
                with self.subTest(ending=label):
                    path,version,digest=qualify.target_version_info(root,self.H)
                    self.assertEqual(path,(root/'VERSION').resolve())
                    self.assertEqual(version,'0.4.0')
                    self.assertEqual(digest,hashlib.sha256(raw).hexdigest())

            repo_path,repo_version,repo_sha=qualify.target_version_info(qualify.ROOT,self.H)
            self.assertEqual(repo_path,(qualify.ROOT/'VERSION').resolve())
            self.assertEqual(repo_version,(qualify.ROOT/'VERSION').read_text(encoding='utf-8').strip())
            self.assertEqual(repo_sha,hashlib.sha256((qualify.ROOT/'VERSION').read_bytes()).hexdigest())

    def test_target_version_rejects_missing_malformed_and_symlink_files(self):
        with tempfile.TemporaryDirectory() as directory:
            base=Path(directory).resolve()
            outside=base/'outside-version'
            outside.write_bytes(b'0.4.0\n')
            for name,content in [('missing',None),('empty',b''),('blank',b'   \n'),('leading',b' 0.4.0\n'),
                                 ('trailing',b'0.4.0 \n'),('multi',b'0.4.0\n0.5.0\n'),('blankline',b'0.4.0\n\n'),
                                 ('doublecrlf',b'0.4.0\r\n\r\n'),('barecr',b'0.4.0\r'),('spaces',b'0.4.0 extra\n'),
                                 ('nul',b'0.4.0\x00\n'),('vt',b'0.4.0\x0b'),('ff',b'0.4.0\x0c'),
                                 ('fs',b'0.4.0\x1c'),('gs',b'0.4.0\x1d'),('rs',b'0.4.0\x1e'),
                                 ('vt_lf',b'0.4.0\x0b\n'),('nonascii',b'0.4.\xff\n')]:
                root=base/name
                root.mkdir()
                if content is not None:
                    (root/'VERSION').write_bytes(content)
                with self.subTest(case=name),self.assertRaises(RuntimeError):
                    qualify.target_version_info(root,self.H)
            if os.name!='nt':
                for case_name,make_target in [
                        ('escaping_symlink',lambda r:outside),
                        ('in_tree_symlink',lambda r:(r/'REAL_VERSION').write_bytes(b'0.4.0\n') and (r/'REAL_VERSION'))]:
                    root=base/case_name
                    root.mkdir()
                    target=make_target(root)
                    (root/'VERSION').symlink_to(target)
                    with self.subTest(case=case_name),self.assertRaisesRegex(RuntimeError,'regular file required'):
                        qualify.target_version_info(root,self.H)

    def test_verify_native_cli_accepts_matching_030_and_040_targets(self):
        cases=[
            ('0.3.0','mlf-native',b'emlf 0.3.0\n',b'MLF/shared-haskell-v1 native-MLF\n'),
            ('0.4.0','mlf-native',b'emlf 0.4.0\n',b'MLF/shared-haskell-v1 native-MLF\n'),
            ('0.4.0','ghc-native',b'emlf 0.4.0\n',b'MLF/shared-haskell-v1 GHC\n'),
            ('0.3.0','ghc-native',b'emlf 0.3.0\n',b'MLF/shared-haskell-v1 GHC\n'),
        ]
        for version,lane,ver_out,id_out in cases:
            with self.subTest(version=version,lane=lane),tempfile.TemporaryDirectory() as directory:
                base=Path(directory).resolve()
                source=base/'src'
                out=base/'out'
                source.mkdir();out.mkdir()
                (source/'VERSION').write_text(version+'\n',encoding='utf-8')
                _,resolved,_=qualify.target_version_info(source,self.H)
                commands=[]
                stub=stub_runner_helper(self.H,{'--version':ver_out,'--implementation-identity':id_out})
                qualify.verify_native_cli(out,source,lane,{},resolved,stub,commands)
                self.assertEqual([c['argv'][-1] for c in commands],['--version','--implementation-identity'])

    def test_verify_native_cli_rejects_version_and_identity_mismatches(self):
        mismatches=[
            ('0.4.0','mlf-native',b'emlf 0.3.0\n',b'MLF/shared-haskell-v1 native-MLF\n','version',['--version']),
            ('0.3.0','mlf-native',b'emlf 0.4.0\n',b'MLF/shared-haskell-v1 native-MLF\n','version',['--version']),
            ('0.4.0','ghc-native',b'emlf 0.3.0\n',b'MLF/shared-haskell-v1 GHC\n','version',['--version']),
            ('0.4.0','mlf-native',b'emlf 0.4.0\n',b'MLF/shared-haskell-v1 GHC\n','identity',['--version','--implementation-identity']),
        ]
        for version,lane,ver_out,id_out,failed,expected_cmds in mismatches:
            with self.subTest(version=version,lane=lane,failed=failed),tempfile.TemporaryDirectory() as directory:
                base=Path(directory).resolve()
                source=base/'src'
                out=base/'out'
                source.mkdir();out.mkdir()
                (source/'VERSION').write_text(version+'\n',encoding='utf-8')
                _,resolved,_=qualify.target_version_info(source,self.H)
                commands=[]
                stub=stub_runner_helper(self.H,{'--version':ver_out,'--implementation-identity':id_out})
                with self.assertRaisesRegex(RuntimeError,'independent authored CLI result '+failed):
                    qualify.verify_native_cli(out,source,lane,{},resolved,stub,commands)
                self.assertEqual([c['argv'][-1] for c in commands],expected_cmds)

    def run_main_fixture(self,version,cli_version_output,*,historical=False,mutate_version=None):
        with tempfile.TemporaryDirectory() as directory:
            base=Path(directory).resolve()
            target_root=base/'target'
            workload=make_target_checkout(target_root,version+'\n',historical=historical)
            workload_path=base/'workload.json'
            workload_path.write_text(json.dumps(workload),encoding='utf-8')
            setup_path=base/'setup.json'
            setup_path.write_text(json.dumps({'builtin':str(base/'builtin')}),encoding='utf-8')
            producer=base/'producer'
            (producer/'bin').mkdir(parents=True)
            (producer/'receipt.json').write_text(json.dumps({'complete':True}),encoding='utf-8')
            producer_source=base/'producer-source'
            producer_source.mkdir()
            (producer_source/'VERSION').write_text('9.9.9\n',encoding='utf-8')
            out=base/'out'
            base_H=self.H

            class NoopLock:
                def __init__(self,_):pass
                def __enter__(self):return self
                def __exit__(self,*_):return False

            class MainStubRunner:
                def __init__(self,out_dir,_limits):
                    self.out_dir=Path(out_dir)

                def run(self,argv,cwd,destination,timed=False):
                    destination=Path(destination)
                    destination.mkdir(parents=True,exist_ok=True)
                    if timed:
                        (self.out_dir/'stages.json').write_text(
                            json.dumps({'complete':True,'stages':[{'name':'source-to-llvm','exit_code':0}]}),
                            encoding='utf-8')
                        (self.out_dir/'unit.queries').write_text(
                            json.dumps({'reused_groups':0,'inferred_groups':1,
                                        'groups':[{'id':'g0','members':['MLF.Entry.Emlf'],'cached':False}]}),
                            encoding='utf-8')
                        (self.out_dir/'unit.mlfci').write_bytes(b'ci')
                        (self.out_dir/'unit.mlfco').write_bytes(b'co')
                        if mutate_version=='during_run':
                            (target_root/'VERSION').write_bytes(b'8.8.8\n')
                        return {'argv':[str(x) for x in argv],'exit_code':0,'wall_seconds':0.01}
                    if argv[-1]=='--version':
                        (destination/'stdout').write_bytes(cli_version_output)
                    elif argv[-1]=='--implementation-identity':
                        (destination/'stdout').write_bytes(b'MLF/shared-haskell-v1 native-MLF\n')
                    else:
                        raise AssertionError(f'unexpected argv: {argv}')
                    return {'argv':[str(x) for x in argv],'cwd':str(cwd),'exit_code':0}

            real_info=qualify.target_version_info

            def wrapped_info(src,H):
                result=real_info(src,H)
                if mutate_version=='immediately_after_read':
                    (target_root/'VERSION').write_bytes(b'0.5.0\n')
                return result

            guard=types.SimpleNamespace(
                require=base_H.require,regular=base_H.regular,sha=base_H.sha,load=base_H.load,
                save=base_H.save,check_pins=base_H.check_pins,SerialLock=NoopLock,
                authenticate=lambda _p,_s:{'ok':True},Runner=MainStubRunner)
            argv=['qualify.py','--workload',str(workload_path),'--setup',str(setup_path),
                  '--producer',str(producer),'--producer-source',str(producer_source),
                  '--lane','mlf-native','--output',str(out)]
            raised=None
            with patch.object(qualify,'load_guard',return_value=guard), \
                 patch.object(qualify,'target_version_info',side_effect=wrapped_info), \
                 patch.object(qualify.crate_cli,'detect',return_value='v1'), \
                 patch('sys.argv',argv),contextlib.redirect_stdout(io.StringIO()):
                try:
                    qualify.main()
                except BaseException as exc:
                    raised=exc
            return raised,json.loads((out/'receipt.json').read_text(encoding='utf-8')),str((target_root/'VERSION').resolve())

    def test_main_uses_target_checkout_version_and_pins_version_file(self):
        for version,historical in [('0.3.0',True),('0.4.0',False)]:
            with self.subTest(version=version,historical=historical):
                raised,receipt,version_key=self.run_main_fixture(
                    version,f'emlf {version}\n'.encode('utf-8'),historical=historical)
                self.assertIsNone(raised)
                self.assertTrue(receipt['complete'])
                self.assertTrue(receipt['native_cli_checks'])
                self.assertEqual(receipt['inputs'][version_key],hashlib.sha256((version+'\n').encode('ascii')).hexdigest())
        raised,receipt,_=self.run_main_fixture('0.4.0',b'emlf 0.3.0\n',historical=False)
        self.assertIsInstance(raised,RuntimeError)
        self.assertIn('independent authored CLI result version',str(raised))
        self.assertFalse(receipt['complete'])
        self.assertEqual(receipt['commands'][-1]['argv'][-1],'--version')
        for when in ('immediately_after_read','during_run'):
            with self.subTest(mutate=when):
                raised,receipt,version_key=self.run_main_fixture('0.4.0',b'emlf 0.4.0\n',historical=False,mutate_version=when)
                self.assertIsInstance(raised,RuntimeError)
                self.assertIn('immutable input changed:',str(raised))
                self.assertIn(version_key,str(raised))
                self.assertFalse(receipt['complete'])
                self.assertEqual(receipt['inputs'][version_key],hashlib.sha256(b'0.4.0\n').hexdigest())


if __name__=='__main__':unittest.main()
