import copy
import unittest
import profile_hosted_split as p

class HostedSplitProfile(unittest.TestCase):
    def setUp(self):
        self.paths={'emlf':'/host/emlf','mlfpkg':'/host/mlfpkg'}
        self.pids={'23':{'tool':'emlf','exe':'/host/emlf','argv':['/host/emlf','build','--emit','library-llvm','/tmp/library-prelude-a/spec'],'operation':'library-llvm/library-prelude-a'},
                   '30':{'tool':'mlfpkg','exe':'/host/mlfpkg','argv':['/host/mlfpkg','build','--manifest','x'],'operation':'package-build'}}
        self.data={'producer':'MLF/shared-haskell-v1 GHC','crate_layout':'multi','source_commit':'aaaa','workload_sha256':'target','tool_sha256':{'compiler':'c','manager':'m'},'products':{'emlf':'e'},'manifest_sha256':'manifest',
                   'cache_state':'cold','cache_hits':0,'cache_lookups':3,'queries':{'reused_groups':0,'inferred_groups':7,'group_count':7},
                   'dependency_modes':[{'stage':'link','mode':'native','count':1}],'link_mode':'native','schedule':'split','targets':['emlf'],'cpu':0}
        self.report={'complete':True,'scheduler_results':[{'jobs':1,'maximum_parallel_jobs':1,'complete':True}],
                     'dependency_modes':[{'stage':'link','mode':'native'}],'commands':[{'job_id':'link-e-emlf','exit_code':0}]}
    def test_parser_keeps_unresolved_and_symbols_with_spaces(self):
        data=['  23  b4  leaf (/host/emlf)','23  e123 [unknown] (/host/emlf)',' 30  ff fn (outer) (/host/mlfpkg)','  # comment','\n']
        self.assertEqual(list(p.observations(data)),[(23,'leaf','/host/emlf'),(23,'[unknown]','/host/emlf'),(30,'fn (outer)','/host/mlfpkg')])
        for row in ['23','23 label (fake)','23  ff label']:
            with self.assertRaises(ValueError):list(p.observations([row]))
    def test_charge_each_event_once(self):
        events=[(23,'leaf','/host/emlf'),(23,'leaf','/host/emlf'),(23,'[unknown]','/host/emlf'),(23,'malloc','/lib/c.so'),
                (30,'pkg','/host/mlfpkg'),(30,'[unknown]','[unknown]'),(31,'pkg','/host/mlfpkg'),(50,'other','/other')]
        r=p.attribute(events,self.pids,self.paths)
        self.assertEqual(r['total_events'],8)
        self.assertEqual(r['executable_events'],{'emlf':3,'mlfpkg':1})
        self.assertEqual(r['observed_process_events'],{'emlf':4,'mlfpkg':2})
        self.assertEqual(r['observed_image_without_pid'],{'/host/mlfpkg':1})
        self.assertEqual(r['other_process_events'],2)
        self.assertEqual(r['unknown_in_executable'],{'emlf':1,'mlfpkg':0})
        self.assertEqual(r['symbols']['emlf'],[('leaf',2),('[unknown]',1)])
    def test_actions_by_command(self):
        self.assertEqual(p.action(['/host/emlf','build','--emit','llvm','/work/spec']),'llvm')
        self.assertEqual(p.action(['/host/emlf','--help']),'--help')
        with self.assertRaises(ValueError):p.action(['/host/emlf','--emit'])
    def test_mismatched_pid_or_action(self):
        events=[(23,'x','/host/emlf'),(30,'y','/host/mlfpkg')]
        for k,v in [('exe','/copy/emlf'),('tool','mlfpkg'),('argv',['/unknown','build']),('operation','different')]:
            ids=copy.deepcopy(self.pids);ids['23'][k]=v
            with self.assertRaises(ValueError):p.attribute(events,ids,self.paths)
        with self.assertRaises(ValueError):p.attribute(events[:1],self.pids,self.paths)
        with self.assertRaises(ValueError):p.attribute(events,self.pids,{'emlf':'/same','mlfpkg':'/same'})
    def test_cold_identities_and_job_count(self):
        p.check_runs(self.data,copy.deepcopy(self.data),self.report,{'emlf':'c','mlfpkg':'m'},0)
        for key,value in [('producer','MLF/shared-haskell-v1 native-MLF'),('crate_layout','single'),('products',{'emlf':'changed'}),('workload_sha256','new'),('manifest_sha256','new'),('source_commit','new'),('targets',['emlf','mlfpkg'])]:
            cold=copy.deepcopy(self.data);cold[key]=value
            with self.assertRaises(ValueError):p.check_runs(self.data,cold,self.report,{'emlf':'c','mlfpkg':'m'},0)
        bad=copy.deepcopy(self.report);bad['scheduler_results'][0]['maximum_parallel_jobs']=2
        with self.assertRaises(ValueError):p.check_runs(self.data,self.data,bad,{'emlf':'c','mlfpkg':'m'},0)
    def test_rejects_incomplete_cache_and_fallback_changes(self):
        for k,v in [('producer','MLF/shared-haskell-v1 native-MLF'),('crate_layout','single'),('cache_state','warm'),('cache_hits',1),('cache_lookups',0),('schedule','fused'),('cpu',2)]:
            a=copy.deepcopy(self.data);a[k]=v
            with self.assertRaises(ValueError):p.check_runs(a,a,self.report,{'emlf':'c','mlfpkg':'m'},0)
        a=copy.deepcopy(self.data);a['queries']['reused_groups']=1
        with self.assertRaises(ValueError):p.check_runs(a,a,self.report,{'emlf':'c','mlfpkg':'m'},0)
        for k,v in [('complete',False),('dependency_modes',[{'stage':'link','mode':'ir'}]),('commands',[])]:
            b=copy.deepcopy(self.report);b[k]=v
            with self.assertRaises(ValueError):p.check_runs(self.data,self.data,b,{'emlf':'c','mlfpkg':'m'},0)
    def test_explicit_native_producer_and_reference(self):
        native = copy.deepcopy(self.data)
        native['producer'] = 'MLF/shared-haskell-v1 native-MLF'
        tools = {'emlf': 'c', 'mlfpkg': 'm'}
        p.check_runs(native, copy.deepcopy(native), self.report, tools, 0, 'native')
        with self.assertRaises(ValueError):
            p.check_runs(self.data, native, self.report, tools, 0, 'native')
        with self.assertRaises(ValueError):
            p.check_runs(native, self.data, self.report, tools, 0, 'native')
        with self.assertRaises(ValueError):
            p.check_runs(native, native, self.report, tools, 0)
        with self.assertRaises(ValueError):
            p.check_runs(native, native, self.report, tools, 0, 'automatic')

    def test_native_rejects_changed_binaries_and_cache(self):
        native = copy.deepcopy(self.data)
        native['producer'] = 'MLF/shared-haskell-v1 native-MLF'
        for field, value in [('cache_state', 'warm'), ('cache_hits', 1),
                             ('link_mode', 'ir'), ('schedule', 'fused'), ('cpu', 1)]:
            changed = {**native, field: value}
            with self.assertRaises(ValueError):
                p.check_runs(changed, changed, self.report, {'emlf':'c','mlfpkg':'m'}, 0, 'native')
        with self.assertRaises(ValueError):
            p.check_runs(native, native, self.report, {'emlf':'other','mlfpkg':'m'}, 0, 'native')

    def test_rejects_unmatched_tool(self):
        with self.assertRaises(ValueError):p.check_runs(self.data,self.data,self.report,{'emlf':'other','mlfpkg':'m'},0)

if __name__=='__main__':unittest.main()
