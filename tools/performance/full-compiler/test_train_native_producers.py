"""Controls for native profile input selection and no-feedback equivalence."""
import hashlib
from pathlib import Path
import struct
import tempfile
import unittest

import train_native_producers as p


def elf(text=b'code', note=b'id', address=0x1000, entry=0x1000, permissions=5):
    names=b'\0.text\0.rodata\0.note.gnu.build-id\0.shstrtab\0'
    sections=[(0,0,0,0,b''), (1,1,6,address,text), (7,1,2,0x2000,b'data'),
              (15,7,2,0x3000,note), (34,3,0,0,names)]
    base=64+56+64*len(sections)
    rows=[];payload=b''
    for off,kind,flags,addr,data in sections:
        rows.append(struct.pack('<IIQQQQIIQQ',off,kind,flags,addr,base+len(payload),len(data),0,0,1,0))
        payload+=data
    ident=b'\x7fELF\x02\x01\x01'+b'\0'*9
    header=struct.pack('<16sHHIQQQIHHHHHH',ident,2,62,1,entry,64,120,0,64,56,1,64,len(rows),4)
    segment=struct.pack('<IIQQQQQQ',1,permissions,0,0x1000,0x1000,base+len(payload),base+len(payload),4096)
    return header+segment+b''.join(rows)+payload


class NativeProducerInputs(unittest.TestCase):
    def test_release_runtime_keeps_ordinary_clang_flags(self):
        f=Path('profile')
        self.assertEqual(p.feedback_flags('instrumented','runtime',None),['-fprofile-generate'])
        self.assertEqual(p.feedback_flags('control','library-a',None),[])
        self.assertEqual(p.feedback_flags('pgo','runtime',f),[])
        self.assertEqual(p.feedback_flags('pgo','library-a',f),['-fprofile-use='+str(f),'-Werror=profile-instr-out-of-date'])
        for ph,profile in [('unknown',f),('pgo',None)]:
            with self.subTest(phase=ph),self.assertRaises(ValueError):
                p.feedback_flags(ph,'runtime',profile)

    def test_distinguishes_internal_profile_names_per_unit(self):
        raw=b'; MLF\nsource_filename = "emlf-native-crate"\ndefine internal void @one() { ret void }\n'
        self.assertNotEqual(p.named_ir('library-a',raw),p.named_ir('library-b',raw))
        self.assertEqual(raw.splitlines()[2],p.named_ir('library-a',raw).splitlines()[2])
        for bad in (b'',raw+raw,raw.replace(b'emlf-native-crate',b'other')):
            with self.subTest(bad=bad),self.assertRaises(ValueError):
                p.named_ir('library-a',bad)
        for name in ('', '../test', 'a/b', 'bad"name', 'x\n'):
            with self.subTest(name=name),self.assertRaises(ValueError):
                p.named_ir(name,raw)

    def test_elf_equivalence_ignores_only_build_id(self):
        with tempfile.TemporaryDirectory() as d:
            f=Path(d)/'a'
            f.write_bytes(elf());orig=p.loaded_sections(f)
            layout=p.loader_layout(f)
            self.assertEqual(set(orig),{'.text','.rodata'})
            f.write_bytes(elf(note=b'x!'));self.assertEqual(p.loaded_sections(f),orig)
            self.assertEqual(p.loader_layout(f),layout)
            for different in (elf(entry=0x2000),elf(permissions=7)):
                f.write_bytes(different);self.assertEqual(p.loaded_sections(f),orig)
                self.assertNotEqual(p.loader_layout(f),layout)
            f.write_bytes(elf(text=b'c0de'));self.assertNotEqual(p.loaded_sections(f),orig)
            f.write_bytes(elf(address=0x1004));self.assertNotEqual(p.loaded_sections(f),orig)
            for raw in (b'broken',elf()[:100],elf().replace(b'\x7fELF\x02\x01',b'\x7fELF\x02\x02')):
                f.write_bytes(raw)
                with self.assertRaises(ValueError):
                    p.loaded_sections(f)

    def test_only_expected_native_compile_and_link_flags(self):
        with tempfile.TemporaryDirectory() as d:
            lib=Path(d)/'libgc.a';lib.touch()
            for row in (['-O2','-std=c11','-I'+d],['-O2','-Wno-override-module']):
                self.assertEqual(p.driver_flags(row),row)
            row=['-O2','-lgmp',str(lib),'-lm']
            self.assertEqual(p.driver_flags(row,True),row)
            for row,link in ((['-O0'],False),(['-O2','-Xclang'],False),(['-O2','@flags'],True),
                             (['-O2','-Wl,-T,bad'],True),(['-O2','-Irelative'],False),
                             (['-O2',str(lib)],False),(['-O2','-std=c11'],True)):
                with self.subTest(row=row),self.assertRaises(ValueError):
                    p.driver_flags(row,link)

    def test_optional_runtime_feedback_is_confined_to_the_final_runtime(self):
        profile=Path('examples.profdata')
        h=Path('runtime')
        self.assertEqual(p.feedback_flags('control','runtime',None,h),['-fstack-usage'])
        self.assertEqual(p.feedback_flags('instrumented','runtime',None,h),['-fprofile-generate'])
        self.assertEqual(p.feedback_flags('pgo','runtime',profile),[])
        self.assertEqual(p.feedback_flags('pgo','runtime',profile,h),
                         ['-fprofile-use=examples.profdata','-Werror=profile-instr-out-of-date','-iquote',str(h),'-fstack-usage'])
        for kind, data in [('control',None),('instrumented',None),('pgo',profile)]:
            self.assertEqual(p.feedback_flags(kind,'library-one',data,h),p.feedback_flags(kind,'library-one',data))
        with self.assertRaises(ValueError):
            p.feedback_flags('pgo','runtime',None,h)

    def test_only_complete_evaluator_definitions_are_annotated(self):
        force='static inline MlfValue *force_fast(MlfValue *entry) {'
        apply='static MlfValue *apply_forced(MlfValue *function, MlfValue *argument) {'
        raw='/* untouched */\n'+apply+'\nreturn argument;\n}\n'+force+'\nreturn entry;\n}\n'
        annotated=p.frame_source(raw)
        self.assertEqual(annotated,raw.replace('static MlfValue *apply_forced','static MLF_NOINLINE MlfValue *apply_forced').replace('static inline MlfValue *force_fast','static MLF_NOINLINE MlfValue *force_fast'))
        for wrong in [raw.replace('force_fast','another_func'),raw+raw,raw.replace(apply,apply[:-1]+';'),annotated]:
            with self.assertRaises(ValueError):
                p.frame_source(wrong)

    def test_stack_usage_parser_and_frame_comparison(self):
        with tempfile.TemporaryDirectory() as d:
            path=Path(d)/'runtime.su'
            path.write_text('rt.c:10:force\t24\tstatic\nrt.c:15:mlf_apply2\t40\tstatic\n'
                            'rt.c:8:apply_forced\t56\tstatic\nrt.c:12:force_fast\t0\tstatic\n')
            parsed=p.observed_frames(path);self.assertEqual(parsed['force_fast'],0)
            ordinary={'force':24,'mlf_apply2':40}
            p.confirm_frames(ordinary,parsed)
            for changed in [dict(parsed,force=152),dict(parsed,mlf_apply2=216),
                            {k:v for k,v in parsed.items() if k!='force_fast'}]:
                with self.assertRaises(ValueError):
                    p.confirm_frames(ordinary,changed)
            for suffix in ['rt.c:99:force\t24\tstatic\n','rt.c:15:force_fast\t8\tdynamic\n','invalid\n']:
                path.write_text('rt.c:10:force\t24\tstatic\nrt.c:15:mlf_apply2\t40\tstatic\n'+suffix)
                with self.assertRaises(ValueError):
                    p.observed_frames(path)

    def test_recipe_authenticates_both_links_and_compiled_input_roots(self):
        with tempfile.TemporaryDirectory() as d:
            path=Path(d).resolve();original=path/'capture';cache=path/'renamed-cache';cache.mkdir()
            cc=path/'clang';cc.touch();rt=path/'runtime.c';rt.write_bytes(b'/*rt*/')
            cmds=[];refs={}
            for i,unit in enumerate(['runtime','library-m','object-e-emlf','object-e-mlfpkg']):
                key=f'{i:064x}';root=cache/key;root.mkdir()
                old=original/(key+'.work-2');obj=old/'program.o'
                f=rt if not i else old/'unit.ll'
                if i: (root/'unit.ll').write_bytes(b'source_filename = "emlf"\n')
                opts=['-O2','-Wno-override-module'] if i else ['-O2','-std=c11']
                (root/'program.o').write_bytes(unit.encode());refs[unit]=str(obj)
                cmds.append({'job_id':unit if i else 'runtime-ordinary','argv':[str(cc),*opts,'-c',str(f),'-o',str(obj)],'exit_code':0})
            for tool in p.TOOLS:
                cmds.append({'job_id':'link-e-'+tool,'argv':[str(cc),'-O2',refs['object-e-'+tool],refs['library-m'],refs['runtime'],'-lm','-o','program'],'exit_code':0})
            r={'cache_directory':str(original),'commands':cmds,'complete':True}
            units,flags,links,pins=p.recipe(r,cache,cc,rt,path)
            self.assertEqual(set(units),set(refs))
            self.assertEqual(pins['library-m']['stock_object'],hashlib.sha256(b'library-m').hexdigest())
            self.assertEqual(links['emlf'],['-O2','@object-e-emlf','@library-m','@runtime','-lm'])
            for bad in ('-Xlinker','@response'):
                wrong={**r,'commands':[dict(row,argv=list(row['argv'])) for row in cmds]}
                wrong['commands'][-1]['argv'].insert(2,bad)
                with self.subTest(bad=bad),self.assertRaises(ValueError):
                    p.recipe(wrong,cache,cc,rt,path)
            wrong={**r,'commands':cmds+[cmds[-1]]}
            with self.assertRaises(ValueError):
                p.recipe(wrong,cache,cc,rt,path)


if __name__=='__main__':
    unittest.main()
