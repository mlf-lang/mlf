#!/usr/bin/env python3
"""Actual lowered QUERY4 and checked distribution public-entry controls.
Independent format expectations are fixed here; no learned target oracle.
"""
import base64
import copy
import hashlib
import json
import struct
import zlib
import artifact_binary_open as opened
from pathlib import Path


def run_integration(fixture,output,run,record,typed,ref,shared_fixtures,selection=None):
    def wants(*labels):
        return selection is None or selection in labels
    def require(ok,message):
        if not ok:raise ValueError(message)
    def sha(raw):return hashlib.sha256(raw).hexdigest()
    def invoke(name,*args,**kw):return run(name,[fixture,*args],**kw)
    if wants('production-admission'):
        require(invoke('production-admission','admission')==b'PASS production-admission-distinct-from-raw-codec\n','production syntax-domain exact oracles')
    if wants('source-admission'):
        source_admission=output/'source-admission'
        require(invoke('source-admission','source-admission',source_admission)==b'PASS source-key-context-admission-and-priority\n','current shared source cache, memo, and rejection regression')
        guarded_query=typed.inspect_artifact((source_admission/'record.mlfq').read_bytes(),2)
        guarded_root = guarded_query.values()[-1]
        context_offsets = {303: 0, 306: 2}
        require(len(guarded_query.roots) == 2 and guarded_root[1] in context_offsets,
                'source admission publishes an addressed shared record')
        reference = typed.text(guarded_root[2][context_offsets[guarded_root[1]]])
        carrier = source_admission / ('context-' + reference + '.mlfqc')
        require(sha(carrier.read_bytes())==reference,'source admission physical context SHA')
        guarded_context=typed.inspect_artifact(carrier.read_bytes(),1)
        require(typed.list_values(typed.value_node(guarded_context.values()[0],244,1)[0])==(),'source admission real empty typed context')
        record['source_admission']={'record_sha256':sha((source_admission/'record.mlfq').read_bytes()),'context_sha256':reference,
                                    'scope':'unchanged full key; int-only body; only expectedDS changes; cold and genuine warm memo; missing/digest/mismatch priority; legacy text and unaddressed records miss'}
    if wants('base64'):
        base64_dir=output/'base64'
        require(invoke('base64','base64',base64_dir)==b'PASS canonical-base64\n','base64 fixture complete marker')
        require((base64_dir/'allbytes.base64').read_bytes()==base64.b64encode(bytes(range(256))),'base64 independent all-byte canonical encoding')
    if selection in ('production-admission', 'source-admission', 'base64'):
        return
    if selection is None or selection.startswith('lowered-'):
        lowered=output/'lowered';lowered.mkdir();cache=lowered/'cache'
        phases=[]
        def phase(name,value,inferred,reused,expected_formats=None):
            result=lowered/(name+'.objects')
            report=json.loads(invoke('lowered-'+name,'lowered-query',cache,result,str(value)))
            require(report['format']==1 and report['inferred_groups']==inferred and report['reused_groups']==reused,'lowered actual inference/reuse count '+name)
            keys=[row['query_key'] for row in report['groups']]
            require(len(keys)==2 and len(set(keys))==2,'lowered two exact query records')
            snapshot=typed.cache_snapshot(cache,keys)
            if expected_formats is not None:require(set(snapshot['active_records'].values())==set(expected_formats),'lowered exact physical formats '+name)
            require(not snapshot['reachable_contexts'],'lowered QUERY4 must not invent source-v6 context')
            require(not (cache/'query-key.new').exists(),'lowered scratch lifecycle')
            phases.append(dict(name=name,query_report=report,cache=snapshot,final_sha256=sha(result.read_bytes())))
            return keys,result.read_bytes()
        binary={'MLFBIN-QUERY-INLINE-1'}
        keys,cold=phase('cold',41,2,0,binary)
        record['lowered_query']=phases
        if wants('lowered-warm'):
            _,warm=phase('warm',41,0,2,binary)
            require(warm==cold,'lowered exact cold/warm semantic artifacts')
        if selection in ('lowered-cold', 'lowered-warm'):
            return
        changed_keys,changed=phase('change',42,1,1,binary)
        require(changed!=cold,'lowered real value change')
        if wants('lowered-changed-warm'):
            _,changed_warm=phase('changed-warm',42,0,2,binary)
            require(changed_warm==changed,'lowered changed warm semantics')
        if selection in ('lowered-change', 'lowered-changed-warm'):
            return
        if wants('lowered-install-unsupported', 'lowered-rebuild-unsupported', 'lowered-rebuilt-warm'):
            target=cache/(changed_keys[0]+'.mlfq')
            original=target.read_bytes()
            require(invoke('lowered-install-unsupported','lowered-unsupported',target)==b'PASS lowered-install-unsupported\n',
                    'unsupported lowered record installed')
            require(target.read_bytes()==b'MLF-QUERY-CACHE-UNSUPPORTED', 'unsupported record bytes')
            if wants('lowered-rebuild-unsupported', 'lowered-rebuilt-warm'):
                _,mixed=phase('rebuild-unsupported',42,1,1,binary)
                groups=phases[-1]['query_report']['groups']
                require(all(row['cached']==(row['query_key']!=changed_keys[0]) for row in groups),
                        'only the group owning the unsupported entry reinfers')
                require(mixed==changed and target.read_bytes()==original,
                        'rebuild restores canonical output and bytes')
            if wants('lowered-rebuilt-warm'):
                _,warm=phase('rebuilt-warm',42,0,2,binary)
                require(warm==changed and target.read_bytes()==original,
                        'the rebuilt lowered entry and its sibling both hit')
        if wants('lowered-identified-binary-corruption'):
            target=cache/(changed_keys[0]+'.mlfq');original=target.read_bytes()
            corrupted=bytearray(original);corrupted[8:12]=(2).to_bytes(4,'little');target.write_bytes(ref.repair_crc(corrupted))
            _,repaired=phase('identified-binary-corruption',42,1,1,binary)
            require(repaired==changed and target.read_bytes()==original,'identified binary cannot fallback and repairs canonical bytes')
    if selection is not None and selection.startswith('lowered-'):
        return
    seed=output/'distribution-seed'
    require(invoke('distribution-seed','distribution-seed',seed)==b'PASS actual-binary-library-and-scalar-projection\n','real Session binary library producer')
    if wants('open-interface-controls'):
        require(invoke('open-interface-controls','open-interface-controls',seed)==b'PASS open-interface-context-closure-and-portable-paths\n',
                'actual supplied-interface closure and portable-path admission controls')
    binary_pair=((seed/'seed.mlfci').read_bytes(),(seed/'seed.mlfco').read_bytes())
    legacy_pair=((seed/'legacy.mlfci').read_bytes(),(seed/'legacy.mlfco').read_bytes())
    original_builtin_pair=((seed/'builtin.mlfci').read_bytes(),(seed/'builtin.mlfco').read_bytes())
    typed.inspect_closed_pair(*original_builtin_pair)
    closed_pair=((seed/'closed.mlfci').read_bytes(),(seed/'closed.mlfco').read_bytes())
    dependency_interfaces=[(seed/'builtin.mlfci').read_bytes()]
    opened.inspect_pair(binary_pair,dependency_interfaces)
    current_schema, _, fields8 = opened.open_document(binary_pair[1])
    require(current_schema == 8, 'current Session writer emits schema8')
    # Exercise a second supported storage family on identical logical
    # fragments. The transfer must preserve its bytes; re-auditing may select
    # the smaller schema 8 representation for this uncompressed fixture.
    fields9 = [opened.string(opened.OPEN_FORMATS[9]), *fields8[1:]]
    schema9_pair = opened.repinned(binary_pair, opened.open_bytes(9, fields9))
    opened.inspect_pair(schema9_pair, dependency_interfaces)
    for suffix, data in zip(('.mlfci', '.mlfco'), schema9_pair):
        (seed / ('schema9' + suffix)).write_bytes(data)
    for schema,data in zip((3,4),closed_pair):typed.inspect_artifact(data,schema)
    require(not any(raw.startswith(ref.MAGIC) for raw in legacy_pair),'scalar witness must be text')
    require(typed.unpack(legacy_pair[1].decode('utf-8'))[0]=='MLFCO-2',
            'scalar witness contains a complete ordinary payload, not an open summary')
    for variant in ('seed','schema9','closed','scalar'):
        if not wants('formal-'+variant):
            continue
        case = 'accept-scalar' if variant == 'scalar' else 'accept'
        path = seed / ('closed' if variant == 'scalar' else variant)
        require(invoke('formal-'+variant,'formal-check',path,case)==b'PASS formal-accept\n','formal '+variant)

    def mixed_pair(kind,binary,scalar):
        return tuple((scalar if form == 'text' else binary)[i]
                     for i,form in enumerate(kind.split('-')))

    # Exactly the same complete payload as the ordinary closed companion.
    # Refuse the offending file, not an unrelated pairing/checksum error.
    retired_kinds = ('text-text','text-binary','binary-text')
    for kind in retired_kinds:
        labels = [backend+'-retired-'+kind for backend in ('formal','shared-ghc','shared-native')]
        if not wants(*labels):
            continue
        pair = mixed_pair(kind,closed_pair,legacy_pair)
        prefix = seed/('retired-'+kind)
        for suffix,data in zip(('.mlfci','.mlfco'),pair):
            prefix.with_suffix(suffix).write_bytes(data)
        mode = 'retired-object' if kind=='binary-text' else 'retired-interface'
        if wants(labels[0]):
            require(invoke(labels[0],'formal-check',prefix,mode)==b'PASS formal-text-reject\n',
                    'exact formal transport refusal')
        for backend,label in zip(('shared-ghc','shared-native'),labels[1:]):
            if wants(label):
                require(run(label,[shared_fixtures[backend]],(mode+'\n'+str(prefix)+'\n').encode())
                        ==b'PASS shared-text-reject\n','exact shared transport refusal')

    # The open pair remains primary. Re-encode the pure scalar projection
    # through a current closed pair before the independent fingerprint checks.
    public_pairs={}
    for backend in ('shared-ghc','shared-native'):
        if selection is not None and not selection.startswith(backend+'-public-pair'):
            continue
        backend_rows={}
        scalar_rebuilt_pair=None
        scalar_projection=None
        for variant,expected_pair in (('closed',closed_pair),('scalar',closed_pair),
                                      ('schema9',schema9_pair),('seed',binary_pair)):
            label=backend+'-public-pair'+('' if variant=='seed' else '-'+variant)
            companion = variant == 'scalar' and selection in (backend+'-public-pair', backend+'-public-pair-schema9')
            if not wants(label) and not companion:
                continue
            destination=output/label;destination.mkdir();prefix=destination/'unit'
            mode='scalar' if variant=='scalar' else 'formal'
            path=seed/('closed' if variant=='scalar' else variant)
            result=run(label,[shared_fixtures[backend]],
                       (mode+'\n'+str(path)+'\n'+str(prefix)+'\n').encode())
            require(result==b'PASS shared-public-binary-pair\n','public pair exact completion')
            expected_files={'unit.mlfci','unit.mlfco'}
            if variant=='scalar':expected_files|={'unit.interface.scalar','unit.object.scalar'}
            if variant in ('seed','schema9'):expected_files|={'unit-audited.mlfci','unit-audited.mlfco'}
            require({p.name for p in destination.iterdir()}==expected_files,'public exact publication inventory/no staging')
            actual_pair=tuple(prefix.with_suffix(suffix).read_bytes() for suffix in ('.mlfci','.mlfco'))
            require(actual_pair==expected_pair,'cross-backend full pair exact bytes')
            if variant=='scalar':
                scalar_rebuilt_pair=actual_pair
                scalar_projection=tuple(prefix.with_suffix(s).read_bytes()
                                        for s in ('.interface.scalar','.object.scalar'))
                opened.verify_scalar_projection(legacy_pair,scalar_projection)
            if variant in ('seed','schema9'):
                audited_pair=tuple((destination/('unit-audited'+suffix)).read_bytes() for suffix in ('.mlfci','.mlfco'))
                comparison=opened.compare_companion(closed_pair,expected_pair,dependency_interfaces,audited_pair,
                                                    legacy_pair,scalar_rebuilt_pair,scalar_projection)
                controls=opened.independent_controls(expected_pair,closed_pair,dependency_interfaces,audited_pair,
                                                     legacy_pair,scalar_rebuilt_pair,scalar_projection)
                backend_rows[variant]={'comparison':comparison,'independent_controls':controls}
            else:
                docs=[typed.inspect_artifact(raw,schema) for raw,schema in zip(actual_pair,(3,4))]
                backend_rows[variant]=[{'sha256':sha(raw),**doc.accounting()} for raw,doc in zip(actual_pair,docs)]
        public_pairs[backend]=backend_rows
    if selection is None:
        require(public_pairs['shared-ghc']==public_pairs['shared-native'],'cross-host complete public pair identity')
    record['shared_public_pairs']=public_pairs
    record['native_scope']='raw bytes, wire, typed Graph/admission, full open/closed pairs, scalar codec, retired transport refusal and retained audit; not native Session or Distribution'
    # Preserve the existing schema3/schema4 recognized-family no-fallback tests
    # on the genuine ordinary closed companion.
    for schema,suffix in ((3,'.mlfci'),(4,'.mlfco')):
        if not wants('formal-corrupt-'+str(schema)):
            continue
        bad=output/('formal-corrupt-'+str(schema));bad.mkdir()
        for extension,data in zip(('.mlfci','.mlfco'),closed_pair):(bad/('unit'+extension)).write_bytes(data)
        damaged=bytearray((bad/('unit'+suffix)).read_bytes());damaged[8:12]=(2).to_bytes(4,'little')
        damaged=ref.repair_crc(damaged)
        (bad/('unit'+suffix)).write_bytes(damaged)
        family='interface' if schema==3 else 'object'
        require(invoke('formal-corrupt-'+str(schema),'formal-check',bad/'unit','reject-'+family+'-version')==('PASS formal-'+family+'-version-reject\n').encode(),'formal exact binary-version diagnostic; no legacy fallback')
    if selection is None or any(selection.startswith(backend+'-') and 'open-' in selection for backend in ('formal', 'shared-ghc', 'shared-native')):
        open_negatives=[]
        resource_cases, resource_witnesses = opened.resource_mutation_cases(
            binary_pair, dependency_interfaces)
        content_stamp_cases = [opened.content_stamp_mutation(pair)
                               for pair in (binary_pair, schema9_pair)]
        for _, damaged, _ in content_stamp_cases:
            # Must reach content binding, not fail an independent syntax/shape check.
            opened.inspect_pair(damaged, dependency_interfaces)
        for label,pair,diagnostic in [*opened.mutation_cases(binary_pair), *resource_cases,
                                      *content_stamp_cases]:
            if not wants(*[backend+'-'+label for backend in ('formal', 'shared-ghc', 'shared-native')]):
                continue
            bad=output/label;bad.mkdir();prefix=bad/'unit'
            for suffix,data in zip(('.mlfci','.mlfco'),pair):prefix.with_suffix(suffix).write_bytes(data)
            if wants('formal-'+label):
                require(invoke('formal-'+label,'formal-error',prefix,diagnostic)==b'PASS formal-open-reject\n',
                        'GHC exact open-family rejection')
            for backend in ('shared-ghc','shared-native'):
                if not wants(backend+'-'+label):
                    continue
                result=run(backend+'-'+label,[shared_fixtures[backend]],
                           ('reject\n'+str(prefix)+'\n'+diagnostic+'\n').encode())
                require(result==b'PASS shared-public-reject\n','both hosts exact open-family rejection')
            open_negatives.append({'name':label,'expected_diagnostic':diagnostic,
                                   'pair_sha256':[sha(data) for data in pair],
                                   'resource_witness':resource_witnesses.get(label)})
        record['open_public_negatives']=open_negatives
    if selection is None or selection == 'audit-stamp' or selection.endswith('-wrong-checked-receipt'):
        audit_negatives=[]
        audit_stamp=invoke('audit-stamp', 'audit-stamp', seed/'seed').decode('utf-8').strip()
        require(audit_stamp and all(part.isdecimal() for part in audit_stamp.split('-'))
                and len(audit_stamp.split('-')) == 2, 'fixture structural stamp format')
        for label,pair,diagnostic in opened.audit_mutation_cases(binary_pair, audit_stamp):
            if not wants(*[backend+'-'+label for backend in ('shared-ghc', 'shared-native')]):
                continue
            bad=output/label;bad.mkdir();prefix=bad/'unit'
            for suffix,data in zip(('.mlfci','.mlfco'),pair):prefix.with_suffix(suffix).write_bytes(data)
            # The independent parser does not manufacture checker evidence. A
            # self-consistent raw receipt still needs the actual semantic audit.
            opened.inspect_pair(pair,dependency_interfaces)
            for backend in ('shared-ghc','shared-native'):
                if not wants(backend+'-'+label):
                    continue
                result=run(backend+'-'+label,[shared_fixtures[backend]],
                           ('audit-reject\n'+str(prefix)+'\n'+diagnostic+'\n').encode())
                require(result==b'PASS shared-public-reject\n','both actual hosts reject changed checked receipt')
            audit_negatives.append({'name':label,'expected_diagnostic':diagnostic})
        record['open_audit_negatives']=audit_negatives
    def release_branches():
        require(invoke('release-builtin-branches','release-builtin-branches',seed)==b'PASS release-canonical-builtin-paths-ownership-binary-scalar\n',
                'current builtin binary/scalar verify and all exact ownership/path branch oracles')

    def release_forged():
        require(invoke('release-forged-current','release-forged-current',seed,expected_status=1,
                       expected_stderr=b'mlfpkg: release contains a noncanonical builtin Prelude\n')==b'PASS release-forged-current-fully-typed\n',
                'same-current noncanonical object must pass ordinary full type linking before exact canonicality refusal')

    if selection == 'release-builtin-branches':
        release_branches()
        return
    if selection == 'release-forged-current':
        release_forged()
        return
    if selection is not None and not selection.startswith(('distribution-', 'release-materialize-')):
        return
    distro=output/'distribution';distro.mkdir();distribution=[]
    builtin_id='mlf:builtin-shared-haskell-v1:16';root_id='binary-package/1/library'
    identities=(builtin_id,root_id)
    def pair_at(prefix):return tuple(prefix.with_suffix(suffix).read_bytes() for suffix in ('.mlfci','.mlfco'))
    def interface_summary(pair,dependencies=()):
        metadata,body=pair
        if metadata.startswith(ref.MAGIC):
            fields=typed.value_node(typed.inspect_artifact(metadata,3).values()[0],242,14)
            schema=int.from_bytes(body[16:20],'little')
            if schema in opened.OPEN_FORMATS:
                return opened.inspect_pair(pair,list(dependencies))['summary']
            if body.startswith(b'MLFCR2\r\n'):
                h=struct.unpack_from('<14I',body,8)
                count=h[5]
                require(h[:5]==(2,0,4,64,len(body)) and count>0 and h[6]>0 and
                        h[7:13]==(64,32,32*count,64+32*count,0,0) and
                        h[13]==zlib.crc32(body[:60]+bytes(4)+body[64:]),
                        'bounded release envelope: current framing, mode and full CRC')
            else:
                require(schema==4,'ordinary closed or current open object family')
                object_fields=typed.value_node(typed.inspect_artifact(body,4).values()[0],243,3)
                require(object_fields[1]==('node',242,fields),'binary full object/interface exact metadata')
            dependencies=[tuple(typed.text(x) for x in typed.value_node(row,3,3)) for row in typed.list_values(fields[1])]
            return {'identity':typed.text(fields[0]),'dependencies':dependencies,
                    'modules':[typed.text(x) for x in typed.list_values(fields[2])],'entry':typed.text(fields[10])}
        require(not body.startswith(ref.MAGIC),'legacy pair must have two text artifacts')
        fields=typed.unpack(metadata.decode('utf-8','strict'))
        require(len(fields)==15 and fields[0]=='MLFCI-6','exact legacy interface framing')
        object_fields=typed.unpack(body.decode('utf-8','strict'))
        require(len(object_fields)==4 and object_fields[0]=='MLFCO-2' and object_fields[1]==fields[1],
                'exact complete projected legacy object framing/identity')
        dependencies=[tuple(typed.unpack(row)) for row in typed.unpack(fields[2])]
        require(all(len(row)==3 for row in dependencies),'legacy dependency triples')
        return {'identity':fields[1],'dependencies':dependencies,'modules':typed.unpack(fields[3]),'entry':fields[10]}
    original_summary=interface_summary(binary_pair,dependency_interfaces)
    require(original_summary['identity']==root_id and original_summary['modules']==['BinaryPackage'] and original_summary['entry']=='',
            'original real Session root identity/modules/no entry')
    original_dependencies=original_summary['dependencies']
    require(len(original_dependencies)==1 and original_dependencies[0][0]==builtin_id and
            original_dependencies[0][1]==str((seed/'builtin.mlfci').resolve()) and original_dependencies[0][2],
            'original real Session root exact builtin edge')
    semantic=original_dependencies[0][2]
    original_builtin_summary=interface_summary(original_builtin_pair)
    require(original_builtin_summary['identity']==builtin_id and original_builtin_summary['dependencies']==[] and
            original_builtin_summary['entry']=='' and original_builtin_summary['modules']==['MLF.Primitive'],
            'actual builtin leaf identity/dependency inventory')
    require(interface_summary(legacy_pair)==original_summary,'Session legacy export preserves complete dependency edge')
    published=seed/'release-binary'
    published_manifest=json.loads((published/'release.json').read_bytes())
    require([row['identity'] for row in published_manifest['crates']]==list(identities),'production release exact topological builtin/root order')
    binary_closure=tuple(pair_at(published/'crates'/row['key']/'unit') for row in published_manifest['crates'])
    legacy_closure=(pair_at(seed/'release-legacy-builtin'),pair_at(seed/'release-legacy-root'))
    def manifest_bytes(pairs,ids=identities,name='binary-package',module='BinaryPackage'):
        require(len(pairs)==2,'complete two-crate closure')
        keys=[sha(pair[0])+sha(pair[1]) for pair in pairs]
        require(len(set(keys))==2,'distinct leaf/root keys')
        manifest={'format':1,'name':name,'version':'1','compiler_sha256':sha(fixture.read_bytes()),
                  'no_prelude':True,'root':keys[1],'modules':[module],
                  'crates':[{'key':key,'identity':identity,'metadata_sha256':sha(pair[0]),'object_sha256':sha(pair[1])}
                            for key,identity,pair in zip(keys,ids,pairs)]}
        raw=(json.dumps(manifest,ensure_ascii=False,sort_keys=True,separators=(',',':'))+'\n').encode()
        return manifest,raw,keys
    def manifest_for(pairs,legacy):
        manifest,raw,keys=manifest_bytes(pairs)
        summaries=[interface_summary(pairs[0]),interface_summary(pairs[1],[pairs[0][0]])]
        require([item['identity'] for item in summaries]==list(identities),'exact closure crate identities')
        require(summaries[0]==original_builtin_summary,'canonical builtin leaf full summary unchanged')
        require(summaries[1]==dict(original_summary,dependencies=[(builtin_id,'/__mlf_release__/'+keys[0]+'/unit.mlfci',semantic)]),
                'root depends on its own actual portable builtin byte key with unchanged semantic identity')
        if legacy:
            require(all(not raw.startswith((ref.MAGIC,b'MLFCR2\r\n')) for pair in pairs for raw in pair),
                    'retired witnesses have two complete scalar pairs')
        else:
            require(all(meta.startswith(ref.MAGIC) and body.startswith((ref.MAGIC,b'MLFCR2\r\n'))
                        for meta,body in pairs),'current metadata, current binary or bounded object')
        return manifest,raw,keys
    binary_manifest,manifest_raw,binary_keys=manifest_for(binary_closure,False)
    require(published_manifest==binary_manifest,'production Release.publish matches independent complete manifest')
    require(binary_closure[0]==original_builtin_pair,'production release preserves canonical builtin leaf bytes')
    expected_published={'release.json',*('crates/'+key+'/unit'+suffix for key in binary_keys for suffix in ('.mlfci','.mlfco'))}
    require({str(p.relative_to(published)) for p in published.rglob('*') if p.is_file()}==expected_published,
            'production release full five-file inventory, no hidden crate or staging')
    legacy_manifest,_,legacy_keys=manifest_for(legacy_closure,True)
    require(binary_keys[0]!=legacy_keys[0] and binary_keys[1]!=legacy_keys[1],'binary and legacy closure use distinct actual pair keys')
    def write_stage(directory,pairs,raw,keys):
        for key,pair in zip(keys,pairs):
            prefix=directory/'crates'/key/'unit';prefix.parent.mkdir(parents=True)
            for extension,data in zip(('.mlfci','.mlfco'),pair):prefix.with_suffix(extension).write_bytes(data)
        (directory/'release.json').write_bytes(raw)
    def seed_bundle(name,pairs,legacy):
        manifest,raw,keys=manifest_for(pairs,legacy);directory=distro/name
        write_stage(directory,pairs,raw,keys)
        return directory,manifest,raw,keys
    # Use the actual five-file Release.publish result already in the measured
    # controls tree. Its manifest must match even the independently rendered
    # bytes, not merely the parsed fields. Do not copy the builtin a second time.
    source,keys=published,binary_keys
    def check_source():
        require((source/'release.json').read_bytes()==manifest_raw and
                tuple(pair_at(source/'crates'/item/'unit') for item in keys)==binary_closure and
                {str(p.relative_to(source)) for p in source.rglob('*') if p.is_file()}==expected_published,
                'production release changed or differs from canonical bytes')
    check_source()
    key=keys[1];release_root_pair=binary_closure[1]
    current_asset = (selection is None or selection.startswith('distribution-') and
                     selection != 'distribution-retired-text-envelope' and not selection.startswith((
                        'distribution-pack-closed','distribution-pack-envelope','distribution-format2-closed-pair',
                        'distribution-format2-envelope-pair','distribution-retired-pack-',
                        'distribution-retired-unpack-','distribution-retired-formal-')))
    asset=distro/'binary.mlfr'
    if current_asset:
        receipt=json.loads(invoke('distribution-pack-binary','distribution-pack',source,asset))
        require(receipt=={'sha256':sha(manifest_raw),'asset_sha256':sha(asset.read_bytes())},'public pack returns exact manifest and asset SHA')
        envelope=json.loads(asset.read_bytes());require(set(envelope)=={'format','manifest','crates'} and envelope['format']==2,'default checked release format2')
        require(envelope['manifest'].encode()==manifest_raw and [row['key'] for row in envelope['crates']]==keys,'manifest bytes and exact ordered two-crate inventory retained')
        for entry,pair in zip(envelope['crates'],binary_closure):
            require(set(entry)=={'key','metadata_base64','object_base64'},'closed binary envelope field set')
            for field,data in zip(('metadata_base64','object_base64'),pair):
                require(base64.b64decode(entry[field],validate=True)==data and base64.b64encode(data).decode()==entry[field],'both complete pairs exact canonical base64')
        entry=envelope['crates'][1]
        require(entry['key']==key,'explicit root target for all payload mutations')
    def unpack_case(name,env,expected_digest,pairs=None,error=None,packed=None):
        label='distribution-'+name
        if not wants(label, label+'-formal'):
            return
        case=distro/name;case.mkdir()
        if packed is None:
            source=case/'asset.mlfr';source.write_text(json.dumps(env,ensure_ascii=False,separators=(',',':'))+'\n')
        else:
            source=packed
            require(json.loads(source.read_bytes())==env,'unpack consumes the real packed asset')
        input_digest=sha(source.read_bytes())
        destination=case/'bundle'
        if error is not None:
            invoke('distribution-'+name,'distribution-unpack',source,destination,expected_digest,
                   expected_status=1,expected_stderr=('mlfpkg: '+error+'\n').encode())
            if error == 'unsupported checked release asset format':
                require(not destination.exists() and not (case/'manifest.json').exists(),
                        'unsupported transport staged or published a release')
        else:
            decoded=json.loads(invoke('distribution-'+name,'distribution-unpack',source,destination,expected_digest))
            wanted=json.loads(env['manifest']);independent,_,wanted_keys=manifest_for(pairs,False)
            require(wanted==independent and decoded==wanted,'unpack exact independently checked full manifest')
            actual_pairs=[]
            for row,pair in zip(wanted['crates'],pairs):
                prefix=destination/'crates'/row['key']/'unit'
                actual=pair_at(prefix);require(actual==pair,'unpack both full raw artifact pairs byte-for-byte');actual_pairs.append(actual)
            manifest_for(actual_pairs,False)
            actual={str(p.relative_to(destination)) for p in destination.rglob('*') if p.is_file()}
            require(actual=={'release.json',*('crates/'+k+'/unit'+suffix for k in wanted_keys for suffix in ('.mlfci','.mlfco'))},'unpack exact five-file two-crate physical inventory')
            if wants(label+'-formal'):
                require(invoke(label+'-formal','formal-bundle',destination,expected_digest)==b'PASS formal-accept\n','unpacked complete authenticated bundle-context checked reader')
        require(sha(source.read_bytes())==input_digest,'unpack changed release asset bytes')
        distribution.append({'name':name,'asset_sha256':input_digest,'expected_manifest_sha256':expected_digest,
                             'expected_outcome':'reject' if error else 'accept','error_oracle':error})
    if current_asset:
        unpack_case('format2-roundtrip',envelope,sha(manifest_raw),binary_closure,packed=asset)
    def binary_asset(raw,pairs,pair_keys):
        return {'format':2,'manifest':raw.decode('utf-8'),
                'crates':[{'key':item,'metadata_base64':base64.b64encode(meta).decode('ascii'),
                           'object_base64':base64.b64encode(body).decode('ascii')}
                          for item,(meta,body) in zip(pair_keys,pairs)]}
    def structural_asset():
        # A real second release passed publish, pack, unpack, read and link in
        # distribution-seed. Independently bind every payload and digest, and
        # check the local-to-portable edge, before deriving any syntax faults.
        directory=seed/'syntax-published'
        rows=json.loads((directory/'release.json').read_bytes())['crates']
        ids=['owner-fixture','syntax-package/1/library']
        require([r['identity'] for r in rows]==ids and
                all(len(r['key'])==128 and set(r['key'])<=set('0123456789abcdef') for r in rows),
                'structural release inventory')
        pairs=tuple(pair_at(directory/'crates'/r['key']/'unit') for r in rows)
        _,raw,syntax_keys=manifest_bytes(pairs,ids,'syntax-package','SyntaxWrapper')
        expected={'release.json':raw}
        for item,pair in zip(syntax_keys,pairs):
            for ext,data in zip(('.mlfci','.mlfco'),pair):
                expected['crates/'+item+'/unit'+ext]=data
        for bundle in (directory,seed/'syntax-unpacked'):
            require({str(p.relative_to(bundle)):p.read_bytes() for p in bundle.rglob('*') if p.is_file()}==expected,
                    'structural release publication and full unpack')
        require(pairs[0]==pair_at(seed/'ordered-library-raw') and
                interface_summary(pairs[0])==dict(identity=ids[0],dependencies=[],modules=['Main'],entry=''),
                'structural release exact checked open leaf')
        root=interface_summary(pair_at(seed/'syntax-root'))
        [(leaf,local,semantic)]=root['dependencies']
        require(root['identity']==ids[1] and root['modules']==['SyntaxWrapper'] and root['entry']=='' and
                leaf==ids[0] and local==str((seed/'ordered-library-raw.mlfci').resolve()) and semantic and
                interface_summary(pairs[1])==dict(root,dependencies=[
                    (leaf,'/__mlf_release__/'+syntax_keys[0]+'/unit.mlfci',semantic)]),
                'structural release exact dependency relocation')
        envelope=json.loads((seed/'syntax.mlfr').read_bytes())
        require(envelope==binary_asset(raw,pairs,syntax_keys),'structural asset exact manifest and both original pairs')
        return envelope,sha(raw)
    if wants('distribution-retired-text-envelope'):
        _,old_raw,old_keys=manifest_for(legacy_closure,True)
        legacy_envelope={'format':1,'manifest':old_raw.decode(),'crates':[{'key':k,'metadata':pair[0].decode('utf-8'),'object':pair[1].decode('utf-8')} for k,pair in zip(old_keys,legacy_closure)]}
        unpack_case('retired-text-envelope',legacy_envelope,sha(old_raw),error='unsupported checked release asset format')
    # Use the identical canonical leaf and portable dependency key, including
    # for the ordinary and bounded closed roots. Verify all bytes in both
    # directions, not just successful parser status.
    closed_release=pair_at(seed/'release-closed-root')
    bounded_release=pair_at(seed/'release-envelope-root')
    text_release=pair_at(seed/'release-retired-root')
    typed.inspect_closed_pair(*closed_release)
    require(closed_release[0]==bounded_release[0] and bounded_release[1].startswith(b'MLFCR2\r\n'),
            'both closed families retain identical metadata, with a real bounded envelope')
    require(interface_summary(closed_release)==interface_summary(text_release)==interface_summary(bounded_release),
            'all portable closed representations carry the same semantic dependency')
    for variant,root_pair in (('closed',closed_release),('envelope',bounded_release)):
        pack_label='distribution-pack-'+variant
        wire_case='format2-'+variant+'-pair'
        if not wants(pack_label,'distribution-'+wire_case,'distribution-'+wire_case+'-formal'):
            continue
        pairs=(original_builtin_pair,root_pair)
        path,_,raw,pair_keys=seed_bundle(variant+'-source',pairs,False)
        packed=distro/(variant+'.mlfr')
        result=json.loads(invoke(pack_label,'distribution-pack',path,packed))
        data=packed.read_bytes()
        require(result=={'sha256':sha(raw),'asset_sha256':sha(data)},'current closed pair pins')
        obj=json.loads(data)
        require(obj==binary_asset(raw,pairs,pair_keys),'all format2 fields, pair bytes, order and canonical base64')
        unpack_case(wire_case,obj,sha(raw),pairs,packed=packed)
    # All assets below are complete format-2 envelopes. Every digest, key
    # and dependency is valid for the actual bytes, so failure must occur on
    # the named inner artifact, not on the outer transport or stale hashes.
    for kind in ('all-text',*retired_kinds):
        pack_label='distribution-retired-pack-'+kind
        formal_label='distribution-retired-formal-'+kind
        wire_case='retired-unpack-'+kind
        unpack_label='distribution-'+wire_case
        if not wants(pack_label,formal_label,unpack_label):
            continue
        pairs=legacy_closure if kind=='all-text' else (
            original_builtin_pair,mixed_pair(kind,closed_release,text_release))
        _,raw,pair_keys=manifest_bytes(pairs)
        bad_key=pair_keys[0 if kind=='all-text' else 1]
        suffix='.mlfco' if kind=='binary-text' else '.mlfci'
        directory=distro/wire_case/'bundle'
        offending=directory/'crates'/bad_key/('unit'+suffix)
        diagnostic=str(offending.resolve())+': binary magic mismatch'
        if wants(unpack_label):
            unpack_case(wire_case,binary_asset(raw,pairs,pair_keys),sha(raw),error=diagnostic)
        else:
            # Focused pack/formal controls do not depend on a prior command.
            write_stage(directory,pairs,raw,pair_keys)
        # Unpack validates after writing the private stage. Reuse only an
        # exact, immutable five-file stage; keep all physical evidence in the
        # existing 16 MiB inventory, with no copies outside it or hardlinks.
        expected={'release.json':raw}
        for item,pair in zip(pair_keys,pairs):
            for ext,data in zip(('.mlfci','.mlfco'),pair):
                expected['crates/'+item+'/unit'+ext]=data
        def check_stage():
            require({str(p.relative_to(directory)):p.read_bytes()
                     for p in directory.rglob('*') if p.is_file()}==expected,
                    'retired pair retains exact complete private stage')
        check_stage()
        failure=('mlfpkg: '+diagnostic+'\n').encode()
        if wants(pack_label):
            target=distro/(wire_case+'.mlfr')
            invoke(pack_label,'distribution-pack',directory,target,
                   expected_status=1,expected_stderr=failure)
            require(not target.exists() and not Path(str(target)+'.work').exists(),
                    'retired payload published or staged a release asset')
            check_stage()
        if wants(formal_label):
            invoke(formal_label,'formal-bundle',directory,sha(raw),
                   expected_status=1,expected_stderr=failure)
            check_stage()
    if current_asset:
        # Neither an otherwise valid text asset nor a current payload with
        # only the outer version downgraded can cross the extraction boundary.
        old_version=copy.deepcopy(envelope);old_version['format']=1
        unpack_case('retired-envelope-current-payload',old_version,sha(manifest_raw),error='unsupported checked release asset format')
        # Restrict the small control to structural mutations. The bad pin,
        # payload hashes, retired transports and materialization still use
        # the full builtin and original Session library, as does roundtrip.
        syntax,syntax_digest=structural_asset()
        wrong=copy.deepcopy(syntax);wrong['format']=3
        unpack_case('wrong-version',wrong,syntax_digest,error='unsupported checked release asset format')
        missing=copy.deepcopy(syntax);missing['crates']=[]
        unpack_case('missing-crate',missing,syntax_digest,error='release asset crate inventory mismatch')
        duplicate=copy.deepcopy(syntax);duplicate['crates']*=2
        unpack_case('duplicate-crate',duplicate,syntax_digest,error='release asset crate inventory mismatch')
        extra=copy.deepcopy(syntax);extra['crates'].append(dict(syntax['crates'][1],key='a'*128))
        unpack_case('extra-crate',extra,syntax_digest,error='release asset crate inventory mismatch')
        escaping=copy.deepcopy(syntax);escaping['crates'][1]['key']='../escape'
        unpack_case('escaping-key',escaping,syntax_digest,error='invalid release asset crate key')
        unknown=copy.deepcopy(syntax);unknown['extra']=True
        unpack_case('unknown-envelope-field',unknown,syntax_digest,error='checked release asset: unknown field extra')
        mixed=copy.deepcopy(syntax);mixed['crates'][1]['metadata']='legacy text in binary envelope'
        unpack_case('mixed-payload-fields',mixed,syntax_digest,error='release asset crate: unknown field metadata')
        unpack_case('manifest-pin',envelope,'0'*64,error='release asset manifest SHA-256 mismatch',packed=asset)
        for name,text,error in [('base64-padding','Zh==','noncanonical release base64'),('base64-length','Zg=','invalid release base64 length')]:
            malformed=copy.deepcopy(syntax);malformed['crates'][1]['metadata_base64']=text
            unpack_case(name,malformed,syntax_digest,error=error)
        for index,(field,suffix) in enumerate((('metadata_base64','.mlfci'),('object_base64','.mlfco'))):
            name='payload-'+('metadata' if index==0 else 'object')+'-sha'
            poisoned=copy.deepcopy(envelope);changed=bytearray(release_root_pair[index]);changed[-1]^=1
            poisoned['crates'][1][field]=base64.b64encode(changed).decode('ascii')
            require(base64.b64decode(poisoned['crates'][1][field],validate=True)==bytes(changed),'poison stays valid canonical base64 transport')
            require(poisoned['manifest']==envelope['manifest'] and poisoned['crates'][1]['key']==key and poisoned['crates'][0]==envelope['crates'][0],'root payload-only mutation retains manifest/key/builtin pins')
            expected_path=distro/name/'bundle'/'crates'/key/('unit'+suffix)
            unpack_case(name,poisoned,sha(manifest_raw),error='release artifact digest mismatch: '+str(expected_path))
        if wants('distribution-retired-body-sha-priority'):
            # Correct asset grammar, but a stale body pin AND a scalar body.
            # The original digest check must precede transport refusal.
            wrong_digest=copy.deepcopy(envelope)
            wrong_digest['crates'][1]['object_base64']=base64.b64encode(text_release[1]).decode('ascii')
            require(sha(text_release[1])!=key[64:] and not text_release[1].startswith(ref.MAGIC),
                    'priority witness must violate both body identity and binary framing')
            path=distro/'retired-body-sha-priority'/'bundle'/'crates'/key/'unit.mlfco'
            unpack_case('retired-body-sha-priority',wrong_digest,sha(manifest_raw),
                        error='release artifact digest mismatch: '+str(path))
        for label,digest in [('valid',sha(asset.read_bytes())),('invalid','0'*64)]:
            if not wants('distribution-asset-'+label):
                continue
            require(invoke('distribution-asset-'+label,'distribution-asset',asset,digest,label)==b'PASS distribution-asset-pin\n','actual asset SHA validator')
    record['release_closure']={'identities':identities,'binary_keys':binary_keys,'legacy_keys':legacy_keys,
                             'original_session_dependencies':original_dependencies,'production_published_manifest':published_manifest,
                             'scope':'complete canonical builtin plus original Session library; current binary and rejected text independently relocated to their own actual byte keys'}
    record['distribution']=distribution
    record['distribution_physical_inventory']=ref.physical_inventory(distro)

    if selection is None:
        release_branches()
        release_forged()
    elif not selection.startswith('release-materialize-'):
        check_source()
        return
    compiler_digest=sha(fixture.read_bytes());install_cache=distro/'materialized-cache'
    require(not install_cache.exists() and not install_cache.is_symlink(),'materialization starts with an empty cache')
    expected_root=install_cache/'.releases'/compiler_digest/key
    installed_prefixes=[install_cache/'.queries/builtin-prelude'/compiler_digest/'unit',expected_root/'unit']
    receipt_path=install_cache/'.releases/verified'/(sha(manifest_raw)+'-'+compiler_digest+'.json')
    saved_materialized=None
    for phase_name in (('cold',) if selection == 'release-materialize-cold' else ('cold','warm')):
        result=invoke('release-materialize-'+phase_name,'release-materialize',source,sha(manifest_raw),install_cache,compiler_digest)
        require(result==(str(expected_root)+'\n').encode(),'public materialize returns exact ordinary root path')
        actual_pairs=[pair_at(prefix) for prefix in installed_prefixes]
        require(actual_pairs[0]==binary_closure[0],'materialize installs exact canonical builtin into dedicated compiler cache')
        expected_installed_root=dict(original_summary,dependencies=[(builtin_id,str(installed_prefixes[0])+'.mlfci',semantic)])
        require(interface_summary(actual_pairs[1],[actual_pairs[0][0]])==expected_installed_root,'materialized root relocates exact local dependency and remains typed')
        expected_files={str(prefix)+suffix:sha(data) for prefix,pair in zip(installed_prefixes,actual_pairs) for suffix,data in zip(('.mlfci','.mlfco'),pair)}
        saved=json.loads(receipt_path.read_bytes())
        require(saved=={'format':1,'release':sha(manifest_raw),'validator_sha256':compiler_digest,'files':expected_files},
                'public materialization verified receipt binds all four exact installed files and current validator')
        physical={str(p) for p in install_cache.rglob('*') if p.is_file() and p.suffix in ('.mlfci','.mlfco')}
        require(physical==set(expected_files),'exact installed artifact population and canonical builtin destination')
        # Byte equality alone does not prove receiptValid took the warm path:
        # a reconstruction may reproduce those same bytes. Exclude atime only,
        # since successful verification legitimately reads these five files.
        retained_paths=[Path(name) for name in sorted(expected_files)]+[receipt_path]
        retained_stats={}
        for path in retained_paths:
            info=path.lstat()
            require(not path.is_symlink() and path.is_file(),'retained installed artifact/receipt must be regular')
            retained_stats[str(path)]=[info.st_dev,info.st_ino,info.st_size,info.st_mtime_ns,info.st_ctime_ns]
        state={'files':expected_files,'receipt_sha256':sha(receipt_path.read_bytes()),
               'retained_lstat_without_atime':retained_stats}
        if phase_name=='cold':saved_materialized=state
        else:require(state==saved_materialized,'warm receiptValid reuses exact four objects and verified receipt without rewrite')
    check_source()
    record['release_authority_regressions']={'commands':4 if selection is None else 1 if selection.endswith('-cold') else 2,
        'canonical_binary_and_scalar_verified':selection is None,
        'old_and_forged_owners_rejected':selection is None,'noncanonical_current_object_fully_typed_then_rejected':selection is None,
        'cold_warm_materialization':saved_materialized}
    record['distribution_physical_inventory']=ref.physical_inventory(distro)
