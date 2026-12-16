#!/usr/bin/env python3
"""Static author only: expand the frozen published schema into explicit tests.
Never imported by the runtime runner; no target implementation source is read.
The checked-in result, not a freshly observed implementation, is the oracle.
"""
import json
from pathlib import Path
HERE = Path(__file__).resolve().parent
contract = json.loads((HERE/'artifact_structure_contract.json').read_text())
rows = contract['schema_fields']
alias = {'Modules.Role':'Role','Modules.Entity':'Entity','Modules.FrontendMetadata':'FrontendMetadata'}
def norm(t): return alias.get(t,t)
def constructor(name):
    if name.startswith('Modules.'): return 'M.'+name.split('.')[1]
    if name.startswith('Separate.'): return 'U.'+name.split('.')[1]
    if name in ('CrateInterfaceFields','CrateObjectFields'): return 'A.'+name
    return 'T.'+name

def expr(field, n, expected=False):
    if isinstance(field,str): return ('expect' if expected else 'sample')+norm(field)+' ('+n+')'
    form,*args=field
    if form=='list': return ('expectList' if expected else 'sampleList')+' (\\z -> '+expr(args[0],'z',expected)+') ('+n+')'
    if form=='maybe': return ('expectMaybe' if expected else 'sampleMaybe')+' (\\z -> '+expr(args[0],'z',expected)+') ('+n+')'
    children=[expr(arg,'('+n+') * 5 + '+str(i+1),expected) for i,arg in enumerate(args)]
    if expected: return 'W.VNode '+str(2 if form=='pair' else 3)+' ['+', '.join(children)+']'
    return '('+', '.join(children)+')'

def ctor_expr(row, n, expected):
    typ, tag, ctor, fs=row
    children=[expr(f,'('+n+') * 7 + '+str(i+1),expected) for i,f in enumerate(fs)]
    return ('W.VNode '+str(tag)+' ['+', '.join(children)+']') if expected else '('+constructor(ctor)+' '+ ' '.join('('+c+')' for c in children)+')'

def hs_string(s): return json.dumps(s,ensure_ascii=False)
parts=[]
first={}
for row in rows:
    typ=norm(row[0]); first.setdefault(typ,row)
for typ,row in first.items():
    if typ == 'SourceSyntax':
        # Exercise the new tag inside complete SourceModule payloads, too.
        row = next(row for row in rows if row[2] == 'MlfHaskellV1')
    parts += ['sample'+typ+' n = '+ctor_expr(row,'n',False)+'\n',
              'expect'+typ+' n = '+ctor_expr(row,'n',True)+'\n']
parts.append('\nconstructorTests = sequence [\n')
cases=[]
for index,row in enumerate(rows):
    typ=norm(row[0]); label=row[2]
    cases.append('  checkCase '+hs_string(label)+' A.to'+typ+' A.from'+typ+' '+ctor_expr(row,str(index+1),False)+' ('+ctor_expr(row,str(index+1),True)+')')
for name,code in contract['primitive_codes']:
    cases.append('  checkCase '+hs_string(name)+' A.toPrimitive A.fromPrimitive T.'+name+' (W.VNode 32 [W.VInt '+str(code)+'])')
parts.append(',\n'.join(cases)+'\n  ]\n')
parts.append('\ngraphChecks = [\n')
graph_cases=[]
for index,row in enumerate(rows):
    typ=norm(row[0])
    graph_cases.append('  \\g root -> checkGraph '+hs_string(row[2])+' A.to'+typ+' A.fromGraph'+typ+' g root ('+ctor_expr(row,str(index+1),True)+')')
for name,code in contract['primitive_codes']:
    graph_cases.append('  \\g root -> checkGraph '+hs_string(name)+' A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt '+str(code)+'])')
parts.append(',\n'.join(graph_cases)+'\n  ]\n')
parts.append('\n')
# Only the schema tables are generated. The checked-in driver is the one
# source of truth for handwritten imports and controls; never replace it with
# an incomplete generated harness when it is missing.
fixture = HERE / 'fixtures/item4/ArtifactBinary.hs'
if not fixture.is_file():
    raise SystemExit('restore the checked-in ArtifactBinary.hs driver before authoring schema tables')
original = fixture.read_text()
start = original.index('\nsampleKind n = ') + 1
end = original.index('\ncheckGraph label encode decode graph root expected =', start) + 1
fixture.write_text(original[:start] + ''.join(parts) + original[end:])
