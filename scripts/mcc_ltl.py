#!/usr/bin/env python3
"""MCC LTL via pinned Spot 2.14.4, explicit Büchi product and accepting SCCs."""
import hashlib,json,os,pathlib,re,subprocess,sys,xml.etree.ElementTree as ET
VERSION='2.14.4'
class Unsupported(Exception): pass
def tag(n): return n.tag.rsplit('}',1)[-1]
def kids(n): return list(n)
def integer(n,state,places):
    name=tag(n)
    if name=='integer-constant': return int(n.text)
    if name=='tokens-count': return sum(state[places[x.text.strip()]] for x in n)
    if name=='integer-sum': return sum(integer(x,state,places) for x in n)
    if name=='integer-difference': return integer(n[0],state,places)-integer(n[1],state,places)
    raise Unsupported('integer expression '+name)
def atomic(n,state,places,enabled):
    name=tag(n)
    if name=='deadlock':return not enabled
    if name=='is-fireable':return any(x.text.strip() in enabled for x in n)
    if name=='integer-le':return integer(n[0],state,places)<=integer(n[1],state,places)
    if name=='true':return True
    if name=='false':return False
    raise Unsupported('LTL atom '+name)
def translate(n,atoms):
    name=tag(n)
    if name=='all-paths': return translate(n[0],atoms)
    if name in ('deadlock','is-fireable','integer-le','true','false'):
        atoms.append(n);return 'p'+str(len(atoms)-1)
    if name=='negation':return '!('+translate(n[0],atoms)+')'
    operators={'conjunction':' & ','disjunction':' | ','implication':' -> ','equivalence':' <-> ','exclusive-disjunction':' xor '}
    if name in operators:return '('+operators[name].join(translate(x,atoms) for x in n)+')'
    if name in ('globally','finally'):return ('G' if name=='globally' else 'F')+'('+translate(n[0],atoms)+')'
    # MCC LTL uses infinite words obtained by stuttering at terminal markings.
    if name=='next':return 'X('+translate(n[0],atoms)+')'
    if name=='until':
        before=next(x for x in n if tag(x)=='before')[0];reach=next(x for x in n if tag(x)=='reach')[0]
        return '('+translate(before,atoms)+' U '+translate(reach,atoms)+')'
    raise Unsupported('LTL operator '+name)
def label_parser(text,aps):
    tokens=re.findall(r'\d+|[tf!&|()]',text.replace(' ',''));pos=0
    if ''.join(tokens)!=text.replace(' ',''):raise Unsupported('HOA label syntax')
    def primary():
        nonlocal pos
        tok=tokens[pos];pos+=1
        if tok=='!':return ('not',primary())
        if tok=='(':
            e=disjunction()
            if tokens[pos]!=')':raise Unsupported('HOA label parenthesis')
            pos+=1;return e
        if tok in ('t','f'):return ('constant',tok=='t')
        return ('ap',aps[int(tok)])
    def conjunction():
        nonlocal pos
        e=primary()
        while pos<len(tokens) and tokens[pos]=='&':pos+=1;e=('and',e,primary())
        return e
    def disjunction():
        nonlocal pos
        e=conjunction()
        while pos<len(tokens) and tokens[pos]=='|':pos+=1;e=('or',e,conjunction())
        return e
    expr=disjunction()
    if pos!=len(tokens):raise Unsupported('HOA trailing label')
    return expr
def eval_label(expr,values):
    op=expr[0]
    if op=='constant':return expr[1]
    if op=='ap':return values[expr[1]]
    if op=='not':return not eval_label(expr[1],values)
    if op=='and':return eval_label(expr[1],values) and eval_label(expr[2],values)
    if op=='or':return eval_label(expr[1],values) or eval_label(expr[2],values)
    raise Unsupported('unknown HOA expression')
def hoa(text):
    aps=[];states=None;start=None;accepting=set();edges={};current=None;body=False;acceptance=False
    for line in text.splitlines():
        if line.startswith('States:'): states=int(line.split(':')[1])
        elif line.startswith('Start:'):
            value=line.split(':',1)[1].strip()
            if not value.isdecimal():raise Unsupported('alternating HOA initial state')
            if start is not None:raise Unsupported('multiple HOA starts')
            start=int(value)
        elif line.startswith('AP:'):aps=re.findall(r'"([^"\\]*)"',line)
        elif line.startswith('Acceptance:'):
            acceptance=line.strip()=='Acceptance: 1 Inf(0)'
        elif line=='--BODY--':body=True
        elif line=='--END--':body=False
        elif body and line.startswith('State:'):
            match=re.fullmatch(r'State: (\d+)(?: "[^"\\]*")?(?: \{(0)\})?',line)
            if not match:raise Unsupported('HOA state syntax')
            current=int(match[1]);edges[current]=[]
            if match[2]:accepting.add(current)
        elif body:
            match=re.fullmatch(r'\[(.*)\] (\d+)',line)
            if not match:raise Unsupported('expected explicit, state-based Buchi edge')
            edges[current].append((label_parser(match[1],aps),int(match[2])))
    if not acceptance or states is None or start is None or set(edges)!=set(range(states)):raise Unsupported('incomplete or unsupported HOA automaton')
    if any(d not in edges for es in edges.values() for _,d in es):raise Unsupported('invalid HOA destination')
    return start,accepting,edges

def accepting_cycle(graph,automaton,values):
    start,accepting,aut=automaton
    # Product pairs refer to automaton states before consuming the marking label.
    initial=(0,start);todo=[initial];seen={initial};edges={}
    while todo:
        s,q=todo.pop();nexts=graph[s] or [s];dest=[]
        for label,target in aut[q]:
            if eval_label(label,values[s]):
                for t in nexts:
                    node=(t,target);dest.append(node)
                    if node not in seen:seen.add(node);todo.append(node)
        edges[(s,q)]=dest
    # Iterative Kosaraju avoids Python recursion limits on long lassos.
    visited=set();order=[];reverse={v:[] for v in seen}
    for v,es in edges.items():
        for w in es:reverse[w].append(v)
    for v in seen:
        if v in visited:continue
        visited.add(v);stack=[(v,iter(edges[v]))]
        while stack:
            u,children=stack[-1]
            try: w=next(children)
            except StopIteration: order.append(u);stack.pop();continue
            if w not in visited: visited.add(w);stack.append((w,iter(edges[w])))
    visited=set()
    for v in reversed(order):
        if v in visited:continue
        component=[];stack=[v];visited.add(v)
        while stack:
            u=stack.pop();component.append(u)
            for w in reverse[u]:
                if w not in visited:visited.add(w);stack.append(w)
        if any(q in accepting for _,q in component) and (len(component)>1 or v in edges[v]):return True
    return False

def solve(data,properties):
    command=os.environ.get('MCC_SPOT','ltl2tgba');lock=json.loads(pathlib.Path('data_mcc/converters.json').read_text())['spot']
    try: version=subprocess.check_output([command,'--version'],text=True).splitlines()[0]
    except (OSError,subprocess.CalledProcessError):raise Unsupported('Spot '+VERSION+' is unavailable')
    if not re.search(r'\b'+re.escape(VERSION)+r'\b',version):raise Unsupported('Spot version mismatch: '+version)
    resolved=pathlib.Path(command) if '/' in command else pathlib.Path(__import__('shutil').which(command))
    digest=hashlib.sha256(resolved.read_bytes()).hexdigest()
    if not lock.get('binary_sha256') or lock['binary_sha256']!=digest:raise Unsupported('Spot binary digest is not pinned or differs')
    for name,expected in lock.get('libraries',{}).items():
        library=resolved.resolve().parent.parent/'lib'/name
        if not library.exists() or hashlib.sha256(library.read_bytes()).hexdigest()!=expected:raise Unsupported('Spot shared-library digest mismatch: '+name)
    states=[[int(n) for n in s] for s in data['states']];places={p:i for i,p in enumerate(data['places'])}
    edges=[[dest for _,dest in es] for es in data['edges']];enabled=[{tr for tr,_ in es} for es in data['edges']]
    verdicts={};max_required=data["variables"]
    for p in ET.parse(properties).getroot():
        id=next(x.text.strip() for x in p if tag(x)=='id');node=next(x for x in p if tag(x)=='formula')[0]
        atoms=[];formula=translate(node,atoms)
        for atom in atoms:
            if tag(atom)=='is-fireable' and any(x.text.strip() not in data['transitions'] for x in atom):raise ValueError('unknown LTL transition')
        # Negation recognizes counterexamples to universal LTL satisfaction.
        proc=subprocess.run([command,'--ba','--state-based-acceptance','-H1','-f','!('+formula+')'],capture_output=True,text=True)
        if proc.returncode:raise Unsupported('Spot conversion failed: '+proc.stderr)
        automaton=hoa(proc.stdout)
        if os.environ.get('MCC_RUN_DIR'):
            folder=pathlib.Path(os.environ['MCC_RUN_DIR'])/'ltl'/hashlib.sha256(id.encode()).hexdigest()[:16];folder.mkdir(parents=True,exist_ok=True)
            (folder/'automaton.hoa').write_text(proc.stdout)
            (folder/'command.json').write_text(json.dumps(dict(property_id=id,argv=[command,'--ba','--state-based-acceptance','-H1','-f','!('+formula+')'],binary_sha256=digest,atoms=[ET.tostring(a,encoding='unicode') for a in atoms]),indent=2))
        required=data['variables']+2*max(1,(len(automaton[2])-1).bit_length())
        max_required=max(max_required,required)
        if required>256:raise Unsupported(f'Buchi product requires {required} variables, maximum 256')
        values=[dict(alive=bool(enabled[i]),**{'p'+str(j):atomic(a,s,places,enabled[i]) for j,a in enumerate(atoms)}) for i,s in enumerate(states)]
        verdicts[id]=not accepting_cycle(edges,automaton,values)
    return dict(status='SOLVED',verdicts=verdicts,required_variables=max_required,converter=dict(version=version,binary_sha256=digest))
if __name__=='__main__':
    try: print(json.dumps(solve(json.loads(pathlib.Path(sys.argv[1]).read_text()),sys.argv[2])))
    except Unsupported as e:print(json.dumps(dict(status='UNSUPPORTED',message=str(e))));sys.exit(2)
    except Exception as e:print(json.dumps(dict(status='INVALID_INPUT',message=str(e))));sys.exit(2)
