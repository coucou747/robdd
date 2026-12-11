#!/usr/bin/env python3
"""Compile MCC LTL properties to state-based Büchi automata with pinned Spot."""
import hashlib,json,os,pathlib,re,subprocess,sys,xml.etree.ElementTree as ET
from concurrent.futures import FIRST_COMPLETED, CancelledError, ThreadPoolExecutor, wait
from threading import Lock
VERSION='2.14.4'
class Unsupported(Exception): pass
def tag(n): return n.tag.rsplit('}',1)[-1]
def kids(n): return list(n)
def integer(n):
    name=tag(n)
    if name=='integer-constant':return ('constant',str(int(n.text)))
    if name=='tokens-count':return ('tokens',[x.text.strip() for x in n])
    if name=='integer-sum':return ('sum',[integer(x) for x in n])
    if name=='integer-difference':return ('difference',integer(n[0]),integer(n[1]))
    raise Unsupported('integer expression '+name)

def atomic(n):
    name=tag(n)
    if name in ('true','false','deadlock'):return (name,)
    if name=='is-fireable':return ('fireable',[x.text.strip() for x in n])
    if name=='integer-le':return ('le',integer(n[0]),integer(n[1]))
    raise Unsupported('LTL atom '+name)

def translate(n,atoms):
    name=tag(n)
    if name=='all-paths': return translate(n[0],atoms)
    if name in ('true','false'):
        return '1' if name=='true' else '0'
    if name in ('deadlock','is-fireable','integer-le'):
        predicate=atomic(n)
        for i,previous in enumerate(atoms):
            if atomic(previous)==predicate:
                return 'p'+str(i)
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
    if not acceptance or states is None or start not in edges or set(edges)!=set(range(states)):raise Unsupported('incomplete or unsupported HOA automaton')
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

def compile_properties(properties, emit=None, workers=1, skip=()):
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
    converter=dict(version=version,binary_sha256=digest)
    automata=[];ids=set();queries=[];skip=set(skip)
    for p in ET.parse(properties).getroot():
        id=next(x.text.strip() for x in p if tag(x)=='id');node=next(x for x in p if tag(x)=='formula')[0]
        if id in ids:raise ValueError('duplicate property '+id)
        ids.add(id)
        if id not in skip:
            queries.append((id,node))
    if emit is not None:
        emit(dict(converter=converter))
    workers=max(1,min(workers,len(queries)))
    active=set()
    lock=Lock()
    cancelled=False

    def run_spot(argv):
        if workers==1:
            proc=subprocess.run(argv,capture_output=True,text=True)
            return proc.returncode,proc.stdout,proc.stderr
        with lock:
            if cancelled:
                raise CancelledError()
            proc=subprocess.Popen(argv,stdout=subprocess.PIPE,stderr=subprocess.PIPE,text=True)
            active.add(proc)
        try:
            stdout,stderr=proc.communicate()
            return proc.returncode,stdout,stderr
        except BaseException:
            proc.kill()
            proc.wait()
            raise
        finally:
            with lock:
                active.remove(proc)

    def compile_query(id,node):
        atoms=[];formula=translate(node,atoms)
        # Negation recognizes counterexamples to universal LTL satisfaction.
        argv=[command,'--ba','--state-based-acceptance','-H1','-f','!('+formula+')']
        status,stdout,stderr=run_spot(argv)
        if status:raise Unsupported('Spot conversion failed: '+stderr)
        start,accepting,edges=hoa(stdout)
        if os.environ.get('MCC_RUN_DIR'):
            folder=pathlib.Path(os.environ['MCC_RUN_DIR'])/'ltl'/hashlib.sha256(id.encode()).hexdigest()[:16];folder.mkdir(parents=True,exist_ok=True)
            (folder/'automaton.hoa').write_text(stdout)
            (folder/'command.json').write_text(json.dumps(dict(property_id=id,argv=argv,binary_sha256=digest,atoms=[ET.tostring(a,encoding='unicode') for a in atoms]),indent=2))
        return dict(id=id,atoms=[atomic(a) for a in atoms],start=start,accepting=sorted(accepting),
                    edges=[edges[q] for q in range(len(edges))])

    def deliver(index,automaton):
        if emit is None:
            automata.append((index,automaton))
        else:
            emit(dict(index=index,automaton=automaton))

    if workers==1:
        for index,(id,node) in enumerate(queries):
            deliver(index,compile_query(id,node))
    else:
        pool=ThreadPoolExecutor(max_workers=workers)
        try:
            pending={}
            remaining=iter(enumerate(queries))
            def submit():
                item=next(remaining,None)
                if item is not None:
                    index,(id,node)=item
                    pending[pool.submit(compile_query,id,node)]=index

            for _ in range(workers):
                submit()
            while pending:
                done,_=wait(pending,return_when=FIRST_COMPLETED)
                for future in sorted(done,key=pending.__getitem__):
                    index=pending.pop(future)
                    deliver(index,future.result())
                    submit()
        finally:
            with lock:
                cancelled=True
                for proc in active:
                    proc.kill()
            pool.shutdown(wait=True,cancel_futures=True)
    return dict(status='SOLVED',automata=[value for _,value in sorted(automata)],converter=converter)

if __name__=='__main__':
    stream=sys.argv[2:3]==['--stream']
    def emit(message):
        print(json.dumps(message),flush=True)
    if stream:
        import signal
        def terminate(_signal, _frame):
            raise KeyboardInterrupt
        signal.signal(signal.SIGTERM,terminate)
    try: emit(compile_properties(sys.argv[1],emit if stream else None,
                                 int(sys.argv[3]) if stream and len(sys.argv)>3 else 1,
                                 sys.argv[4:] if stream else ()))
    except Unsupported as e:print(json.dumps(dict(status='UNSUPPORTED',message=str(e))));sys.exit(2)
    except Exception as e:print(json.dumps(dict(status='INVALID_INPUT',message=str(e))));sys.exit(2)
    except KeyboardInterrupt:sys.exit(130)
