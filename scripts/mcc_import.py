#!/usr/bin/env python3
"""Use official PT counterparts, or pinned unfolding with validated identifier maps."""
import errno,hashlib,json,os,pathlib,shutil,subprocess,sys,time,xml.etree.ElementTree as ET

from mcc_data import atomic
import mcc_shared_memory
class Unsupported(Exception):pass
class UnfoldingLimit(Exception):pass
def tag(n):return n.tag.rsplit('}',1)[-1]
def digest(path):
    h=hashlib.sha256()
    with open(path,'rb') as f:
        for block in iter(lambda:f.read(65536),b''):h.update(block)
    return h.hexdigest()

def tail(path,limit=8192):
    try:
        with open(path,'rb') as f:
            f.seek(0,os.SEEK_END);size=f.tell();f.seek(max(0,size-limit))
            return f.read().decode(errors='replace').strip()
    except OSError:
        return ''

GENERIC_EXAMS=('OneSafe','StableMarking','QuasiLiveness','Liveness')

def declarations(net, member):
    result={}
    for page in net.iter():
        if tag(page)!='page':continue
        for node in page:
            if tag(node)!=member:continue
            id=node.get('id')
            if not id or id in result:raise Unsupported('missing/duplicate '+member+' declaration')
            result[id]=node
    return result

def unfolding_declarations(model):
    """Keep identifier declarations and traceability, discarding arc subtrees."""
    stack = []
    retained = {}
    opaque_depth = None
    for event, node in ET.iterparse(model, events=('start', 'end')):
        if event == 'start':
            stack.append(node)
            if opaque_depth is None and tag(node) == 'toolspecific':
                opaque_depth = len(stack)
            if opaque_depth is None and tag(node) in ('net', 'page'):
                retained[node] = []
            continue

        depth = len(stack)
        if depth == opaque_depth:
            opaque_depth = None
        if node in retained:
            node.extend(retained.pop(node))
        if opaque_depth is None and depth > 1 and stack[-2] in retained:
            parent = stack[-2]
            parent.remove(node)
            kind = tag(node)
            if kind in ('page', 'place', 'transition', 'toolspecific'):
                if kind == 'transition':
                    node[:] = []
                retained[parent].append(node)
            else:
                node.clear()
        stack.pop()
    return node

def validate_maps(net, ptnet, tools, *, complete=False, auxiliary=()):
    maps={}
    for kind,member in [('places','place'),('transitions','transition')]:
        expected=set(declarations(ptnet,member));originals=set(declarations(net,member))
        if member=='place':
            if not set(auxiliary)<=expected:raise Unsupported('unknown auxiliary place')
            expected.difference_update(auxiliary)
        containers=[x for x in tools if tag(x)==kind]
        if len(containers)>1:raise Unsupported('duplicate unfolding map container')
        mapping={};covered=set()
        for node in (containers[0] if containers else []):
            id=node.get('id')
            if tag(node)!=member or id not in originals or id in mapping:raise Unsupported('invalid/ambiguous colored identifier map')
            if any(tag(x)!='name' or not x.text or not x.text.strip() for x in node):raise Unsupported('invalid unfolding map name')
            names=[x.text.strip() for x in node]
            if len(names)!=len(set(names)) or any(n not in expected or n in covered for n in names):raise Unsupported('invalid/ambiguous unfolding identifier map')
            mapping[id]=names;covered.update(names)
        if covered!=expected:raise Unsupported('incomplete unfolding identifier map')
        # A declaration omitted by the converter is not proof of an empty group.
        # Explicit empty groups are meaningful (e.g. no transition bindings).
        if complete and set(mapping)!=originals:raise Unsupported('missing original declarations in unfolding map: '+kind)
        maps[kind]=mapping
    return maps

def generic_property(exam,maps,ptnet):
    """Quantify over original declarations, with sums/disjunctions over bindings."""
    def node(name,*children,text=None):
        result=ET.Element(name);result.extend(children);result.text=text;return result
    def boolean(operator,terms):
        if not terms:return node('true' if operator=='conjunction' else 'false')
        if len(terms)==1:return terms[0]
        middle=len(terms)//2
        return node(operator,boolean(operator,terms[:middle]),boolean(operator,terms[middle:]))
    def constant(value):return node('integer-constant',text=str(value))
    def tokens(names):return node('tokens-count',*(node('place',text=n) for n in names))
    def temporal(quantifier,operator,formula):return node(quantifier,node(operator,formula))
    places=declarations(ptnet,'place')
    def initial(name):
        markings=[x for x in places[name] if tag(x)=='initialMarking']
        if not markings:return 0
        if len(markings)!=1:raise Unsupported('duplicate unfolded initial marking')
        texts=[x for x in markings[0] if tag(x)=='text']
        if len(texts)!=1:raise Unsupported('invalid unfolded initial marking')
        value=int(texts[0].text)
        if value<0:raise Unsupported('negative unfolded initial marking')
        return value
    formulas=[]
    if exam in ('OneSafe','StableMarking'):
        for id,names in sorted(maps['places'].items()):
            if exam=='OneSafe':formula=node('integer-le',tokens(names),constant(1))
            else:
                total=sum(initial(n) for n in names)
                formula=node('conjunction',node('integer-le',tokens(names),constant(total)),node('integer-le',constant(total),tokens(names)))
            formulas.append(temporal('all-paths','globally',formula))
    else:
        for id,names in sorted(maps['transitions'].items()):
            enabled=node('is-fireable',*(node('transition',text=n) for n in names))
            formula=temporal('exists-path','finally',enabled)
            if exam=='Liveness':formula=temporal('all-paths','globally',formula)
            formulas.append(formula)
    operator='disjunction' if exam=='StableMarking' else 'conjunction'
    result=node('property-set',node('property',node('id',text=exam),node('formula',boolean(operator,formulas))))
    result.set('xmlns','http://mcc.lip6.fr/')
    return ET.ElementTree(result)

def save_artifacts(directory, run_dir, provenance):
    artifact=pathlib.Path(run_dir)/'unfolding';artifact.mkdir(parents=True,exist_ok=True)
    for p in directory.iterdir():
        if p.is_file() and p.name!='conversion.json':
            target=artifact/p.name
            try:
                os.link(p,target)
            except OSError as error:
                if error.errno not in (errno.EXDEV,errno.EEXIST):
                    raise
                shutil.copy2(p,target)
    (artifact/'command.json').write_text(json.dumps(provenance,indent=2))

def convert(path,properties,exam,out,native=None):
    started = time.monotonic()
    run_dir = os.environ.get('MCC_RUN_DIR')
    def progress(step):
        if run_dir:
            atomic(pathlib.Path(run_dir) / 'progress.json', dict(
                phase='parse', step=step, elapsed_seconds=time.monotonic()-started))

    source=pathlib.Path(path).resolve();directory=pathlib.Path(out);root=ET.parse(source).getroot()
    net=next(x for x in root if tag(x)=='net')
    if net.get('type')!='http://www.pnml.org/version-2009/grammar/symmetricnet':raise Unsupported('unsupported PNML net type')
    generic=exam in GENERIC_EXAMS
    # An official marker certifies equivalence; guessing filenames alone is insufficient.
    name=source.parent.name
    counterpart=source.parents[2]/name.replace('-COL-','-PT-')/name.replace('-COL-','-PT-')/'model.pnml' if len(source.parents)>2 else None
    marker=source.parent/'equiv_pt'
    certified=False
    catalogue=pathlib.Path('data_mcc/catalogue.json')
    if catalogue.exists() and counterpart and counterpart.exists():
        entries=json.loads(catalogue.read_text())['instances']
        def recorded(file):return next((e for e in entries if (pathlib.Path('data_mcc')/e['model']).resolve()==file),None)
        original=recorded(source);pt=recorded(counterpart)
        certified=bool(original and pt and original['sha256']==digest(source) and pt['sha256']==digest(counterpart) and original['provenance']==pt['provenance'])
    if certified and not generic and not properties and marker.exists() and marker.read_text().strip()=='TRUE' and counterpart and counterpart.exists():
        return dict(status='SOLVED',model=str(counterpart),properties=None,conversion=dict(kind='official-pt',model_sha256=digest(counterpart)))
    if exam in {'LTLCardinality', 'ReachabilityCardinality'} and properties:
        quotient=mcc_shared_memory.quotient(root,properties)
        if quotient is not None:
            progress('colored_quotient')
            processors,ptnet,formulas,mapping=quotient
            model,prop_output=directory/'model.pnml',directory/'properties.xml'
            ptnet.write(model,encoding='utf-8',xml_declaration=True)
            formulas.write(prop_output,encoding='utf-8',xml_declaration=True)
            mapping_path=directory/'mapping.json'
            mapping_path.write_text(json.dumps(mapping,indent=2))
            conversion=dict(kind='shared_memory_quotient',processors=processors,
                            model_sha256=digest(model),properties_sha256=digest(prop_output),
                            mapping_sha256=digest(mapping_path))
            if run_dir:
                progress('colored_artifacts')
                save_artifacts(directory,run_dir,dict(source_sha256=digest(source),conversion=conversion))
            return dict(status='SOLVED',model=str(model),properties=str(prop_output),conversion=conversion)
    model=directory/'model.pnml'
    executable,memory,timeout,*workers=native or ('_build/default/bin/mcc.exe',str(16 * 1024**3),'30')
    file_budget=min(int(memory),shutil.disk_usage(directory).free)
    command=[executable,'--unfold-colored',str(source),str(file_budget),timeout,*workers]
    progress('native_colored_unfolding')
    with open(model,'w') as output:
        proc=subprocess.run(command,stdout=output,stderr=subprocess.PIPE,text=True)
    failures={3:Unsupported,4:UnfoldingLimit,5:TimeoutError}
    if proc.returncode in failures:
        raise failures[proc.returncode](proc.stderr.strip())
    if proc.returncode:
        details=[]
        if proc.stderr.strip():details.append('stderr: '+proc.stderr.strip())
        output_tail=tail(model)
        if output_tail:details.append('stdout tail: '+output_tail)
        raise ValueError('native unfolding failed (exit '+str(proc.returncode)+'): '+
                         ('\n'.join(details) if details else 'no child diagnostic'))
    provenance=dict(kind='native_colored_pnml',binary_sha256=digest(executable))
    progress('colored_mapping')
    unfolded=unfolding_declarations(model);ptnet=next(x for x in unfolded if tag(x)=='net')
    tools=[x for x in ptnet.iter() if tag(x)=='toolspecific' and x.get('tool')=='mcc-unfolder']
    if len(tools)!=1:raise Unsupported('unfolder omitted/duplicated traceability')
    auxiliary=tools[0].find('{*}auxiliary-places')
    factorization=tools[0].find('{*}binding-factorization')
    auxiliary_ids=[] if auxiliary is None else [p.get('id') for p in auxiliary]
    if auxiliary is not None:
        if exam!='UpperBounds' or workers[-1:]!=['factor-reads'] or factorization is None:
            raise Unsupported('unexpected binding factorization')
        if len(set(auxiliary_ids))!=len(auxiliary_ids) or any(
                tag(p)!='place' or not p.get('id') or len(p) for p in auxiliary):
            raise Unsupported('invalid auxiliary place declarations')
        provenance=dict(kind='factored_colored_pnml',binary_sha256=digest(executable),
                        emitted_transitions=int(factorization.get('transitions')),
                        factorized_events=[dict(event=e.get('id'),variables=int(e.get('variables')),
                                                original=int(e.get('original')),emitted=int(e.get('emitted')))
                                           for e in factorization])
    maps=validate_maps(net,ptnet,tools[0],complete=generic or bool(auxiliary_ids),
                       auxiliary=auxiliary_ids)
    del unfolded, tools
    progress('colored_properties')
    prop_output=None
    if generic:
        prop_output=directory/'properties.xml'
        generic_property(exam,maps,ptnet).write(prop_output,encoding='utf-8',xml_declaration=True)
    elif properties:
        tree=ET.parse(properties)
        for node in tree.getroot().iter():
            if tag(node) in ('tokens-count','place-bound','is-fireable'):
                kind='transitions' if tag(node)=='is-fireable' else 'places';member='transition' if kind=='transitions' else 'place';identifiers=[]
                for child in list(node):
                    if tag(child)!=member:raise Unsupported('unexpected property identifier')
                    id=child.text.strip()
                    if id not in maps[kind]:raise Unsupported('no reliable unfolding correspondence for '+id)
                    identifiers.extend(maps[kind][id]);node.remove(child)
                if len(identifiers)!=len(set(identifiers)):raise Unsupported('overlapping property identifier map')
                for id in identifiers:ET.SubElement(node,member).text=id
        prop_output=directory/'properties.xml';tree.write(prop_output,encoding='utf-8',xml_declaration=True)
    del ptnet
    with (directory/'mapping.json').open('w') as output:
        json.dump(maps, output, indent=2)
    if run_dir:
        progress('colored_artifacts')
        save_artifacts(directory,run_dir,dict(argv=command,source_sha256=digest(source),**provenance))
    conversion=dict(**provenance,model_sha256=digest(model),mapping_sha256=digest(directory/'mapping.json'),
                    properties_sha256=digest(prop_output) if prop_output else None,generic_exam=exam if generic else None)
    return dict(status='SOLVED',model=str(model),properties=str(prop_output) if prop_output else None,
                generic_exam=exam if generic else None,conversion=conversion)
if __name__=='__main__':
    try:print(json.dumps(convert(sys.argv[1],None if sys.argv[2]=='-' else sys.argv[2],sys.argv[3],sys.argv[4],sys.argv[5:] or None)))
    except Unsupported as e:print(json.dumps(dict(status='UNSUPPORTED',message=str(e))));sys.exit(2)
    except UnfoldingLimit as e:print(json.dumps(dict(status='OUT_OF_MEMORY',message=str(e))));sys.exit(2)
    except TimeoutError as e:print(json.dumps(dict(status='TIMEOUT',message=str(e))));sys.exit(2)
    except Exception as e:print(json.dumps(dict(status='INVALID_INPUT',message=str(e))));sys.exit(2)
