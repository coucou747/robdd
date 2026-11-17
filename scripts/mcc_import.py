#!/usr/bin/env python3
"""Use official PT counterparts, or pinned unfolding with validated identifier maps."""
import hashlib,json,os,pathlib,shutil,subprocess,sys,xml.etree.ElementTree as ET
class Unsupported(Exception):pass
def tag(n):return n.tag.rsplit('}',1)[-1]
def digest(path):
    h=hashlib.sha256()
    with open(path,'rb') as f:
        for block in iter(lambda:f.read(65536),b''):h.update(block)
    return h.hexdigest()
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

def validate_maps(net, ptnet, tools, *, complete=False):
    maps={}
    for kind,member in [('places','place'),('transitions','transition')]:
        expected=set(declarations(ptnet,member));originals=set(declarations(net,member))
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

def convert(path,properties,exam,out):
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
    lock=json.loads(pathlib.Path('data_mcc/converters.json').read_text())['unfolder'];command=os.environ.get('MCC_UNFOLDER','mcc-unfold')
    resolved=shutil.which(command)
    if not resolved:raise Unsupported('pinned dalzilio/mcc 2.0.0 converter unavailable')
    if not lock.get('binary_sha256') or digest(resolved)!=lock['binary_sha256']:raise Unsupported('unfolder binary digest mismatch')
    model=directory/'model.pnml'
    with open(model,'w') as f:
        proc=subprocess.run([resolved,'pnml','--properties','-i',str(source),'-o','-'],stdout=f,stderr=subprocess.PIPE,text=True)
    if proc.returncode:raise Unsupported('unfolding failed: '+proc.stderr)
    unfolded=ET.parse(model).getroot();ptnet=next(x for x in unfolded if tag(x)=='net')
    tools=[x for x in ptnet.iter() if tag(x)=='toolspecific' and x.get('tool')=='mcc-unfolder']
    if len(tools)!=1:raise Unsupported('unfolder omitted/duplicated traceability')
    maps=validate_maps(net,ptnet,tools[0],complete=generic)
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
    (directory/'mapping.json').write_text(json.dumps(maps,indent=2))
    if os.environ.get('MCC_RUN_DIR'):
        artifact=pathlib.Path(os.environ['MCC_RUN_DIR'])/'unfolding';artifact.mkdir(parents=True,exist_ok=True)
        for p in directory.iterdir():
            if p.is_file() and p.name!='conversion.json':shutil.copy2(p,artifact/p.name)
        (artifact/'command.json').write_text(json.dumps(dict(argv=[resolved,'pnml','--properties','-i',str(source),'-o','-'],source_sha256=digest(source),binary_sha256=digest(resolved)),indent=2))
    return dict(status='SOLVED',model=str(model),properties=str(prop_output) if prop_output else None,generic_exam=exam if generic else None,conversion=dict(kind='dalzilio/mcc',version='2.0.0',binary_sha256=digest(resolved),model_sha256=digest(model),mapping_sha256=digest(directory/'mapping.json'),properties_sha256=digest(prop_output) if prop_output else None,generic_exam=exam if generic else None))
if __name__=='__main__':
    try:print(json.dumps(convert(sys.argv[1],None if sys.argv[2]=='-' else sys.argv[2],sys.argv[3],sys.argv[4])))
    except Unsupported as e:print(json.dumps(dict(status='UNSUPPORTED',message=str(e))));sys.exit(2)
    except Exception as e:print(json.dumps(dict(status='INVALID_INPUT',message=str(e))));sys.exit(2)
