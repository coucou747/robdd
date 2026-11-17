#!/usr/bin/env python3
"""Content-addressed MCC acquisition. Only regular files and directories are accepted."""
import argparse, hashlib, json, os, pathlib, shutil, tarfile, tempfile, urllib.request
import xml.etree.ElementTree as ET
ROOT=pathlib.Path('data_mcc')
URL='https://mcc.lip6.fr/{edition}/archives/INPUTS-{edition}.tar.gz'
def sha(path):
    h=hashlib.sha256()
    with open(path,'rb') as f:
        for b in iter(lambda:f.read(1024*1024),b''): h.update(b)
    return h.hexdigest()
def atomic(path, value):
    path.parent.mkdir(parents=True,exist_ok=True)
    temp=path.with_suffix(path.suffix+'.tmp')
    with open(temp,'w') as f: json.dump(value,f,indent=2); f.write('\n')
    os.replace(temp,path)
def extract(archive, target, quota):
    seen=set()
    with tarfile.open(archive,'r:*') as t:
        for m in t:
            p=pathlib.PurePosixPath(m.name)
            if p.is_absolute() or '..' in p.parts or '\\' in m.name: raise ValueError('unsafe archive path: '+m.name)
            if not p.parts: continue
            quota[1]-=1
            if quota[1]<0: raise ValueError('archive member quota exceeded')
            dest=target.joinpath(*p.parts)
            if m.isdir(): dest.mkdir(parents=True,exist_ok=True); continue
            if not m.isfile() or p in seen: raise ValueError('non-regular or duplicate archive member: '+m.name)
            seen.add(p); quota[0]-=m.size
            if min(quota)<0: raise ValueError('extraction quota exceeded')
            dest.parent.mkdir(parents=True,exist_ok=True)
            with t.extractfile(m) as src, open(dest,'xb') as out: shutil.copyfileobj(src,out)
def fetch(edition, limit, files):
    archive=ROOT/'archives'/f'INPUTS-{edition}.tar.gz'; archive.parent.mkdir(parents=True,exist_ok=True)
    if not archive.exists():
        part=archive.with_suffix('.gz.part')
        with urllib.request.urlopen(URL.format(edition=edition),timeout=120) as src, open(part,'wb') as out:
            size=0
            while b:=src.read(1024*1024):
                size+=len(b)
                if size>limit: raise ValueError('download quota exceeded')
                out.write(b)
        os.replace(part,archive)
    if archive.stat().st_size>limit: raise ValueError('archive exceeds size quota')
    digest=sha(archive)
    manifest=ROOT/'sources.json'
    if manifest.exists():
        source=next((s for s in json.loads(manifest.read_text())['sources'] if s['edition']==edition),None)
        if source and source.get('sha256_observed') and source['sha256_observed']!=digest: raise ValueError('archive differs from pinned observed digest')
    receipt=ROOT/'corpus'/str(edition)/'receipt.json'
    if receipt.exists():
        if json.loads(receipt.read_text())['sha256']!=digest: raise ValueError('edition already acquired with a different digest')
        return
    final=receipt.parent
    if final.exists(): raise ValueError('incomplete corpus exists: move it aside explicitly')
    final.parent.mkdir(parents=True,exist_ok=True)
    staging=pathlib.Path(tempfile.mkdtemp(prefix='.extract-',dir=final.parent))
    try:
        quota=[limit,files]; outer=staging/'outer'; outer.mkdir()
        extract(archive,outer,quota)
        instances=staging/'instances'; instances.mkdir()
        nested=sorted(outer.rglob('*.tgz'))
        if not nested: raise ValueError('no instance archives')
        for n in nested:
            dest=instances/n.name[:-4]
            if dest.exists(): raise ValueError('duplicate instance '+dest.name)
            dest.mkdir(); extract(n,dest,quota)
        shutil.rmtree(outer)
        # Flatten just the extraction container, preserving the official member paths.
        for p in instances.iterdir(): p.rename(staging/p.name)
        instances.rmdir()
        atomic(staging/'receipt.json',dict(edition=edition,url=URL.format(edition=edition),sha256=digest,instances=len(nested)))
        staging.rename(final)
    except BaseException:
        shutil.rmtree(staging,ignore_errors=True); raise
def index(edition):
    corpus=ROOT/'corpus'/str(edition); entries=[]
    receipt=json.loads((corpus/'receipt.json').read_text())
    previous_path=ROOT/'catalogue.json'
    previous={e['model']:e for e in json.loads(previous_path.read_text())['instances'] if e['edition']==edition} if previous_path.exists() else {}
    for directory in sorted(p for p in corpus.iterdir() if p.is_dir()):
        models=sorted(directory.rglob('*.pnml'))
        for model in models:
            digest=sha(model);old=previous.get(str(model.relative_to(ROOT)))
            if old and old['sha256']!=digest:raise ValueError('catalogued model changed: '+str(model))
            if old:
                kind=old['kind'];places=old['places'];transitions=old['transitions'];error=old['error']
            else:
                kind='unknown'; places=transitions=0; error=None
                try:
                    for event,elem in ET.iterparse(model,events=('start','end')):
                        tag=elem.tag.rsplit('}',1)[-1]
                        if event=='start':
                            if tag=='net': kind='pt' if elem.get('type','').endswith('/ptnet') else 'colored'
                            places+=tag=='place'; transitions+=tag=='transition'
                        else: elem.clear()
                except ET.ParseError as e: error=str(e)
            entries.append(dict(id=directory.name,edition=edition,family=directory.name.split('-')[0],kind=kind,
                places=places,transitions=transitions,model=str(model.relative_to(ROOT)),bytes=model.stat().st_size,
                sha256=digest,provenance=receipt,
                properties=[dict(path=str(p.relative_to(ROOT)),sha256=sha(p),bytes=p.stat().st_size) for p in sorted(directory.rglob('*.xml'))],error=error))
            if old:
                expected={p['path']:p['sha256'] for p in old['properties']}
                actual={p['path']:p['sha256'] for p in entries[-1]['properties']}
                if expected!=actual:raise ValueError('catalogued properties changed: '+str(directory))
        config=ROOT/'strategies'/str(edition)/(directory.name+'.yaml')
        if not config.exists():
            exams=['StateSpace','ReachabilityDeadlock','OneSafe','StableMarking','QuasiLiveness','Liveness','UpperBounds','ReachabilityCardinality','ReachabilityFireability','CTLCardinality','CTLFireability','LTLCardinality','LTLFireability']
            instance_entries=[e for e in entries if e['id']==directory.name]
            atomic(config,dict(instance=directory.name,exams={exam:dict(state='untested',model_sha256=instance_entries[0]['sha256'] if instance_entries else None,options=None,evidence=[]) for exam in exams}))
    atomic(ROOT/'catalogue.json',dict(format_version=1,edition=edition,instances=entries))
    finalize(edition)
def finalize(edition):
    path=ROOT/'catalogue.json';catalogue=json.loads(path.read_text())
    for entry in catalogue['instances']:
        model=ROOT/entry['model'];directory=model.parent
        entry['metadata']=[dict(path=str(p.relative_to(ROOT)),sha256=sha(p),bytes=p.stat().st_size) for p in sorted(directory.iterdir()) if p.is_file() and p.suffix not in ('.pnml','.xml')]
        config_path=ROOT/'strategies'/str(edition)/(entry['id']+'.yaml')
        try:config=json.loads(config_path.read_text())
        except json.JSONDecodeError:continue  # preserve hand-edited YAML
        by_exam={pathlib.Path(p['path']).stem:p['sha256'] for p in entry['properties']}
        for exam,section in config['exams'].items():
            if section['state']=='untested':
                section['model_sha256']=entry['sha256'];section['properties_sha256']=by_exam.get(exam)
        atomic(config_path,config)
    atomic(path,catalogue)

def main():
    ap=argparse.ArgumentParser();ap.add_argument('command',choices=['fetch','index','list']);ap.add_argument('--edition',type=int,default=2026);ap.add_argument('--max-bytes',type=int,default=60*1024**3);ap.add_argument('--max-files',type=int,default=500000); a=ap.parse_args()
    if a.command=='fetch': fetch(a.edition,a.max_bytes,a.max_files)
    elif a.command=='index': index(a.edition)
    else:
        for e in json.loads((ROOT/'catalogue.json').read_text())['instances']:
            if e['edition']==a.edition: print(e['id'],e['kind'],e['places'],e['transitions'])
if __name__=='__main__':
    try: main()
    except Exception as e: print(json.dumps(dict(status='INVALID_INPUT',message=str(e)))); raise SystemExit(2)
