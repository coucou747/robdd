#!/usr/bin/env python3
"""Install the verified update only after the preserved campaign has finished."""
import argparse,hashlib,json,os,pathlib,subprocess,sys,tempfile,time,zipfile

def sha(data):return hashlib.sha256(data).hexdigest()
def install(root,artifact,*,campaign='pilot-2026-v2',check=False,build=True):
    root=root.resolve()
    if pathlib.Path(campaign).name!=campaign:raise ValueError('invalid campaign name')
    running=[p.parent.name for p in (root/'data_mcc/runs').glob('*/campaign.json') if json.loads(p.read_text()).get('status')=='running']
    if running:raise RuntimeError('Campagnes encore marquées running : '+', '.join(running)+'. Aucun fichier modifié.')
    state_path=root/'data_mcc/runs'/campaign/'campaign.json'
    if state_path.exists():
        state=json.loads(state_path.read_text())
        if state.get('status')=='running':raise RuntimeError('La campagne '+campaign+' est encore marquée running. Attendre sa fin ; aucun fichier modifié.')
    manifest=json.loads((artifact/'manifest.json').read_text());payload=artifact/'payload.zip'
    if sha(payload.read_bytes())!=manifest['payload_sha256']:raise ValueError('payload digest mismatch')
    changes=[]
    with zipfile.ZipFile(payload) as archive:
        if set(archive.namelist())!=set(manifest['files']):raise ValueError('payload manifest mismatch')
        for name,info in manifest['files'].items():
            relative=pathlib.PurePosixPath(name)
            if relative.is_absolute() or '..' in relative.parts:raise ValueError('unsafe payload path')
            destination=root.joinpath(*relative.parts)
            if not destination.resolve().is_relative_to(root):raise ValueError('destination escapes project: '+name)
            content=archive.read(name)
            if sha(content)!=info['sha256']:raise ValueError('file digest mismatch: '+name)
            actual=sha(destination.read_bytes()) if destination.exists() else None
            if actual==info['sha256']:continue
            if actual!=info['base_sha256']:raise RuntimeError('Le fichier a changé depuis la préparation : '+name+'. Installation annulée sans modification.')
            changes.append((name,destination,content))
    if check:
        print(str(len(changes))+' fichiers prêts à installer ; campagne terminée et empreintes vérifiées.');return
    if changes:
        backup_dir=root/'data_mcc/runs/structural-reductions-install';backup_dir.mkdir(parents=True,exist_ok=True)
        backup=backup_dir/('backup-'+str(time.time_ns())+'.zip')
        with zipfile.ZipFile(backup,'w',zipfile.ZIP_DEFLATED) as archive:
            for name,destination,_ in changes:
                if destination.exists():archive.write(destination,name)
            archive.writestr('install-manifest.json',json.dumps(manifest,indent=2))
        for name,destination,content in changes:
            destination.parent.mkdir(parents=True,exist_ok=True)
            mode=destination.stat().st_mode & 0o777 if destination.exists() else 0o644
            fd,temporary=tempfile.mkstemp(prefix='.structural-reductions-',dir=destination.parent)
            try:
                with os.fdopen(fd,'wb') as stream:stream.write(content)
                os.chmod(temporary,mode);os.replace(temporary,destination)
            finally:
                if os.path.exists(temporary):os.unlink(temporary)
        print('Sources installées. Sauvegarde : '+str(backup),flush=True)
    else:print('Les sources de cette version sont déjà installées.',flush=True)
    if build:
        env=dict(os.environ);local=pathlib.Path('/tmp/mcc-deps/lib')
        if local.exists():env['OCAMLPATH']=str(local)+(os.pathsep+env['OCAMLPATH'] if env.get('OCAMLPATH') else '')
        subprocess.run(['dune','build','-j2','bin/mcc.exe'],cwd=root,env=env,check=True)
        subprocess.run(['dune','runtest','-j2','test_mcc'],cwd=root,env=env,check=True)
        print('Nouvelle version compilée ; tests MCC réussis.')
def main():
    artifact=pathlib.Path(__file__).resolve().parent
    ap=argparse.ArgumentParser();ap.add_argument('--root',type=pathlib.Path,default=artifact.parents[2]);ap.add_argument('--campaign',default='pilot-2026-v2');ap.add_argument('--check',action='store_true');ap.add_argument('--no-build',action='store_true');args=ap.parse_args()
    install(args.root,artifact,campaign=args.campaign,check=args.check,build=not args.no_build)
if __name__=='__main__':
    try:main()
    except (RuntimeError,ValueError,OSError,subprocess.CalledProcessError) as exc:print(str(exc),file=sys.stderr);sys.exit(2)
