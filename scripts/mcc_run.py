#!/usr/bin/env python3
"""Fresh worker, process-group timeout, atomic logs and resource accounting."""
import argparse, hashlib, json, os, pathlib, resource, signal, subprocess, sys, tempfile, time, uuid
sys.path.insert(0,str(pathlib.Path(__file__).resolve().parent))
from mcc_data import atomic
from mcc_reference import allows_partial, compare, completed_answers, partial_answers

def size(text):
    for suffix,mult in [('GiB',1024**3),('MiB',1024**2),('KiB',1024)]:
        if text.endswith(suffix): return int(text[:-len(suffix)])*mult
    return int(text)

def run(executable,args,run_dir=None,cgroup=None):
    inspect=subprocess.run([executable,'--inspect-config']+args,capture_output=True,text=True)
    try: parsed=json.loads(inspect.stdout)
    except Exception: return dict(status='INTERNAL_ERROR',message='configuration inspection failed',stderr=inspect.stderr)
    if parsed.get('status')!='CONFIG': return parsed
    config=parsed['config'];timeout=float(config['timeout']);memory=size(config['memory'])
    if memory<=0: return dict(status='INVALID_INPUT',message='memory must be positive')
    run_dir=pathlib.Path(run_dir or ('data_mcc/runs/local/'+time.strftime('%Y%m%dT%H%M%S')+'-'+uuid.uuid4().hex[:8]));run_dir.mkdir(parents=True,exist_ok=True)
    checkpoint=run_dir/'partial-result.json'
    checkpoint.unlink(missing_ok=True)
    command=[executable,'--child']+args
    def setup():
        os.setsid()
        if cgroup:
            pathlib.Path(cgroup,'cgroup.procs').write_text(str(os.getpid()))
        else: resource.setrlimit(resource.RLIMIT_AS,(memory,memory))
    start=time.monotonic();timed_out=False
    with (tempfile.TemporaryDirectory(prefix='mcc-work-', dir=run_dir.resolve()) as scratch,
          open(run_dir/'stdout.log','w') as out, open(run_dir/'stderr.log','w') as err):
        env = {**os.environ, "MCC_RUN_DIR": str(run_dir.resolve()), "MCC_IMPORT_TMP": scratch}
        env.pop("MCC_MEMORY_CGROUP", None)
        if cgroup:
            # setup joins the dedicated group before exec exposes this environment.
            env["MCC_MEMORY_CGROUP"] = str(pathlib.Path(cgroup).resolve())
        p=subprocess.Popen(command,stdout=out,stderr=err,preexec_fn=setup,env=env)
        deadline=start+timeout
        while True:
            pid,status,usage=os.wait4(p.pid,os.WNOHANG)
            if pid: break
            if time.monotonic()>=deadline:
                timed_out=True;os.killpg(p.pid,signal.SIGKILL)
                _,status,usage=os.wait4(p.pid,0);break
            time.sleep(min(0.01,max(0,deadline-time.monotonic())))
        p.returncode=os.waitstatus_to_exitcode(status)
    elapsed=time.monotonic()-start
    try: result=json.loads((run_dir/'stdout.log').read_text())
    except Exception: result=dict(status='INTERNAL_ERROR',message='worker exited without a complete JSON result')
    if p.returncode!=0 and result.get('status')=='SOLVED':result=dict(status='INTERNAL_ERROR',message='worker exited unsuccessfully after emitting a result')
    if timed_out: result.update(status='TIMEOUT')
    oom=False
    if cgroup:
        events=dict(line.split() for line in pathlib.Path(cgroup,'memory.events').read_text().splitlines())
        oom=int(events.get('oom_kill',0))>0
    stderr=(run_dir/'stderr.log').read_text(errors='replace')
    if oom or not timed_out and ('Not enough heap memory' in stderr or 'Fatal error: out of memory' in stderr or (not cgroup and 'error while loading shared libraries:' in stderr and 'failed to map segment from shared object' in stderr)): result.update(status='OUT_OF_MEMORY')
    if allows_partial(result):
        partial=partial_answers(checkpoint,config['exam']) or completed_answers(result,config['exam'])
        result.pop('result',None)
        result.pop('partial',None)
        result.update(partial)
    history=run_dir/'bound-history.json'
    if history.exists():
        try: result['bound_history']=json.loads(history.read_text())
        except (ValueError,OSError): result.setdefault('bound_history_error','could not read bound-history.json')
    progress=run_dir/'progress.json'
    if progress.exists():
        try: result['last_progress']=json.loads(progress.read_text())
        except (ValueError,OSError): pass
    try: revision=subprocess.check_output(['git','rev-parse','HEAD'],text=True,stderr=subprocess.DEVNULL).strip();dirty=bool(subprocess.check_output(['git','status','--porcelain'],text=True,stderr=subprocess.DEVNULL))
    except Exception: revision=None;dirty=True
    result.update(command=command,elapsed_seconds=elapsed,peak_rss_kib=usage.ru_maxrss,cpu_seconds=usage.ru_utime+usage.ru_stime,code_revision=revision,code_dirty=dirty,exit_code=p.returncode,isolation='cgroup-v2' if cgroup else 'rlimit-as',run_id=str(run_dir))
    if cgroup: result['cgroup_peak_bytes']=int(pathlib.Path(cgroup,'memory.peak').read_text())
    manifest={}
    for directory in ['colored_pnml','lib_mcc','lib/robdd','scripts']:
        for path in sorted(pathlib.Path(directory).rglob('*')):
            if path.is_file() and not any(part.startswith('.') for part in path.parts) and path.suffix in ['.ml','.mli','.c','.h','.inc','.py','.sh']:
                manifest[str(path)]=hashlib.sha256(path.read_bytes()).hexdigest()
    for name in ['bin/mcc.ml','colored_pnml/dune','lib_mcc/dune','lib/robdd/dune','bin/dune','fourinarow.opam','data_mcc/converters.json']:
        path=pathlib.Path(name)
        if path.exists():manifest[name]=hashlib.sha256(path.read_bytes()).hexdigest()
    result['source_sha256']=hashlib.sha256(json.dumps(manifest,sort_keys=True).encode()).hexdigest()
    atomic(run_dir/'source-manifest.json',manifest)
    compare(result)
    atomic(run_dir/'result.json',result)
    return result

def main():
    ap=argparse.ArgumentParser();ap.add_argument('--executable',required=True);ap.add_argument('--cgroup');ap.add_argument('--run-dir');ap.add_argument('args',nargs=argparse.REMAINDER);a=ap.parse_args()
    args=a.args[1:] if a.args[:1]==['--'] else a.args
    result=run(a.executable,args,run_dir=a.run_dir,cgroup=a.cgroup);print(json.dumps(result,indent=2));return 0 if result['status']=='SOLVED' else 2
if __name__=='__main__':
    try: sys.exit(main())
    except (ValueError,OSError) as e: print(json.dumps(dict(status='INVALID_INPUT',message=str(e))));sys.exit(2)
