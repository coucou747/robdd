#!/usr/bin/env python3
"""Local serial A/B validation of Petri preparation. No campaign/YAML selection."""
import argparse
import collections
import hashlib
import json
import os
import pathlib
import resource
import signal
import statistics
import subprocess
import time

PROJECT=pathlib.Path(__file__).resolve().parents[1]


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def stats(values):
    median=statistics.median(values)
    return dict(n=len(values),median=median,minimum=min(values),maximum=max(values),
                median_absolute_deviation=statistics.median(abs(v-median) for v in values))


def run(executable,arguments,folder,timeout):
    folder.mkdir(parents=True,exist_ok=True)
    def setup():
        os.setsid();resource.setrlimit(resource.RLIMIT_AS,(16*1024**3,16*1024**3))
    started=time.monotonic();timed_out=False
    environment=dict(os.environ);environment.pop('MCC_RUN_DIR',None)
    environment.pop('ROBDD_C68MT_METRICS',None)
    with (folder/'stdout.log').open('w') as out,(folder/'stderr.log').open('w') as err:
        process=subprocess.Popen([str(executable),'--child']+arguments,stdout=out,stderr=err,
                                 env=environment,preexec_fn=setup)
        deadline=started+timeout
        try:
            while True:
                pid,status,usage=os.wait4(process.pid,os.WNOHANG)
                if pid:break
                if time.monotonic()>=deadline:
                    timed_out=True;os.killpg(process.pid,signal.SIGKILL)
                    _,status,usage=os.wait4(process.pid,0);break
                time.sleep(.01)
        except BaseException:
            try:os.killpg(process.pid,signal.SIGKILL)
            except ProcessLookupError:pass
            try:
                _,stopped,_=os.wait4(process.pid,0)
                process.returncode=os.waitstatus_to_exitcode(stopped)
            except ChildProcessError:process.returncode=0
            raise
        process.returncode=os.waitstatus_to_exitcode(status)
    try:value=json.loads((folder/'stdout.log').read_text())
    except ValueError:value={'status':'NO_RESULT'}
    if timed_out:value={'status':'TIMEOUT'}
    value.update(wall_seconds=time.monotonic()-started,cpu_seconds=usage.ru_utime+usage.ru_stime,
                 peak_rss_kib=usage.ru_maxrss,exit_code=process.returncode,executable_sha256=digest(executable))
    (folder/'result.json').write_text(json.dumps(value,indent=2)+'\n')
    return value


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--baseline',type=pathlib.Path,default=pathlib.Path('data_mcc/runs/preparation-opt/baseline-mcc.exe'))
    parser.add_argument('--executable',type=pathlib.Path,default=pathlib.Path('_build/default/bin/mcc.exe'))
    parser.add_argument('--repetitions',type=int,default=3)
    parser.add_argument('--output',type=pathlib.Path,default=pathlib.Path('data_mcc/preparation-optimization.json'))
    parser.add_argument('--run-dir',type=pathlib.Path,default=pathlib.Path('data_mcc/runs/preparation-opt/bench'))
    args=parser.parse_args();os.chdir(PROJECT)
    if args.repetitions<1:parser.error('repetitions must be positive')
    args.run_dir.mkdir(parents=True,exist_ok=True)
    new=args.run_dir/'optimized-mcc.exe';binary=args.executable.read_bytes()
    if new.exists() and new.read_bytes()!=binary:raise ValueError('optimized executable changed; choose a new run directory')
    if not new.exists():new.write_bytes(binary);new.chmod(0o755)
    binaries={'baseline':args.baseline.resolve(),'optimized':new.resolve()}
    entries={e['id']:e for e in json.loads(pathlib.Path('data_mcc/catalogue.json').read_text())['instances']}
    rows=[];summary=[]
    for name in ['Kanban-PT-00005','Diffusion2D-PT-D05N010']:
        model=pathlib.Path('data_mcc')/entries[name]['model']
        if digest(model)!=entries[name]['sha256']:raise ValueError('model digest mismatch')
        expected=None;times=collections.defaultdict(list)
        for repeat in range(args.repetitions):
            roles=['baseline','optimized'] if repeat%2==0 else ['optimized','baseline']
            for role in roles:
                arguments=[str(model),'--workers','4','--memory','16GiB','--timeout','60',
                           '--strategy','bfs-frontier','--relation','global','--transition-repr','relation']
                folder=args.run_dir/name/(str(repeat+1)+'-'+role)
                result=run(binaries[role],arguments,folder,60)
                if result['status']!='SOLVED' or result['exit_code']!=0:raise ValueError((name,role,result))
                signature={k:result['result'][k] for k in ['states','deadlocks','verdicts','variables','state_variables']}
                if expected is None:expected=signature
                if signature!=expected:raise ValueError('baseline/optimized result disagreement')
                times[role].append(result['result']['timings']['prepare'])
                rows.append(dict(instance=name,role=role,repeat=repeat+1,run=str(folder),
                                 result=signature,timings=result['result']['timings'],preparation=result['result'].get('preparation'),
                                 wall_seconds=result['wall_seconds'],cpu_seconds=result['cpu_seconds'],peak_rss_kib=result['peak_rss_kib']))
                print(json.dumps(dict(instance=name,role=role,repeat=repeat+1,prepare_seconds=times[role][-1])),flush=True)
        summary.append(dict(instance=name,baseline_prepare=stats(times['baseline']),optimized_prepare=stats(times['optimized']),
                            preparation_speedup=statistics.median(times['baseline'])/statistics.median(times['optimized']),result=expected))
    report=dict(status='passed',measurement_scope='Local serial A/B, fresh processes, 4 workers, RLIMIT_AS 16GiB. Not cgroup selection evidence.',
                repetitions=args.repetitions,measurement_driver_sha256=digest(pathlib.Path(__file__)),baseline_sha256=digest(binaries['baseline']),optimized_sha256=digest(binaries['optimized']),
                source_archive_sha256=digest(pathlib.Path('data_mcc/runs/preparation-opt/baseline-source.zip')),
                summary=summary,trials=rows)
    args.output.write_text(json.dumps(report,indent=2)+'\n')
    print(json.dumps(dict(report=str(args.output),summary=summary),indent=2))


if __name__=='__main__':main()
