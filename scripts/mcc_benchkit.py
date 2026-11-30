#!/usr/bin/env python3
import argparse,json,os,pathlib,subprocess,sys

def render(result,exam):
    status=result.get('status')
    if status=='UNSUPPORTED':return ['DO_NOT_COMPETE']
    if status!='SOLVED':return ['CANNOT_COMPUTE']
    values=result['result']
    config=values.get('auto_strategy',{}).get('options',result['config'])
    symbolic=config['strategy']!='explicit' and values.get('implementation')!='initial_marking'
    parallel=symbolic and config['workers']>1 and values.get('implementation')!='table'
    tech=('DECISION_DIAGRAMS' if symbolic else 'EXPLICIT')+' '+('PARALLEL_PROCESSING' if parallel else 'SEQUENTIAL_PROCESSING')
    if exam=='StateSpace':
        return [f'STATE_SPACE STATES {values["states"]} TECHNIQUES {tech}']+[
            f'STATE_SPACE {key} -1 TECHNIQUES {tech}' for key in ['TRANSITIONS','MAX_TOKEN_PER_MARKING','MAX_TOKEN_IN_PLACE']]
    verdicts=values.get('verdicts',{})
    if exam=='ReachabilityDeadlock' and 'deadlock' in verdicts:verdicts={'ReachabilityDeadlock':verdicts['deadlock']}
    return [f'FORMULA {name} {("TRUE" if value else "FALSE") if isinstance(value,bool) else value} TECHNIQUES {tech}' for name,value in verdicts.items()]
def main():
    ap=argparse.ArgumentParser();ap.add_argument('--repository',required=True);a=ap.parse_args()
    directory=pathlib.Path.cwd();exam=os.environ.get('BK_EXAMINATION','StateSpace')
    executable=pathlib.Path(os.environ.get('MCC_EXECUTABLE',str(pathlib.Path(a.repository)/'_build/default/bin/mcc.exe')))
    args=[str(executable),str(directory/'model.pnml'),'--exam',exam,'--timeout',os.environ.get('BK_TIME_CONFINEMENT','30'),'--memory',str(int(os.environ.get('BK_MEMORY_CONFINEMENT','16384')))+'MiB','--workers',os.environ.get('MCC_WORKERS','4')]
    properties=directory/(exam+'.xml')
    if properties.exists():args.extend(['--properties',str(properties)])
    if os.environ.get('MCC_BOUND'):args.extend(['--bound',os.environ['MCC_BOUND']])
    try:
        proc=subprocess.run(args,cwd=a.repository,capture_output=True,text=True);result=json.loads(proc.stdout)
        print('\n'.join(render(result,exam)));print(json.dumps(result),file=sys.stderr)
    except Exception as e:print('CANNOT_COMPUTE');print(str(e),file=sys.stderr)
if __name__=='__main__':main()
