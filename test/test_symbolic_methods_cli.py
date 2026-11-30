import json
import subprocess
import sys

binary = sys.argv[1]
for encoding in ('classic', 'bock', 'bock-columns'):
    for width, height, align in ((2,2,2), (3,2,3), (1,3,3), (3,1,3), (1,1,1)):
        reference = None
        mono_calls = {}
        mono_disj = {}
        for columns in (False, True):
            for method in ('rename', 'swap', 'alternating'):
                args = [binary, '--implementation', 'c68mt', '--workers', '4', '--segments', '16',
                        '--encoding', encoding, '--width', str(width), '--height', str(height),
                        '--align', str(align), '--gravity', '--copies', '2', '--canonicalization', 'none',
                        '--symbolic-method', method, '--symbolic-benchmark'] + (['--col-tables'] if columns else [])
                p = subprocess.run(args, capture_output=True, text=True, check=True, timeout=30)
                phases = {r['phase']: r for r in (json.loads(l.split(' ',1)[1])
                          for l in p.stdout.splitlines() if l.startswith('SYMBOLIC_PHASE '))}
                result = json.loads(next(l.split(' ',1)[1] for l in p.stdout.splitlines()
                                         if l.startswith('SYMBOLIC_RESULT ')))
                if reference is None:
                    reference = result
                assert result == reference, (encoding, width, height, method, columns)
                def calls(phase, op):
                    return sum(r['calls'] for r in phases[phase]['primitives'] if r['operation'] == op)
                for phase in ('construction', 'exploration', 'negamax'):
                    assert calls(phase, 'count') == calls(phase, 'count_nodes') == 0
                if method == 'alternating':
                    assert calls('construction', 'swap_adjacent') == 2*(width if columns else 1)
                    for phase in ('exploration', 'negamax'):
                        assert calls(phase, 'swap_adjacent') == calls(phase, 'rename_variables') == 0
                if method == 'rename':
                    for phase in ('exploration', 'negamax'):
                        assert calls(phase, 'AndExistsFlip') > 0 and calls(phase, 'rename_variables') == 0
                projection = 'AndExistsFlip' if method == 'rename' else 'AndExists'
                for phase in ('exploration', 'negamax'):
                    if columns:
                        assert calls(phase, projection) == width*mono_calls[method, phase]
                        # One grouped disjunction for each batch of quantified images.
                        expected_unions = mono_calls[method, phase] if width>1 else 0
                        assert calls(phase, 'disj') == mono_disj[method, phase]+expected_unions
                    else:
                        mono_calls[method, phase] = calls(phase, projection)
                        mono_disj[method, phase] = calls(phase, 'disj')
for extra in (['--implementation', 'c68'], ['--copies', '3'], ['--canonicalization', 'filter']):
    p = subprocess.run([binary, '--implementation', 'c68mt', '--canonicalization', 'none',
                        '--copies', '2', '--symbolic-method', 'swap', *extra], capture_output=True, text=True)
    assert p.returncode == 2
    assert not p.stdout
print('Symbolic CLI: equivalent layers/outcomes, quiet phases, preparation, partition and grouped union call counts passed')
