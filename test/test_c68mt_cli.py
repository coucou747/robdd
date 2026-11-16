"""Public initialization, worker configuration, and bounded CLI regression."""
import os
import subprocess
import sys

binary = sys.argv[1]
common = ['--width', '3', '--height', '2', '--align', '3', '--gravity']
reference = subprocess.run([binary, '--implementation', 'c68', *common],
                           capture_output=True, text=True, check=True, timeout=10).stdout
for workers in (1, 2, 4, 8):
    result = subprocess.run([binary, '--implementation', 'c68mt', '--workers', str(workers),
                             '--segments', '16', *common],
                            capture_output=True, text=True, check=True, timeout=10)
    # Runtime timings differ, while positions and physical node counts agree.
    def stable(text):
        return text.split('Temps par opération ROBDD', 1)[0]
    assert stable(result.stdout) == stable(reference)
command = [binary, '--implementation', 'c68mt', '--workers', '2', '--segments', '16', *common]
for value in ('', '0', '-1', 'invalid', '18446744073709551616Go'):
    result = subprocess.run(command, env={**os.environ, 'ROBDD_C68MT_MEMORY_LIMIT': value},
                            capture_output=True, text=True, timeout=10)
    assert result.returncode and 'Invalid_argument' in result.stderr
result = subprocess.run(command, env={**os.environ, 'ROBDD_C68MT_MEMORY_LIMIT': '1MiB'},
                        capture_output=True, text=True, timeout=10)
assert result.returncode and 'Out of memory' in result.stderr
for workers, segments in (('0', '16'), ('2', '3')):
    result = subprocess.run([binary, '--implementation', 'c68mt', '--workers', workers,
                             '--segments', segments, *common],
                            capture_output=True, text=True, timeout=10)
    assert result.returncode and 'Invalid_argument' in result.stderr
