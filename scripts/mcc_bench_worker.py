"""Run one MCC test in a delegated cgroup and record its provenance."""

from datetime import datetime, timezone
import hashlib
import json
import logging
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import time

from mcc_data import atomic, sha
from mcc_reference import allows_partial, compare, completed_answers, fingerprint, partial_answers
from mcc_sweep import configure_group, remove_group


PROJECT = Path(__file__).resolve().parents[1]
DATA = PROJECT / 'data_mcc'
BINARY = PROJECT / '_build/default/bin/mcc.exe'

GLOBAL_PROPERTIES = {
    'ReachabilityDeadlock', 'OneSafe', 'StableMarking', 'QuasiLiveness', 'Liveness',
}
STATUS_OUTCOMES = {'SOLVED': 'success', 'TIMEOUT': 'timeout', 'OUT_OF_MEMORY': 'memory'}
LOG = logging.getLogger('mcc-bench')


class BuildUnavailable(Exception):
    """The depot executable cannot currently be collected."""


class Interrupted(Exception):
    """The service stopped before an attempt completed."""


class Preempted(Interrupted):
    """A background attempt yielded to a forced request."""


class Cancellation:
    def __init__(self, stopping):
        from threading import Event
        self.stopping = stopping
        self._preempted = Event()

    def preempt(self):
        self._preempted.set()

    def was_preempted(self):
        return self._preempted.is_set() and not self.stopping.is_set()

    def is_set(self):
        return self.stopping.is_set() or self._preempted.is_set()

    def wait(self, timeout=None):
        deadline = None if timeout is None else time.monotonic() + timeout
        while not self.is_set():
            remaining = 0.1 if deadline is None else min(0.1, max(0, deadline - time.monotonic()))
            if deadline is not None and remaining <= 0:
                break
            self.stopping.wait(remaining)
        return self.is_set()


class IsolationError(RuntimeError):
    """The dispatcher cannot safely reuse a slot."""


def timeout_for(exam):
    return 1800 if exam in GLOBAL_PROPERTIES else 3600


def cpu_slots():
    cores = {}
    for cpu in sorted(os.sched_getaffinity(0)):
        siblings = Path(f'/sys/devices/system/cpu/cpu{cpu}/topology/thread_siblings_list')
        cores.setdefault(siblings.read_text().strip(), cpu)
        if len(cores) == 8:
            selected = list(cores.values())
            return selected[:4], selected[4:]
    raise RuntimeError('mcc-bench requires eight available physical cores')


def delegated_root():
    location = next(line[3:] for line in Path('/proc/self/cgroup').read_text().splitlines()
                    if line.startswith('0::'))
    supervisor = Path('/sys/fs/cgroup') / location.lstrip('/')
    if supervisor.name != 'supervisor':
        raise IsolationError('Start mcc-bench with its delegated systemd unit')
    root = supervisor.parent
    if 'memory' not in (root / 'cgroup.controllers').read_text().split():
        raise IsolationError('The systemd unit has no delegated memory controller')
    (root / 'cgroup.subtree_control').write_text('+memory\n')
    for group in root.glob('trial-*'):
        remove_group(group)
    return root


def snapshot_binary(destination, source=BINARY):
    try:
        executable = source.open('rb')
    except OSError as error:
        raise BuildUnavailable(f'Cannot open {source}: {error.strerror}') from error
    with executable:
        original = os.fstat(executable.fileno())
        if not (original.st_mode & 0o111) or not original.st_size:
            raise BuildUnavailable(f'{source} is not an executable build')
        digest = hashlib.md5(usedforsecurity=False)
        with destination.open('xb') as frozen:
            while chunk := executable.read(1024 * 1024):
                frozen.write(chunk)
                digest.update(chunk)
        current = os.fstat(executable.fileno())
        if (original.st_size, original.st_mtime_ns, original.st_ctime_ns) != (
                current.st_size, current.st_mtime_ns, current.st_ctime_ns):
            raise BuildUnavailable(f'{source} changed during snapshot')
    destination.chmod(0o700)
    revision = subprocess.check_output(
        ['git', 'rev-parse', 'HEAD'], cwd=PROJECT, text=True, timeout=10).strip()
    dirty = subprocess.check_output(
        ['git', '--no-optional-locks', 'status', '--porcelain'], cwd=PROJECT, timeout=10)
    build_date = datetime.fromtimestamp(original.st_mtime, timezone.utc).isoformat()
    return {'md5': digest.hexdigest(), 'build_date_utc': build_date,
            'git_commit': revision, 'git_dirty': bool(dirty.strip())}


def solver_args(case, options):
    # Import here so the cgroup entrypoint can exec without importing the campaign.
    from run_auto_strategy_campaign import model_args

    args = model_args(case, DATA)
    args += ['--workers', '4', '--memory', '16GiB', '--timeout', str(timeout_for(case['exam']))]
    for key, value in options.items():
        args.extend((f'--{key}', str(value).lower() if isinstance(value, bool) else str(value)))
    return args


def collect_solver(output, stderr, returncode, memory_events, deadline_reached, case):
    def interrupted(status, message, value=None):
        try:
            progress = json.loads((output.parent / 'progress.json').read_text())
        except (OSError, ValueError, RecursionError):
            progress = {}
        diagnostics = {}
        if isinstance(progress, dict) and 'table_stats' in progress:
            diagnostics = {key: progress[key] for key in
                           ('table_stats', 'symbolic_rounds', 'decision_nodes') if key in progress}
        result = {**diagnostics, **(value or {}), 'status': status, 'message': message}
        partial = partial_answers(output.parent / 'partial-result.json', case.get('exam'), case)
        if not partial and value is not None:
            partial = completed_answers(value, case.get('exam'), case)
        if not partial:
            result.pop('result', None)
            result.pop('partial', None)
        else:
            result.update(partial)
            compare(result, DATA / 'references.json')
        return result

    if int(memory_events.get('oom_kill', 0)) > 0:
        return interrupted('OUT_OF_MEMORY', 'cgroup OOM kill')
    if deadline_reached:
        return interrupted('TIMEOUT', 'wall time limit reached')
    with stderr.open('rb') as stream:
        stream.seek(max(0, stderr.stat().st_size - 65536))
        tail = stream.read()
    if b'Not enough heap memory' in tail or b'Fatal error: out of memory' in tail:
        return interrupted('OUT_OF_MEMORY', 'solver reported memory exhaustion')
    try:
        value = json.loads(output.read_text())
        if not isinstance(value, dict) or not isinstance(value.get('status'), str):
            raise ValueError('missing solver status')
    except (ValueError, RecursionError) as error:
        return {'status': 'INTERNAL_ERROR', 'message': f'Invalid solver output: {error}'}
    if allows_partial(value):
        return interrupted(value['status'], value.get('message', value['status']), value)
    if value['status'] == 'SOLVED':
        if returncode != 0:
            return {**value, 'solver_status': 'SOLVED', 'status': 'INTERNAL_ERROR',
                    'message': 'solver exited unsuccessfully after emitting its result'}
        if fingerprint(value) != (case['model_sha256'], case['properties_sha256'], case['exam']):
            return {**value, 'solver_status': 'SOLVED', 'status': 'INTERNAL_ERROR',
                    'message': 'solver input fingerprints differ from the catalogue'}
        compare(value, DATA / 'references.json')
    return value


def watch(process, deadline, stopping):
    while True:
        pid, status, usage = os.wait4(process.pid, os.WNOHANG)
        if pid:
            process.returncode = os.waitstatus_to_exitcode(status)
            return usage, False
        if time.monotonic() >= deadline:
            return None, True
        if stopping.is_set():
            if getattr(stopping, 'was_preempted', lambda: False)():
                raise Preempted
            return None, False
        stopping.wait(min(0.1, max(0, deadline - time.monotonic())))


def run_solver(binary, args, group, cpus, folder, scratch, environment, timeout, stopping):
    output, stderr = folder / 'stdout.log', folder / 'stderr.log'
    (folder / 'partial-result.json').unlink(missing_ok=True)
    (folder / 'progress.json').unlink(missing_ok=True)
    command = [sys.executable, '-B', str(Path(__file__).resolve()), str(group),
               ','.join(map(str, cpus)), str(binary), '--child', *args]
    profile_variable = {
        'StateSpace': 'MCC_PROFILE_BFS',
        'Liveness': 'MCC_PROFILE_LTL',
        'LTLCardinality': 'MCC_PROFILE_LTL',
        'LTLFireability': 'MCC_PROFILE_LTL',
    }.get(args[args.index('--exam') + 1] if '--exam' in args else '')
    env = {**environment, 'MCC_RUN_DIR': str(folder), 'MCC_IMPORT_TMP': str(scratch)}
    if profile_variable:
        env[profile_variable] = '1'
    with output.open('wb') as out, stderr.open('wb') as err:
        start = time.monotonic()
        process = subprocess.Popen(command, cwd=PROJECT, env=env, stdin=subprocess.DEVNULL,
                                   stdout=out, stderr=err)
        try:
            usage, deadline_reached = watch(process, start + timeout, stopping)
        finally:
            if process.returncode is None:
                process.kill()
            try:
                # Kill converters and any other descendants, including after normal exit.
                (group / 'cgroup.kill').write_text('1')
            except OSError as error:
                raise IsolationError(f'Cannot kill remaining MCC processes in {group}') from error
            finally:
                process.wait(timeout=5)
        if usage is None and not deadline_reached:
            if getattr(stopping, 'was_preempted', lambda: False)():
                raise Preempted
            raise Interrupted
    events = dict(line.split() for line in (group / 'memory.events').read_text().splitlines())
    metrics = {'elapsed_seconds': round(time.monotonic() - start, 3),
               'cgroup_peak_bytes': int((group / 'memory.peak').read_text()),
               'exit_code': process.returncode}
    if usage:
        metrics.update(cpu_seconds=usage.ru_utime + usage.ru_stime, peak_rss_kib=usage.ru_maxrss)
    return output, stderr, events, deadline_reached, metrics


def run_attempt(job, case, root, cpus, state, environment, stopping):
    folder = state / 'runs' / job['id'] / f"attempt-{job['attempts']:03}"
    folder.mkdir(parents=True, exist_ok=True)
    timeout = timeout_for(job['exam'])
    provenance = {'timeout_seconds': timeout, 'cpus': cpus, 'memory_bytes': 16 * 1024**3,
                  'log_directory': str(folder)}
    LOG.info('starting id=%s attempt=%s source=%s instance=%s exam=%s',
             job['id'], job['attempts'], job['source'], job['instance'], job['exam'])
    try:
        with tempfile.TemporaryDirectory(prefix='trial-', dir=state / 'scratch') as temporary:
            scratch = Path(temporary)
            binary = scratch / 'mcc.exe'
            build = snapshot_binary(binary)
            provenance['build'] = build
            atomic(folder / 'build.json', build)
            LOG.info('build id=%s attempt=%s md5=%s build_date_utc=%s git_commit=%s git_dirty=%s',
                     job['id'], job['attempts'], build['md5'], build['build_date_utc'],
                     build['git_commit'], build['git_dirty'])
            if case is None:
                raise ValueError('Model and examination are no longer available in the catalogue')
            args = solver_args(case, job['options'])
            if stopping.is_set():
                if getattr(stopping, 'was_preempted', lambda: False)():
                    raise Preempted
                raise Interrupted
            group = root / f"trial-{job['id']}"
            try:
                group.mkdir()
            except OSError as error:
                raise IsolationError(f'Cannot create MCC cgroup {group}') from error
            try:
                try:
                    configure_group(group)
                    (group / 'memory.oom.group').write_text('1')
                except OSError as error:
                    raise IsolationError(f'Cannot configure MCC cgroup {group}') from error
                output, stderr, events, expired, metrics = run_solver(
                    binary, args, group, cpus, folder, scratch, environment, timeout, stopping)
                provenance.update(metrics)
                if metrics['exit_code'] == 125:
                    raise IsolationError(f'Could not enter MCC cgroup; see {stderr}')
            finally:
                try:
                    remove_group(group)
                except OSError as error:
                    raise IsolationError(f'Cannot clean up MCC cgroup {group}') from error
            solver = collect_solver(output, stderr, metrics['exit_code'], events, expired, case)
    except Preempted:
        # A yielded background attempt is not a test result. Remove its partial
        # stdout/stderr and progress files so the interruption leaves no log.
        shutil.rmtree(folder, ignore_errors=True)
        raise
    except (BuildUnavailable, Interrupted, IsolationError):
        raise
    except (OSError, ValueError, KeyError, TypeError, subprocess.SubprocessError) as error:
        LOG.exception('test failed id=%s attempt=%s', job['id'], job['attempts'])
        solver = {'status': 'INTERNAL_ERROR', 'message': str(error)}
    result = {**provenance, 'solver': solver,
              'outcome': STATUS_OUTCOMES.get(solver['status'], 'internal-fail')}
    atomic(folder / 'result.json', result)
    return result


if __name__ == '__main__':
    # Join the cgroup before exec. This avoids calling preexec_fn in the threaded service.
    cgroup, cores, binary, *args = sys.argv[1:]
    try:
        Path(cgroup, 'cgroup.procs').write_text(str(os.getpid()))
        os.sched_setaffinity(0, map(int, cores.split(',')))
    except OSError as error:
        print(error, file=sys.stderr)
        sys.exit(125)
    # The frozen binary is outside its installation tree. Resolve helpers in
    # the repository, and keep native unfolding on this exact frozen build.
    os.environ.setdefault('MCC_SCRIPT_DIR', str(PROJECT / 'scripts'))
    os.environ['MCC_NATIVE_WORKER'] = str(Path(binary).resolve())
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)
    os.execv(binary, [binary, *args])
