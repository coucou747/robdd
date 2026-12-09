#!/usr/bin/env python3
"""Serve the MCC 2026 dashboard and dispatch benchmarks from a persistent queue."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import fcntl
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import logging
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from urllib.parse import parse_qs, urlsplit
from uuid import UUID, uuid4

from mcc_bench_store import REPLAY_OUTCOMES, Store
from mcc_bench_worker import (
    BINARY, DATA, LOG, PROJECT, BuildUnavailable, Cancellation, Interrupted, Preempted, cpu_slots,
    delegated_root, run_attempt,
)
from mcc_data import sha
from mcc_reference import Scorecard

sys.path.insert(0, str(PROJECT / 'analysis_mcc'))
from run_auto_strategy_campaign import panel, pinned_converters, read


TESTS_URL = '/api/v1/tests'
REPLAY_URL = f'{TESTS_URL}/replay'
RESTART_URL = '/api/v1/service/restart'
CLEAR_RESTART_URL = '/api/v1/service/clear-and-restart'
PAGE = Path(__file__).with_name('mcc_bench.html')
SPOT_DEFAULT = {'MCC_SPOT': '/tmp/mcc-deps/spot/bin/ltl2tgba'}
DIAGNOSTICS = (
    'MCC_PROFILE_BFS', 'MCC_PROFILE_EVENTS', 'MCC_PROFILE_IMAGE_CACHE',
    'MCC_PROFILE_LTL', 'MCC_PROFILE_LIVE_ROOTS', 'MCC_LTL_ACCEPTING_SINK',
    'MCC_LTL_GUARDED_PRE', 'MCC_C68MT_EARLY_GC', 'MCC_C68MT_OCAML_GC',
    'MCC_C68MT_NATIVE_LIMIT', 'ROBDD_C68MT_METRICS',
)
ENUM_OPTIONS = {
    'colored-engine': 'auto unfold factored-unfold parametric',
    'strategy': 'bfs-frontier bfs-reached chaining delta-worklist block-closure hierarchical-closure explicit',
    'encoding': 'binary one-hot nupn',
    'order': 'transition-interleaved interaction nupn leaf-6 hybrid force bit-interleaved',
    'relation': 'local partitioned global groups-same-write groups groups-fixed-mask',
    'transition-repr': 'auto relation',
    'temporaries': 'auto shared',
    'event-order': 'pnml reverse top support',
    'event-groups': 'size support component nupn overlap',
    'reduction': 'none structural',
}
INT_OPTIONS = {'group', 'batch-limit', 'relation-group-divisor'}
BOOL_OPTIONS = {'auto-strat', 'diagnostics', 'seed-repeated-bounds', 'effect-fusion'}
LABELS = {'success': 'Réussi', 'timeout': 'Temps écoulé',
          'memory': 'Limite mémoire', 'internal-fail': 'Échec interne'}


def submission(payload, cases):
    if not isinstance(payload, dict) or not {'instance', 'exam'} <= payload.keys() <= {
            'instance', 'exam', 'options'}:
        raise ValueError('Expected instance, exam and optional options')
    instance, exam, options = payload['instance'], payload['exam'], payload.get('options', {})
    if not isinstance(instance, str) or not isinstance(exam, str) or (instance, exam) not in cases:
        raise ValueError('Unknown MCC 2026 instance and examination pair')
    if not isinstance(options, dict):
        raise ValueError('options must be an object')
    for key, value in options.items():
        if key in ENUM_OPTIONS:
            valid = isinstance(value, str) and value in ENUM_OPTIONS[key].split()
        elif key in BOOL_OPTIONS:
            valid = type(value) is bool
        elif key in INT_OPTIONS:
            valid = type(value) is int and 0 < value < 2**62
        elif key == 'bound':
            valid = (type(value) is int and value >= 0) or (
                isinstance(value, str) and (value == 'auto' or (value.isascii() and value.isdecimal())))
        else:
            valid = False
        if not valid:
            raise ValueError(f'Unknown option or invalid value for {key}')
    if 'colored-engine' in options and options['colored-engine'] != 'auto' and exam != 'UpperBounds':
        raise ValueError('colored-engine is available for UpperBounds')
    automatic = not (options.keys() & ((ENUM_OPTIONS.keys() - {'colored-engine'}) | INT_OPTIONS))
    return instance, exam, {'auto-strat': automatic, **options}


class HttpServer(ThreadingHTTPServer):
    def __init__(self, port, store, cases, wakeup, preempt_background=None):
        self.store = store
        self.state = Path(store.path).parent
        self.cases = cases
        self.wakeup = wakeup
        self.preempt_background = preempt_background or threading.Event()
        super().__init__(('127.0.0.1', port), Handler)
        self.allowed_hosts = {
            f'127.0.0.1:{self.server_port}', f'localhost:{self.server_port}',
        }


class Handler(BaseHTTPRequestHandler):
    def setup(self):
        self.request.settimeout(5)
        super().setup()

    def log_message(self, message, *args):
        LOG.debug('http %s', message % args)

    def send_body(self, status, body, content_type, location=None):
        self.send_response(status)
        self.send_header('Content-Type', content_type)
        self.send_header('Content-Length', str(len(body)))
        self.send_header('Cache-Control', 'no-store')
        self.send_header('X-Content-Type-Options', 'nosniff')
        if location:
            self.send_header('Location', location)
        self.end_headers()
        self.wfile.write(body)

    def respond(self, status, payload, location=None):
        self.send_body(status, json.dumps(payload).encode(), 'application/json', location)

    def valid_host(self):
        if self.headers.get('Host') in self.server.allowed_hosts:
            return True
        self.respond(400, {'error': 'Expected a local Host header'})
        return False

    def do_GET(self):
        if not self.valid_host():
            return
        path = urlsplit(self.path).path
        if path == TESTS_URL:
            query = parse_qs(urlsplit(self.path).query, keep_blank_values=True)
            allowed = {'state', 'outcome', 'instance', 'exam', 'source', 'limit', 'offset'}
            if set(query) - allowed or any(len(values) != 1 for values in query.values()):
                self.respond(400, {'error': 'Invalid tests query parameters'})
                return
            state = query.get('state', [None])[0]
            outcome = query.get('outcome', [None])[0]
            instance = query.get('instance', [None])[0]
            exam = query.get('exam', [None])[0]
            source = query.get('source', [None])[0]
            if state is not None and state not in {'queued', 'running', 'finished'}:
                self.respond(400, {'error': 'state must be queued, running or finished'})
                return
            if outcome is not None and outcome not in {'success', 'timeout', 'memory', 'internal-fail'}:
                self.respond(400, {'error': 'Invalid outcome'})
                return
            if source is not None and source not in {'api', 'background'}:
                self.respond(400, {'error': 'source must be api or background'})
                return
            try:
                limit = int(query.get('limit', ['50'])[0])
                offset = int(query.get('offset', ['0'])[0])
                if not 1 <= limit <= 100 or offset < 0:
                    raise ValueError
            except ValueError:
                self.respond(400, {'error': 'limit must be 1–100 and offset must be non-negative'})
                return
            self.respond(200, self.server.store.list_jobs(
                state=state, outcome=outcome, instance=instance, exam=exam,
                source=source, limit=limit, offset=offset))
            return
        if path == '/':
            self.send_body(200, PAGE.read_bytes(), 'text/html; charset=utf-8')
            return
        if path == '/api/v1/summary':
            self.respond(200, self.server.store.summary())
            return
        if path == '/api/v1/cases':
            query = parse_qs(urlsplit(self.path).query, keep_blank_values=True)
            allowed = {'outcome', 'limit', 'offset'}
            if set(query) - allowed or any(len(values) != 1 for values in query.values()):
                self.respond(400, {'error': 'Invalid cases query parameters'})
                return
            outcome = query.get('outcome', [None])[0]
            if outcome is not None and outcome not in {
                    'success', 'timeout', 'memory', 'internal-fail', 'not-tested'}:
                self.respond(400, {'error': 'Invalid outcome'})
                return
            try:
                limit = int(query.get('limit', ['100'])[0])
                offset = int(query.get('offset', ['0'])[0])
                if not 1 <= limit <= 100 or offset < 0:
                    raise ValueError
            except ValueError:
                self.respond(400, {'error': 'limit must be 1–100 and offset must be non-negative'})
                return
            self.respond(200, self.server.store.list_cases(
                outcome=outcome, limit=limit, offset=offset))
            return
        if path.startswith(f'{TESTS_URL}/'):
            suffix = path[len(TESTS_URL) + 1:]
            parts = suffix.split('/')
            try:
                job_id = str(UUID(parts[0]))
            except (ValueError, IndexError):
                job_id = None
            if job_id and len(parts) == 3 and parts[1] == 'artifacts':
                name = parts[2]
                allowed_files = {'stdout.log', 'stderr.log', 'result.json', 'build.json',
                                 'bfs-profile.json', 'event-profile.json',
                                 'image-cache-profile.json', 'ltl-profile.json',
                                 'bdd-roots-profile.json', 'progress.json',
                                 'bound-history.json', 'auto-strategy-history.json', 'partial-result.json',
                                 'colored-parametric.json', 'colored-fallback.json',
                                 'colored-upper-witnesses.json'}
                query = parse_qs(urlsplit(self.path).query, keep_blank_values=True)
                if name not in allowed_files or set(query) - {'attempt', 'tail'}:
                    self.respond(400, {'error': 'Invalid artifact request'})
                    return
                try:
                    attempt = int(query.get('attempt', ['1'])[0])
                    tail = int(query.get('tail', ['65536'])[0])
                    if attempt < 1 or not 1 <= tail <= 1048576:
                        raise ValueError
                except ValueError:
                    self.respond(400, {'error': 'attempt must be positive and tail must be 1–1048576'})
                    return
                job = self.server.store.get(job_id)
                if not job:
                    self.respond(404, {'error': 'Not found'})
                    return
                artifact = self.server.state / 'runs' / job_id / f'attempt-{attempt:03}' / name
                try:
                    with artifact.open('rb') as stream:
                        stream.seek(max(0, artifact.stat().st_size - tail))
                        content = stream.read(tail)
                except FileNotFoundError:
                    self.respond(404, {'error': 'Artifact not found'})
                    return
                self.send_body(200, content, 'application/json' if name.endswith('.json') else 'text/plain; charset=utf-8')
                return
            if not job_id:
                self.respond(404, {'error': 'Not found'})
                return
            job = self.server.store.get(job_id)
            if job:
                self.respond(200, job)
                return
        self.respond(404, {'error': 'Not found'})

    def do_POST(self):
        if not self.valid_host():
            return
        path = urlsplit(self.path).path
        if path == RESTART_URL:
            if self.headers.get('Origin') and urlsplit(self.headers['Origin']).netloc not in self.server.allowed_hosts:
                self.respond(403, {'error': 'Expected a local Origin'})
                return
            self.respond(202, {'state': 'restarting'})
            threading.Thread(target=self.restart_service, daemon=True).start()
            return
        if path == CLEAR_RESTART_URL:
            if self.headers.get('Origin') and urlsplit(self.headers['Origin']).netloc not in self.server.allowed_hosts:
                self.respond(403, {'error': 'Expected a local Origin'})
                return
            self.respond(202, {'state': 'clearing-and-restarting'})
            threading.Thread(target=self.clear_and_restart_service,
                             args=(self.server.state,), daemon=True).start()
            return
        if path not in {TESTS_URL, REPLAY_URL}:
            self.respond(404, {'error': 'Not found'})
            return
        if self.headers.get_content_type() != 'application/json':
            self.respond(415, {'error': 'Expected application/json'})
            return
        sizes = self.headers.get_all('Content-Length', [])
        if (self.headers.get('Transfer-Encoding') or len(sizes) != 1
                or not sizes[0].isascii() or not sizes[0].isdecimal() or len(sizes[0]) > 10):
            self.respond(400, {'error': 'Expected a valid Content-Length'})
            return
        size = int(sizes[0])
        if size > 8192:
            self.respond(413, {'error': 'Maximum request size is 8192 bytes'})
            return
        try:
            payload = json.loads(self.rfile.read(size))
            if path == REPLAY_URL:
                if (not isinstance(payload, dict) or payload.keys() != {'outcome'}
                        or payload['outcome'] not in REPLAY_OUTCOMES):
                    raise ValueError('Expected outcome: timeout, memory or internal-fail')
                replay = self.server.store.replay(payload['outcome'])
                if replay['queued']:
                    self.server.wakeup.set()
                self.respond(202, replay)
                return
            instance, exam, options = submission(payload, self.server.cases)
        except (ValueError, RecursionError) as error:
            self.respond(400, {'error': str(error)})
            return
        job_id = self.server.store.submit(instance, exam, options)
        location = f'{TESTS_URL}/{job_id}'
        self.server.preempt_background.set()
        self.server.wakeup.set()
        self.respond(202, {'id': job_id, 'url': location, 'state': 'queued'}, location)

    @staticmethod
    def restart_service():
        time.sleep(0.2)
        subprocess.run(['systemctl', '--user', 'restart', 'mcc-bench.service'], check=False)

    @staticmethod
    def clear_and_restart_service(state):
        time.sleep(0.2)
        # A child process inherits the service cgroup and is killed by
        # KillMode=mixed when it stops mcc-bench. Run the destructive sequence
        # as a transient user unit so it can stop the server, clear state, and
        # start it again safely.
        unit = f'mcc-bench-clear-{uuid4().hex[:12]}'
        launch = subprocess.run([
            'systemd-run', '--user', f'--unit={unit}', '--collect', '--no-block',
            '--property=Type=oneshot', '--', sys.executable,
            str(Path(__file__).resolve()), '--clear-data-and-restart',
            '--state', str(state),
        ], check=False, capture_output=True, text=True)
        if launch.returncode:
            LOG.error('could not start clear-and-restart unit: %s', launch.stderr.strip())


def dispatch(store, cases, state, root, slots, environment, stopping, wakeup, notify_wakeup,
             runner=run_attempt, preempt_background=None):
    preempt_background = preempt_background or threading.Event()
    active = {}
    retry_at = 0
    with ThreadPoolExecutor(max_workers=len(slots)) as pool:
        try:
            while not stopping.is_set():
                wakeup.clear()
                forced_pending = store.has_forced_jobs()
                if preempt_background.is_set():
                    if forced_pending:
                        for job, _, cancellation in active.values():
                            if job['source'] == 'background':
                                cancellation.preempt()
                    else:
                        preempt_background.clear()
                for slot, (job, future, cancellation) in list(active.items()):
                    if not future.done():
                        continue
                    try:
                        result = future.result()
                    except BuildUnavailable as error:
                        store.requeue(job['id'])
                        retry_at = time.monotonic() + 10
                        LOG.warning('%s. Dispatch will retry in 10 s', error)
                    except (Preempted, Interrupted):
                        store.requeue(job['id'], staged=True)
                    else:
                        store.finish(job, result)
                        LOG.info('finished id=%s attempt=%s outcome=%s status=%s',
                                 job['id'], job['attempts'], result['outcome'], result['solver']['status'])
                        if job['source'] == 'api':
                            notify_wakeup.set()
                    del active[slot]
                if time.monotonic() >= retry_at:
                    for slot, cpus in enumerate(slots):
                        if slot in active or stopping.is_set():
                            continue
                        forced_pending = store.has_forced_jobs()
                        job = store.claim(forced_only=forced_pending)
                        if job is None:
                            break
                        case = cases.get((job['instance'], job['exam']))
                        cancellation = Cancellation(stopping)
                        future = pool.submit(runner, job, case, root, cpus, state, environment, cancellation)
                        active[slot] = job, future, cancellation
                        future.add_done_callback(lambda _: wakeup.set())
                wakeup.wait(max(0, retry_at - time.monotonic()) if retry_at > time.monotonic() else 30)
        finally:
            stopping.set()
            # Completions racing a clean stop still belong to this attempt.
            for job, future, _ in active.values():
                try:
                    result = future.result()
                except BuildUnavailable:
                    store.requeue(job['id'])
                except (Preempted, Interrupted):
                    store.requeue(job['id'], staged=True)
                except Exception:
                    LOG.exception('attempt stopped with an error id=%s', job['id'])
                    store.requeue(job['id'], staged=True)
                else:
                    store.finish(job, result)


def notify(store, base_url, stopping, wakeup):
    while not stopping.is_set():
        wakeup.clear()
        for row in store.pending_notifications():
            if stopping.is_set():
                return
            outcome = json.loads(row['result'])['outcome']
            body = (f"{row['instance']} · {row['exam']} · {LABELS[outcome]}\n"
                    f"{base_url}{TESTS_URL}/{row['id']}\nVous pouvez prévenir Codex.")
            try:
                subprocess.run([
                    'busctl', '--user', '--timeout=3s', '--auto-start=no', 'call',
                    'org.freedesktop.Notifications', '/org/freedesktop/Notifications',
                    'org.freedesktop.Notifications', 'Notify', 'susssasa{sv}i',
                    'mcc-bench', '0', '', 'Essai MCC terminé', body, '0', '0', '-1',
                ], capture_output=True, text=True, check=True, timeout=4)
            except (OSError, subprocess.SubprocessError) as error:
                LOG.debug('GNOME notification pending for %s: %s', row['id'], error)
                break
            store.notification_sent(row['id'])
        if not stopping.is_set():
            wakeup.wait(60)


def converter_environment(state, *, prepare=False):
    lock_path = DATA / 'converters.json'
    lock = read(lock_path)
    parent = state / 'converters'
    destination = parent / sha(lock_path)
    spot_path = Path('spot/bin/ltl2tgba')
    env = {key: value for key, value in os.environ.items()
           if key not in (*DIAGNOSTICS, 'MCC_SPOT')}
    # Older installations pinned Spot and the Go unfolder together.
    if not destination.exists():
        for candidate in sorted(parent.glob(f'*/{spot_path}')):
            try:
                pinned_converters(lock, {**env, 'MCC_SPOT': str(candidate)})
            except ValueError:
                continue
            destination = candidate.parents[2]
            break
    if prepare and not destination.exists():
        sources = pinned_converters(lock, os.environ, local_paths=SPOT_DEFAULT)
        parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(prefix='install-', dir=parent) as temporary:
            staging = Path(temporary) / 'runtime'
            spot = Path(sources['MCC_SPOT'])
            (staging / spot_path.parent).mkdir(parents=True)
            library_dir = staging / 'spot/lib'
            library_dir.mkdir()
            shutil.copy2(spot, staging / spot_path)
            for name in lock['spot']['libraries']:
                shutil.copy2(spot.parent.parent / 'lib' / name, library_dir / name)
                (library_dir / name.rsplit('.', 2)[0]).symlink_to(name)
            pinned_converters(lock, {**env, 'MCC_SPOT': str(staging / spot_path)})
            staging.rename(destination)
    frozen_spot = destination / spot_path
    if not frozen_spot.is_file():
        raise ValueError('Missing installed Spot converter. Run scripts/install_mcc_bench.sh')
    env.update(pinned_converters(lock, {**env, 'MCC_SPOT': str(frozen_spot)}))
    spot_lib = str(frozen_spot.parent.parent / 'lib')
    env['LD_LIBRARY_PATH'] = os.pathsep.join(filter(None, (spot_lib, env.get('LD_LIBRARY_PATH'))))
    return env


def serve(state, port):
    with (state / 'service.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        cpus = cpu_slots()
        root = delegated_root()
        environment = converter_environment(state)
        catalogue = read(DATA / 'catalogue.json')
        if catalogue['edition'] != 2026:
            raise ValueError('mcc-bench requires the 2026 MCC catalogue')
        cases = {(case['instance'], case['exam']): case for case in panel(catalogue)}
        store = Store(state / 'queue.sqlite3', cases.values(), Scorecard(cases.values(), DATA))
        shutil.rmtree(state / 'scratch', ignore_errors=True)
        (state / 'scratch').mkdir()
        stopping, wakeup, notify_wakeup = threading.Event(), threading.Event(), threading.Event()
        preempt_background = threading.Event()

        def stop(_signal, _frame):
            stopping.set()
            wakeup.set()
            notify_wakeup.set()

        signal.signal(signal.SIGTERM, stop)
        signal.signal(signal.SIGINT, stop)
        with HttpServer(port, store, cases, wakeup, preempt_background) as server:
            address = f'http://127.0.0.1:{server.server_port}'
            web = threading.Thread(target=server.serve_forever, name='http')
            notifications = threading.Thread(
                target=notify, args=(store, address, stopping, notify_wakeup), name='gnome')
            web.start()
            notifications.start()
            LOG.info('listening at %s for %d MCC 2026 cases with CPU slots %s', address, len(cases), cpus)
            try:
                dispatch(store, cases, state, root, cpus, environment, stopping, wakeup,
                         notify_wakeup, preempt_background=preempt_background)
            finally:
                stop(None, None)
                server.shutdown()
                web.join()
                notifications.join()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    default_state = Path(os.environ.get('XDG_STATE_HOME') or Path.home() / '.local/state') / 'mcc-bench'
    parser.add_argument('--state', type=Path, default=default_state)
    parser.add_argument('--port', type=int, default=8765)
    parser.add_argument('--prepare', action='store_true', help='validate inputs and install pinned converters')
    parser.add_argument('--clear-data-and-restart', action='store_true',
                        help=argparse.SUPPRESS)
    args = parser.parse_args()
    logging.basicConfig(level=logging.INFO, format='%(levelname)s %(message)s')
    state = args.state.resolve()
    state.mkdir(mode=0o700, parents=True, exist_ok=True)
    if args.clear_data_and_restart:
        subprocess.run(['systemctl', '--user', 'stop', 'mcc-bench.service'], check=True)
        for name in ('queue.sqlite3', 'queue.sqlite3-shm', 'queue.sqlite3-wal'):
            (state / name).unlink(missing_ok=True)
        for name in ('runs', 'scratch'):
            shutil.rmtree(state / name, ignore_errors=True)
        subprocess.run(['systemctl', '--user', 'start', 'mcc-bench.service'], check=True)
        return
    if args.prepare:
        cpu_slots()
        if not BINARY.is_file() or not os.access(BINARY, os.X_OK):
            parser.error(f'Build the depot executable first: {BINARY}')
        receipt = DATA / 'corpus/2026/receipt.json'
        if not receipt.is_file():
            parser.error('MCC 2026 corpus is missing')
        environment = converter_environment(state, prepare=True)
        subprocess.run([str(BINARY), '--inspect-config', 'model.pnml'], cwd=PROJECT,
                       env=environment, check=True, stdout=subprocess.DEVNULL, timeout=10)
        subprocess.run([environment['MCC_SPOT'], '--version'], env=environment,
                       check=True, stdout=subprocess.DEVNULL, timeout=10)
    else:
        serve(state, args.port)


if __name__ == '__main__':
    try:
        main()
    except (RuntimeError, OSError, ValueError, subprocess.SubprocessError) as error:
        raise SystemExit(f'mcc-bench: {error}') from error
