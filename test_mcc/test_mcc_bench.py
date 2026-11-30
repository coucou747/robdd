"""Exercise the service with synthetic cases and a gated worker."""

from contextlib import contextmanager
from http.client import HTTPConnection
import hashlib
import json
import os
from pathlib import Path
from queue import Queue
import subprocess
import sys
from tempfile import TemporaryDirectory
from threading import Event, Thread
import time
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'scripts'))
from mcc_bench import HttpServer, dispatch, notify
from mcc_bench_store import Store
from mcc_bench_worker import Interrupted, collect_solver, run_solver, snapshot_binary, timeout_for
from mcc_sweep import EXAMS


CASES = {(name, 'StateSpace'): {'instance': name, 'exam': 'StateSpace'} for name in 'ABCD'}
SUCCESS = {'outcome': 'success', 'solver': {'status': 'SOLVED'}}


@contextmanager
def running_http(store, wakeup):
    with HttpServer(0, store, CASES, wakeup) as server:
        thread = Thread(target=server.serve_forever)
        thread.start()
        try:
            yield server.server_port
        finally:
            server.shutdown()
            thread.join()


def http(port, method, path, body=None, headers=None):
    connection = HTTPConnection('127.0.0.1', port, timeout=5)
    try:
        if body is not None:
            body = json.dumps(body)
            headers = {'Content-Type': 'application/json', **(headers or {})}
        connection.request(method, path, body, headers or {})
        response = connection.getresponse()
        raw = response.read()
        return response.status, json.loads(raw) if response.headers['Content-Type'] == 'application/json' else raw
    finally:
        connection.close()


class BenchTests(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.state = Path(temporary.name)
        self.db = self.state / 'queue.sqlite3'
        self.store = Store(self.db, CASES.values())

    def wait_result(self, job_id):
        end = time.monotonic() + 5
        while time.monotonic() < end:
            job = self.store.get(job_id)
            if job['state'] == 'finished':
                return job
            time.sleep(0.02)
        self.fail(f'Job {job_id} did not finish')

    def test_http_priority_and_two_slots(self):
        started, stopping, wakeup, alarms = Queue(), Event(), Event(), Event()

        def runner(job, _case, _root, _cpus, _state, _env, stop):
            release = Event()
            started.put((job, release))
            while not release.wait(0.02):
                if stop.is_set():
                    raise Interrupted
            return SUCCESS

        dispatcher = Thread(target=dispatch, args=(
            self.store, CASES, self.state, None, [[0], [1]], {}, stopping, wakeup, alarms, runner))
        dispatcher.start()
        try:
            first, free_first = started.get(timeout=5)
            second, free_second = started.get(timeout=5)
            self.assertEqual({first['instance'], second['instance']}, {'A', 'B'})
            with running_http(self.store, wakeup) as port:
                status, old = http(port, 'POST', '/api/v1/tests', {'instance': 'C', 'exam': 'StateSpace'})
                self.assertEqual(status, 202)
                status, new = http(port, 'POST', '/api/v1/tests', {
                    'instance': 'D', 'exam': 'StateSpace',
                    'options': {'strategy': 'chaining', 'seed-repeated-bounds': True}})
                self.assertEqual(status, 202)
                self.assertEqual(http(port, 'GET', new['url'])[1]['state'], 'queued')
                self.assertEqual(http(port, 'GET', '/')[0], 200)
                status, summary = http(port, 'GET', '/api/v1/summary')
                self.assertEqual(status, 200)
                self.assertEqual(summary['counts']['not-tested'], 4)
                self.assertEqual(summary['queued'], [
                    {'id': new['id'], 'instance': 'D', 'exam': 'StateSpace', 'source': 'api'},
                    {'id': old['id'], 'instance': 'C', 'exam': 'StateSpace', 'source': 'api'},
                ])
                self.assertCountEqual(summary['running'], [
                    {'id': first['id'], 'instance': 'A', 'exam': 'StateSpace', 'source': 'background'},
                    {'id': second['id'], 'instance': 'B', 'exam': 'StateSpace', 'source': 'background'},
                ])
                self.assertEqual(http(port, 'GET', '/api/v1/tests/missing')[0], 404)
                self.assertEqual(http(port, 'POST', '/api/v1/tests', {
                    'instance': 'C', 'exam': 'StateSpace', 'options': {'timeout': 5}})[0], 400)
                self.assertEqual(http(port, 'GET', '/', headers={'Host': 'example.org'})[0], 400)
                self.assertTrue(started.empty())
                free_first.set()
                next_job, free_next = started.get(timeout=5)
                self.assertEqual(next_job['id'], new['id'])
                self.assertEqual(next_job['options'], {
                    'auto-strat': False, 'strategy': 'chaining', 'seed-repeated-bounds': True})
                self.assertEqual(self.store.get(second['id'])['state'], 'running')
                summary = http(port, 'GET', '/api/v1/summary')[1]
                self.assertEqual([job['id'] for job in summary['queued']], [old['id']])
                self.assertCountEqual([(job['id'], job['source']) for job in summary['running']],
                                      [(new['id'], 'api'), (second['id'], 'background')])
                free_second.set()
                last_job, free_last = started.get(timeout=5)
                self.assertEqual(last_job['id'], old['id'])
                free_next.set()
                free_last.set()
                self.wait_result(new['id'])
                self.wait_result(old['id'])
                self.assertEqual(http(port, 'GET', new['url'])[1]['result'], SUCCESS)
                for _ in range(2):
                    job, release = started.get(timeout=5)
                    self.assertEqual(job['source'], 'background')
                    release.set()
                    self.wait_result(job['id'])
                summary = http(port, 'GET', '/api/v1/summary')[1]
                self.assertEqual(summary['counts']['success'], 4)
                self.assertEqual(summary['queued'], [])
                self.assertEqual(summary['running'], [])
        finally:
            stopping.set()
            wakeup.set()
            dispatcher.join(timeout=5)
        self.assertFalse(dispatcher.is_alive())

    def test_restart_retries_failures_and_keeps_latest_coverage(self):
        outcomes = ['timeout', 'memory', 'internal-fail', 'success']
        for instance, outcome in zip('ABCD', outcomes):
            job = self.store.claim()
            self.assertEqual(job['instance'], instance)
            self.store.finish(job, {'outcome': outcome})
        self.assertEqual(self.store.summary()['counts'], dict.fromkeys(outcomes, 1) | {'not-tested': 0})

        started = self.store.claim()
        self.assertEqual(started['instance'], 'A')
        self.store = Store(self.db, CASES.values())
        self.assertEqual(self.store.summary()['queued'], [])
        self.assertEqual(self.store.summary()['running'], [])
        resumed = self.store.claim()
        self.assertEqual(resumed['id'], started['id'])
        self.assertEqual(resumed['attempts'], 2)
        self.store.finish(resumed, SUCCESS)
        requested = self.store.submit('B', 'StateSpace', {'auto-strat': False})
        api_job = self.store.claim()
        self.assertEqual(api_job['id'], requested)
        self.store.finish(api_job, SUCCESS)
        self.assertEqual(self.store.summary()['counts']['success'], 3)
        # The API result updates coverage. The background pass still retries its own failure.
        self.assertEqual(self.store.claim()['instance'], 'B')
        self.assertEqual(self.store.claim()['instance'], 'C')
        self.assertIsNone(self.store.claim())

    def test_notifications_are_retried(self):
        self.store.submit('A', 'StateSpace', {})
        job = self.store.claim()
        self.store.finish(job, SUCCESS)
        stopping, wakeup = Event(), Event()

        def unavailable(*_args, **_kwargs):
            stopping.set()
            raise subprocess.CalledProcessError(1, 'busctl')

        with patch('mcc_bench.subprocess.run', side_effect=unavailable):
            notify(self.store, 'http://127.0.0.1:8765', stopping, wakeup)
        self.assertEqual(len(self.store.pending_notifications()), 1)

        def delivered(command, **_kwargs):
            self.assertIn('Notify', command)
            self.assertIn(job['id'], command[-4])
            stopping.set()

        stopping.clear()
        with patch('mcc_bench.subprocess.run', side_effect=delivered):
            notify(self.store, 'http://127.0.0.1:8765', stopping, wakeup)
        self.assertEqual(self.store.pending_notifications(), [])

    def test_limits_snapshot_and_subprocess(self):
        short = {exam for exam in EXAMS if timeout_for(exam) == 1800}
        self.assertEqual(short, {'ReachabilityDeadlock', 'OneSafe', 'StableMarking', 'QuasiLiveness', 'Liveness'})
        self.assertTrue(all(timeout_for(exam) == 3600 for exam in set(EXAMS) - short))

        source = self.state / 'source'
        source.write_text('#!/bin/sh\nif [ "$2" = hang ]; then while :; do :; done; fi\nprintf "%s" \'{"status":"TIMEOUT"}\'\n')
        source.chmod(0o700)
        binary = self.state / 'frozen'
        build = snapshot_binary(binary, source)
        self.assertEqual(build['md5'], hashlib.md5(source.read_bytes(), usedforsecurity=False).hexdigest())
        self.assertEqual(len(build['git_commit']), 40)
        self.assertTrue(build['build_date_utc'].endswith('+00:00'))
        source.write_text('updated executable')

        # Regular files simulate the cgroup interface while the real wrapper launches the process.
        group = self.state / 'test-group'
        group.mkdir()
        (group / 'memory.events').write_text('oom_kill 0\n')
        (group / 'memory.peak').write_text('1234\n')
        args = (group, [min(os.sched_getaffinity(0))], self.state, self.state, os.environ)
        output, stderr, events, expired, metrics = run_solver(binary, [], *args, 5, Event())
        self.assertFalse(expired)
        self.assertEqual(metrics['cgroup_peak_bytes'], 1234)
        self.assertEqual(collect_solver(output, stderr, metrics['exit_code'], events, expired, {})['status'], 'TIMEOUT')
        output, stderr, events, expired, metrics = run_solver(binary, ['hang'], *args, 0.25, Event())
        self.assertTrue(expired)
        self.assertEqual((group / 'cgroup.kill').read_text(), '1')
        self.assertEqual(collect_solver(output, stderr, metrics['exit_code'], {'oom_kill': '1'}, expired, {})['status'],
                         'OUT_OF_MEMORY')


if __name__ == '__main__':
    unittest.main()
