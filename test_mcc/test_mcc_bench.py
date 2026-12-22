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
from uuid import uuid4

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'scripts'))
from mcc_bench import HttpServer, archive_campaign, campaign_directory, campaigns, dispatch, notify
from mcc_bench_store import Store
from mcc_bench_worker import Interrupted, collect_solver, run_solver, snapshot_binary, timeout_for
from mcc_reference import Scorecard
from mcc_sweep import EXAMS


CASES = {(name, 'StateSpace'): {'instance': name, 'exam': 'StateSpace'} for name in 'ABCD'}
SUCCESS = {'outcome': 'success', 'solver': {'status': 'SOLVED'}}


@contextmanager
def running_http(store, wakeup, *, state=None):
    with HttpServer(0, store, CASES, wakeup, state=state) as server:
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

    def test_archive_preserves_history_and_resets_active_scores(self):
        case = dict(instance='A', exam='StateSpace', model_sha256='a', properties_sha256=None)
        reference = dict(case, result={'states': '10', 'deadlocks': '3'}, source={})
        (self.state / 'references.json').write_text(json.dumps({'references': [reference]}))
        scorecard = Scorecard([case], self.state)
        original = Store(self.db, [case], scorecard)
        original.submit('A', 'StateSpace', {})
        job = original.claim(forced_only=True)
        artifact = self.state / 'runs' / job['id'] / 'attempt-001' / 'stdout.log'
        artifact.parent.mkdir(parents=True)
        artifact.write_text('old attempt\n')
        (artifact.parent / 'ctl-deadline-journal.jsonl').write_text('{"event":"solver_failure"}\n')
        original.finish(job, {'outcome': 'success', 'solver': {
            'status': 'SOLVED', 'model_sha256': 'a', 'properties_sha256': None,
            'config': {'exam': 'StateSpace'}, 'result': reference['result'],
        }})
        original.submit('A', 'StateSpace', {})
        archive_id = str(uuid4())
        archive_campaign(self.state, archive_id, scorecard)
        active = campaigns(self.state)['active']
        self.assertEqual(active, archive_id)
        store = Store(campaign_directory(self.state, active) / 'queue.sqlite3', [case], scorecard)
        prefix = f'/api/v1/archives/{archive_id}'
        with running_http(store, Event(), state=self.state) as port:
            summary = http(port, 'GET', '/api/v1/summary')[1]
            self.assertEqual(summary['counts']['not-tested'], 1)
            self.assertEqual(summary['score']['verified']['points'], 0)
            self.assertEqual(summary['queued'], [])
            self.assertEqual(http(port, 'GET', '/api/v1/tests')[1]['total'], 0)
            self.assertEqual(http(port, 'GET', f"/api/v1/tests/{job['id']}")[0], 404)
            archives = http(port, 'GET', '/api/v1/archives')[1]['archives']
            self.assertEqual([archive['url'] for archive in archives], [prefix])
            archived = http(port, 'GET', f'{prefix}/summary')[1]
            self.assertEqual(archived, original.summary())
            self.assertGreater(archived['score']['verified']['points'], 0)
            self.assertEqual(http(port, 'GET', f'{prefix}/tests?state=queued')[1]['total'], 1)
            self.assertEqual(http(port, 'GET', f'{prefix}/cases?outcome=success')[1]['total'], 1)
            self.assertEqual(http(port, 'GET', f"{prefix}/tests/{job['id']}")[1], original.get(job['id']))
            self.assertEqual(http(port, 'GET', f"{prefix}/tests/{job['id']}/artifacts/stdout.log?tail=8"),
                             (200, b'attempt\n'))
            self.assertEqual(http(port, 'GET',
                f"{prefix}/tests/{job['id']}/artifacts/ctl-deadline-journal.jsonl?tail=128"),
                (200, b'{"event":"solver_failure"}\n'))
            self.assertEqual(http(port, 'POST', f'{prefix}/tests', {})[0], 404)
        # A second archive preserves both the legacy and the first new campaign.
        current_job = store.submit('A', 'StateSpace', {})
        next_id = str(uuid4())
        archive_campaign(self.state, next_id, scorecard)
        manifest = campaigns(self.state)
        self.assertIsNone(manifest['archives'][archive_id]['directory'])
        self.assertEqual(manifest['archives'][next_id]['directory'], archive_id)
        self.assertIsNotNone(Store(campaign_directory(self.state, archive_id) / 'queue.sqlite3',
                                   read_only=True).get(current_job))

    def record(self, store, instance, outcome, answers=None, *, options=None, seconds=2, memory=4096,
               digest=None, operations=None):
        tests = store.submit(instance, 'StateSpace', options or {'auto-strat': True})
        job = store.claim(forced_only=True)
        self.assertEqual(tests, job['id'])
        solver = {'status': {'success': 'SOLVED', 'timeout': 'TIMEOUT', 'memory': 'OUT_OF_MEMORY',
                             'internal-fail': 'INTERNAL_ERROR'}[outcome],
                  'model_sha256': digest or instance, 'properties_sha256': None,
                  'config': {'exam': 'StateSpace'}}
        if answers is not None:
            solver['result'] = answers
            if outcome in {'timeout', 'memory'}:
                solver['partial'] = True
        if operations is not None:
            solver['table_stats'] = {'operations': operations}
        store.finish(job, {'outcome': outcome, 'solver': solver, 'elapsed_seconds': seconds,
                           'cgroup_peak_bytes': memory})
        return job['id']

    def test_regressions_use_previous_best_and_latest_finished_result(self):
        first = self.record(self.store, 'A', 'success', {'states': '10', 'transitions': '20'})
        failure = self.record(self.store, 'A', 'timeout', {'states': '10'})
        latest = self.record(self.store, 'A', 'memory', {'max_token_in_place': '5'})
        self.store.submit('A', 'StateSpace', {})  # A pending retest must not hide a regression.
        self.record(self.store, 'B', 'success', {'states': '9'})
        self.record(self.store, 'B', 'timeout', digest='different-model')
        self.record(self.store, 'C', 'timeout')
        self.record(self.store, 'C', 'success', {'states': '8'})
        self.record(self.store, 'D', 'timeout')
        with running_http(self.store, Event()) as port:
            status, result = http(port, 'GET', '/api/v1/regressions')
            self.assertEqual(status, 200)
            self.assertEqual(result['total'], 1)
            change = result['regressions'][0]
            self.assertEqual((change['before']['id'], change['after']['id']), (first, latest))
            self.assertIn('success-lost', change['regressions'])
            self.assertIn('answers-lost', change['regressions'])
            self.assertEqual(change['answers']['lost'], [{'path': ['states'], 'value': '10'},
                                                         {'path': ['transitions'], 'value': '20'}])
            history = http(port, 'GET', '/api/v1/regressions?scope=history&limit=1&offset=1')[1]
            self.assertEqual(history['total'], 2)
            self.assertEqual(history['regressions'][0]['after']['id'], failure)
            self.assertEqual(http(port, 'GET', '/api/v1/regressions?instance=B')[1]['total'], 0)
            self.assertEqual(http(port, 'GET', '/api/v1/regressions?scope=invalid')[0], 400)
            self.assertEqual(http(port, 'GET', '/api/v1/regressions?limit=0')[0], 400)
            self.assertEqual(http(port, 'GET', '/api/v1/regressions?campaign=missing')[0], 404)
            self.record(self.store, 'A', 'success', {'states': '10', 'transitions': '20'})
            self.assertEqual(http(port, 'GET', '/api/v1/regressions')[1]['total'], 0)

    def test_compare_two_completed_tests(self):
        first = self.record(self.store, 'A', 'success', {'states': '10', 'transitions': '20'},
                            operations={'and_exists': {'microseconds': 1000000, 'calls': 3}})
        second = self.record(self.store, 'A', 'timeout', {'states': '10'}, seconds=10, memory=8192,
                             options={'strategy': 'explicit'}, operations={'and_exists': {
                                 'microseconds': 3000000, 'active_microseconds': 1000000, 'calls': 5}})
        for job, phases in [(first, 4), (second, 2)]:
            folder = self.state / 'runs' / job / 'attempt-001'
            folder.mkdir(parents=True)
            (folder / 'progress.json').write_text(json.dumps({'completed_phases': phases,
                'phase_auxiliary_history': [{'phase': [0, 1], 'phase_compact_variables': phases}]}))
        route = f'/api/v1/tests/compare?before={first}&after={second}'
        with running_http(self.store, Event()) as port:
            status, result = http(port, 'GET', route)
            self.assertEqual(status, 200)
            self.assertEqual(result['classification'], 'regression')
            self.assertEqual(result['elapsed_seconds']['delta'], 8)
            self.assertEqual(result['cgroup_peak_bytes']['ratio'], 2.)
            self.assertEqual(result['answers']['lost'], [{'path': ['transitions'], 'value': '20'}])
            self.assertEqual(result['options_changed']['strategy']['after'], 'explicit')
            diagnostics = result['diagnostics']
            self.assertEqual(diagnostics['table_operations']['and_exists']['elapsed_seconds']['delta'], 3.)
            self.assertEqual(diagnostics['progress']['completed_phases']['delta'], -2)
            self.assertEqual(diagnostics['phases'][0]['metrics']['phase_compact_variables']['delta'], -2)
            self.assertEqual(http(port, 'GET', '/api/v1/tests/compare')[0], 400)
            self.assertEqual(http(port, 'GET', f'/api/v1/tests/compare?before=bad&after={second}')[0], 400)
            self.assertEqual(http(port, 'GET', f'/api/v1/tests/compare?before={uuid4()}&after={second}')[0], 404)
            pending = self.store.submit('A', 'StateSpace', {})
            self.assertEqual(http(port, 'GET', f'/api/v1/tests/compare?before={first}&after={pending}')[0], 409)

    def test_regression_in_verified_points(self):
        case = dict(instance='A', exam='StateSpace', model_sha256='A', properties_sha256=None)
        reference = dict(case, result={'states': '10', 'transitions': '20'}, source={})
        (self.state / 'references.json').write_text(json.dumps({'references': [reference]}))
        store = Store(self.db, [case], Scorecard([case], self.state))
        before = self.record(store, 'A', 'success', reference['result'])
        after = self.record(store, 'A', 'success', {'states': '9'})
        with running_http(store, Event()) as port:
            change = http(port, 'GET', f'/api/v1/tests/compare?before={before}&after={after}')[1]
            self.assertEqual(change['after']['outcome'], 'internal-fail')
            self.assertIn('verified-points-lost', change['regressions'])
            self.assertIn('reference-disagreement', change['regressions'])
            self.assertEqual(change['score']['verified']['points']['delta'], -16.)
            self.assertEqual(http(port, 'GET', '/api/v1/regressions')[1]['total'], 1)

    def test_regression_summary_covers_all_pages_and_separates_potential_points(self):
        import mcc_bench_compare as comparison
        cases = [dict(instance=name, exam='StateSpace', model_sha256=name, properties_sha256=None)
                 for name in 'AB']
        reference = dict(cases[0], result={'states': '10', 'transitions': '20'}, source={})
        (self.state / 'references.json').write_text(json.dumps({'references': [reference]}))
        store = Store(self.db, cases, Scorecard(cases, self.state))
        self.record(store, 'A', 'success', reference['result'])
        self.record(store, 'A', 'success', {'states': '9'})
        self.record(store, 'B', 'success', {'states': '8'})
        self.record(store, 'B', 'timeout')
        with running_http(store, Event()) as port:
            with patch('mcc_bench.comparison.regressions', wraps=comparison.regressions) as compute:
                first = http(port, 'GET', '/api/v1/regressions?limit=1')[1]
                second = http(port, 'GET', '/api/v1/regressions?limit=1&offset=1')[1]
                self.assertEqual(compute.call_count, 1)
            self.assertEqual(first['total'], 2)
            self.assertEqual(len(first['regressions']), 1)
            self.assertEqual(first['summary'], second['summary'])
            changes = first['regressions'] + second['regressions']
            verified = sum(max(0, -c['score']['verified']['points']['delta']) for c in changes)
            potential = sum(max(0, -c['score']['unverified']['potential_points']['delta']) for c in changes)
            self.assertGreater(verified, 0)
            self.assertGreater(potential, 0)
            self.assertEqual(first['summary'], dict(tests=2, verified_points_lost=verified,
                                                  potential_points_lost=potential, points_lost=verified+potential))
            self.record(store, 'A', 'success', reference['result'])
            recovered = http(port, 'GET', '/api/v1/regressions?limit=1')[1]
            self.assertEqual(recovered['summary']['tests'], 1)
            self.assertEqual(recovered['summary']['verified_points_lost'], 0)
            self.assertEqual(recovered['summary']['potential_points_lost'], potential)
        mixed = {'score': {'verified': {'points': {'delta': -8}},
                           'unverified': {'potential_points': {'delta': 4}}}}
        self.assertEqual(comparison.regression_summary([mixed])['points_lost'], 8)
        self.assertEqual(comparison.regression_summary([])['points_lost'], 0)

    def test_comparison_across_archived_campaigns(self):
        first = self.record(self.store, 'A', 'success', {'states': '10'})
        self.record(self.store, 'B', 'success', {'states': '20'})
        archive = str(uuid4())
        archive_campaign(self.state, archive, None)
        active = Store(campaign_directory(self.state, archive) / 'queue.sqlite3', CASES.values())
        second = self.record(active, 'A', 'timeout')
        self.record(active, 'C', 'success', {'states': '6'})
        with running_http(active, Event(), state=self.state) as port:
            result = http(port, 'GET', '/api/v1/regressions')[1]
            self.assertEqual(result['total'], 1)
            self.assertEqual(result['regressions'][0]['before']['campaign'], archive)
            self.assertEqual(result['regressions'][0]['after']['id'], second)
            self.assertEqual(http(port, 'GET', f'/api/v1/regressions?campaign={archive}')[1]['total'], 0)
            result = http(port, 'GET', f'/api/v1/tests/compare?before={first}&after={second}')[1]
            self.assertEqual(result['before']['url'], f'/api/v1/archives/{archive}/tests/{first}')
            self.assertEqual(result['after']['url'], f'/api/v1/tests/{second}')
            route = f'/api/v1/campaigns/compare?before={archive}&after=active'
            status, result = http(port, 'GET', route)
            self.assertEqual(status, 200)
            self.assertEqual(result['counts']['regression'], 1)
            self.assertEqual(result['counts']['only-before'], 1)
            self.assertEqual(result['counts']['only-after'], 1)
            self.assertEqual(result['campaign_totals']['counts_delta']['success']['delta'], -1)
            result = http(port, 'GET', f'{route}&change=regression')[1]
            self.assertEqual(result['total'], 1)
            self.assertEqual(result['cases'][0]['after']['id'], second)
            self.assertEqual(http(port, 'GET', '/api/v1/campaigns/compare?before=bad&after=active')[0], 404)

    def test_archive_request_reserves_a_single_restart(self):
        route = '/api/v1/service/archive-and-restart'
        with running_http(self.store, Event()) as port, patch(
                'mcc_bench.Handler.schedule_campaign_restart') as schedule:
            self.assertEqual(http(port, 'POST', route, headers={'Origin': 'https://example.org'})[0], 403)
            status, result = http(port, 'POST', route)
            self.assertEqual(status, 202)
            self.assertEqual(result['url'], f"/api/v1/archives/{result['id']}")
            self.assertEqual(http(port, 'POST', route)[0], 409)
            schedule.assert_called_once_with(self.state, result['id'])

    def wait_result(self, job_id):
        end = time.monotonic() + 5
        while time.monotonic() < end:
            job = self.store.get(job_id)
            if job['state'] == 'finished':
                return job
            time.sleep(0.02)
        self.fail(f'Job {job_id} did not finish')

    def test_partial_answers_survive_resource_limit_and_reference_check(self):
        case = {'exam': 'LTLFireability', 'model_sha256': 'model', 'properties_sha256': 'formulas'}
        output, stderr = self.state / 'stdout.log', self.state / 'stderr.log'
        output.write_text('')
        stderr.write_text('')
        refs = dict(references=[dict(case, source={'kind': 'test'},
                                    result={'verdicts': {'first': True, 'later': False}})])
        (self.state / 'references.json').write_text(json.dumps(refs))
        checkpoint = self.state / 'partial-result.json'
        answer = {'model_sha256': 'model', 'properties_sha256': 'formulas',
                  'config': {'exam': 'LTLFireability'}, 'result': {'verdicts': {'first': True}}}
        checkpoint.write_text(json.dumps(answer))
        with patch('mcc_bench_worker.DATA', self.state):
            timeout = collect_solver(output, stderr, -9, {}, True, case)
            self.assertEqual(timeout['status'], 'TIMEOUT')
            self.assertTrue(timeout['partial'])
            self.assertEqual(timeout['result']['verdicts'], {'first': True})
            self.assertEqual(timeout['reference_compared_values'], 1)
            self.assertFalse(timeout['reference_disagreement'])
            self.assertEqual(collect_solver(output, stderr, -9, {'oom_kill': '1'}, False, case)['status'],
                             'OUT_OF_MEMORY')
            answer['result']['verdicts']['first'] = False
            checkpoint.write_text(json.dumps(answer))
            incorrect = collect_solver(output, stderr, -9, {}, True, case)
            self.assertEqual((incorrect['status'], incorrect['solver_status']),
                             ('INTERNAL_ERROR', 'TIMEOUT'))
            output.write_text(json.dumps({'status': 'SOLVED', **answer}))
            incorrect = collect_solver(output, stderr, 0, {}, False, case)
            self.assertEqual((incorrect['status'], incorrect['solver_status']),
                             ('INTERNAL_ERROR', 'SOLVED'))
            answer['model_sha256'] = 'another model'
            checkpoint.write_text(json.dumps(answer))
            self.assertNotIn('result', collect_solver(output, stderr, -9, {}, True, case))

    def test_table_diagnostics_survive_resource_limit(self):
        output, stderr = self.state / 'stdout.log', self.state / 'stderr.log'
        output.write_text('')
        stderr.write_text('')
        stats = {'operations': {'and_exists_flip': {'max_memo_entries': 500000}}}
        progress = {'symbolic_rounds': 2, 'table_stats': stats}
        (self.state / 'progress.json').write_text(json.dumps(progress))
        result = collect_solver(output, stderr, -9, {'oom_kill': '1'}, False, {})
        self.assertEqual(result['table_stats'], stats)
        self.assertEqual(result['symbolic_rounds'], 2)
        self.assertNotIn('result', result)
        output.write_text(json.dumps({'status': 'OUT_OF_MEMORY', 'symbolic_rounds': 3}))
        result = collect_solver(output, stderr, 2, {}, False, {})
        self.assertEqual(result['table_stats'], stats)
        self.assertEqual(result['symbolic_rounds'], 3)

    def test_partial_upper_bounds_survive_variable_limit(self):
        case = dict(instance='A', exam='UpperBounds', model_sha256='model',
                    properties_sha256='formulas', properties='bounds.xml')
        (self.state / 'bounds.xml').write_text(
            '<property-set><property><id>proved</id></property>'
            '<property><id>open</id></property></property-set>')
        refs = dict(references=[dict(case, source={},
                                    result={'verdicts': {'proved': '2', 'open': '3'}})])
        (self.state / 'references.json').write_text(json.dumps(refs))
        checkpoint = self.state / 'partial-result.json'
        answers = dict(model_sha256='model', properties_sha256='formulas',
                       config={'exam': 'UpperBounds'}, result={'verdicts': {'proved': '2'}})
        checkpoint.write_text(json.dumps(answers))
        output, stderr = self.state / 'stdout.log', self.state / 'stderr.log'
        stderr.write_text('')
        with patch('mcc_bench_worker.DATA', self.state):
            output.write_text(json.dumps({'status': 'UNSUPPORTED', 'variable_limit': True}))
            result = collect_solver(output, stderr, 2, {}, False, case)
            self.assertEqual(result['status'], 'UNSUPPORTED')
            self.assertTrue(result['partial'])
            self.assertEqual(result['result']['verdicts'], {'proved': '2'})
            self.assertEqual(result['reference_compared_values'], 1)
            score, _ = Scorecard([case], self.state).score('A', 'UpperBounds', result)
            self.assertEqual((score['correct'], score['missed']), (1, 1))
            output.write_text(json.dumps({'status': 'UNSUPPORTED'}))
            self.assertNotIn('result', collect_solver(output, stderr, 2, {}, False, case))

    def test_provisional_score_counts_latest_verified_answers(self):
        state_case = dict(instance='A', exam='StateSpace', model_sha256='a', properties_sha256=None)
        ltl_case = dict(instance='B', exam='LTLFireability', model_sha256='b',
                        properties_sha256='formulas', properties='ltl.xml')
        global_case = dict(instance='C', exam='OneSafe', model_sha256='c', properties_sha256=None)
        (self.state / 'ltl.xml').write_text(
            '<property-set><property><id>yes</id></property><property><id>no</id></property></property-set>')
        refs = [
            dict(state_case, result={'states': '10', 'deadlocks': '3'}, source={}),
            dict(ltl_case, result={'verdicts': {'yes': True, 'no': False}}, source={}),
        ]
        (self.state / 'references.json').write_text(json.dumps({'references': refs}))
        cases = [state_case, ltl_case, global_case]
        store = Store(self.state / 'score.sqlite3', cases, Scorecard(cases, self.state))

        def finish(case, status, result, **extras):
            store.submit(case['instance'], case['exam'], {})
            job = store.claim(forced_only=True)
            solver = {'status': status, 'config': {'exam': case['exam']},
                      'model_sha256': case['model_sha256'], 'properties_sha256': case['properties_sha256'],
                      'result': result, **extras}
            store.finish(job, {'solver': solver, 'outcome': 'success' if status == 'SOLVED' else 'timeout'})

        finish(state_case, 'SOLVED', {'states': '10', 'deadlocks': '3'})
        finish(ltl_case, 'TIMEOUT', {'verdicts': {'yes': True}}, partial=True)
        with running_http(store, Event()) as port:
            score = http(port, 'GET', '/api/v1/summary')[1]['score']
        self.assertEqual({key: score[key] for key in ('verified', 'unverified')}, {
            'verified': {'correct': 2, 'missed': 1, 'points': 12., 'possible': 20.},
            'unverified': {'computed': 0, 'missed': 3, 'potential_points': 0., 'possible': 12.},
        })
        self.assertEqual(score['categories']['StateSpace']['tested'], 1)
        self.assertEqual(score['categories']['LTL']['tested'], 1)
        finish(state_case, 'INTERNAL_ERROR', {'states': '9', 'deadlocks': '3'},
               reference_disagreement=True, solver_status='SOLVED')
        finish(global_case, 'SOLVED', {'verdicts': {'OneSafe': True}})
        score = store.summary()['score']
        self.assertEqual({key: score[key] for key in ('verified', 'unverified')}, {
            'verified': {'correct': 1, 'missed': 2, 'points': 0., 'possible': 20.},
            'unverified': {'computed': 1, 'missed': 3, 'potential_points': 3.2, 'possible': 15.2},
        })
        self.assertEqual(score['categories']['GlobalProperties']['tested'], 1)

    def test_background_prioritizes_references_each_pass(self):
        cases = [dict(CASES[key], model_sha256=key[0]) for key in CASES]
        store = Store(self.db, cases)
        queued = store.claim()
        self.assertEqual(queued['instance'], 'A')
        # A previously queued job must also follow the new ordering after migration.
        with store.connect() as db:
            db.execute('ALTER TABLE cases DROP COLUMN has_reference')
        refs = [dict(cases[2], result={'states': '10'}, source={}),
                dict(cases[1], model_sha256='different', result={'states': '10'}, source={}),
                dict(cases[3], result={'deadlocks': '3'}, source={})]
        (self.state / 'references.json').write_text(json.dumps({'references': refs}))
        store = Store(self.db, cases, Scorecard(cases, self.state))
        request = store.submit('B', 'StateSpace', {})
        self.assertEqual(store.claim()['id'], request)
        for instance in 'CABDCA':
            job = store.claim()
            self.assertEqual((job['instance'], job['source']), (instance, 'background'))
            if instance == 'A' and job['attempts'] == 2:
                self.assertEqual(job['id'], queued['id'])
            store.finish(job, {'outcome': 'timeout'})

    def test_new_reference_invalidates_a_historical_success(self):
        case = dict(instance='A', exam='StateSpace', model_sha256='a', properties_sha256=None)
        store = Store(self.state / 'historic.sqlite3', [case])
        job = store.claim()
        store.finish(job, {'outcome': 'success', 'solver': {
            'status': 'SOLVED', 'model_sha256': 'a', 'properties_sha256': None,
            'config': {'exam': 'StateSpace'}, 'result': {'states': '9'}}})
        refs = [dict(case, result={'states': '10'}, source={'kind': 'test'})]
        (self.state / 'references.json').write_text(json.dumps({'references': refs}))
        reopened = Store(store.path, [case], Scorecard([case], self.state))
        self.assertEqual(reopened.summary()['counts']['internal-fail'], 1)
        self.assertEqual(reopened.summary()['score']['verified'],
                         {'correct': 0, 'missed': 1, 'points': -8., 'possible': 4.})
        self.assertEqual(reopened.get(job['id'])['result']['solver']['status'], 'INTERNAL_ERROR')
        self.assertEqual(reopened.claim()['instance'], 'A')

    def test_replay_by_latest_outcome_skips_active_cases(self):
        for outcome in ('timeout', 'timeout', 'memory', 'internal-fail'):
            self.store.finish(self.store.claim(), {'outcome': outcome})
        active = self.store.claim()
        self.assertEqual((active['instance'], active['source']), ('A', 'background'))

        wakeup = Event()
        with running_http(self.store, wakeup) as port:
            path = '/api/v1/tests/replay'
            self.assertEqual(http(port, 'POST', path, {'outcome': 'success'})[0], 400)
            self.assertEqual(http(port, 'POST', path, {'outcome': 'timeout'}),
                             (202, {'queued': 1, 'already_active': 1}))
            self.assertTrue(wakeup.is_set())
            self.assertEqual(http(port, 'POST', path, {'outcome': 'timeout'}),
                             (202, {'queued': 0, 'already_active': 2}))
            self.assertEqual(http(port, 'POST', path, {'outcome': 'memory'}),
                             (202, {'queued': 1, 'already_active': 0}))
            self.assertEqual(http(port, 'POST', path, {'outcome': 'internal-fail'}),
                             (202, {'queued': 1, 'already_active': 0}))
            summary = http(port, 'GET', '/api/v1/summary')[1]
            self.assertEqual([job['instance'] for job in summary['queued']], ['D', 'C', 'B'])
            self.assertEqual([job['id'] for job in summary['running']], [active['id']])
            self.store.finish(self.store.claim(forced_only=True), SUCCESS)
            self.assertEqual(http(port, 'POST', path, {'outcome': 'internal-fail'}),
                             (202, {'queued': 0, 'already_active': 0}))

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
                    'options': {'strategy': 'chaining', 'seed-repeated-bounds': True,
                                'profile-robdd-ops': True}})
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
                    {key: job[key] for key in ('id', 'instance', 'exam', 'source', 'started_at', 'attempts')}
                    for job in (first, second)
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
                    'auto-strat': False, 'strategy': 'chaining', 'seed-repeated-bounds': True,
                    'profile-robdd-ops': True})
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
        source.write_text(f'#!{sys.executable}\nimport json, os, sys, time\n'
                          'if len(sys.argv)>2 and sys.argv[2]=="hang": time.sleep(60)\n'
                          'print(json.dumps(dict(status="TIMEOUT",scripts=os.environ.get("MCC_SCRIPT_DIR"),'
                          'native_worker=os.environ.get("MCC_NATIVE_WORKER"))))\n')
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
        launched=json.loads(output.read_text())
        self.assertEqual(launched['scripts'], os.environ.get('MCC_SCRIPT_DIR',
                         str(Path(__file__).resolve().parents[1] / 'scripts')))
        self.assertEqual(launched['native_worker'], str(binary.resolve()))
        self.assertEqual(metrics['cgroup_peak_bytes'], 1234)
        self.assertEqual(collect_solver(output, stderr, metrics['exit_code'], events, expired, {})['status'], 'TIMEOUT')
        output, stderr, events, expired, metrics = run_solver(binary, ['hang'], *args, 0.25, Event())
        self.assertTrue(expired)
        self.assertEqual((group / 'cgroup.kill').read_text(), '1')
        self.assertEqual(collect_solver(output, stderr, metrics['exit_code'], {'oom_kill': '1'}, expired, {})['status'],
                         'OUT_OF_MEMORY')


if __name__ == '__main__':
    unittest.main()
