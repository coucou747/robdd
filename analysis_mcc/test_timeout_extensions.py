import contextlib
import hashlib
import io
import json
import pathlib
import tempfile
import unittest
from unittest import mock

import run_timeout_extensions as extension


class TimeoutExtensionTests(unittest.TestCase):
    def fixture(self, root):
        data = root / 'data_mcc'
        runs = data / 'runs'
        source = runs / 'source-campaign'
        source.mkdir(parents=True)
        executable = root / 'mcc.exe'
        executable.write_bytes(b'fixture executable')
        (source / 'mcc.exe').write_bytes(executable.read_bytes())
        options = {'strategy': 'bfs-frontier', 'relation': 'local', 'encoding': 'binary',
                   'order': 'transition-interleaved', 'group': 8, 'transition-repr': 'auto',
                   'event-order': 'pnml', 'event-groups': 'size'}
        entries, trials, completed = [], [], []
        for index in range(10):
            instance = f'model-{index}'
            model = data / f'{instance}.pnml'
            model.parent.mkdir(parents=True, exist_ok=True)
            model.write_text('<pnml/>')
            entries.append(dict(id=instance, kind='pt', model=model.relative_to(data).as_posix(),
                                sha256=extension.sha(model), properties=[]))
            target = dict(id=f'test-{index}', instance=instance, exam='StateSpace',
                          last_phase='solve', options=options)
            trials.append(target)
            key = extension.key_for(target)
            completed.append(key)
            trial_dir = extension.trial_path(source, key)
            trial_dir.mkdir(parents=True)
            command = [str(executable), '--child', str(model), '--exam', 'StateSpace',
                       '--workers', '4', '--timeout', '30', '--memory', '16GiB']
            for name, value in options.items():
                command += ['--' + name, str(value)]
            (trial_dir / 'result.json').write_text(json.dumps(dict(
                status='TIMEOUT', isolation='cgroup-v2', elapsed_seconds=30.01,
                last_progress={'phase': 'solve'}, command=command)))
        (data / 'catalogue.json').write_text(json.dumps({'instances': entries}))
        (data / 'references.json').write_text(json.dumps({'references': []}))
        (source / 'campaign.json').write_text(json.dumps(dict(status='budget_exhausted', completed=completed)))
        plan = root / 'plan.json'
        plan.write_text(json.dumps(dict(source_campaign='source-campaign', timeout_seconds=3600,
                                        trials=trials)))
        return data, source, executable, plan

    def test_dry_run_validates_ten_exact_source_timeouts(self):
        with tempfile.TemporaryDirectory() as folder:
            root = pathlib.Path(folder)
            data, source, executable, plan = self.fixture(root)
            output = extension.execute(plan, executable, 'extension', 40000,
                                       data_root=data, dry_run=True)
            self.assertEqual(output['status'], 'PLAN')
            self.assertEqual(output['trials'], 10)
            self.assertEqual(output['max_worker_time_seconds'], 36000)
            _, _, _, trials = extension.resolve_plan(plan, data)
            self.assertTrue(all(item['args'][item['args'].index('--timeout') + 1] == '3600'
                                for item in trials))

    def test_only_completed_extensions_are_skipped_on_resume(self):
        with tempfile.TemporaryDirectory() as folder:
            root = pathlib.Path(folder)
            data, source, executable, plan = self.fixture(root)
            groups = root / 'groups'
            groups.mkdir()
            calls = []
            source_sha = hashlib.sha256(json.dumps(extension.source_manifest(extension.PROJECT),
                                                    sort_keys=True).encode()).hexdigest()

            def worker(exe, args, run_dir, cgroup):
                calls.append(str(run_dir))
                result = dict(status='TIMEOUT', isolation='cgroup-v2', elapsed_seconds=3600,
                              command=[exe, '--child'] + args, source_sha256=source_sha,
                              last_progress={'phase': 'solve'}, bound_history=[])
                extension.atomic(pathlib.Path(run_dir) / 'result.json', result)
                return result

            with mock.patch.object(extension, 'cgroup_root', return_value=groups), \
                 mock.patch.object(extension, 'configure_group'), \
                 mock.patch.object(extension, 'run_worker', side_effect=worker), \
                 contextlib.redirect_stdout(io.StringIO()):
                first = extension.execute(plan, executable, 'extension', 40000, data_root=data)
                state_path = data / 'runs/extension/campaign.json'
                state = json.loads(state_path.read_text())
                state['infrastructure_error'] = 'stale error from an earlier invocation'
                state_path.write_text(json.dumps(state))
                second = extension.execute(plan, executable, 'extension', 40000, data_root=data)
            self.assertEqual(first['completed_count'], 10)
            self.assertEqual(second['completed_count'], 10)
            self.assertEqual(len(calls), 10)
            saved_state = json.loads((data / 'runs/extension/campaign.json').read_text())
            self.assertNotIn('infrastructure_error', saved_state)
            summary = json.loads((data / 'runs/extension/summary.json').read_text())
            self.assertEqual(summary['trial_statuses'], {'TIMEOUT': 10})
            self.assertIsNone(summary['trials'][0]['previous_profiles_agree'])
            self.assertEqual(summary['trials'][0]['previous_profiles_available'], 0)

    def test_rejects_a_source_trial_that_was_not_a_timeout(self):
        with tempfile.TemporaryDirectory() as folder:
            root = pathlib.Path(folder)
            data, source, executable, plan = self.fixture(root)
            state = json.loads((source / 'campaign.json').read_text())
            key = state['completed'][0]
            path = extension.trial_path(source, key) / 'result.json'
            result = json.loads(path.read_text())
            result['status'] = 'SOLVED'
            path.write_text(json.dumps(result))
            with self.assertRaisesRegex(ValueError, 'cgroup-isolated TIMEOUT'):
                extension.resolve_plan(plan, data)


if __name__ == '__main__':
    unittest.main()
