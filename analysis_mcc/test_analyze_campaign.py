import copy
import pathlib
import tempfile
import unittest

from analyze_campaign import (DEFAULTS, coarse_comparisons, consistency, effective_options,
                              marking, pair_summary, phases, strict_comparisons, write_outputs)


def trial(strategy='bfs-frontier', status='SOLVED', wall=2., solve=1., **options):
    params = dict(DEFAULTS, strategy=strategy, **options)
    return dict(instance='model', exam='StateSpace', options=params, full_budget=True, timeout=30,
                path=strategy, result=dict(status=status, source_sha256='source', isolation='cgroup-v2',
                elapsed_seconds=wall, peak_rss_kib=2000, cpu_seconds=wall,
                result=dict(states='8', deadlocks='0', verdicts={}, variables=4,
                            timings=dict(solve=solve, diagnostics=.3, count_nodes=.2))))


class Analysis(unittest.TestCase):
    def test_report_outputs_have_no_generated_markdown(self):
        with tempfile.TemporaryDirectory() as directory:
            output = pathlib.Path(directory)
            report_path = write_outputs(output, {'trials': 1}, {'next': []}, [trial()])
            self.assertEqual(report_path.name, 'report.json')
            self.assertEqual({path.name for path in output.iterdir()},
                             {'report.json', 'next_trials.json', 'trials.csv'})

    def test_censored_times_are_not_imputed(self):
        summary = pair_summary([(trial(status='TIMEOUT', wall=30.5), trial('chaining'))])
        self.assertEqual(summary['alternative_solves_baseline_timeout'], 1)
        self.assertEqual(summary['both_solved'], 0)
        self.assertEqual(summary['wall_speedup']['pairs'], 0)
        self.assertIsNone(summary['wall_speedup']['median'])

    def test_only_matching_contexts(self):
        a, b = trial(), trial('chaining', wall=1.)
        self.assertEqual(strict_comparisons([a, b])['chaining']['wall_speedup']['median'], 2.)
        for key, value in [('workers', '2'), ('bound', '2'), ('transition-repr', 'relation')]:
            other = copy.deepcopy(b); other['options'][key] = value
            self.assertEqual(strict_comparisons([a, other]), {})
        other = copy.deepcopy(b);other['result']['source_sha256'] = 'different'
        self.assertEqual(strict_comparisons([a, other]), {})

    def test_grouping_confound_is_separate(self):
        a, b = trial(), trial('block-closure', **{'event-groups':'support'})
        self.assertEqual(strict_comparisons([a, b]), {})
        self.assertEqual(coarse_comparisons([a, b])['block_support']['both_solved'], 1)

    def test_disagreements_excluded(self):
        a, b = trial(), trial('chaining')
        b['result']['result']['states'] = '9'
        summary = pair_summary([(a, b)])
        self.assertEqual(summary['disagreements'], 1)
        self.assertEqual(summary['wall_speedup']['pairs'], 0)
        self.assertEqual(len(consistency([a, b])), 1)

    def test_short_and_truncated_trials(self):
        a, b = trial(wall=.001, solve=.0001), trial('chaining', wall=.002, solve=.0002)
        self.assertEqual(pair_summary([(a,b)])['wall_speedup']['pairs'], 0)
        b['full_budget'] = False
        self.assertEqual(coarse_comparisons([a,b]), {})

    def test_duplicate_configurations_rejected(self):
        with self.assertRaises(ValueError): strict_comparisons([trial(), trial()])

    def test_failed_worker_resource_arguments(self):
        params, timeout = effective_options({'strategy':'chaining'},
                    {'command':['solver','--child','model.pnml','--workers','2','--memory','8GiB','--timeout','3']})
        self.assertEqual(params['workers'],'2');self.assertEqual(params['memory'],'8GiB')
        self.assertEqual(params['strategy'],'chaining');self.assertEqual(timeout,3)

    def test_phase_count_is_not_duplicated(self):
        summary = phases([trial()])
        self.assertNotIn('count_nodes',summary['additive_phase_seconds'])
        self.assertEqual(summary['solved_phase_seconds']['diagnostics'],.3)

    def test_semantic_places_ignore_toolspecific_maps(self):
        text = '''<pnml xmlns="ns"><net><page><place id="p"><initialMarking><text>9223372036854775808</text></initialMarking></place>
        <page><place id="q"/></page><toolspecific><place id="p"/><page><place id="metadata"/></page></toolspecific></page></net></pnml>'''
        with tempfile.TemporaryDirectory() as directory:
            path=pathlib.Path(directory)/'model.pnml';path.write_text(text)
            self.assertEqual(marking(path),{'p':9223372036854775808,'q':0})


if __name__ == '__main__':
    unittest.main()
