import unittest

import pandas as pd

from run_comparison import comparison_view, summarize


class RunComparisonTests(unittest.TestCase):
    def setUp(self):
        self.events = pd.DataFrame([
            (0, 'setup', 'phase', 0, 10, 0),
            (0, 'init', 'phase', 10, 10, 0),
            (0, 'apply', 'barrier', 30, 5, 0),
            (0, 'apply', 'phase', 30, 20, 0),
            (0, 'apply', 'diagnostic_barrier', 35, 5, 0),
            (0, 'apply', 'alltoallv', 40, 10, 1024),
            (1, 'mapreduce', 'phase', 150, 30, 0),
        ], columns=['rank', 'context', 'kind', 'start_ns', 'dur_ns',
                    'send_bytes'])
        self.events['allocated_bytes'] = 100
        self.events['gc_pause_ns'] = 1
        self.events['compile_ns'] = 2
        self.events['recompile_ns'] = 1

    def test_scopes_and_nesting(self):
        before = self.events.copy()
        full = summarize(self.events, 'full')
        self.assertEqual(full['Wall time'], 50e-9)
        self.assertEqual(full['Allocations total'], 400)
        self.assertEqual(full['Allocations / rank'], 200)
        self.assertEqual(full['GC share'], 400 / 70)
        self.assertEqual(full['GC time / rank'], 2e-9)
        self.assertEqual(full['Compilation time / rank'], 4e-9)
        self.assertEqual(full['Recompilation time / rank'], 2e-9)
        init = summarize(self.events, 'init')
        self.assertEqual(init['Allocations total'], 200)
        sim = summarize(self.events, 'simulation')
        self.assertEqual(sim['Barrier share'], 10)
        self.assertEqual(sim['Send time / rank'], 5e-9)
        self.assertEqual(sim['Total bytes sent'], 1024)
        pd.testing.assert_frame_equal(before, self.events)

    def test_unavailable_and_single_trace(self):
        self.events.loc[0, 'allocated_bytes'] = -1
        self.events.loc[1, 'gc_pause_ns'] = float('nan')
        run = summarize(self.events, 'full')
        self.assertTrue(pd.isna(run['Allocations total']))
        self.assertTrue(pd.isna(run['GC share']))
        self.assertEqual(summarize(self.events.iloc[:0], 'full'), {})
        self.assertNotIn('Trace 2', str(comparison_view([run])))
        self.assertIn('Trace 2', str(comparison_view([run, {}])))
