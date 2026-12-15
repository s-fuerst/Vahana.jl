"""Synthetic rank patterns for the timeline explorer."""
import unittest

import numpy as np
import pandas as pd

from event_views import _interval_depths, filter_events
from explorer import (
    BINS, METRICS, choose_ranks, compact_timeline, overview, selected_calls,
)


class ExplorerTests(unittest.TestCase):
    def setUp(self):
        data = [(7, 1, 0, 10), (2, 1, 700, 30), (7, 2, 20, 10)]
        self.events = pd.DataFrame([
            dict(rank=r, transition_nr=t, start_ns=s, dur_ns=d,
                 duration_ms=d / 1e6, step=t, caller=f"c{t}",
                 label="apply_total",
                 context="apply", kind="apply", send_bytes=0, recv_bytes=0)
            for r, t, s, d in data
        ])
        self.calls = selected_calls(self.events, ["c1", "c2"], [2, 7], None)

    def test_metrics_and_missing_calls(self):
        phases = self.calls.assign(phase="transition")
        for metric in METRICS:
            with self.subTest(metric=metric):
                fig, slow = overview(self.calls, self.events, metric, "slow",
                                     phases, ["transition"])
                self.assertEqual(slow, [2, 7])
                layer = fig.data[0]
                self.assertEqual(list(layer.y), ["Rank 2", "Rank 7"])
                if metric != "time":
                    self.assertTrue(np.isnan(layer.z[0, 1]))
                if metric == "relative":
                    np.testing.assert_allclose(layer.z[:, 0], [1.5, 0.5])

    def test_compiler_heatmaps_use_only_apply_totals(self):
        data = self.events.assign(compile_ns=[2e6, np.nan, 0],
                                  recompile_ns=[1e6, np.nan, 0])
        events = pd.concat([data, data.assign(label="transition")])
        calls = selected_calls(events, ["c1", "c2"], [2, 7], None)
        for metric, ms in [("compile", 2), ("recompile", 1)]:
            fig, _ = overview(calls, events, metric, "slow")
            z = fig.data[0].z
            self.assertTrue(np.isnan(z[0, 0]))
            np.testing.assert_equal(z[1], [ms, 0])

    def test_clock_offsets_and_gaps(self):
        layer = compact_timeline(self.calls, [2, 7])
        self.assertEqual(layer.z.shape, (2, BINS))
        self.assertTrue(np.all(layer.z[0] == 0))
        self.assertTrue(np.isnan(layer.z[1, BINS // 2]))
        self.assertEqual(layer.z[1, -1], 1)

    def test_selection_is_local(self):
        slow = [2, 7]
        point = {"points": [{"y": "Rank 7"}]}
        add = choose_ranks("explorer-map", slow, [2], point, False)
        self.assertEqual(add, [2, 7])
        remove = choose_ranks("explorer-map", slow, add, point, False)
        self.assertEqual(remove, [2])
        self.assertEqual(add, [2, 7])
        self.assertEqual(choose_ranks("explorer-clear", slow, add, None,
                                      False), [])

    def test_scope_and_zero_median(self):
        calls = selected_calls(self.events, ["c2"], [7], (2, 2))
        self.assertEqual(len(calls), 1)
        fig, _ = overview(calls.assign(duration_ms=0), self.events,
                          "relative", "rank")
        self.assertTrue(np.isnan(fig.data[0].z[0, 0]))

    def test_nested_filter_ties_and_rank_isolation(self):
        parent = self.events.iloc[[0]].assign(label="transition")
        child = parent.assign(label="child", dur_ns=5)
        outside = child.assign(start_ns=8)
        other = child.assign(rank=2)
        calls = self.events.assign(dur_ns=30)
        data = pd.concat([child, outside, other, parent, calls],
                         ignore_index=True)
        rows = filter_events(data, ["c1"], ["transition"], [2, 7], None)
        self.assertEqual(rows.label.tolist(), ["child", "transition"])
        np.testing.assert_array_equal(_interval_depths(rows), [1, 0])
