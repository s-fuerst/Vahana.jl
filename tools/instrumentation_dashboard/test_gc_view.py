import unittest

import numpy as np
import pandas as pd
from dash import dcc

from gc_view import gc_decisions, gc_view, outside_collections


def trace():
    rows = []
    for rank in range(3):
        def add(label, phase, start, duration, pauses=0, full=0):
            rows.append(dict(rank=rank, transition_nr=4, step=2, caller="move",
                             label=label, type=phase, start_ns=start,
                             dur_ns=duration, gc_pauses=pauses,
                             gc_full_sweeps=full))

        add("gc_full", "Nothing", 0, 10, 1, 1)
        add("apply_total", "Nothing", 10, 100, 4, 2)
        add("transition", "Agent", 45, 10, 2, 1)
        for phase, start, request, outcome in (
            ("GCPrepare", 12, "none", None),
            ("GCTransition", 20, ["minor", "full", "fallback"][rank], "full"),
            ("GCFinish", 60, "minor" if rank else "none", "minor"),
        ):
            add("gc_allreduce_" + request, phase, start, 2)
            if outcome:
                add("gc_" + outcome, phase, start + 2, 8, 1,
                    int(outcome == "full"))
    return pd.DataFrame(rows)


class GCViewTests(unittest.TestCase):
    def test_requests_and_outcomes(self):
        events = trace()
        original = events.copy()
        matrix, decisions = gc_decisions(events, [0, 1, 2])
        self.assertEqual(decisions.tolist(), [0, 2, 1])
        self.assertEqual(matrix.iloc[1].tolist(), [1, 2, 3])
        self.assertEqual(matrix.iloc[2].tolist(), [0, 1, 1])
        view = gc_view(events, "all", False, 1, (2, 2))
        plots = [x.figure for x in view if isinstance(x, dcc.Graph)]
        self.assertEqual(len(plots), 3)
        self.assertEqual(plots[0].data[0].z.tolist(),
                         [[2, 1], [1, 0], [2, 1], [3, 1]])
        pd.testing.assert_frame_equal(original, events)

    def test_scope_and_phase(self):
        events = trace()
        view = gc_view(events, "GCPrepare", True, 99, None)
        plot = next(x.figure for x in view if isinstance(x, dcc.Graph))
        self.assertEqual(list(plot.data[0].x), ["4 · Prepare"])
        self.assertIn("No GC", str(gc_view(events, "all", False, 1, (3, 4))))

    def test_missing_votes_and_incomplete_collections(self):
        events = trace()
        drop = (events["rank"] == 1) & events.label.isin(
            ["gc_allreduce_full", "gc_minor"])
        matrix, actual = gc_decisions(events[~drop], [0, 1, 2])
        self.assertTrue(pd.isna(matrix.iloc[1, 1]))
        self.assertEqual(actual.isna().tolist(), [False, True, True])

    def test_exclude_nested_and_initial_collections(self):
        events = trace()
        counts = outside_collections(events)
        self.assertEqual(counts.gc_pauses.tolist(), [2, 2, 2])
        self.assertEqual(counts.gc_full_sweeps.tolist(), [1, 1, 1])
        events.loc[events.label.eq("gc_minor"), "gc_pauses"] = np.nan
        self.assertTrue(outside_collections(events).gc_pauses.isna().all())

    def test_julia_full_vote_takes_precedence(self):
        events = trace().query("type == 'GCTransition'").copy()
        full = events.label.eq("gc_full")
        minor_runs = events.loc[full].assign(label="gc_julia", gc_full_sweeps=0)
        first_votes = events.loc[~full].assign(label="gc_allreduce_none")
        first_votes.loc[first_votes["rank"].eq(0), "label"] = (
            "gc_allreduce_minor")
        second_votes = first_votes.assign(label="gc_allreduce_none")
        second_votes.loc[second_votes["rank"].eq(1), "label"] = (
            "gc_allreduce_full")
        full_runs = events.loc[full]
        both = pd.concat([first_votes, minor_runs, second_votes, full_runs],
                         ignore_index=True)
        matrix, decisions = gc_decisions(both, [0, 1, 2])
        self.assertEqual(matrix.iloc[0].tolist(), [1, 2, 0])
        self.assertEqual(decisions.tolist(), [2])
        third_rank_votes = both.index[both["rank"].eq(2) &
                                      both.label.eq("gc_allreduce_none")]
        missing_vote = both.drop(index=third_rank_votes[-1])
        self.assertTrue(gc_decisions(missing_vote, [0, 1, 2])[1].isna().all())
        missing_full = both.drop(index=both.index[-1])
        self.assertTrue(gc_decisions(missing_full, [0, 1, 2])[1].isna().all())

        minor = pd.concat([first_votes, minor_runs,
                           second_votes.assign(label="gc_allreduce_none")])
        matrix, decisions = gc_decisions(minor, [0, 1, 2])
        self.assertEqual(matrix.iloc[0].tolist(), [1, 0, 0])
        self.assertEqual(decisions.tolist(), [1])

    def test_julia_collections_without_votes(self):
        events = trace()
        events = events.loc[~events.label.str.startswith("gc_allreduce")]
        events = events.copy()
        scheduled = events.type.isin(["GCTransition", "GCFinish"])
        events.loc[scheduled, "label"] = "gc_julia"
        events.loc[scheduled & events["rank"].eq(1), "gc_full_sweeps"] = 0

        matrix, _ = gc_decisions(events, [0, 1, 2])
        self.assertTrue(matrix.empty)
        counts = outside_collections(events)
        self.assertEqual(counts.gc_pauses.tolist(), [2, 2, 2])
        self.assertEqual(counts.gc_full_sweeps.tolist(), [1, 2, 1])
        view = str(gc_view(events, "GCTransition", False, 1, (2, 2)))
        self.assertIn("Julia GC checkpoints", view)
        self.assertIn("3 rank-local collection events", view)
        self.assertNotIn("No synchronized GC requests", view)

    def test_no_policy_and_old_trace(self):
        calls = trace().query("label == 'apply_total'")
        self.assertTrue(outside_collections(calls).gc_pauses.eq(4).all())
        calls = calls.drop(columns=["gc_pauses", "gc_full_sweeps"])
        view = gc_view(calls, "all", False, 1, None)
        self.assertIn("No synchronized", str(view))
        self.assertIn("No GC counters", str(view))
