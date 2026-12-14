"""Scaling families, critical-rank timing and normalization."""
import unittest
from unittest.mock import Mock

import pandas as pd
from dash.exceptions import PreventUpdate

from analysis import PHASES
from dashboard import create_dashboard
from experiments import experiments
from scaling import cached_measure, measure, rank_filter, scalable
from scaling import scaling_series, summarize


class ScalingTests(unittest.TestCase):
    def setUp(self):
        self.paths = [
            "x-nodes1-tasks2-mode-a_1.h5",
            "x-nodes1-tasks2-mode-a_2.h5",
            "x-nodes2-tasks4-mode-a_3.h5",
            "x-nodes1-tasks2-mode-b.h5",
            "y-nodes1-tasks2-mode-a.h5",
        ]
        files = [{"value": p} for p in self.paths]
        self.catalog = {"groups": experiments(files)}
        self.events = pd.DataFrame([
            dict(label="apply_total", rank=r, caller=caller, step=step,
                 transition_nr=nr, duration_ms=times[r])
            for nr, step, caller, times in [
                (1, 1, "move", [10, 4]), (2, 1, "draw", [1, 9]),
                (3, 2, "move", [3, 5]),
            ] for r in (0, 1)
        ])

    def test_families(self):
        a, repeat, bigger, b, y = self.paths
        family = scaling_series(self.catalog, a, bigger)
        self.assertTrue(scalable(family))
        self.assertEqual(len(family), 1)
        self.assertEqual(family[0]["selected"], {1: a, 2: bigger})
        self.assertEqual([r["path"] for r in family[0]["runs"]],
                         [a, repeat, bigger])
        self.assertEqual(len(scaling_series(self.catalog, a, b)), 2)
        self.assertEqual(len(scaling_series(self.catalog, a, y)), 2)
        self.assertFalse(scalable(scaling_series(self.catalog, b, None)))
        self.assertFalse(scalable(scaling_series(self.catalog, b, y)))
        self.assertEqual(scaling_series(self.catalog, "missing.h5", None), [])

    def test_all_and_partial_filters(self):
        rows = [{"id": 0}, {"id": 1}]
        self.assertIsNone(rank_filter([1, 0], rows))
        self.assertEqual(rank_filter([0], rows), (0,))
        self.assertEqual(rank_filter([], rows), ())
        names = ["move", "draw"]
        full = measure(self.events, None, names, None, None, None)
        self.assertEqual(full["time"], (10 + 9 + 5) / 2)
        self.assertEqual(full["calls"], 3)
        sample = measure(self.events, None, ["move"], None, (1,), (1, 1))
        self.assertEqual(sample["time"], 4)
        self.assertEqual((sample["used"], sample["ranks"]), (1, 2))
        self.assertIsNone(measure(self.events, None, names, None, (9,), None))

    def test_filtered_phase_maximum_after_summing_per_rank(self):
        phases = pd.DataFrame([
            dict(rank=rank, transition_nr=1, phase=label, duration_ms=value)
            for label, times in [("prepare_read", [2, 1]),
                                 ("transition", [1, 6])]
            for rank, value in enumerate(times)
        ])
        stats = measure(self.events, phases, ["move"],
                        ["prepare_read", "transition"], None, (1, 1))
        self.assertEqual(stats["time"], 7)

    def test_normalization_and_different_work(self):
        family = scaling_series(self.catalog, self.paths[0], None)[0]
        data = {path: dict(time=t, ranks=n, work="same")
                for path, t, n in zip(self.paths, (10, 14, 4), (2, 2, 8))}
        read = lambda path, *_: data[path]
        points, warnings = summarize(family, read, (), None, None, None)
        self.assertFalse(warnings)
        self.assertEqual(points[-1]["speedup"], 3)
        self.assertEqual(points[-1]["efficiency"], 75)
        data[self.paths[2]]["work"] = "different"
        points, warnings = summarize(family, read, (), None, None, None)
        self.assertTrue(warnings)
        self.assertIsNone(points[-1]["speedup"])
        self.assertIsNone(points[-1]["efficiency"])

    def test_cache_and_file_changes(self):
        load = Mock(return_value=self.events)
        phases = Mock()
        signature = Mock(return_value=("run", 1))
        read = cached_measure(signature, load, phases)
        args = ("run", ("move",), None, None, None)
        read(*args)
        read(*args)
        load.assert_called_once()
        phases.assert_not_called()
        signature.return_value = ("run", 2)
        read(*args)
        self.assertEqual(load.call_count, 2)

    def test_page_navigation_and_hidden_callback(self):
        app = create_dashboard(".")
        callbacks = {v["callback"].__wrapped__.__name__: v["callback"]
                     .__wrapped__ for v in app.callback_map.values()}
        nav = callbacks["navigation"]
        options, _ = nav(self.paths[0], None, self.catalog, "plots")
        self.assertIn("scaling", [o["value"] for o in options])
        options, current = nav(self.paths[-1], None, self.catalog, "scaling")
        self.assertNotIn("scaling", [o["value"] for o in options])
        self.assertEqual(current, "traces")
        with self.assertRaises(PreventUpdate):
            callbacks["scaling"]("plots", *([None] * 10))
        _, message, _ = callbacks["scaling"](
            "scaling", self.paths[0], None, ["move"], PHASES, "all", [],
            "time", [], [{"id": 1}], self.catalog,
        )
        self.assertIn("Filters", message)
