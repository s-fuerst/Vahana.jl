"""Compiler counter semantics in Filters and Plots."""
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

from analysis import (
    PHASES, phase_figure, phase_summary, phases, step_figure,
    transition_summary, transition_totals,
)
from dashboard import create_dashboard


def sample():
    rows = []
    for number, (step, rank, duration, comp) in enumerate([
        (1, 0, 10, 1), (1, 1, 5, 3), (2, 0, 20, 7), (2, 1, 5, 0),
    ]):
        for label in ("apply_total", "transition"):
            total = label == "apply_total"
            ms = duration + int(total)
            rows.append(dict(
                context="apply", step=step, rank=rank, label=label,
                caller="move", type="Test", transition_nr=number // 2 + 1,
                duration_ms=ms, start_ns=0, dur_ns=ms * 10**6,
                compile_ns=(comp + int(total)) * 10**6,
                recompile_ns=comp * 10**5, gc_pause_ns=0,
                kind="phase", send_bytes=0, recv_bytes=0,
            ))
    return pd.DataFrame(rows)


class PlotTimingTests(unittest.TestCase):
    def setUp(self):
        self.events = sample()
        self.data = phases(self.events)

    def test_weighted_shares(self):
        args = (self.events, ["move"], ["transition"], self.data)
        stats = phase_summary(self.events, self.data).set_index("Phase")
        for row in (stats.loc["transition"], transition_summary(*args).iloc[0],
                    transition_totals(*args)):
            self.assertEqual(row["Compilation share (%)"], 27.5)
            self.assertEqual(row["Recompilation share (%)"], 2.75)
            self.assertEqual(row["GC share (%)"], 0)

    def test_independent_maxima_and_cumulative(self):
        args = ([("a", self.events)], ["move"])
        fig = step_figure(*args, False, overlay="compile")
        np.testing.assert_equal(fig.data[0].y, [11, 21])
        np.testing.assert_equal(fig.data[1].y, [4, 8])
        self.assertEqual(fig.data[1].line.dash, "dash")
        fig = step_figure(*args, True, ["transition"], [self.data], "compile")
        np.testing.assert_equal(fig.data[0].y, [10, 30])
        np.testing.assert_equal(fig.data[1].y, [3, 10])

    def test_partial_measurements(self):
        rows = self.events.copy()
        rows.loc[[0, 1], "compile_ns"] = np.nan
        # A second event with the same label must not hide a missing value.
        repeat = self.events.iloc[[1]].assign(start_ns=12_000_000)
        data = phases(pd.concat([rows, repeat], ignore_index=True))
        stats = phase_summary(rows, data).set_index("Phase")
        share = stats.at["transition", "Compilation share (%)"]
        self.assertTrue(pd.isna(share))
        self.assertEqual(stats.at["transition", "GC share (%)"], 0)
        for cumulative in (False, True):
            fig = step_figure([("a", rows)], ["move"], cumulative,
                              overlay="compile")
            if cumulative:
                self.assertEqual(len(fig.data), 1)
                self.assertIn("unavailable", fig.layout.annotations[0].text)
            else:
                np.testing.assert_equal(fig.data[1].y, [np.nan, 8])
            self.assertTrue(np.isfinite(fig.data[0].y).all())

    def test_phase_hatching(self):
        args = (self.events, self.data, ["move"], "transition", None, "a", [0])
        for key, expected in [("compile", [1, 7]), ("recompile", [0.1, 0.7]),
                              ("gc_pause", [0, 0])]:
            bars = phase_figure(*args, overlay=key).data
            np.testing.assert_allclose(bars[1].y, expected)
            np.testing.assert_allclose(bars[0].y + bars[1].y, [10, 20])
            self.assertIn("Compilation: 1.0000 ms", bars[0].hovertext[0])
        self.assertEqual(len(phase_figure(*args, overlay="none").data), 1)
        old = self.events.drop(columns=["compile_ns", "recompile_ns"])
        fig = phase_figure(old, phases(old), *args[2:], overlay="compile")
        self.assertEqual(len(fig.data), 1)
        self.assertIn("Compilation: unavailable", fig.data[0].hovertext[0])

    def test_filter_and_plot_callbacks(self):
        app = create_dashboard(".")
        callbacks = {
            v["callback"].__wrapped__.__name__: v["callback"].__wrapped__
            for v in app.callback_map.values()
        }
        with patch("dashboard.get_trace", return_value=self.events), \
             patch("dashboard.get_phases", return_value=self.data):
            args = ("a", None, 1, ["transition"])
            data, cols = callbacks["rank_rows"](*args, ["move"], "all")
            self.assertIn("Compilation share (%)", [c["id"] for c in cols])
            self.assertEqual(data[0]["Compilation share (%)"], 26.67)
            total = callbacks["rank_total"](data, [0, 1])
            cells = total.children[1].children.children
            self.assertEqual([c.children for c in cells[2:]], [0, 27.5, 2.75])
            steps, bars = callbacks["plots"](
                "a", "b", 1, PHASES, "all", "step", ["move"], [0],
                "plots", "compile",
            )
            self.assertEqual(len(steps.data), 4)
            np.testing.assert_equal(bars.data[1].y, [1, 7])
