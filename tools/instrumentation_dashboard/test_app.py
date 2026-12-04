"""Dash smoke tests; run in the dashboard virtual environment."""
import unittest

import numpy as np
import pandas as pd

from app import create_app, make_gantt_figure
from hdf5_reader import load_instrumentation_hdf5
from test_fixtures import trace


SAMPLE = trace("InstrumentationExample")


class DashAppTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.events = load_instrumentation_hdf5(SAMPLE)

    def test_gantt_uses_time_as_horizontal_interval_and_rank_as_lane(self):
        figure = make_gantt_figure(self.events, 1)
        self.assertGreater(len(figure.data), 0)
        self.assertTrue(any(trace.orientation == "h" for trace in figure.data))
        total = next(trace for trace in figure.data if trace.name.startswith("apply_total"))
        expected = self.events[(self.events.transition_nr == 1) &
                               (self.events.context == "apply") &
                               (self.events.label == "apply_total")]
        np.testing.assert_allclose(total.x, expected.duration_ms)
        self.assertEqual(total.base, 0)

        bars = [trace for trace in figure.data if trace.type == "bar" and not trace.name.startswith("apply_total")]
        for trace in bars:
            self.assertTrue(all(float(x) > 0 for x in trace.x))
            self.assertTrue(all(str(y).startswith("Rank ") for y in trace.y))
            self.assertTrue(all(float(x) >= 0 for x in trace.base))
        self.assertIn("nicht separat instrumentiert", figure.layout.title.text)

    def test_gantt_detail_bars_and_short_markers(self):
        apply = self.events[self.events.label == "apply_total"].iloc[[0]].copy()
        long = self.events[self.events.label == "transition"].iloc[[0]].copy()
        short = long.copy()
        for frame in (apply, long, short):
            frame["rank"] = 0
            frame["transition_nr"] = 1
            frame["context"] = "apply"
            frame["kind"] = "phase"
        apply["start_ns"] = 1_000_000_000
        apply["dur_ns"] = 100_000_000
        apply["duration_ms"] = 100.0
        long["start_ns"] = 1_010_000_000
        long["dur_ns"] = 10_000_000
        long["duration_ms"] = 10.0
        short["start_ns"] = 1_025_000_000
        short["dur_ns"] = 10_000
        short["duration_ms"] = 0.01
        figure = make_gantt_figure(pd.concat([apply, long, short]), 1)
        bar = next(t for t in figure.data if t.type == "bar" and
                   t.name == "Berechnung")
        np.testing.assert_allclose(bar.x, [10.0])
        np.testing.assert_allclose(np.asarray(bar.base, dtype=float), [10.0])
        self.assertEqual(list(bar.y), ["Rank 0"])
        marker = next(t for t in figure.data if t.type == "scatter" and
                      t.name.startswith("Berechnung"))
        np.testing.assert_allclose(np.asarray(marker.x, dtype=float), [25.0])
        self.assertEqual(list(marker.y), ["Rank 0"])

    def test_dash_serves_page_and_serialized_layout_from_real_hdf5(self):
        app = create_app(self.events, SAMPLE)
        client = app.server.test_client()
        page = client.get("/")
        self.assertEqual(page.status_code, 200)
        layout = client.get("/_dash-layout")
        self.assertEqual(layout.status_code, 200)
        body = layout.get_data(as_text=True)
        self.assertIn(SAMPLE.name, body)
        self.assertIn("apply! duration by transition", body)

        callback_key = next(iter(app.callback_map))
        update = client.post("/_dash-update-component", json={
            "output": callback_key,
            "outputs": [
                {"id": "gantt", "property": "figure"},
                {"id": "agent-distribution", "property": "figure"},
                {"id": "diagnostic-table", "property": "children"},
            ],
            "changedPropIds": ["transition-select.value"],
            "inputs": [
                {"id": "transition-select", "property": "value", "value": 1},
                {"id": "agent-type-select", "property": "value", "value": "A1"},
            ],
            "state": [],
        })
        self.assertEqual(update.status_code, 200, update.get_data(as_text=True))
        self.assertIn("Rank 0", update.get_data(as_text=True))


if __name__ == "__main__":
    unittest.main()
