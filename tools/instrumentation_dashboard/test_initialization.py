"""Initialization analysis, legacy data and callback boundaries."""
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from dash.exceptions import PreventUpdate
from dash._utils import to_json

from dashboard import create_dashboard
from initialization import (
    breakdown, init_events, overview, phase_stats, type_stats, type_values,
)
from initialization_view import timeline, palette


def event(label, start, end, rank=0, context="init", **kwargs):
    row = dict(
        label=label, start_ns=10**18 + (start + rank * 500) * 10**6,
        dur_ns=(end - start) * 10**6, duration_ms=end - start,
        context=context, rank=rank, type="Nothing", caller="", kind="phase",
        transition_nr=int(label == "init_total"), step=-1,
        compile_ns=100_000, recompile_ns=0, gc_pause_ns=0,
        send_bytes=0, recv_bytes=0, send_items=0, recv_items=0,
    )
    return {**row, **kwargs}


def sample():
    rows = [
        event("model_setup", 0, 10, context="setup"),
        event("user_phase", 1, 8, context="setup", caller="Load"),
        event("user_phase", 2, 4, context="setup", caller="Inner"),
        event("init_total", 11, 40), event("init_prepare", 12, 14),
        event("partition_graph", 14, 15), event("partition_compute", 15, 17),
        event("distribute", 18, 35), event("barrier", 19, 20, kind="barrier"),
        event("sendagents", 21, 31, type="Person", compile_ns=2_000_000),
        event("agent_init_alltoall", 22, 23, type="Person", send_items=2,
              send_bytes=16),
        event("agent_init_alltoallv", 24, 30, type="Person", send_items=8,
              recv_items=4, send_bytes=80),
        event("barrier", 32, 34, kind="barrier"),
        event("init_finalize", 36, 39),
        event("apply_total", 41, 500, context="apply", send_bytes=12345),
        event("model_setup", 0, 1, rank=1, context="setup"),
        event("init_total", 1, 39, rank=1),
        event("distribute", 2, 38, rank=1),
        event("sendagents", 13, 30, rank=1, type="Person", compile_ns=np.nan),
        event("agent_init_alltoallv", 14, 19, rank=1, type="Person",
              recv_items=0),
    ]
    return pd.DataFrame(rows[::-1])


class InitializationTests(unittest.TestCase):
    def test_rank_local_breakdown(self):
        raw = sample()
        original = raw.copy()
        data = init_events(raw)
        stats = overview(data)
        self.assertEqual(stats["Recorded span (ms)"], 40)
        self.assertEqual(stats["Finish initialization (ms)"], 38)
        self.assertEqual(stats["Model setup (ms)"], 10)
        self.assertEqual(stats["Partition work (ms)"], 3)
        self.assertEqual(stats["Recorded sent (MiB)"], 96 / 1024**2)
        parts, detail = breakdown(data)
        self.assertEqual(parts.groupby("rank").duration_ms.sum().tolist(),
                         [39, 39])
        self.assertNotIn("Setup · Inner", set(parts.phase))
        self.assertEqual(detail.loc[detail.phase == "Setup · Inner",
                                    "depth"].item(), 2)
        self.assertEqual(set(detail.groupby("rank").start_ms.min()), {0})
        table = phase_stats(parts).set_index("Phase")
        self.assertEqual(table.at["Partitioning", "Ranks"], 1)
        self.assertEqual(table.at["barrier", "Mean (ms)"], 3)
        self.assertAlmostEqual(table.at["Setup · Load", "Compilation (%)"],
                               100 * 0.1 / 7)
        self.assertTrue(pd.isna(table.at["Agent distribution",
                                         "Compilation (%)"]))
        self.assertEqual(table.at["Agent distribution", "Sent (MiB)"],
                         96 / 1024**2)
        pd.testing.assert_frame_equal(raw, original)

    def test_payload_not_counts(self):
        data = init_events(sample())
        values = type_values(data, "sendagents")
        self.assertEqual(values.send_items.sum(), 8)
        self.assertEqual(values.send_bytes.sum(), 80)
        self.assertEqual(values.duration_ms.sum(), 27)
        self.assertEqual(values.compile_ms.iloc[0], 2)
        self.assertTrue(pd.isna(values.compile_ms.iloc[1]))
        self.assertEqual(type_stats(values)["Max / mean"].item(), 2)
        self.assertTrue(type_values(data, "sendedges").empty)

    def test_legacy_and_no_distribution(self):
        data = init_events(pd.DataFrame([
            event("barrier_pre_distribute", 8, 10, compile_ns=np.nan),
            event("barrier_post_distribute", 12, 13, compile_ns=np.nan),
        ]))
        self.assertEqual(set(data.label), {"barrier"})
        self.assertNotIn("Finish initialization (ms)", overview(data))
        self.assertEqual(overview(data)["Recorded span (ms)"], 5)
        parts, _ = breakdown(data)
        self.assertEqual(parts.duration_ms.sum(), 3)
        fig = timeline(parts, "compile", palette(parts.phase))
        self.assertEqual(len(fig.data), 1)
        self.assertIn("Compilation: unavailable", fig.data[0].hovertext[0])
        data = init_events(pd.DataFrame([event("init_total", 0, 1)]))
        self.assertNotIn("Distribution (ms)", overview(data))
        self.assertEqual(breakdown(data)[0].compile_ns.item(), 100_000)

    def test_callbacks_and_filters(self):
        data = init_events(sample())
        original = data.copy()
        with patch("dashboard.get_init", return_value=data) as load:
            app = create_dashboard(".")
            callbacks = {v["callback"].__wrapped__.__name__:
                         v["callback"].__wrapped__
                         for k, v in app.callback_map.items() if "init-" in k}
            args = ["initialization", "a.h5", "b.h5", 1, [0],
                    [{"id": 0}, {"id": 1}]]
            summary = callbacks["summary"]
            with self.assertRaises(PreventUpdate):
                summary("plots", *args[1:], "compile")
            load.assert_not_called()
            result = summary(*args, "compile")
            self.assertEqual([o["value"] for o in result[3]], [0])
            self.assertIn("Change (%)", to_json(result))
            self.assertIn("compile_overlay", to_json(result))
            args[4] = [0, 1]
            self.assertEqual(len(summary(*args, "none")[3]), 2)
            types = callbacks["types"](*args, "sendagents", "duration_ms")
            self.assertIn("Person", to_json(types))
            detail = callbacks["detail"](*args, [0], "gc_pause")
            self.assertIn("Setup · Inner", [t.name for t in detail.figure.data])
            load.return_value = data.iloc[:0]
            self.assertIn("no setup", to_json(summary(*args, "compile")))
        pd.testing.assert_frame_equal(data, original)
