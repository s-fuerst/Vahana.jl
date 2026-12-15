import unittest

import pandas as pd

from shared_memory import shared_memory_view, summarize_shared_memory


def trace(*rows):
    return pd.DataFrame(rows, columns=[
        "rank", "transition_nr", "start_ns", "kind", "label", "items",
    ])


class SharedMemoryTests(unittest.TestCase):
    def test_resize_reuse_and_rank_local_peaks(self):
        events = trace(
            (1, 2, 20, "shared_memory", "shared_free", 80),
            (0, 0, 10, "phase", "init_total", 0),
            (1, 0, 1, "phase", "init_total", 0),
            (0, 0, 11, "shared_memory", "shared_alloc", 40),
            (1, 0, 2, "shared_memory", "shared_alloc", 80),
            (0, 1, 12, "phase", "apply_total", 0),
            (0, 2, 16, "shared_memory", "shared_alloc", 64),
            (0, 2, 15, "shared_memory", "shared_free", 40),
            (0, 2, 13, "phase", "apply_total", 0),
        )
        before = events.copy(deep=True)
        totals, peaks, baseline = summarize_shared_memory(events)
        self.assertTrue(baseline)
        self.assertEqual(totals["allocated"].tolist(), [120, 0, 64])
        self.assertEqual(totals["freed"].tolist(), [0, 0, 120])
        self.assertEqual(totals["reserved"].tolist(), [120, 120, 64])
        self.assertEqual(peaks.to_dict(), {0: 64, 1: 80})
        self.assertEqual(len(shared_memory_view(events)[0].figure.data), 3)
        pd.testing.assert_frame_equal(before, events)

    def test_late_start_does_not_infer_capacity(self):
        events = trace((0, 2, 10, "shared_memory", "shared_alloc", 64))
        totals, _, baseline = summarize_shared_memory(events)
        self.assertFalse(baseline)
        self.assertNotIn("reserved", totals)
        self.assertEqual(totals.loc[2, "allocated"], 64)
        self.assertEqual(len(shared_memory_view(events)[0].figure.data), 2)

    def test_unmatched_free_invalidates_capacity(self):
        events = trace(
            (0, 0, 1, "phase", "init_total", 0),
            (0, 2, 4, "shared_memory", "shared_free", 64),
        )
        self.assertFalse(summarize_shared_memory(events)[2])

    def test_legacy_differs_from_supported_trace_with_no_allocations(self):
        events = trace(
            (0, 0, 1, "phase", "init_total", 0),
            (0, 1, 5, "phase", "apply_total", 0),
        )
        self.assertIsNone(summarize_shared_memory(events))
        events.attrs["has_shared_memory_events"] = True
        totals, peaks, baseline = summarize_shared_memory(events)
        self.assertTrue(baseline)
        self.assertEqual(totals.loc[1, "reserved"], 0)
        self.assertEqual(peaks.loc[0], 0)
