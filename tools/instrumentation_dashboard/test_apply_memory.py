"""Regression tests for post-apply memory snapshots and the Memory page."""

from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

from dash.exceptions import PreventUpdate
import h5py
import numpy as np
import pandas as pd

from apply_memory import (
    COLUMNS, DATASET, heap_figure, load_apply_memory, node_figure,
)
from dashboard import create_dashboard, get_apply_memory

GIB = 1024**3
ROWS = [
    (0, 0, 10, 1, 1 * GIB, 8 * GIB),
    (1, 0, 10, 1, 3 * GIB, -1),
    (2, 1, 10, 1, 2 * GIB, 4 * GIB),
    (3, 1, 10, 1, 6 * GIB, -1),
    (0, 0, 12, 3, 4 * GIB, 0),
    (2, 1, 12, 3, 2 * GIB, 3 * GIB),
]


def write_trace(path, rows=None):
    with h5py.File(path, "w") as handle:
        handle.create_group("instrumentation")
        if rows is not None:
            dtype = [(c, "i4" if c in {"rank", "node"} else "i8")
                     for c in COLUMNS]
            handle[DATASET] = np.array(rows, dtype=dtype)


class ApplyMemoryTests(unittest.TestCase):
    def test_reads_shared_and_split_files_without_requiring_events(self):
        with TemporaryDirectory() as tmp:
            directory = Path(tmp)
            shared = directory / "shared.h5"
            write_trace(shared, ROWS)
            for rank in range(4):
                write_trace(directory / f"split_{rank}.h5",
                            [r for r in ROWS if r[0] == rank])
            write_trace(directory / "split_4.h5")
            common = load_apply_memory(shared)
            split = load_apply_memory(directory / "split")
            self.assertEqual(len(common), len(ROWS))
            ordered = common.sort_values(
                ["rank", "transition_nr"], ignore_index=True,
            )
            pd.testing.assert_frame_equal(ordered, split)
            self.assertEqual(len(load_apply_memory(directory / "split_0.h5")),
                             2)

    def test_legacy_and_cache_invalidation(self):
        with TemporaryDirectory() as tmp:
            path = Path(tmp) / "trace.h5"
            write_trace(path)
            empty = get_apply_memory(str(path))
            self.assertTrue(empty.empty)
            self.assertEqual(list(empty.columns), COLUMNS)
            write_trace(path, ROWS)
            self.assertEqual(len(get_apply_memory(str(path))), len(ROWS))

    def test_figures_show_rank_distribution_and_node_leaders(self):
        rows = pd.DataFrame(ROWS, columns=COLUMNS)
        before = rows.copy(deep=True)
        minimum, maximum, median, rank = heap_figure(rows, [1]).data
        self.assertEqual(list(median.x), [1, 2, 3])
        np.testing.assert_equal(minimum.y, [1, np.nan, 2])
        np.testing.assert_equal(maximum.y, [6, np.nan, 4])
        np.testing.assert_equal(median.y, [2.5, np.nan, 3])
        self.assertEqual((rank.name, list(rank.y)), ("Rank 1", [3]))
        node, = node_figure(rows, [0]).data
        self.assertEqual(node.name, "Node 0")
        np.testing.assert_equal(node.y, [8, np.nan, 0])
        self.assertFalse(node_figure(rows, [99]).data)
        pd.testing.assert_frame_equal(rows, before)

    def test_callbacks_only_read_active_trace_on_memory_page(self):
        with patch("dashboard.get_apply_memory") as get_samples:
            app = create_dashboard(".")
            callbacks = app.callback_map

            def callback(output):
                return next(v["callback"].__wrapped__
                            for k, v in callbacks.items() if output in k)

            select = callback("heap-ranks.options")
            draw = callback("heap-memory-content.children")
            with self.assertRaises(PreventUpdate):
                select("filters", "one", "two", 2, [], None)
            with self.assertRaises(PreventUpdate):
                draw("traces", "one", "two", 2, [], None)
            get_samples.assert_not_called()

            rows = pd.DataFrame(ROWS, columns=COLUMNS)
            get_samples.return_value = rows
            selectors = select("memory", "one", "two", 2, [1], None)
            self.assertEqual(selectors[1], [1])
            self.assertEqual(selectors[4], [0, 1])
            heap, node = draw("memory", "one", "two", 2, [1], [1])
            self.assertEqual(heap.figure.data[-1].name, "Rank 1")
            self.assertEqual(node.figure.data[0].name, "Node 1")
            get_samples.assert_called_with("two")

            get_samples.return_value = rows.iloc[:0]
            legacy = draw("memory", "legacy", None, 1, [], None)
            for part in legacy:
                self.assertIn("unavailable", part.children)
            self.assertIn("shared-memory-content.children", callbacks)
