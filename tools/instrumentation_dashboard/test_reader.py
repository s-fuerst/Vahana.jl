"""Reader tests against generated Vahana instrumentation traces."""
from pathlib import Path
import tempfile
import unittest

import h5py
import numpy as np

from analysis import PHASES, phases, transition_summary
from event_views import filter_events
from fast_reader import load_trace
from hdf5_reader import load_instrumentation_hdf5
from test_fixtures import records, trace


SAMPLE_FILE = trace("InstrumentationExample")
NEIGHBORHOODS = trace("InstrumentationNeighborhoods")


class HDF5ReaderTests(unittest.TestCase):
    def test_reads_real_vahana_file(self):
        frame = load_instrumentation_hdf5(SAMPLE_FILE)
        self.assertEqual(sorted(frame["rank"].unique().tolist()), [0, 1, 2])
        self.assertEqual(sorted(frame["transition_nr"].unique().tolist()), [1, 2])
        for label in ("apply_total", "transition"):
            self.assertEqual(int((frame["label"] == label).sum()), 6)
        self.assertNotIn("transition_stats", set(frame["label"]))
        self.assertEqual(set(frame.loc[frame.label == "transition", "type"]),
                         {"A1"})
        self.assertEqual(frame.attrs["mpi_size"], 3)

    def test_accepts_base_filename_without_h5_suffix(self):
        base = SAMPLE_FILE.with_suffix("")
        self.assertEqual(len(load_instrumentation_hdf5(base)),
                         len(load_instrumentation_hdf5(SAMPLE_FILE)))

    def test_reads_per_rank_hdf5_files_from_base_name(self):
        data, attrs = records(SAMPLE_FILE)
        with tempfile.TemporaryDirectory() as temporary:
            base = Path(temporary).resolve() / "parallel_run"
            for rank in (0, 1, 2):
                part = data[data["rank"] == rank]
                with h5py.File(f"{base}_{rank}.h5", "w") as output:
                    group = output.create_group("instrumentation")
                    for key, value in attrs.items():
                        group.attrs[key] = value
                    group.attrs["n_events_per_rank"] = [len(part)]
                    group.attrs["displace"] = [0]
                    group.create_dataset("events", data=part)
            frame = load_instrumentation_hdf5(base)
            actual = load_trace(base)
            expected = load_instrumentation_hdf5(SAMPLE_FILE)
            self.assertEqual(len(frame.attrs["source_files"]), 3)
            self.assertEqual(frame["rank"].value_counts().to_dict(),
                             expected["rank"].value_counts().to_dict())
            self.assertEqual(actual["label"].tolist(), frame["label"].tolist())

    def test_compiler_counters(self):
        data, attrs = records(SAMPLE_FILE)
        self.assertGreaterEqual(attrs["format_version"], 9)
        for field in ("gc_pauses", "gc_full_sweeps"):
            data[field] = 2
            data[field][0] = -1
        data["allocated_bytes"] = 4096
        data["allocated_bytes"][0] = -1
        data["compile_ns"] = 2_000_000
        data["recompile_ns"] = 0
        data["compile_ns"][0] = -1
        data["recompile_ns"][0] = -1
        with tempfile.TemporaryDirectory() as temporary:
            path = Path(temporary) / "compiler.h5"
            with h5py.File(path, "w") as output:
                group = output.create_group("instrumentation")
                for name, value in attrs.items():
                    group.attrs[name] = value
                group.create_dataset("events", data=data)
            for reader in (load_trace, load_instrumentation_hdf5):
                frame = reader(path)
                for field in ("gc_pauses", "gc_full_sweeps"):
                    self.assertEqual(frame[field].isna().sum(), 1)
                    self.assertTrue(frame[field].dropna().eq(2).all())
                self.assertEqual(frame.allocated_bytes.isna().sum(), 1)
                self.assertEqual(frame.allocated_bytes.dropna().min(), 4096)
                self.assertEqual(frame.compile_ns.isna().sum(), 1)
                self.assertEqual(frame.recompile_ns.isna().sum(), 1)
                self.assertEqual(frame.compile_ns.dropna().min(), 2_000_000)
                self.assertEqual(frame.recompile_ns.dropna().max(), 0)

    def test_infers_rank_for_legacy_compound_without_rank_field(self):
        data, attrs = records(SAMPLE_FILE)
        omitted = {"rank", "compile_ns", "recompile_ns", "allocated_bytes",
                   "gc_pauses", "gc_full_sweeps"}
        names = [name for name in data.dtype.names if name not in omitted]
        dtype = np.dtype([(name, data.dtype.fields[name][0]) for name in names])
        legacy = np.empty(len(data), dtype=dtype)
        for name in names:
            legacy[name] = data[name]
        counts = [int((data["rank"] == rank).sum()) for rank in range(3)]
        with tempfile.TemporaryDirectory() as temporary:
            target = Path(temporary) / "legacy.h5"
            with h5py.File(target, "w") as output:
                group = output.create_group("instrumentation")
                for name, value in attrs.items():
                    group.attrs[name] = value
                group.attrs["n_events_per_rank"] = counts
                group.attrs["displace"] = np.cumsum([0] + counts[:-1])
                group.create_dataset("events", data=legacy)
            for reader in (load_trace, load_instrumentation_hdf5):
                frame = reader(target)
                self.assertEqual(frame["rank"].value_counts().to_dict(),
                                 dict(enumerate(counts)))
                self.assertTrue(frame.allocated_bytes.isna().all())
                self.assertTrue(frame.gc_pauses.isna().all())
                self.assertTrue(frame.gc_full_sweeps.isna().all())
                self.assertTrue(frame.compile_ns.isna().all())
                self.assertTrue(frame.recompile_ns.isna().all())

    def test_neighborhood_trace(self):
        old = load_instrumentation_hdf5(NEIGHBORHOODS)
        fast = load_trace(NEIGHBORHOODS)
        self.assertEqual(old["label"].tolist(), fast["label"].tolist())
        self.assertEqual(set(fast["rank"]), {0, 1, 2})
        self.assertEqual(set(fast["transition_nr"]), set(range(1, 6)))
        cell = {
            "cell_collect_pack", "cell_exchange", "cell_index_plan",
            "cell_shared_alloc", "cell_index_fill", "cell_publish",
        }
        random = {
            "random_collect_local", "random_shared_alloc",
            "random_exchange_ids", "random_shared_publish",
        }
        families = {
            "dense_query": ("prepare_spatial", cell),
            "sparse_query": ("prepare_spatial", cell),
            "auto_query": ("prepare_spatial", cell | {"cell_layout_select"}),
            "random_projected": ("prepare_random", random | {
                "random_exchange_projections"}),
            "random_ids": ("prepare_random", random),
        }
        self.assertEqual(set(fast.caller), set(families))
        data = phases(fast)
        for caller, (parent, distinctive) in families.items():
            with self.subTest(caller=caller):
                subset = fast[fast.caller == caller]
                self.assertEqual(subset.transition_nr.nunique(), 1)
                for rank in range(3):
                    local = subset[subset['rank'] == rank]
                    labels = set(local.label)
                    self.assertTrue(distinctive <= labels, distinctive - labels)
                    self.assertIn(parent, labels)
                    self.assertIn("finish_random" if parent == "prepare_random"
                                  else "finish_spatial", labels)
                    if caller == "random_ids":
                        self.assertNotIn("random_exchange_projections", labels)
                    if caller in ("dense_query", "sparse_query"):
                        self.assertNotIn("cell_layout_select", labels)
                    nr = int(local.transition_nr.iloc[0])
                    actual = data[(data.transition_nr == nr) &
                                  (data['rank'] == rank)].set_index("phase")
                    selected = distinctive & set(actual.index)
                    self.assertIn(parent, actual.index)
                    for label in selected | {parent}:
                        expected = local.loc[local.label == label,
                                             "duration_ms"].sum()
                        self.assertAlmostEqual(actual.loc[label, "duration_ms"],
                                               expected)
                selected = [parent] + sorted(distinctive & set(PHASES))
                filtered = filter_events(fast, [caller], [parent], [0, 1, 2],
                                         None)
                self.assertEqual(set(filtered.caller), {caller})
                for rank in range(3):
                    labels = set(filtered.loc[filtered['rank'] == rank, "label"])
                    self.assertTrue(distinctive <= labels, distinctive - labels)
                children = sorted(distinctive & set(PHASES))
                if children:
                    child_summary = transition_summary(
                        fast, [caller], children, data).iloc[0]
                    child_expected = subset[subset.label.isin(children)].groupby(
                        "rank").duration_ms.sum().max()
                    self.assertEqual(child_summary["Calls"], 1)
                    self.assertEqual(child_summary["Mean phase (ms)"],
                                     round(child_expected, 2))
                parent_only = transition_summary(fast, [caller], [parent], data)
                combined = transition_summary(fast, [caller], selected, data)
                self.assertEqual(combined.iloc[0]["Calls"], 1)
                self.assertEqual(combined.iloc[0]["Mean phase (ms)"],
                                 parent_only.iloc[0]["Mean phase (ms)"])
                expected = subset[subset.label == parent].groupby(
                    "rank").duration_ms.sum().max()
                self.assertEqual(combined.iloc[0]["Mean phase (ms)"],
                                 round(expected, 2))


if __name__ == "__main__":
    unittest.main()
