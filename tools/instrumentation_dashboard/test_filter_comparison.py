"""Exercise the shared Filters display mode through its Dash callbacks."""

import unittest
from unittest.mock import patch

import pandas as pd
from dash import no_update

from analysis import SHARES
from dashboard import create_dashboard


MEAN = "Mean phase (ms)"
GC = SHARES["gc_ms"]


def trace(calls):
    events, phases = [], []
    for number, (step, name, ranks) in enumerate(calls, start=1):
        for rank, (duration, gc) in ranks.items():
            keys = {"transition_nr": number, "rank": rank}
            phases.append(dict(keys, phase="transition", duration_ms=duration,
                               gc_ms=gc, compile_ms=0, recompile_ms=0))
            for label in ("apply_total", "transition"):
                events.append(dict(
                    keys, label=label, step=step, caller=name, context="apply",
                    kind="phase", send_bytes=0, recv_bytes=0,
                    duration_ms=duration, type="agent",
                ))
    return pd.DataFrame(events), pd.DataFrame(phases)


def cells(total):
    return {
        header.children: cell.children
        for header, cell in zip(*(part.children.children
                                  for part in total.children))
    }


class FilterComparisonTests(unittest.TestCase):
    def setUp(self):
        first = trace([
            (1, "core", {0: (10, 1), 1: (30, 9), 2: (10, 0)}),
            (1, "only first", {0: (3, 0)}),
            (2, "core", {0: (0.001, 0)}),
        ])
        second = trace([
            (1, "core", {0: (20, 8), 1: (10, 1), 3: (15, 3)}),
            (1, "only second", {0: (2, 0)}),
            (2, "core", {0: (0.002, 0)}),
        ])
        traces = {"one": first, "two": second}
        self.enterContext(patch(
            "dashboard.get_trace", side_effect=lambda path: traces[path][0],
        ))
        self.enterContext(patch(
            "dashboard.get_phases", side_effect=lambda path: traces[path][1],
        ))
        self.app = create_dashboard(".")
        self.callbacks = self.app.callback_map

    def callback(self, output):
        return next(v["callback"].__wrapped__
                    for k, v in self.callbacks.items() if output in k)

    def test_phase_modes_and_single_trace_fallback(self):
        phase = self.callback("phase-table.data")
        rows, columns = phase("one", "two", 2, "1", "delta")
        row = next(r for r in rows if r["id"] == "transition")
        self.assertAlmostEqual(row[MEAN], -5.5)
        self.assertAlmostEqual(row[GC], 100 * (12 / 47 - 10 / 53))
        missing = next(r for r in rows if r["id"] == "prepare_read")
        self.assertIsNone(missing[GC])
        headers = {c["id"]: c for c in columns}
        self.assertEqual(headers[GC]["name"], "Δ GC share (pp)")
        self.assertEqual(headers[GC]["type"], "numeric")

        relative, _ = phase("one", "two", 1, "1", "relative")
        row = next(r for r in relative if r["id"] == "transition")
        self.assertAlmostEqual(row[MEAN], 100 * -5.5 / 16.5)
        self.assertIsNone(row[GC])
        self.assertEqual([r["id"] for r in rows], [r["id"] for r in relative])

        single = phase("one", None, 2, "1", "delta")
        self.assertEqual(single, phase("one", None, 1, "1", "active"))
        options = self.callback("filter-table-mode.options")
        self.assertEqual(options("one", None)[1], "active")
        self.assertTrue(all(o["disabled"] for o in options("one", None)[0][1:]))
        self.assertIs(options("one", "two")[1], no_update)

        small, _ = phase("one", "two", 1, "2", "relative")
        small_row = next(r for r in small if r["id"] == "transition")
        self.assertEqual(small_row[MEAN], 100)

    def test_transition_comparison_and_aggregate_then_compare(self):
        args = ("one", "two", 1, ["transition"])
        transition = self.callback("transition-table.data")
        rows = transition(*args, "1", "relative")[0]
        by_name = {r["id"]: r for r in rows}
        self.assertEqual(set(by_name), {"core", "only first", "only second"})
        self.assertAlmostEqual(by_name["core"][MEAN], -100 / 3)
        self.assertIsNone(by_name["core"]["Apply sent (MiB)"])
        self.assertIsNone(by_name["only first"][MEAN])
        self.assertIsNone(by_name["only second"][MEAN])

        totals = self.callback("transition-total.children")
        phase, total = totals(*args, list(by_name), "1", "filters", "delta")
        self.assertEqual(cells(phase)[f"Δ {MEAN}"], "-5.5")
        # The unmatched transitions contribute to their own trace's total.
        self.assertEqual(cells(total)[f"Δ {MEAN}"], "-11")
        self.assertEqual(cells(total)["Δ GC share (pp)"], "+6.664")

    def test_rank_comparison_serializes_only_scalar_cells(self):
        key = next(k for k in self.callbacks if "rank-table.data" in k)
        values = ["one", "two", 1, ["transition"], ["core"], "1", "delta"]
        response = self.app.server.test_client().post(
            "/_dash-update-component", json={
                "output": key,
                "outputs": [
                    {"id": "rank-table", "property": prop}
                    for prop in ("data", "columns")
                ],
                "inputs": [
                    dict(spec, value=value)
                    for spec, value in zip(
                        self.callbacks[key]["inputs"], values,
                    )
                ],
                "state": [],
                "changedPropIds": ["filter-table-mode.value"],
            },
        )
        self.assertEqual(response.status_code, 200)
        rows = response.get_json()["response"]["rank-table"]["data"]
        self.assertEqual([row[MEAN] for row in rows], [10, -20, None])
        for row in rows:
            for field, value in row.items():
                self.assertIsInstance(
                    value, (type(None), str, int, float, bool), field,
                )

    def test_rank_matching_selection_and_weighted_totals(self):
        ranks = self.callback("rank-table.data")
        args = (["transition"], ["core"], "1", "delta")
        rows, _ = ranks("one", "two", 1, *args)
        self.assertEqual([r["id"] for r in rows], [0, 1, 2])
        self.assertEqual([r[MEAN] for r in rows], [10, -20, None])
        other, _ = ranks("one", "two", 2, *args)
        self.assertEqual([r["id"] for r in other], [0, 1, 3])
        self.assertEqual([r[MEAN] for r in other], [10, -20, None])

        select = self.callback("rank-table.selected_rows")
        state = {"path": "one", "all": 0, "none": 0}
        self.assertEqual(select(0, 0, rows, [1], "one", "two", 1, state)[1],
                         [1])
        total = self.callback("rank-total.children")
        expected = {f"Δ {MEAN}": "-5", "Δ GC share (pp)": "+5"}
        for active, records in enumerate((rows, other), start=1):
            result = cells(total(records, [0, 1], active, "delta"))
            self.assertEqual({key: result[key] for key in expected}, expected)
        relative, _ = ranks("one", "two", 1, *args[:-1], "relative")
        result = cells(total(relative, [0, 1], 1, "relative"))
        self.assertEqual(result["Δ Mean phase (%)"], "-25")
        self.assertEqual(result["Δ GC share (%)"], "—")
