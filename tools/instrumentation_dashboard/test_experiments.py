"""Filename grammar, sparse configurations and optional comparisons."""
import unittest

from experiments import (
    comparison_key, experiments, parameters, parse_run, run_options, values,
)
from trace_controls import catalog_for, guided_selection


def files(*names):
    return [{"value": name, "label": name} for name in names]


class ExperimentTests(unittest.TestCase):
    def test_parse(self):
        run = parse_run("test-halo1-config1-nodes4-tasks32-backend-halo-"
                        "index-dense-part-equal_9764503.h5")
        self.assertEqual(run["name"], "test-halo1-config1")
        self.assertEqual(run["job"], "9764503")
        self.assertEqual(run["params"], {
            "nodes": "4", "tasks": "32", "backend": "halo",
            "index": "dense", "part": "equal",
        })
        for name in ["no-tasks-nodes2", "no-nodes-tasks4", "nodes2-tasks4",
                     "x-nodes2-tasks4-a", "x-nodes2-tasks4-nodes-4",
                     "x-nodes2-tasks4-a-b-a-c", "x-nodes2-tasks4-a-",
                     "x-nodes1-tasks-ab", "x-nodes-tasks4"]:
            with self.subTest(name=name):
                self.assertIsNone(parse_run(name + ".h5"))

    def test_mixed_directory_and_manual_mode(self):
        paths = files("a.h5", "b-nodes1-tasks1.h5",
                      "c-nodes2-tasks1-rate-0.8.h5")
        catalog = catalog_for(paths, "/", None, None)
        self.assertEqual(catalog["experiment"], "b")
        self.assertEqual(set(catalog["groups"]), {"b", "c"})
        self.assertEqual(len(catalog["files"]), 3)
        manual = catalog_for(paths, "/", "a.h5", None)
        self.assertEqual(manual["experiment"], "")
        self.assertEqual(manual["first"], "a.h5")
        other = catalog_for(paths, "/", paths[1]["value"], paths[2]["value"])
        self.assertEqual(other["experiment"], "")
        self.assertEqual(catalog_for(files("a.h5"), "/", None, None)["groups"],
                         {})

    def test_sparse_grid(self):
        runs = experiments(files(
            "x-nodes1-tasks2-mode-a.h5", "x-nodes1-tasks32-mode-a.h5",
            "x-nodes4-tasks32-mode-a.h5", "x-nodes1-tasks8.h5",
        ))["x"]
        self.assertEqual(parameters(runs), ["nodes", "tasks", "mode"])
        self.assertEqual(values(runs, "tasks"), ["2", "8", "32"])
        self.assertEqual(values(runs, "mode"), ["", "a"])
        first, second = [r["path"] for r in runs[:2]]
        self.assertEqual(comparison_key(runs, first, second, "nodes"), "tasks")
        config, options, a, b = guided_selection(
            runs, "nodes", first, second, {}, "variable",
        )
        self.assertEqual(config, {"tasks": "32", "mode": "a"})
        self.assertEqual([o["label"] for o in options], ["1", "4"])
        self.assertNotEqual(a, b)
        config, options, a, b = guided_selection(
            runs, "tasks", first, "", {"nodes": "4", "mode": "a"},
            {"type": "fixed-param", "key": "nodes"},
        )
        self.assertEqual(config["nodes"], "4")
        self.assertEqual(len(options), 1)
        self.assertFalse(b)

    def test_repeat_jobs_and_split_files(self):
        name = "x-nodes1-tasks2"
        runs = experiments(files(name + "_24.h5", name + "_25.h5"))["x"]
        options = run_options(runs, "tasks")
        self.assertEqual([o["label"] for o in options], ["2 · 24", "2 · 25"])
        runs = experiments(files(name + "_0.h5", name + "_1.h5", name))["x"]
        self.assertEqual([r["path"] for r in runs], [name])
