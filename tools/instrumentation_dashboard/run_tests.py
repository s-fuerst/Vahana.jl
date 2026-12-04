"""Generate instrumentation fixtures once, then run the dashboard suite."""
import argparse
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import h5py


HERE = Path(__file__).resolve().parent
PROJECT = Path(os.environ.get("VAHANA_PROJECT", HERE.parents[1])).resolve()


def split_shared_traces(directory):
    """Convert shared traces to rank files to exercise split-file readers."""
    for name in ("InstrumentationExample", "InstrumentationNeighborhoods"):
        shared = directory / f"{name}.h5"
        if not shared.is_file():
            continue
        with h5py.File(shared, "r") as source:
            group = source["instrumentation"]
            data = group["events"][:]
            for rank in range(3):
                part = data[data["rank"] == rank]
                target = directory / f"{name}_{rank}.h5"
                with h5py.File(target, "w") as output:
                    result = output.create_group("instrumentation")
                    for key, value in group.attrs.items():
                        result.attrs[key] = value
                    result.attrs["n_events_per_rank"] = [len(part)]
                    result.attrs["displace"] = [0]
                    result.create_dataset("events", data=part)
        shared.unlink()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--split", action="store_true", help=(
        "convert generated shared files to rank-split files before testing"))
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="vahana-dashboard-tests-") as tmp:
        work = Path(tmp).resolve()
        command = [
            os.environ.get("MPIEXECJL", "mpiexecjl"), "-n", "3",
            os.environ.get("JULIA", "julia"), f"--project={PROJECT}",
            str(HERE / "generate_test_traces.jl"),
        ]
        subprocess.run(command, cwd=work, check=True)
        if args.split:
            split_shared_traces(work / "h5")
        os.environ["VAHANA_DASHBOARD_TRACE_DIR"] = str(work / "h5")
        suite = unittest.defaultTestLoader.discover(
            str(HERE), pattern="test_*.py"
        )
        result = unittest.TextTestRunner(verbosity=2).run(suite)
        return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    sys.exit(main())
