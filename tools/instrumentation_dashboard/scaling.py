"""Strong-scaling series for comparable instrumentation traces."""
from functools import lru_cache
from hashlib import sha256
from pathlib import Path
from statistics import median

from analysis import _selected_phase_rows
from experiments import by_path


def configuration(run):
    return {k: v for k, v in run["params"].items()
            if k not in ("nodes", "tasks")}


def layout_size(run):
    params = run["params"]
    return int(params["nodes"]) * int(params["tasks"])


def scaling_series(catalog, first, second):
    """Find both families, merging only identical non-placement parameters."""
    groups = (catalog or {}).get("groups", {})
    series = {}
    for number, path in enumerate((first, second), 1):
        if not path:
            continue
        for name, runs in groups.items():
            selected = by_path(runs, path)
            if not selected:
                continue
            params = configuration(selected)
            key = (name, tuple(sorted(params.items())))
            if key not in series:
                series[key] = {
                    "name": name, "params": params, "selected": {},
                    "runs": sorted([r for r in runs
                                    if configuration(r) == params],
                                   key=layout_size),
                }
            series[key]["selected"][number] = path
            break
    return list(series.values())


def scalable(series):
    return any(len({layout_size(r) for r in s["runs"]}) > 1 for s in series)


def rank_filter(selected, rows):
    # All means all on each run, not the IDs present on the active trace.
    available = {r["id"] for r in rows or []}
    chosen = set(selected or [])
    if available and chosen == available:
        return None
    return tuple(sorted(chosen))


def measure(events, phase_data, names, selected, ranks, bounds):
    """Use the step plot's critical-rank metric within the selected scope."""
    calls = events.loc[events.label.eq("apply_total"), [
        "transition_nr", "rank", "step", "caller", "duration_ms",
    ]]
    total_ranks = events["rank"].nunique()
    calls = calls[calls.caller.isin(names)]
    if bounds is not None:
        calls = calls[calls.step.between(*bounds)]
    if ranks is not None:
        calls = calls[calls["rank"].isin(ranks)]
    if selected is not None:
        keys = ["transition_nr", "rank"]
        phases = _selected_phase_rows(phase_data, selected)
        durations = phases.groupby(keys, as_index=False).duration_ms.sum()
        calls = calls.drop(columns="duration_ms").merge(durations, on=keys)
    if calls.empty:
        return None
    keys = ["step", "caller", "transition_nr"]
    critical = calls.groupby(keys).duration_ms.max()
    steps = critical.groupby(level="step").sum()
    # Compare call multiplicities, not run-specific transition numbers.
    work = critical.groupby(level=["step", "caller"]).size()
    signature = sha256(work.to_json().encode()).digest()
    return {
        "ranks": int(total_ranks), "used": int(calls["rank"].nunique()),
        "steps": len(steps), "calls": len(critical), "work": signature,
        "time": float(steps.mean()),
    }


def cached_measure(signature, get_trace, get_phases):
    # Retain only scalar summaries across filters, never all raw runs.
    @lru_cache(maxsize=256)
    def compute(key, names, selected, ranks, bounds):
        path = key[0]
        events = get_trace(path)
        data = get_phases(path) if selected is not None else None
        return measure(events, data, names, selected, ranks, bounds)

    def read(path, names, selected, ranks, bounds):
        return compute(signature(path), names, selected, ranks, bounds)

    return read


def summarize(series, read, names, selected, ranks, bounds):
    """Keep individual runs visible and normalize against the smallest size."""
    points = []
    warnings = []
    for run in series["runs"]:
        path = run["path"]
        label = Path(path).name
        try:
            stats = read(path, names, selected, ranks, bounds)
        except (OSError, ValueError, KeyError) as exc:
            warnings.append(f"{label}: {exc}")
            continue
        if not stats:
            warnings.append(f"{label}: no matching calls or ranks.")
            continue
        if stats["ranks"] != layout_size(run):
            warnings.append(f"{label}: using recorded rank count "
                            f"({stats['ranks']}) instead of filename size.")
        markers = [str(n) for n, p in series["selected"].items() if p == path]
        points.append({**stats, "file": label, "selected": ", ".join(markers),
                       "nodes": run["params"]["nodes"],
                       "tasks": run["params"]["tasks"]})
    if not points:
        return [], warnings
    points.sort(key=lambda p: p["ranks"])
    base = points[0]["ranks"]
    reference = [p for p in points if p["ranks"] == base]
    baseline = median(p["time"] for p in reference)
    workloads = {p["work"] for p in reference}
    for point in points:
        point["speedup"] = point["efficiency"] = None
        if workloads != {point["work"]}:
            warnings.append(f"{point['file']}: different steps or calls; "
                            "no speedup or efficiency reported.")
        elif baseline > 0 and point["time"] > 0:
            point["speedup"] = baseline / point["time"]
            point["efficiency"] = 100 * point["speedup"] * base / point["ranks"]
    return points, warnings
