"""Rank-local setup and initialization measurements, independent of steps."""
import numpy as np
import pandas as pd

from event_views import LEGACY_BARRIERS, TIMINGS


PHASE_NAMES = {
    "model_setup": "Model setup",
    "init_total": "Finish initialization",
    "init_prepare": "Preparation",
    "partition_graph": "Graph construction",
    "partition_compute": "Partitioning",
    "partition_remap": "ID remapping",
    "distribute": "Distribution",
    "sendagents": "Agent distribution",
    "join_idmapping_keys": "ID mapping exchange",
    "join_idmapping_values": "ID mapping exchange",
    "sendedges": "Edge distribution",
    "raster_bcast": "Raster broadcast",
    "init_finalize": "Finalization",
}
CONTAINERS = {"model_setup", "init_total", "distribute"}
COUNTERS = [f"{name}_ns" for name in TIMINGS]
PAYLOAD = {
    "sendagents": "agent_init_alltoallv",
    "sendedges": "edge_add_alltoallv",
}
VOLUMES = ["send_bytes", "recv_bytes", "send_items", "recv_items"]
MIB = 1024 ** 2


def init_events(events):
    mask = events.context.isin(["setup", "init"])
    data = events.loc[mask].copy()
    # The transition counter changes inside finish_init!, even within a
    # single enclosing interval. Only rank and local time define nesting.
    data.sort_values(["rank", "start_ns", "dur_ns"],
                     ascending=[True, True, False], inplace=True,
                     ignore_index=True)
    data["end_ns"] = data.start_ns + data.dur_ns
    data["start_ms"] = (data.start_ns - data.groupby("rank").start_ns
                        .transform("min")) / 1e6
    data.loc[data.label.isin(LEGACY_BARRIERS), "label"] = "barrier"
    return data


def overview(data):
    """Form per-rank totals before taking maxima; never sum parent and child."""
    result = {"Ranks": data["rank"].nunique()}
    if data.empty:
        return result
    ranks = data.groupby("rank")
    span = ranks.end_ns.max() - ranks.start_ns.min()
    result["Recorded span (ms)"] = span.max() / 1e6
    for label in ("model_setup", "init_total", "distribute"):
        rows = data[data.label == label]
        if rows.empty:
            continue
        title = PHASE_NAMES[label]
        result[f"{title} (ms)"] = rows.duration_ms.max()
        if label != "distribute":
            for key, name in TIMINGS.items():
                values = rows[f"{key}_ns"]
                if values.notna().all():
                    result[f"{title} · {name} (ms)"] = values.max() / 1e6
    part = data[data.label.str.startswith("partition_")]
    if not part.empty:
        totals = part.groupby("rank").duration_ms.sum()
        result["Partition work (ms)"] = totals.max()
    result["Recorded sent (MiB)"] = data.send_bytes.sum() / MIB
    result["Recorded received (MiB)"] = data.recv_bytes.sum() / MIB
    return result


def _name(row):
    if row.label == "user_phase":
        return f"Setup · {row.caller}"
    if row.kind == "diagnostic_barrier":
        return "Diagnostic barrier"
    return PHASE_NAMES.get(row.label, row.label)


def breakdown(data):
    """Keep outermost named work and split wrappers into uncovered gaps.

    Assign each nested communication record to its enclosing displayed phase.
    Gaps have a duration but no measured counter values. Do not invent spans
    between disconnected root events in older traces.
    """
    records = []
    stack = []
    depths = []
    names = []

    def gap(parent, end):
        start = parent["cursor"]
        if parent["owner"] is None and not parent["children"]:
            row = parent["row"]
            records.append({
                "rank": row.rank, "phase": _name(row),
                "start_ms": row.start_ms, "duration_ms": row.duration_ms,
                "send_bytes": row.send_bytes,
                **{c: getattr(row, c) for c in COUNTERS},
            })
        elif parent["owner"] is None and end > start:
            row = parent["row"]
            records.append({
                "rank": row.rank, "phase": f"Other · {_name(row)}",
                "start_ms": row.start_ms + (start - row.start_ns) / 1e6,
                "duration_ms": (end - start) / 1e6, "send_bytes": 0,
                **dict.fromkeys(COUNTERS, np.nan),
            })

    for row in data.itertuples():
        while stack:
            parent = stack[-1]["row"]
            if (row.rank == parent.rank and row.start_ns < parent.end_ns
                    and row.end_ns <= parent.end_ns):
                break
            gap(stack.pop(), parent.end_ns)
        depths.append(len(stack))
        phase = _name(row)
        names.append(phase)
        owner = None
        if stack:
            parent = stack[-1]
            parent["children"] = True
            gap(parent, row.start_ns)
            parent["cursor"] = row.end_ns
            owner = parent["owner"]
        if owner is None and row.label not in CONTAINERS:
            owner = {
                "rank": row.rank, "phase": phase, "start_ms": row.start_ms,
                "duration_ms": row.duration_ms, "send_bytes": 0,
                **{c: getattr(row, c) for c in COUNTERS},
            }
            records.append(owner)
        if owner is not None:
            owner["send_bytes"] += row.send_bytes
        stack.append({"row": row, "cursor": row.start_ns, "owner": owner,
                      "children": False})
    while stack:
        gap(stack[-1], stack[-1]["row"].end_ns)
        stack.pop()
    detail = data.assign(depth=depths, phase=names)
    return pd.DataFrame.from_records(records), detail


def phase_stats(parts):
    """Repeated intervals form one observation per participating rank."""
    totals = parts.groupby(["phase", "rank"], sort=False).duration_ms.sum()
    grouped = totals.groupby(level=0, sort=False)
    stats = grouped.agg(["size", "mean", "max"])
    stats.columns = ["Ranks", "Mean (ms)", "Max (ms)"]
    groups = parts.groupby("phase", sort=False)
    duration = groups.duration_ms.sum().replace(0, np.nan)
    for key, name in TIMINGS.items():
        counter = groups[f"{key}_ns"]
        ns = counter.sum().where(counter.count() == groups.size())
        stats[f"{name} (%)"] = ns / 1e4 / duration
    stats["Sent (MiB)"] = groups.send_bytes.sum() / MIB
    return stats.rename_axis("Phase").reset_index()


def type_values(data, label):
    """Time the wrapper, but count only payloads, not count exchanges."""
    keys = ["rank", "type"]
    init = data[data.context == "init"]
    work = init[init.label == label].groupby(keys)
    values = work.duration_ms.sum().to_frame()
    ns = work.compile_ns.sum().where(work.compile_ns.count() == work.size())
    values["compile_ms"] = ns / 1e6
    payload = init[init.label == PAYLOAD[label]].groupby(keys)
    return values.join(payload[VOLUMES].sum(), how="outer").reset_index()


def type_stats(values):
    groups = values.groupby("type")
    stats = groups[["send_items", "send_bytes"]].sum(min_count=1)
    stats["send_bytes"] /= MIB
    stats.columns = ["Sent items", "Sent (MiB)"]
    received = groups.recv_items
    stats["Max received"] = received.max()
    stats["Mean received"] = received.mean()
    stats["Max / mean"] = received.max() / received.mean().replace(0, np.nan)
    return stats.rename_axis("Type").reset_index()
