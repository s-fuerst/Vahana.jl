"""Aggregation and figure helpers shared by dashboard pages."""
from __future__ import annotations
from itertools import groupby
from operator import attrgetter

import numpy as np
import pandas as pd
import plotly.graph_objects as go

TIMINGS = {
    "gc_pause": "GC",
    "compile": "Compilation",
    "recompile": "Recompilation",
}
COUNTER_MS = {"gc_pause": "gc_ms", "compile": "compile_ms",
              "recompile": "recompile_ms"}
SHARES = {COUNTER_MS[k]: f"{name} share (%)" for k, name in TIMINGS.items()}
TIME_COLUMNS = ["duration_ms", *SHARES]


def timing_totals(rows, keys, operation="sum"):
    """Keep a counter missing if any contributing observation is missing."""
    groups = rows.groupby(keys, sort=False)
    values = groups[TIME_COLUMNS]
    result = values.agg(operation)
    return result.where(values.count().eq(groups.size(), axis=0))


def timing_shares(totals):
    duration = totals.duration_ms.replace(0, np.nan)
    return totals[list(SHARES)].div(duration, axis=0).mul(100).rename(
        columns=SHARES,
    )


def _with_counters(events):
    values = {}
    for key, column in COUNTER_MS.items():
        values[column] = events.get(f"{key}_ns", np.nan) / 1e6
    return events.assign(**values)


PRE_PHASES = [
    "prepare_read", "prepare_write", "prepare_spatial", "prepare_random",
]
POST_PHASES = [
    "edges_remove", "edges_add", "finish_read", "finish_write",
    "finish_spatial", "finish_random",
]
CELL_PHASES = [
    "cell_layout_select", "cell_collect_pack", "cell_exchange",
    "cell_index_plan", "cell_shared_alloc", "cell_index_fill", "cell_publish",
]
RANDOM_PHASES = [
    "random_collect_local", "random_shared_alloc", "random_exchange_ids",
    "random_exchange_projections", "random_shared_publish",
]
PHASES = PRE_PHASES + CELL_PHASES + RANDOM_PHASES + ["transition"] + POST_PHASES
COLLECTIVES = {
    "alltoall", "alltoallv", "allreduce", "win_fence", "allgather", "allgatherv",
}
PLOT_COLORS = [
    "#08786f", "#b94b19", "#636efa", "#ab63fa", "#19d3f3",
    "#ff6692", "#b6e880", "#ff97ff", "#fecb52",
]


# Aggregate phases can contain MPI without a mechanism-level event.
CELL_MPI_PHASES = {
    "cell_exchange", "cell_index_plan", "cell_shared_alloc", "cell_publish",
}

RANDOM_MPI_PHASES = {"random_shared_alloc", "random_shared_publish"}


def _selected_phase_rows(data: pd.DataFrame, selected: list[str]):
    rows = data[data.phase.isin(selected)]
    keys = ["transition_nr", "rank"]
    for parent_phase, children in (
        ("prepare_spatial", CELL_PHASES), ("prepare_random", RANDOM_PHASES),
    ):
        if parent_phase not in selected:
            continue
        parent = rows.loc[rows.phase == parent_phase, keys]
        covered = pd.MultiIndex.from_frame(rows[keys]).isin(
            pd.MultiIndex.from_frame(parent)
        )
        rows = rows.loc[~(rows.phase.isin(children) & covered)]
    return rows


def phases(events: pd.DataFrame) -> pd.DataFrame:
    """Reproduce notebook phase aggregates; exclude barriers and avoid nested local double counts."""
    app = events[
        events.context.eq("apply")
        & events.label.ne("apply_total")
        & ~events.label.str.startswith(("barrier", "ready_wait_"))
    ]
    keys = ["transition_nr", "rank"]
    columns = [*keys, "phase", *TIME_COLUMNS]
    if app.empty:
        return pd.DataFrame(columns=columns).astype(
            {col: float for col in TIME_COLUMNS}
        )
    app = _with_counters(app)
    individual = timing_totals(app, keys + ["label"]).reset_index()
    individual.rename(columns={"label": "phase"}, inplace=True)
    # Sort once, keeping the original order of rank/call groups.
    app["batch"] = app.groupby(keys, sort=False).ngroup()
    app = app.sort_values(
        ["batch", "start_ns", "dur_ns"], ascending=[True, True, False]
    )
    extra = []
    groups = groupby(app.itertuples(index=False), attrgetter(*keys))
    for (nr, rank), items in groups:
        group = list(items)
        labels = {r.label for r in group}
        sync_labels = CELL_MPI_PHASES | RANDOM_MPI_PHASES
        if labels.intersection(CELL_PHASES):
            sync_labels = sync_labels | {"finish_spatial"}
        if "random_shared_alloc" in labels:
            sync_labels = sync_labels | {"finish_random"}
        mpi = [
            r for r in group
            if r.kind in COLLECTIVES or r.label in sync_labels
            or (r.label == "cell_layout_select" and r.send_bytes > 0)
        ]
        mpi_labels = {r.label for r in mpi}
        starts = np.array([r.start_ns for r in mpi])
        ends = np.array([r.start_ns + r.dur_ns for r in mpi])
        earliest_end = np.minimum.accumulate(ends[::-1])[::-1]
        max_end = -1
        top_pos = -1
        rows = []
        for row in group:
            end = int(row.start_ns) + int(row.dur_ns)
            nested = end <= max_end
            if not nested:
                top_pos += 1
            first = np.searchsorted(starts, row.start_ns, side="left")
            sync = (
                row.label in mpi_labels or
                (first < len(starts) and earliest_end[first] <= end)
            )
            rows.append((row, end, nested, top_pos, sync))
            max_end = max(max_end, end)
        transition_positions = [pos for row, _, nested, pos, _ in rows if not nested and row.label == "transition"]
        if not transition_positions:
            continue
        max_local_end = -1
        selected = {"pre_transition": [], "post_transition": []}
        for row, end, _, pos, sync in rows:
            if sync:
                continue
            outer = end > max_local_end
            max_local_end = max(max_local_end, end)
            if not outer:
                continue
            name = "pre_transition" if pos < min(transition_positions) else "post_transition" if pos > max(transition_positions) else None
            if name:
                selected[name].append(row)
        for name, local in selected.items():
            if local:
                extra.append({
                    "transition_nr": nr, "rank": rank, "phase": name,
                    **{c: sum(getattr(r, c) for r in local)
                       for c in TIME_COLUMNS},
                })
    if extra:
        individual = pd.concat([individual, pd.DataFrame(extra)],
                               ignore_index=True)
    return individual[columns]


def transition_summary(
    events: pd.DataFrame, all_names: list[str], phase: str | list[str],
    phase_data: pd.DataFrame, *, rounded: bool = True,
) -> pd.DataFrame:
    selected = [phase] if isinstance(phase, str) else phase
    metadata = events.loc[events.label == "apply_total", ["transition_nr", "caller"]].drop_duplicates()
    rows = _selected_phase_rows(phase_data, selected)
    ranked = timing_totals(rows, ["transition_nr", "rank"]).reset_index()
    ranked = ranked.merge(metadata, on="transition_nr", how="inner")
    calls = ranked.groupby(["caller", "transition_nr"], as_index=False).duration_ms.max()
    timing = calls.groupby("caller").duration_ms.agg(
        Calls="count",
        **{"Min phase (ms)": "min", "Mean phase (ms)": "mean",
           "Max phase (ms)": "max"},
    )
    shares = timing_shares(timing_totals(ranked, "caller"))
    comm = events[events.context == "apply"].groupby("caller")[["send_bytes", "recv_bytes"]].sum() / (1024 ** 2)
    comm.columns = ["Apply sent (MiB)", "Apply received (MiB)"]
    apply_calls = events.loc[events.label == "apply_total", ["transition_nr", "rank", "caller"]].drop_duplicates()
    barrier_events = events[
        events.context.eq("apply")
        & events.label.str.startswith("barrier")
        & events.kind.ne("diagnostic_barrier")
    ]
    barriers = barrier_events.groupby(["transition_nr", "rank"], as_index=False).duration_ms.sum()
    per_rank = apply_calls.merge(barriers, on=["transition_nr", "rank"], how="left")
    per_rank["duration_ms"] = per_rank.duration_ms.fillna(0)
    barrier_mean = per_rank.groupby("caller").duration_ms.mean().rename("Mean apply barrier (ms)")
    result = (pd.DataFrame({"Transition": all_names}).set_index("Transition")
              .join(timing).join(shares).join(comm).join(barrier_mean)
              .reset_index())
    if rounded:
        result = result.round(2)
    return result.replace({np.nan: None})


def selected_summary(
    events: pd.DataFrame, names: list[str], selected_phases: list[str],
    phase_data: pd.DataFrame, *, rounded: bool = True,
) -> dict | None:
    """Recompute aggregates from calls, rather than summing averages or percentages."""
    if not names or not selected_phases:
        return None
    calls = events.loc[(events.label == "apply_total") & events.caller.isin(names), "transition_nr"].unique()
    if not len(calls):
        return None
    selected_events = events[events.transition_nr.isin(calls)].copy()
    selected_events["caller"] = "Selected total"
    summary = transition_summary(
        selected_events, ["Selected total"], selected_phases, phase_data,
        rounded=rounded,
    )
    return summary.iloc[0].to_dict()


def transition_totals(
    events: pd.DataFrame, names: list[str], selected_phases: list[str],
    phase_data: pd.DataFrame, *, rounded: bool = True,
) -> dict | None:
    """Sum per-transition times; retain weighted shares and byte totals."""
    total = selected_summary(
        events, names, selected_phases, phase_data, rounded=rounded,
    )
    if total is None:
        return None
    rows = transition_summary(
        events, names, selected_phases, phase_data, rounded=rounded,
    )
    for column in (
        "Min phase (ms)", "Mean phase (ms)", "Max phase (ms)",
        "Mean apply barrier (ms)",
    ):
        values = pd.to_numeric(rows[column], errors="coerce")
        value = float(values.sum(min_count=1))
        total[column] = round(value, 2) if rounded else value
        if np.isnan(value):
            total[column] = None
    return total


def phase_summary(
    events: pd.DataFrame, phase_data: pd.DataFrame, *, rounded: bool = True,
) -> pd.DataFrame:
    """Aggregate each phase independently without computing traffic metrics."""
    ids = events.loc[events.label.eq("apply_total"), "transition_nr"]
    data = phase_data[phase_data.transition_nr.isin(ids)]
    keys = ["phase", "transition_nr", "rank"]
    ranked = timing_totals(data, keys)
    calls = ranked.duration_ms.groupby(level=[0, 1]).max()
    result = calls.groupby(level=0).agg(["count", "min", "mean", "max"])
    result.columns = [
        "Calls", "Min phase (ms)", "Mean phase (ms)", "Max phase (ms)",
    ]
    result = result.join(timing_shares(timing_totals(ranked, "phase")))
    result = result.reindex(PHASES).rename_axis("Phase").reset_index()
    return result.round(2) if rounded else result


def step_figure(runs: list[tuple[str, pd.DataFrame]], names: list[str], cumulative: bool,
                selected_phases: list[str] | None = None,
                phase_data: list[pd.DataFrame] | None = None,
                overlay: str = "none") -> go.Figure:
    """Compare apply totals, or max-rank sums of selected phases, by step."""
    if selected_phases is not None and (phase_data is None or len(phase_data) != len(runs)):
        raise ValueError("Phase data is required for each trace when filtering phases")
    fig = go.Figure()
    unavailable = []
    for index, (label, events) in enumerate(runs):
        rows = events[(events.label == "apply_total") & events.caller.isin(names)]
        if selected_phases is None:
            by_rank = _with_counters(rows)
        else:
            metadata = rows[["transition_nr", "step"]].drop_duplicates()
            selected = _selected_phase_rows(phase_data[index], selected_phases)
            by_rank = timing_totals(selected, ["transition_nr", "rank"])
            by_rank = by_rank.reset_index().merge(metadata, on="transition_nr")
        calls = timing_totals(by_rank, ["transition_nr", "step"], "max")
        steps = timing_totals(calls, "step").sort_index()
        if cumulative:
            steps = steps.cumsum(skipna=False)
        steps = steps.reset_index()
        color = PLOT_COLORS[index % len(PLOT_COLORS)]
        fig.add_scatter(
            x=steps.step,
            y=steps.duration_ms,
            mode="lines+markers",
            name=label,
            line=dict(color=color, width=2.5),
            marker=dict(line=dict(color="white", width=1)),
        )
        if overlay != "none" and not steps.empty:
            values = steps[COUNTER_MS[overlay]]
            short = (label.split(": ", 1)[0] if label.startswith("Trace ")
                     else label)
            caption = f"{short} · {TIMINGS[overlay]}"
            if values.isna().all():
                unavailable.append(short)
                continue
            if values.isna().any():
                caption += " (incomplete)"
            fig.add_scatter(
                x=steps.step, y=values, mode="lines+markers", name=caption,
                line=dict(color=color, dash="dash", width=2),
                marker=dict(symbol="diamond-open"), connectgaps=False,
            )
    if unavailable:
        fig.add_annotation(
            xref="paper", yref="paper", x=1, y=1, showarrow=False,
            text=f"{TIMINGS[overlay]} unavailable: {', '.join(unavailable)}",
            bgcolor="rgba(255,255,255,0.9)",
        )
    title = ", ".join(names) if names else "No transitions"
    metric = "Apply duration" if selected_phases is None else "Selected phase duration"
    phase_label = "" if selected_phases is None else f" — {', '.join(selected_phases) if selected_phases else 'No phases'}"
    fig.update_layout(
        template="plotly_white",
        height=455,
        margin=dict(t=40, b=55),
        legend=dict(orientation="h", y=1.03, yanchor="bottom"),
        title=f"{metric} by step — {title}{phase_label} — "
              f"{'Cumulative' if cumulative else 'Per step'}",
        xaxis_title="Step",
        yaxis_title="Cumulative duration (ms)"
                    if cumulative else "Duration (ms)",
    )
    return fig


def phase_figure(events: pd.DataFrame, phase_data: pd.DataFrame,
                 names: list[str], phase: str | list[str],
                 step: int | list[int] | None, active_name: str,
                 ranks: list[int] | None = None,
                 overlay: str = "gc_pause") -> go.Figure:
    selected = [phase] if isinstance(phase, str) else phase
    meta = events.loc[events.label == "transition", ["transition_nr", "caller", "step"]].drop_duplicates()
    data = _selected_phase_rows(phase_data, selected).merge(
        meta, on="transition_nr", how="inner"
    )
    if ranks is not None:
        data = data[data['rank'].isin(ranks)]
    data = data[data.caller.isin(names)]
    selected_steps = [step] if isinstance(step, int) else step
    if selected_steps is not None:
        data = data[data.step.isin(selected_steps)]
    xcol = "transition_nr" if selected_steps is not None or len(names) != 1 else "step"
    data = timing_totals(data, [xcol, "rank"]).sort_index().reset_index()
    fig = go.Figure()
    for index, (rank, sub) in enumerate(data.groupby("rank")):
        text = []
        for row in sub.itertuples():
            lines = [f"Duration: {row.duration_ms:.4f} ms"]
            for key, name in TIMINGS.items():
                value = getattr(row, COUNTER_MS[key])
                lines.append(f"{name}: unavailable" if pd.isna(value)
                             else f"{name}: {value:.4f} ms")
            text.append("<br>".join(lines))
        common = dict(
            x=sub[xcol].astype(str), legendgroup=str(rank),
            offsetgroup=str(rank), hovertext=text,
            hovertemplate="%{x}<br>%{hovertext}<extra>Rank " + str(rank)
                          + "</extra>",
            marker_color=PLOT_COLORS[index % len(PLOT_COLORS)],
        )
        duration = sub.duration_ms
        if overlay != "none":
            hatched = sub[COUNTER_MS[overlay]].clip(lower=0, upper=duration)
            duration = duration - hatched.fillna(0)
        fig.add_bar(**common, y=duration, name=f"Rank {rank}")
        if overlay != "none" and hatched.notna().any():
            fig.add_bar(**common, y=hatched, marker_pattern_shape="/",
                        name=f"Rank {rank} {TIMINGS[overlay]}",
                        showlegend=False)
    if selected_steps is not None:
        ticks = meta[meta.step.isin(selected_steps) & meta.caller.isin(names)].sort_values("transition_nr").drop_duplicates("transition_nr")
        ticktext = ticks.caller if len(selected_steps) == 1 else ticks.step.astype(str) + " · " + ticks.caller
        fig.update_xaxes(tickmode="array", tickvals=ticks.transition_nr.astype(str), ticktext=ticktext, tickangle=-45)
    phase_label = ", ".join(selected) if selected else "No phases"
    fig.update_layout(
        template="plotly_white",
        height=455,
        margin=dict(t=40, b=55),
        legend=dict(orientation="h", y=1.03, yanchor="bottom"),
        barmode="stack",
        title=f"{phase_label} by "
              f"{'step' if xcol == 'step' else 'transition'} "
              f"and rank — {active_name}",
        xaxis_title="Step" if xcol == "step" else "Transition",
        yaxis_title="Duration (ms)",
    )
    return fig
