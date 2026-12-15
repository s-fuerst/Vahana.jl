"""Filtered event data and rank-local timeline figures."""
from __future__ import annotations

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.colors import qualitative

from analysis import PHASES, TIMINGS


BARRIER_COLOR = "#6A4C93"
APPLY_CONTEXT = "apply_total (context)"
LEGACY_BARRIERS = {
    "barrier_pre_apply",
    "barrier_post_apply",
    "barrier_pre_distribute",
    "barrier_post_distribute",
}


def _timeline_colors(labels):
    palette = qualitative.Plotly
    other_labels = sorted(set(labels) - {"barrier", APPLY_CONTEXT})
    return {
        "barrier": BARRIER_COLOR,
        **{label: palette[i % len(palette)]
           for i, label in enumerate(other_labels)},
    }


def align_event_timelines(first: go.Figure, second: go.Figure) -> None:
    """Give two populated timelines the same time scale and color mapping."""
    if first.data and second.data:
        bars = (*first.data, *second.data)
        colors = _timeline_colors(bar.legendgroup for bar in bars)
        for bar in bars:
            if bar.legendgroup in colors:
                bar.marker.color = colors[bar.legendgroup]

        left = min(0.0, min(min(bar.base) for bar in bars))
        right = max(
            max(start + width for start, width in zip(bar.base, bar.x))
            for bar in bars
        )
        padding = 0.02 * (right - left) if right > left else 1.0

        for figure in (first, second):
            figure.update_xaxes(
                range=[left, right + padding], autorange=False,
                automargin=False,
            )
            figure.update_yaxes(automargin=False)
            # Legends of different widths must not resize the plot area.
            figure.update_layout(margin=dict(l=90, r=230, autoexpand=False))


def filter_events(events: pd.DataFrame, names: list[str], selected_phases: list[str],
                  ranks: list[int], bounds: tuple[int, int] | None) -> pd.DataFrame:
    """Filter by selected calls, ranks and steps; restrict details to selected phase intervals.

    All phases means all event types. For a subset, include phase events and
    nested apply-context events whose full interval is inside a selected phase.
    Timestamps are compared only within the same transition and rank.
    """
    all_names = set(events.loc[events.label == "apply_total", "caller"])
    all_transitions = bool(all_names) and all_names.issubset(names)
    if all_transitions:
        # Keep initialization and other events that do not belong to an apply call.
        filtered = events[events['rank'].isin(ranks)].copy()
    else:
        calls = events[(events.label == "apply_total") & events.caller.isin(names) & events['rank'].isin(ranks)]
        if bounds is not None:
            calls = calls[calls.step.between(*bounds)]
        keys = calls[["transition_nr", "rank"]].drop_duplicates()
        filtered = events.merge(keys, on=["transition_nr", "rank"], how="inner")
    if bounds is not None:
        filtered = filtered[filtered.step.between(*bounds)]
    if set(selected_phases) == set(PHASES):
        return filtered
    if not selected_phases or filtered.empty:
        return filtered.iloc[0:0]
    filtered = filtered[filtered.context == "apply"].copy()
    filtered = filtered.reset_index(drop=True)
    keys = ["transition_nr", "rank"]
    spans = filtered[keys + ["start_ns"]].copy()
    end = spans.start_ns.astype(np.int64) + filtered.dur_ns.astype(np.int64)
    # Process the longest selected window first at each tied start time.
    spans["limit"] = end.where(filtered.label.isin(selected_phases),
                               np.iinfo(np.int64).min)
    spans = spans.sort_values(["start_ns", "limit"], ascending=[True, False])
    limit = spans.groupby(keys, sort=False).limit.cummax()
    return filtered.loc[end <= limit.reindex(end.index)]


def event_table_frame(events: pd.DataFrame) -> pd.DataFrame:
    """Prepare user-facing columns; zero start is the minimum of filtered events."""
    data = events.drop(columns=["source_file"], errors="ignore").copy()
    if not data.empty:
        # Subtract in integer nanoseconds before converting, to avoid float precision loss.
        origin = int(data["start_ns"].min())
        relative_ns = data["start_ns"] - origin
        data["start_rel_ms"] = relative_ns / 1_000_000.0
        data["end_rel_ms"] = (relative_ns + data["dur_ns"]) / 1_000_000.0
    else:
        data["start_rel_ms"] = pd.Series(dtype="float64")
        data["end_rel_ms"] = pd.Series(dtype="float64")
    data.drop(columns=["start_ns", "dur_ns"], inplace=True, errors="ignore")
    for key in TIMINGS:
        if f"{key}_ns" in data:
            data[f"{key}_ms"] = data.pop(f"{key}_ns") / 1e6
    leading = ["rank", "step", "transition_nr", "caller", "label", "start_rel_ms", "end_rel_ms", "duration_ms",
               "items", "type", "context", "kind", "send_items", "recv_items", "send_bytes",
               "recv_bytes", "gc_pause_ms", "compile_ms", "recompile_ms"]
    leading = [column for column in leading if column in data]
    agent = [column for column in data if column.startswith("agent_")]
    remaining = [column for column in data if column not in leading and column not in agent]
    return data[leading + remaining + agent]


def _empty(message: str) -> go.Figure:
    return go.Figure().add_annotation(text=message, showarrow=False)


def _interval_depths(events: pd.DataFrame) -> np.ndarray:
    """Infer nesting per rank from visible intervals; equal intervals are ambiguous."""
    depths = np.zeros(len(events), dtype=int)
    keys = ["rank", "transition_nr", "start_ns", "dur_ns"]
    spans = events[keys].reset_index(drop=True).sort_values(
        keys, ascending=[True, True, True, False],
    )
    previous = None
    stack = []
    for index, rank, call, start, duration in spans.itertuples(name=None):
        if previous != (rank, call):
            stack.clear()
            previous = (rank, call)
        end = start + duration
        while stack and (start >= stack[-1] or end > stack[-1]):
            stack.pop()
        depths[index] = len(stack)
        if end > start:
            stack.append(end)
    return depths


def _timings(events):
    """Return GC, compile and recompile ms in JS customdata order."""
    columns = [f"{key}_ns" for key in TIMINGS]
    return events.reindex(columns=columns).div(1e6).set_axis(TIMINGS, axis=1)


def _timing_data(values):
    return [None if pd.isna(v) else float(v) for v in values]


def _timing_hover(values):
    return "".join(
        f"<br>{label}: unavailable" if pd.isna(v)
        else f"<br>{label}: {v:.4f} ms"
        for label, v in zip(TIMINGS.values(), values)
    )


def _add_overlay(fig, events, times, metric, width, color, legendgroup):
    """Cap hatching at bar width; tooltips retain the full counter."""
    values = times[metric]
    measured = (values > 0) & (events.duration_ms > 0)
    if not measured.any():
        return
    rows = events.loc[measured]
    portions = values.loc[measured].clip(upper=rows.duration_ms)
    fig.add_bar(
        name=f"{legendgroup} {TIMINGS[metric]}",
        y=[f"Rank {r}" for r in rows['rank']], x=portions.tolist(),
        base=(rows.start_ms + rows.duration_ms - portions).tolist(),
        orientation="h", width=width,
        marker={"color": color, "pattern": {"shape": "/"}},
        legendgroup=legendgroup, showlegend=False, hoverinfo="skip",
        meta="gc_overlay" if metric == "gc_pause" else f"{metric}_overlay",
    )


def event_timeline(events: pd.DataFrame, apply_events: pd.DataFrame,
                   trace_name: str | None = None,
                   overlay: str = "gc_pause") -> go.Figure:
    """Show selected calls on each rank's clock, aligned to its first selected apply."""
    apply_rows = apply_events.copy()
    if apply_rows.empty:
        return _empty("No apply events for the current filters.")
    keys = apply_rows[["rank", "transition_nr"]].drop_duplicates()
    details = events[(events.context == "apply") & (events.label != "apply_total")].merge(keys, on=["rank", "transition_nr"], how="inner")
    origins = apply_rows.groupby("rank").start_ns.min()
    apply_rows["start_ms"] = (apply_rows.start_ns - apply_rows['rank'].map(origins)) / 1e6
    fig = go.Figure()
    timings = _timings(apply_rows)
    apply_metadata = [
        [float(row.start_ms), float(row.duration_ms), 0, 0, 0,
         int(row.step), int(row.transition_nr), str(row.caller),
         *_timing_data(values)]
        for row, values in zip(apply_rows.itertuples(), timings.values)
    ]
    apply_hover = [_timing_hover(v) for v in timings.values]
    fig.add_bar(name="apply_total (context)", y=[f"Rank {r}" for r in apply_rows['rank']],
                x=apply_rows.duration_ms.tolist(), base=apply_rows.start_ms.tolist(), orientation="h", width=0.85,
                customdata=apply_metadata, marker_color="rgba(115,130,124,0.22)", legendrank=0,
                legendgroup=APPLY_CONTEXT, hovertext=apply_hover,
                hovertemplate="%{y}<br>Step %{customdata[5]}<br>Transition %{customdata[6]} · %{customdata[7]}<br>Start %{customdata[0]:.4f} ms<br>Duration %{customdata[1]:.4f} ms%{hovertext}<extra>%{fullData.name}</extra>")
    _add_overlay(fig, apply_rows, timings, overlay, 0.85,
                 "rgba(115,130,124,0.5)", APPLY_CONTEXT)
    if not details.empty:
        details = details[details['rank'].isin(origins.index)].copy()
        details["start_ms"] = (details.start_ns - details['rank'].map(origins)) / 1e6
        details["depth"] = _interval_depths(details)
        barrier = (
            details.label.isin(LEGACY_BARRIERS)
            | details.label.str.startswith("ready_wait_", na=False)
        )
        details.loc[barrier, "label"] = "barrier"
        labels = sorted(details.label.unique())
        colors = _timeline_colors(labels)
        first_starts = details.groupby("label").start_ms.min()
        legend_order = sorted(labels, key=lambda label: (first_starts[label], label))
        legend_ranks = {label: index for index, label in enumerate(legend_order)}
        shown = set()
        # Draw parents first so narrower children remain visible on top.
        for (depth, label), group in details.groupby(["depth", "label"], sort=True):
            send_bytes = group.get("send_bytes", pd.Series(0, index=group.index)).fillna(0)
            send_items = group.get("send_items", pd.Series(0, index=group.index)).fillna(0)
            timings = _timings(group)
            event_hover = [
                _timing_hover(v) +
                (f"<br>Sent: {int(b):,} bytes ({int(n):,} items)"
                 if b > 0 or n > 0 else "")
                for v, b, n in zip(timings.values, send_bytes, send_items)
            ]
            fig.add_bar(name=str(label), y=[f"Rank {r}" for r in group['rank']],
                        x=group.duration_ms.tolist(), base=group.start_ms.tolist(), orientation="h",
                        width=0.65 * 0.7 ** int(depth), marker_color=colors[label],
                        legendgroup=str(label), legendrank=legend_ranks[label] + 1, showlegend=label not in shown,
                        customdata=[[float(row.start_ms), float(row.duration_ms), int(row.depth) + 1,
                                     int(nbytes), int(items), int(row.step), int(row.transition_nr), str(row.caller),
                                     *_timing_data(v)]
                                    for row, nbytes, items, v in zip(
                                        group.itertuples(), send_bytes,
                                        send_items, timings.values)],
                        hovertext=event_hover,
                        hovertemplate="%{y}<br>Step %{customdata[5]}<br>Transition %{customdata[6]} · %{customdata[7]}<br>Start %{customdata[0]:.4f} ms<br>Duration %{customdata[1]:.4f} ms<br>Visible nesting level %{customdata[2]:.0f}%{hovertext}<extra>%{fullData.name}</extra>")
            _add_overlay(fig, group, timings, overlay,
                         0.65 * 0.7 ** int(depth), colors[label], str(label))
            shown.add(label)
    fig.update_layout(title=f"Event timeline: {trace_name}" if trace_name else "Event timeline: selected transitions", xaxis_title="Time relative to the first selected apply on each rank (ms)", yaxis_title="Rank", barmode="overlay", hovermode="closest", height=max(300, 50 * apply_rows['rank'].nunique() + 130))
    return fig
