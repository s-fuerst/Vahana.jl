"""Rank overview and bounded, on-demand timeline details."""
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from dash import Input, Output, State, ctx, dcc, html, no_update
from dash.exceptions import PreventUpdate
from plotly.colors import qualitative

from analysis import _selected_phase_rows
from event_views import event_timeline


METRICS = {
    "relative": "Apply / median (×)",
    "duration": "Apply duration (ms)",
    "compile": "Apply compilation (ms)",
    "recompile": "Apply recompilation (ms)",
    "phases": "Selected phases (ms)",
    "barriers": "Apply barriers (ms)",
    "send_bytes": "Apply sent (KiB)",
    "recv_bytes": "Apply received (KiB)",
    "time": "Compact timeline",
}
LIMIT = 12
BINS = 1200
KEYS = ["rank", "transition_nr"]


def picker(label, name, options, value):
    return html.Div([
        html.Label(label),
        dcc.Dropdown(id=name, options=options, value=value,
                     searchable=False, clearable=False),
    ])


def explorer_layout():
    hidden = {"display": "none"}
    return html.Section(id="explorer-page", style=hidden, children=[
        html.H2("Timeline explorer"),
        html.P("Choose a metric or the compact timeline. Click any cell to "
               "toggle that rank in the detail view below."),
        html.Div([
            picker("Source", "explorer-source", {
                "active": "Active trace", "1": "Trace 1", "2": "Trace 2",
            }, "active"),
            picker("Overview", "explorer-metric", METRICS, "relative"),
            picker("Order ranks by", "explorer-order", {
                "rank": "Rank ID", "slow": "Longest total apply first",
                "fast": "Shortest total apply first",
            }, "rank"),
        ], className="explorer-controls"),
        dcc.Store(id="explorer-index"),
        dcc.Store(id="explorer-previous"),
        html.Div(id="explorer-status", role="status"),
        html.Div(id="explorer-summary", role="status"),
        dcc.Graph(id="explorer-map", config={"displaylogo": False}),
        html.H2("Event details"),
        html.P(f"Select up to {LIMIT} ranks. Presets use total apply time. "
               "These selections do not change the global filters."),
        html.Div([
            html.Button(label, id=f"explorer-{name}")
            for name, label in [("slow", "Slowest 8"), ("fast", "Fastest 8"),
                                ("first", "First 8"), ("clear", "Clear")]
        ], className="explorer-actions"),
        dcc.Dropdown(id="explorer-ranks", multi=True, value=[],
                     placeholder="Search ranks…", maxHeight=360),
        html.Div(id="explorer-note", role="status"),
        dcc.Graph(id="explorer-detail", config={"displaylogo": False}),
    ])


def selected_calls(events, names, ranks, bounds):
    columns = KEYS + ["step", "caller", "duration_ms", "start_ns", "dur_ns"]
    columns += [c for c in ("compile_ns", "recompile_ns") if c in events]
    calls = events.loc[events.label.eq("apply_total"), columns]
    calls = calls[calls.caller.isin(names) & calls["rank"].isin(ranks)]
    if bounds is not None:
        calls = calls[calls.step.between(*bounds)]
    return calls.sort_values("transition_nr")


def call_values(calls, events, metric, phases, selected):
    """One observation per rank and call. Preserve missing calls as gaps."""
    durations = calls.set_index(KEYS).duration_ms
    if metric == "relative":
        median = durations.groupby(level=1).transform("median")
        return durations / median.replace(0, np.nan)
    if metric == "duration":
        return durations
    if metric in ("compile", "recompile"):
        column = f"{metric}_ns"
        if column not in calls:
            return pd.Series(np.nan, index=durations.index)
        return calls.set_index(KEYS)[column] / 1e6
    if metric == "phases":
        rows = _selected_phase_rows(phases, selected)
        values = rows.groupby(KEYS).duration_ms.sum()
        return values.reindex(durations.index)
    mask = events.context.eq("apply")
    if metric == "barriers":
        mask &= events.label.str.startswith("barrier")
        mask &= events.kind.ne("diagnostic_barrier")
        values = events.loc[mask].groupby(KEYS).duration_ms.sum()
    else:
        values = events.loc[mask].groupby(KEYS)[metric].sum() / 1024
    return values.reindex(durations.index, fill_value=0)


def rank_labels(ranks):
    return [f"Rank {r}" for r in ranks]


def compact_timeline(calls, ranks):
    """Sample apply intervals at bin centers using rank-local clocks."""
    frame = calls.sort_values("start_ns").copy()
    origins = frame.groupby("rank").start_ns.transform("min")
    frame["offset"] = (frame.start_ns - origins) / 1e6
    end = (frame.offset + frame.dur_ns / 1e6).max()
    centers = (np.arange(BINS) + 0.5) * max(end, 1e-6) / BINS
    labels = sorted(frame.caller.unique())
    codes = {label: i for i, label in enumerate(labels)}
    frame["code"] = frame.caller.map(codes)
    grid = np.full((len(ranks), BINS), np.nan, dtype=np.float32)
    row = {rank: i for i, rank in enumerate(ranks)}
    for rank, group in frame.groupby("rank", sort=False):
        starts = group.offset.to_numpy()
        ends = starts + group.dur_ns.to_numpy() / 1e6
        pos = np.searchsorted(starts, centers, side="right") - 1
        valid = (pos >= 0) & (centers < ends[pos])
        grid[row[rank], valid] = group.code.to_numpy()[pos[valid]]
    palette = qualitative.Dark24
    scale = [[edge / len(labels), palette[i % len(palette)]]
             for i in range(len(labels)) for edge in (i, i + 1)]
    return go.Heatmap(
        x=centers, y=rank_labels(ranks), z=grid, colorscale=scale,
        zmin=-0.5, zmax=len(labels) - 0.5, hoverongaps=False,
        colorbar=dict(tickvals=list(range(len(labels))),
                      ticktext=[f"{i} · {s}" for i, s in enumerate(labels)]),
        hovertemplate="%{y} · %{x:.3f} ms · Caller %{z}<extra></extra>",
    )


def overview(calls, events, metric, order, phases=None, selected=None):
    totals = calls.groupby("rank").duration_ms.sum()
    slow = totals.sort_values(ascending=False, kind="stable").index.tolist()
    ranks = totals.index.tolist()
    if order == "slow":
        ranks = slow
    elif order == "fast":
        ranks = slow[::-1]
    if metric == "time":
        layer = compact_timeline(calls, ranks)
        axis = "Time since first selected apply on each rank (ms)"
    else:
        values = call_values(calls, events, metric, phases, selected)
        matrix = values.unstack().reindex(ranks)
        info = calls.drop_duplicates("transition_nr").set_index("transition_nr")
        labels = [f"{n} · {info.at[n, 'caller']} · step {info.at[n, 'step']}"
                  for n in matrix.columns]
        relative = metric == "relative"
        layer = go.Heatmap(
            z=matrix.to_numpy(dtype=np.float32), y=rank_labels(ranks),
            x=labels, hoverongaps=False,
            colorscale="RdBu_r" if relative else "Viridis",
            zmid=1 if relative else None,
            hovertemplate="%{y}<br>%{x}<br>" + METRICS[metric]
                          + ": %{z:.4g}<extra></extra>",
        )
        axis = "Transition number · caller · step"
    fig = go.Figure(layer)
    fig.update_layout(
        template="plotly_white", height=min(980, max(340, 6 * len(ranks))),
        margin=dict(l=80, r=30, t=16, b=70), plot_bgcolor="#edf2f2",
        yaxis=dict(type="category", autorange="reversed", automargin=True,
                   tickmode="linear", dtick=max(1, len(ranks) // 28)),
        xaxis=dict(title=axis, automargin=True, nticks=12),
    )
    return fig, slow


def message(text):
    fig = go.Figure()
    fig.update_layout(height=160, template="plotly_white",
                      xaxis_visible=False, yaxis_visible=False)
    return fig.add_annotation(text=text, showarrow=False)


def source_path(source, active, first, second):
    index = active if source == "active" else int(source)
    return first if index == 1 else second


def choose_ranks(trigger, slow, current, click, reset):
    keep = [r for r in current if r in slow]
    if trigger == "explorer-map" and click:
        rank = int(click["points"][0]["y"].split()[-1])
        if rank in keep:
            keep.remove(rank)
        elif rank in slow:
            keep.append(rank)
    elif trigger == "explorer-slow":
        keep = slow[:8]
    elif trigger == "explorer-fast":
        keep = slow[::-1][:8]
    elif trigger == "explorer-first":
        keep = sorted(slow)[:8]
    elif trigger == "explorer-clear":
        keep = []
    elif reset:
        keep = slow[:4]
    return keep


def register_explorer(app, get_trace, get_phases, parse_range, filtered_view):
    shared = [
        Input("page", "value"), Input("explorer-source", "value"),
        Input("active-trace", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"),
        Input("transition-table", "selected_row_ids"),
        Input("phase-table", "selected_row_ids"), Input("step-range", "value"),
    ]

    @app.callback(
        Output("explorer-map", "figure"), Output("explorer-index", "data"),
        Output("explorer-status", "children"), *shared,
        Input("rank-table", "selected_row_ids"),
        Input("explorer-metric", "value"), Input("explorer-order", "value"),
    )
    def draw(page, source, active, first, second, names, selected, steps,
             ranks, metric, order):
        if page != "explorer":
            raise PreventUpdate
        path = source_path(source, active, first, second)
        try:
            if not path:
                raise ValueError("Select a trace.")
            events = get_trace(path)
            calls = selected_calls(events, names or [], ranks or [],
                                   parse_range(steps))
            if calls.empty:
                raise ValueError("No apply calls match the filters.")
            phases = get_phases(path) if metric == "phases" else None
            fig, slow = overview(calls, events, metric, order, phases,
                                 selected or [])
            note = {
                "relative": "1× is the median across selected ranks per call.",
                "time": "Colors show callers at 1,200 sample points per "
                        "rank. Short calls can disappear. Clocks are local.",
                "phases": "Blank cells have no matching phase data.",
            }.get(metric, "Values are per rank and apply call.")
            if metric in ("compile", "recompile"):
                note = ("Apply totals include nested events. Compilation "
                        "includes recompilation. Blank cells mean unavailable "
                        "data. Detail hatching shows the selected counter.")
                if not calls[f"{metric}_ns"].notna().any():
                    note = "No compiler timings recorded for these calls."
            if metric != "phases":
                note += " Phase filters apply only to details."
            status = html.Div([
                html.Strong(f"{len(slow)} ranks · "
                            f"{calls.transition_nr.nunique()} calls · "
                            f"{Path(path).name}"), html.Div(note),
            ])
            return fig, {"path": path, "slow": slow}, status
        except Exception as exc:
            return message("No overview available"), None, str(exc)

    @app.callback(
        Output("explorer-ranks", "options"), Output("explorer-ranks", "value"),
        Output("explorer-previous", "data"),
        Input("explorer-index", "data"), Input("explorer-map", "clickData"),
        Input("explorer-slow", "n_clicks"), Input("explorer-fast", "n_clicks"),
        Input("explorer-first", "n_clicks"),
        Input("explorer-clear", "n_clicks"),
        State("explorer-ranks", "value"), State("explorer-previous", "data"),
    )
    def select(index, click, _slow, _fast, _first, _clear, current, previous):
        if not index:
            return [], [], None
        slow = index["slow"]
        chosen = choose_ranks(ctx.triggered_id, slow, current or [], click,
                              previous != index["path"])
        options = [{"label": f"Rank {r}", "value": r} for r in sorted(slow)]
        if chosen == current and previous == index["path"]:
            chosen = no_update
        return options, chosen, index["path"]

    @app.callback(Output("explorer-summary", "children"),
                  Input("explorer-ranks", "value"))
    def summary(ranks):
        if not ranks:
            return "No detail ranks selected"
        if len(ranks) > LIMIT:
            return f"Select at most {LIMIT} ranks to display details."
        return "Detail ranks: " + ", ".join(map(str, ranks))

    @app.callback(
        Output("explorer-detail", "figure"),
        Output("explorer-note", "children"),
        *shared, Input("explorer-ranks", "value"),
        Input("explorer-metric", "value"),
    )
    def detail(page, source, active, first, second, names, selected, steps,
               ranks, metric=None):
        if page != "explorer":
            raise PreventUpdate
        path = source_path(source, active, first, second)
        if not path or not ranks:
            return message("Select ranks above to inspect their events."), ""
        if len(ranks) > LIMIT:
            return message(f"Reduce the selection to {LIMIT} ranks."), ""
        try:
            events, apply = filtered_view(path, None, 1, names, selected,
                                          ranks, steps)
            count = int(events.context.eq("apply").sum())
            if count > 40000:
                return (message("Narrow the rank or step selection."),
                        f"{count:,} events exceed the 40,000-event limit.")
            overlay = (metric if metric in ("compile", "recompile")
                       else "gc_pause")
            fig = event_timeline(events, apply, Path(path).name, overlay)
            return fig, f"{len(ranks)} selected ranks · {count:,} apply events"
        except Exception as exc:
            return message("No details available"), str(exc)
