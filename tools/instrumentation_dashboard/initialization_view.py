"""Initialization page for setup and finish_init! traces."""
from pathlib import Path

import pandas as pd
import plotly.graph_objects as go
from dash import Input, Output, dcc, html
from dash.exceptions import PreventUpdate
from plotly.colors import qualitative

from event_views import TIMINGS, _add_overlay, _timing_hover, _timings
from initialization import (
    breakdown, overview, phase_stats, type_stats, type_values,
)
from scaling import rank_filter


METRICS = {
    "duration_ms": "Duration (ms)", "compile_ms": "Compilation (ms)",
    "send_bytes": "Sent bytes", "recv_bytes": "Received bytes",
    "send_items": "Sent items", "recv_items": "Received items",
}
LIMIT = 12


def initialization_layout():
    return html.Section([
        html.H2("Initialization"),
        html.P("Uses the rank filter, independent of steps, transitions and "
               "apply phases. Times are maxima across selected ranks; volumes "
               "are sums. Recorded span runs from the first to the last local "
               "event, not necessarily the complete initialization. A dash "
               "means no measurement."),
        html.Div(id="init-overview"),
        html.H2("Rank breakdown"),
        html.P("Local clocks start at each rank’s first recorded setup or "
               "init event. Hatching shows an amount, not when it occurred. "
               "Compilation includes recompilation. Other marks time inside "
               "a measured parent without a separate child measurement."),
        html.Label("Hatching"),
        dcc.RadioItems(id="init-overlay", options={"none": "None", **TIMINGS},
                       value="compile", inline=True),
        html.Div(id="init-breakdown"),
        html.H2("Phase statistics"),
        html.P("Active trace only. Repeated phases are summed per rank before "
               "averaging over participating ranks. Percentages are weighted "
               "by duration. Nested work is counted in its enclosing phase."),
        html.Div(id="init-stats"),
        html.H2("Distribution by type"),
        html.P("Times cover the entire send operation. Volumes count only "
               "Alltoallv payloads. Max / mean compares received items per "
               "rank, not final population sizes."),
        html.Div([
            html.Div([html.Label("Category"), dcc.RadioItems(
                id="init-category", value="sendagents", inline=True,
                options={"sendagents": "Agents", "sendedges": "Edges"},
            )]),
            html.Div([html.Label("Metric"), dcc.Dropdown(
                id="init-metric", options=METRICS, value="duration_ms",
                clearable=False, searchable=False,
            )]),
        ], className="explorer-controls"),
        html.Div(id="init-types"),
        html.H2("Detailed timeline"),
        html.P("Active trace, including nested events. Select up to 12 ranks. "
               "With no selection, the first eight available ranks are shown. "
               "Zoom in to inspect short events."),
        dcc.Dropdown(id="init-ranks", multi=True, placeholder="First 8 ranks"),
        html.Div(id="init-detail"),
    ], id="initialization-page", style={"display": "none"})


def table(frame):
    def cell(value):
        if pd.isna(value):
            return "—"
        if isinstance(value, str):
            return value
        if value and abs(value) < 0.001:
            return f"{value:.3g}"
        return f"{value:,.3f}".rstrip("0").rstrip(".")

    return html.Div(html.Table([
        html.Thead(html.Tr([html.Th(c) for c in frame.columns])),
        html.Tbody([html.Tr([html.Td(cell(v)) for v in row])
                    for row in frame.itertuples(index=False, name=None)]),
    ]), className="scaling-table")


def comparison(runs):
    frame = pd.DataFrame({name: overview(data) for name, data in runs.items()})
    if len(runs) == 2:
        first, second = frame.columns
        base = frame[first].where(frame[first] != 0)
        frame["Change (%)"] = 100 * (frame[second] - base) / base
    return table(frame.rename_axis("Measurement").reset_index())


def timeline(rows, overlay, colors, detail=False):
    """Use native Plotly hover; apply-specific JS assumes transition IDs."""
    fig = go.Figure()
    shown = set()
    if not detail:
        rows = rows.assign(depth=0)
    for (depth, phase), group in rows.groupby(["depth", "phase"], sort=True):
        color = colors[phase]
        width = 0.8 * 0.74 ** depth
        times = _timings(group)
        hover = []
        for row, values in zip(group.itertuples(), times.values):
            text = _timing_hover(values)
            if detail:
                text += f"<br>Event: {row.label}"
                if row.type and row.type != "Nothing":
                    text += f"<br>Type: {row.type}"
            if row.send_bytes:
                text += f"<br>Sent: {row.send_bytes:,} bytes"
            hover.append(text)
        fig.add_bar(
            name=phase, legendgroup=phase, showlegend=phase not in shown,
            y=[f"Rank {r}" for r in group["rank"]], orientation="h",
            x=group.duration_ms.tolist(), base=group.start_ms.tolist(),
            customdata=group[["start_ms", "duration_ms"]].values.tolist(),
            width=width, marker_color=color, hovertext=hover,
            hovertemplate=("%{y}<br>Start: %{customdata[0]:.4f} ms"
                           "<br>Duration: %{customdata[1]:.4f} ms%{hovertext}"
                           "<extra>%{fullData.name}</extra>"),
        )
        shown.add(phase)
        if overlay != "none":
            _add_overlay(fig, group, times, overlay, width, color, phase)
    ranks = sorted(rows["rank"].unique())
    fig.update_layout(
        barmode="overlay", template="plotly_white", hovermode="closest",
        height=max(350, min(1600, 170 + len(ranks) * (64 if detail else 32))),
        xaxis_title="Time since first local event (ms)",
        yaxis=dict(categoryorder="array", autorange="reversed",
                   categoryarray=[f"Rank {r}" for r in ranks]),
        margin=dict(t=20, b=55, l=75), legend=dict(orientation="h", y=1.03),
    )
    return fig


def palette(names):
    colors = qualitative.Dark24
    return {name: "#a7b5b9" if name.startswith("Other · ")
            else colors[i % len(colors)]
            for i, name in enumerate(sorted(set(names)))}


def distribution(data, category, metric):
    values = type_values(data, category)
    if values.empty:
        return "No distribution recorded for this category."
    matrix = values.pivot(index="rank", columns="type", values=metric)
    result = [table(type_stats(values))]
    if matrix.isna().all().all():
        result.append(html.P(f"{METRICS[metric]} unavailable."))
    else:
        fig = go.Figure(go.Heatmap(
            z=matrix.to_numpy(), x=matrix.columns.tolist(),
            y=[f"Rank {r}" for r in matrix.index], hoverongaps=False,
            colorscale="Viridis", zmin=0,
            hovertemplate=("%{y} · %{x}<br>" + METRICS[metric]
                           + ": %{z:,.6g}<extra></extra>"),
        ))
        fig.update_layout(yaxis_autorange="reversed", template="plotly_white",
                          height=max(300, min(950, 150 + 24 * len(matrix))),
                          margin=dict(t=15, b=60))
        result.append(dcc.Graph(figure=fig))
    return result


def register_initialization(app, get_init):
    shared = [Input("page", "value"), Input("trace-1", "value"),
              Input("trace-2", "value"), Input("active-trace", "value"),
              Input("rank-table", "selected_row_ids"),
              Input("rank-table", "data")]

    def load(page, first, second, active, selected, rows, both=False):
        if page != "initialization":
            raise PreventUpdate
        ranks = rank_filter(selected, rows) if rows else None
        runs = {}
        errors = []
        for i, path in enumerate([first, second], 1):
            if path and (both or i == active):
                try:
                    run = get_init(path)
                    if ranks is not None:
                        run = run[run["rank"].isin(ranks)]
                    if run.empty:
                        errors.append(f"Trace {i}: no setup or initialization "
                                      "events for the selected ranks.")
                    else:
                        runs[i] = run
                except (ValueError, OSError, KeyError) as exc:
                    errors.append(f"Trace {i}: {exc}")
        return runs, [html.P(text) for text in errors]

    @app.callback(
        Output("init-overview", "children"),
        Output("init-breakdown", "children"),
        Output("init-stats", "children"), Output("init-ranks", "options"),
        *shared, Input("init-overlay", "value"),
    )
    def summary(page, first, second, active, selected, rows, overlay):
        runs, notes = load(page, first, second, active, selected, rows, True)
        if not runs:
            return notes or "Select a trace.", [], [], []
        paths = {1: first, 2: second}
        names = {i: f"Trace {i} · {Path(paths[i]).name}" for i in runs}
        notes.append(comparison({f"Trace {i}": run for i, run in runs.items()}))
        parts = {i: breakdown(run)[0] for i, run in runs.items()}
        colors = palette(p for data in parts.values() for p in data.phase)
        plots = []
        limit = max((d.start_ms + d.duration_ms).max() for d in parts.values())
        for i, data in parts.items():
            fig = timeline(data, overlay, colors)
            if limit > 0:
                fig.update_xaxes(range=[0, limit * 1.02])
            plots.append(html.H3(names[i]))
            if overlay != "none" and data[f"{overlay}_ns"].isna().all():
                plots.append(html.P(f"{TIMINGS[overlay]} times unavailable."))
            plots.append(dcc.Graph(figure=fig))
        if active not in runs:
            return notes, plots, "No data for the active trace.", []
        options = [{"label": f"Rank {r}", "value": int(r)}
                   for r in runs[active]["rank"].unique()]
        stats = [html.H3(names[active]), table(phase_stats(parts[active]))]
        return notes, plots, stats, options

    @app.callback(Output("init-types", "children"), *shared,
                  Input("init-category", "value"),
                  Input("init-metric", "value"))
    def types(page, first, second, active, selected, rows, category, metric):
        runs, notes = load(page, first, second, active, selected, rows)
        if active not in runs:
            return notes
        return distribution(runs[active], category, metric)

    @app.callback(Output("init-detail", "children"), *shared,
                  Input("init-ranks", "value"), Input("init-overlay", "value"))
    def detail(page, first, second, active, selected, rows, ranks, overlay):
        runs, notes = load(page, first, second, active, selected, rows)
        if active not in runs:
            return notes
        run = runs[active]
        chosen = ranks or run["rank"].unique()[:8]
        if len(chosen) > LIMIT:
            return f"Select at most {LIMIT} detail ranks."
        subset = run[run["rank"].isin(chosen)]
        if subset.empty:
            return "Clear the detail selection or choose available ranks."
        _, events = breakdown(subset)
        fig = timeline(events, overlay, palette(events.phase), detail=True)
        return dcc.Graph(figure=fig)
