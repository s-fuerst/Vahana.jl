"""Interactive strong-scaling plots and per-run measurements."""
from collections import defaultdict
from statistics import median

import plotly.graph_objects as go
from dash import Input, Output, State, dcc, html, no_update
from dash.exceptions import PreventUpdate

from analysis import PHASES
from scaling import rank_filter, scalable, scaling_series, summarize


METRICS = {
    "time": "Mean time per step (ms)",
    "speedup": "Speedup (×)",
    "efficiency": "Parallel efficiency (%)",
}
COLORS = {1: "#08786f", 2: "#b94b19"}


def scaling_layout():
    return html.Section([
        html.H2("Strong scaling"),
        html.P("Each curve keeps the experiment and all parameters except "
               "nodes and tasks fixed. Diamonds mark the selected files. "
               "Lines connect median values at each rank count."),
        html.Div([
            dcc.RadioItems(id="scaling-metric", inline=True, value="time",
                           options=METRICS),
            dcc.Checklist(id="scaling-ideal", inline=True, value=[],
                          options={"show": "Show ideal scaling"}),
        ], className="scaling-controls"),
        html.Div(id="scaling-scope", role="status"),
        dcc.Graph(id="scaling-plot", config={"displaylogo": False}),
        html.Div(id="scaling-runs"),
        html.Details([
            html.Summary("How to read these measurements"),
            html.P("For each call, take the maximum duration across included "
                   "ranks. Sum these durations per step and average over "
                   "matching steps. This is not whole-step wall time. All "
                   "phases use apply_total; a subset uses non-overlapping "
                   "phase totals per rank as in Plots."),
            html.P("Each curve uses its smallest matching run size as the "
                   "baseline. Speedup = baseline median time / run time. "
                   "Efficiency = speedup × baseline ranks / run ranks. "
                   "These comparisons assume a fixed problem size. Different "
                   "step or caller counts are flagged. The horizontal axis "
                   "always uses the full recorded run size."),
        ]),
    ], id="scaling-page", style={"display": "none"})


def series_name(series):
    return "Trace " + " + ".join(map(str, series["selected"]))


def legend_label(series, families):
    parts = [series_name(series)]
    if len({s["name"] for s in families}) > 1:
        parts.append(series["name"])
    for key, value in series["params"].items():
        if any(s["params"].get(key) != value for s in families):
            parts.append(f"{key}={value}")
    return " · ".join(parts)


def run_table(series, points):
    label = series_name(series)
    params = [f"{k}={v}" for k, v in series["params"].items()]
    title = " · ".join([label, series["name"], *params])
    headers = ["Ranks", "Used", "Nodes", "Tasks", "Steps", "Calls",
               "ms / step", "Speedup", "Efficiency", "File"]
    rows = []
    for p in points:
        cells = [p[key] for key in ("ranks", "used", "nodes", "tasks",
                                    "steps", "calls")]
        cells.extend([
            f"{p['time']:.5g}",
            f"{p['speedup']:.3f}×" if p["speedup"] is not None else "—",
            f"{p['efficiency']:.2f}%" if p["efficiency"] is not None else "—",
            p["file"],
        ])
        rows.append(html.Tr([html.Td(c) for c in cells],
                            className="chosen" if p["selected"] else ""))
    return html.Div([
        html.H3(title),
        html.Div(html.Table([
            html.Thead(html.Tr([html.Th(h) for h in headers])),
            html.Tbody(rows),
        ]), className="scaling-table"),
    ])


def add_curve(fig, series, points, metric, ideal, label):
    color = COLORS[min(series["selected"])]
    samples = defaultdict(list)
    for p in points:
        if p[metric] is not None:
            samples[p["ranks"]].append(p[metric])
    if not samples:
        return
    sizes = sorted(samples)
    typical = [median(samples[n]) for n in sizes]
    fig.add_scatter(
        name=label, legendgroup=label, x=sizes, y=typical,
        mode="lines", line=dict(color=color, width=2.5), hoverinfo="skip",
    )
    symbols = ["diamond" if p["selected"] else "circle" for p in points]
    fig.add_scatter(
        name=label, legendgroup=label, showlegend=False,
        x=[p["ranks"] for p in points], y=[p[metric] for p in points],
        mode="markers", text=[p["file"] for p in points],
        marker=dict(color=color, symbol=symbols,
                    size=[13 if p["selected"] else 9 for p in points],
                    line=dict(color="white", width=1)),
        hovertemplate="%{text}<br>%{x} ranks<br>" + METRICS[metric]
                      + ": %{y:.5g}<extra>" + label + "</extra>",
    )
    if ideal:
        if metric == "time":
            expected = [typical[0] * sizes[0] / n for n in sizes]
        elif metric == "speedup":
            expected = [n / sizes[0] for n in sizes]
        else:
            expected = [100] * len(sizes)
        fig.add_scatter(name=f"{label} · ideal", x=sizes, y=expected,
                        mode="lines", line=dict(dash="dot", color=color),
                        opacity=0.65, legendgroup=label)


def page_options(pages, available):
    return [{"label": name, "value": name.lower()} for name in pages
            if available or name != "Scaling"]


def register_scaling(app, pages, read, parse_range):
    @app.callback(
        Output("page", "options"), Output("page", "value"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        State("catalog", "data"), State("page", "value"),
    )
    def navigation(first, second, catalog, current):
        available = scalable(scaling_series(catalog, first, second))
        reset = current == "scaling" and not available
        return page_options(pages, available), "traces" if reset else no_update

    @app.callback(
        Output("scaling-plot", "figure"), Output("scaling-scope", "children"),
        Output("scaling-runs", "children"),
        Input("page", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"),
        Input("transition-table", "selected_row_ids"),
        Input("phase-table", "selected_row_ids"), Input("step-range", "value"),
        Input("rank-table", "selected_row_ids"),
        Input("scaling-metric", "value"),
        Input("scaling-ideal", "value"), State("rank-table", "data"),
        State("catalog", "data"),
    )
    def scaling(page, first, second, names, phases, steps, selected_ranks,
                metric, ideal, rows, catalog):
        if page != "scaling":
            raise PreventUpdate
        fig = go.Figure()
        fig.update_layout(
            template="plotly_white", height=455, margin=dict(t=40, b=55),
            xaxis=dict(title="MPI ranks", type="log"),
            yaxis=dict(title=METRICS[metric], rangemode="tozero"),
            legend=dict(orientation="h", y=1.03, yanchor="bottom"),
        )
        ranks = rank_filter(selected_ranks, rows)
        try:
            bounds = parse_range(steps)
        except ValueError as exc:
            return fig, str(exc), []
        if not names or not phases or ranks == ():
            return fig, "Select transitions, phases and ranks in Filters.", []
        selected = None if set(phases) == set(PHASES) else tuple(sorted(phases))
        transitions = (f"Transition: {names[0]}" if len(names) == 1
                       else f"{len(names)} transitions")
        phase_label = "apply_total"
        if selected is not None:
            phase_label = (f"Phase: {selected[0]}" if len(selected) == 1
                           else f"{len(selected)} phases")
        scope = [f"Steps: {steps or 'all'}", transitions, phase_label,
                 "All ranks per run" if ranks is None else
                 "Matching rank IDs only · not full-run performance"]
        families = scaling_series(catalog, first, second)
        tables, warnings = [], []
        sizes = set()
        for family in families:
            points, issues = summarize(family, read, tuple(sorted(names)),
                                       selected, ranks, bounds)
            warnings.extend(issues)
            if points:
                sizes.update(p["ranks"] for p in points)
                add_curve(fig, family, points, metric, bool(ideal),
                          legend_label(family, families))
                tables.append(run_table(family, points))
        included = {n for s in families for n in s["selected"]}
        for number, path in enumerate([first, second], 1):
            if path and number not in included:
                warnings.append(f"Trace {number} has no experiment metadata.")
        if not fig.data:
            fig.add_annotation(text="No comparable values for this selection.",
                               showarrow=False)
        if warnings:
            tables.insert(0, html.Details([
                html.Summary(f"Measurement notes ({len(warnings)})"),
                html.Ul([html.Li(text) for text in warnings]),
            ]))
        ticks = sorted(sizes)
        fig.update_xaxes(tickvals=ticks, ticktext=list(map(str, ticks)))
        return fig, " · ".join(scope), tables
