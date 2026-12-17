"""Rank-local GC requests, collective outcomes and inclusive GC counters."""
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from dash import Input, Output, dcc, html


PHASES = {"GCPrepare": "Prepare", "GCTransition": "Transition",
          "GCFinish": "Finish"}
REQUESTS = {"gc_allreduce_none": 0, "gc_allreduce_minor": 1,
            "gc_allreduce_full": 2, "gc_allreduce_fallback": 3}
COLLECTIONS = {"gc_minor": 1, "gc_full": 2}
SCHEDULED = (*COLLECTIONS, "gc_julia")
NAMES = ("None", "Minor", "Full", "Fallback")
COLORS = ("#e2ebef", "#e5a323", "#c33e50", "#7054ba")
COUNTERS = ["gc_pauses", "gc_full_sweeps"]
CALL = ["transition_nr", "rank"]
POINT = ["transition_nr", "type"]


def gc_decisions(events, ranks):
    """One row per boundary, one column per rank; never infer missing votes."""
    votes = events.loc[events.label.isin(REQUESTS), POINT + ["rank", "label"]]
    if votes.empty:
        return pd.DataFrame(), pd.Series(dtype=float)
    votes = votes.copy()
    votes["request"] = votes.label.map(REQUESTS)
    julia_runs = events.loc[events.label.eq("gc_julia")]
    julia_points = pd.MultiIndex.from_frame(julia_runs[POINT])
    julia_vote = pd.MultiIndex.from_frame(votes[POINT]).isin(julia_points)
    if votes.loc[~julia_vote].duplicated(POINT + ["rank"]).any():
        raise ValueError("Duplicate GC requests for the same rank and phase.")
    matrix = votes.groupby(POINT + ["rank"])["request"].max().unstack("rank")
    matrix = matrix.reindex(columns=ranks).sort_index(
        key=lambda s: s.map({p: i for i, p in enumerate(PHASES)})
        if s.name == "type" else s)

    # The initial full GC has no phase marker and no preceding vote.
    runs = events.loc[events.label.isin(SCHEDULED) & events.type.isin(PHASES)]
    counts = runs.groupby(POINT).size().reindex(matrix.index, fill_value=0)
    actual = runs.label.map({**COLLECTIONS, "gc_julia": 1}).groupby(
        [runs.transition_nr, runs.type]).max().reindex(matrix.index)
    complete = matrix.notna().all(axis=1)
    actual = actual.mask(complete & counts.eq(0), 0)
    # A fallback is a mode change, not a higher-priority collection.
    expected = matrix.replace(3, 0).max(axis=1)
    is_julia = matrix.index.isin(julia_points)

    def all_ranks(rows):
        grouped = rows.groupby(POINT)["rank"]
        return (grouped.size().reindex(matrix.index, fill_value=0)
                .eq(len(ranks)) & grouped.nunique()
                .reindex(matrix.index, fill_value=0).eq(len(ranks)))

    for code, label in enumerate(("gc_minor", "gc_full"), start=1):
        valid = all_ranks(runs.loc[runs.label.eq(label)])
        complete &= is_julia | ~actual.eq(code) | (valid & counts.eq(len(ranks)))

    if is_julia.any():
        ballots = votes.loc[julia_vote].groupby(POINT + ["rank"]).size()
        two_votes = (ballots.unstack("rank").reindex(
            index=matrix.index, columns=ranks).eq(2).all(axis=1))
        minor_requested = pd.MultiIndex.from_frame(
            votes.loc[votes.request.eq(1), POINT])
        julia_valid = (two_votes & matrix.index.isin(minor_requested) &
                       ~matrix.eq(3).any(axis=1) & all_ranks(julia_runs) &
                       counts.eq(len(ranks) * (1 + actual.eq(2))))
        julia_valid &= ~actual.eq(2) | all_ranks(runs.loc[runs.label.eq(
            "gc_full")])
        complete &= ~is_julia | julia_valid
    return matrix, actual.where(complete & actual.eq(expected))


def outside_collections(events):
    """Subtract only GC calls nested in each rank's apply_total interval."""
    columns = CALL + ["start_ns", "dur_ns"] + COUNTERS
    if not set(columns).issubset(events):
        return pd.DataFrame()
    calls = events.loc[events.label.eq("apply_total"), columns].copy()
    if calls.empty or calls[COUNTERS].isna().all().all():
        return pd.DataFrame()
    if calls.duplicated(CALL).any():
        raise ValueError("Duplicate apply_total for the same rank and call.")
    calls["end"] = calls.start_ns + calls.dur_ns
    calls = calls.set_index(CALL)
    runs = events.loc[events.label.isin(SCHEDULED), columns].join(
        calls[["start_ns", "end"]], on=CALL, rsuffix="_apply", how="inner")
    nested = runs.loc[(runs.start_ns >= runs.start_ns_apply) &
                      (runs.start_ns + runs.dur_ns <= runs.end)]
    group = nested.reset_index(drop=True).groupby(CALL)[COUNTERS]
    totals = group.sum().where(group.count().eq(group.size(), axis=0))
    delta = calls[COUNTERS] - totals.reindex(calls.index, fill_value=0)
    # A missing or inconsistent measurement makes the rank total unknown.
    delta = delta.where(delta >= 0)
    by_rank = delta.groupby(level="rank")
    return by_rank.sum().where(by_rank.count().eq(by_rank.size(), axis=0))


def decision_table(matrix, actual):
    rows = []
    for code in (2, 1):
        subset = matrix.loc[actual.eq(code)]
        counts = subset.eq(code).sum(axis=1)
        share = (f"{counts.mean() / len(matrix.columns):.1%}"
                 if len(counts) else "—")
        rows.append([NAMES[code], len(counts), share, int(counts.eq(1).sum())])
    header = ["Scheduled GC", "Decisions", "Mean requesting share", "Solo"]
    return html.Table([
        html.Thead(html.Tr([html.Th(s) for s in header])),
        html.Tbody([html.Tr([html.Td(x) for x in row]) for row in rows]),
    ], className="gc-summary")


def request_plot(matrix, actual, callers):
    """Use a separate outcome row; the heatmap shows local votes below it."""
    x = [f"{n} · {PHASES.get(t, t)}" for n, t in matrix.index]
    y = ["Decision"] + [f"Rank {r}" for r in matrix.columns]
    z = np.vstack([actual.to_numpy(), matrix.to_numpy().T]).astype(float)
    labels = [*NAMES, "Missing / inconsistent"]
    colors = [*COLORS, "#465664"]
    z[np.isnan(z)] = 4
    scale = [[(i + j) / len(colors), color]
             for i, color in enumerate(colors) for j in (0, 1)]
    names = [str(callers.get(n, "")) for n, _ in matrix.index]
    fig = go.Figure(go.Heatmap(
        x=x, y=y, z=z, zmin=-0.5, zmax=4.5, colorscale=scale,
        colorbar=dict(tickvals=list(range(5)), ticktext=labels),
        hovertemplate="%{x}<br>%{y}: %{text}<extra></extra>",
        text=[[f"{labels[int(code)]}<br>{name}"
               for code, name in zip(row, names)] for row in z],
    ))
    fig.update_yaxes(autorange="reversed", type="category", automargin=True)
    fig.update_xaxes(type="category", tickangle=-40, automargin=True)
    fig.update_layout(template="plotly_white",
                      height=min(1100, 280 + 17 * len(y)),
                      margin=dict(l=20, r=20, t=25, b=20))
    return fig


def gc_layout():
    return html.Section(id="gc-page", style={"display": "none"}, children=[
        html.H2("Garbage collection"),
        html.P("Uses the active trace and global step range. All ranks are "
               "included to show who requested each collective GC."),
        html.Div([
            dcc.Dropdown(id="gc-phase", clearable=False, value="all", options=[
                {"label": "All phases", "value": "all"},
                *[{"label": v, "value": k} for k, v in PHASES.items()],
            ], style={"width": "190px"}),
            dcc.Checklist(id="gc-show-idle", value=[], options=[
                {"label": " Include unanimous no-GC votes", "value": "idle"}
            ]),
            html.Label(["Heatmap page ", dcc.Input(
                id="gc-page-number", type="number", min=1, step=1, value=1,
                debounce=True, style={"width": "80px"})]),
        ], className="gc-controls"),
        dcc.Loading(html.Div(id="gc-content")),
    ])


def gc_view(events, phase, show_idle, page, bounds):
    expected = range(events.attrs.get("mpi_size", 0))
    ranks = sorted(set(events["rank"].unique()) | set(expected))
    keep = events.label.isin(["apply_total", *REQUESTS, *SCHEDULED])
    if bounds is not None:
        calls = events.loc[events.label.eq("apply_total") &
                           events.step.between(*bounds), "transition_nr"]
        keep &= events.transition_nr.isin(calls)
    scoped = events.loc[keep]
    if scoped.empty:
        return [html.P("No GC or apply events in this step range.")]
    matrix, actual = gc_decisions(scoped, ranks)
    julia_runs = scoped.loc[scoped.label.eq("gc_julia")]
    parts = []
    if not julia_runs.empty:
        if phase in PHASES:
            julia_runs = julia_runs.loc[julia_runs.type.eq(phase)]
        boundaries = len(julia_runs[POINT].drop_duplicates())
        julia_points = pd.MultiIndex.from_frame(julia_runs[POINT])
        vote_note = ("Full takes precedence over Minor in the request view."
                     if matrix.index.isin(julia_points).any() else
                     "No local requests were recorded for these checkpoints.")
        parts.extend([
            html.H3("Julia GC checkpoints"),
            html.P(f"{boundaries:,} checkpoints with collections · "
                   f"{len(julia_runs):,} rank-local collection events. "
                   f"{vote_note}"),
        ])
    if matrix.empty:
        if not scoped.label.eq("gc_julia").any():
            parts.append(html.P("No synchronized GC requests or Julia GC "
                                "collections recorded in this step range."))
    else:
        if phase in PHASES:
            matrix = matrix.loc[matrix.index.get_level_values("type") == phase]
            actual = actual.reindex(matrix.index)
        parts.extend([
            html.H3("Collective decisions"), decision_table(matrix, actual),
            html.P(f"{len(matrix):,} boundaries · "
                   f"{matrix.eq(3).any(axis=1).sum():,} with fallback votes · "
                   f"{actual.isna().sum():,} incomplete or inconsistent. "
                   "Solo means one rank requested the winning collection. "
                   "Startup GC and incomplete votes are excluded from totals."),
        ])
        shown = matrix if show_idle else matrix.loc[
            ~matrix.eq(0).all(axis=1) | actual.isna()]
        if not shown.empty:
            size = max(1, min(150, 100000 // len(ranks)))
            pages = (len(shown) + size - 1) // size
            number = max(1, min(int(page or 1), pages))
            chunk = shown.iloc[(number - 1)*size:number*size]
            callers = scoped.drop_duplicates("transition_nr").set_index(
                "transition_nr").caller
            parts.extend([
                html.H3("Local requests by rank"),
                html.P(f"Page {number} of {pages} · {len(shown):,} boundaries. "
                       "Columns show transition number and upcoming phase. "
                       "Fallback may accompany a collection on other ranks."),
                dcc.Graph(figure=request_plot(chunk, actual.loc[chunk.index],
                                              callers)),
            ])
        else:
            parts.append(html.P("No matching requests. Try including idle "
                                "votes."))
        counts = matrix.loc[actual.notna()]
        fig = go.Figure()
        for code in (2, 1, 3):
            fig.add_bar(x=ranks, y=counts.eq(code).sum(axis=0).to_numpy(),
                        name=NAMES[code], marker_color=COLORS[code])
        fig.update_layout(template="plotly_white", barmode="stack",
                          xaxis_title="MPI rank", yaxis_title="Local requests")
        parts.extend([html.H3("Requests per rank"), dcc.Graph(figure=fig)])

    outside = outside_collections(scoped)
    parts.append(html.H3("GC outside scheduled collections · all phases"))
    if outside.empty:
        parts.append(html.P("No GC counters available for these transitions."))
    else:
        fig = go.Figure()
        for key, name, color in zip(COUNTERS, ["Pauses", "Full sweeps"],
                                    ["#137d79", COLORS[2]]):
            fig.add_bar(x=outside.index, y=outside[key], name=name,
                        marker_color=color)
        fig.update_layout(template="plotly_white", barmode="group",
                          xaxis_title="MPI rank", yaxis_title="Count")
        parts.extend([
            html.P("Counts inside apply_total minus nested scheduled GC "
                   "events. These can include explicit model calls. "
                   "Pauses and full sweeps are not additive. "
                   f"Incomplete ranks: {outside.isna().any(axis=1).sum()}."),
            dcc.Graph(figure=fig),
        ])
    return parts


def register_gc(app, get_trace, parse_range):
    @app.callback(
        Output("gc-content", "children"), Input("page", "value"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"), Input("step-range", "value"),
        Input("gc-phase", "value"), Input("gc-show-idle", "value"),
        Input("gc-page-number", "value"),
    )
    def draw(page, first, second, active, steps, phase, idle, number):
        if page != "gc":
            return []
        path = first if active == 1 else second
        if not path:
            return "Select a trace on the Traces page."
        try:
            bounds = parse_range(steps)
            return [html.H3(Path(path).name), *gc_view(
                get_trace(path), phase, bool(idle), number, bounds)]
        except (OSError, ValueError, KeyError) as exc:
            return html.P(str(exc), role="alert")
