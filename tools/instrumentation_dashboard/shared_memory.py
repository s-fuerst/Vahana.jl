"""Summarize rank-local MPI shared-window allocation and free markers."""
from __future__ import annotations

from dash import Input, Output, dcc, html
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots

from apply_memory import apply_memory_layout


_MIB = 1024**2


def summarize_shared_memory(events: pd.DataFrame):
    """Return transition volumes, rank peaks and baseline status."""
    markers = events.loc[
        (events["kind"] == "shared_memory")
        & events["label"].isin(["shared_alloc", "shared_free"]),
        ["rank", "transition_nr", "start_ns", "label", "items"],
    ].sort_values(["rank", "start_ns"], kind="stable")
    if markers.empty and not events.attrs.get("has_shared_memory_events"):
        return None

    allocation = markers["label"] == "shared_alloc"
    markers["allocated"] = markers["items"].where(allocation, 0)
    markers["freed"] = markers["items"].where(~allocation, 0)
    markers["delta"] = markers["allocated"] - markers["freed"]
    markers["reserved"] = markers.groupby("rank")["delta"].cumsum()

    ranks = pd.Index(sorted(events["rank"].unique()), name="rank")
    initialized = set(events.loc[events["label"] == "init_total", "rank"])
    baseline = initialized == set(ranks) and not markers["reserved"].lt(0).any()
    # Transition numbers provide run boundaries without comparing rank clocks.
    # Within a transition, short-lived buffers contribute to the rank peaks.
    progress = events.loc[events["label"] == "apply_total", "transition_nr"]
    volumes = ["allocated", "freed", "delta"]
    totals = markers.groupby("transition_nr")[volumes].sum()
    index = totals.index.union(pd.Index(progress.unique())).sort_values()
    totals = totals.reindex(index, fill_value=0)
    if baseline:
        totals["reserved"] = totals["delta"].cumsum()
    peaks = markers.groupby("rank")["reserved"].max()
    return totals, peaks.reindex(ranks, fill_value=0), baseline


def shared_memory_layout():
    return html.Section(id="memory-page", children=[
        html.H2("MPI shared memory"),
        html.P(
            "Requested MPI window capacity, not physical RAM. Select a trace "
            "on the Traces page. Plot filters do not apply here."
        ),
        html.Div(id="shared-memory-content"),
        apply_memory_layout(),
    ], style={"display": "none"})


def shared_memory_view(events: pd.DataFrame):
    metrics = summarize_shared_memory(events)
    if metrics is None:
        return html.P("This trace has no MPI shared-memory measurements.")
    totals, peaks, baseline = metrics
    if totals.empty:
        return html.P("No MPI shared-window allocations were recorded.")

    fig = (
        make_subplots(specs=[[{"secondary_y": True}]])
        if baseline else go.Figure()
    )
    for key, name in [("allocated", "Allocated"), ("freed", "Freed")]:
        fig.add_trace(go.Bar(x=totals.index, y=totals[key] / _MIB, name=name))
    fig.update_layout(barmode="group", xaxis_title="Transition number")
    fig.update_yaxes(title_text="Allocated / freed (MiB)", selector=0)
    if baseline:
        fig.add_trace(go.Scatter(
            x=totals.index,
            y=totals["reserved"] / _MIB,
            mode="lines+markers",
            name="Reserved at transition end",
        ), secondary_y=True)
        fig.update_yaxes(title_text="Reserved (MiB)", secondary_y=True)
    graphs = [dcc.Graph(figure=fig)]
    if baseline:
        peak_fig = go.Figure(go.Bar(x=peaks.index, y=peaks / _MIB))
        peak_fig.update_layout(
            xaxis_title="Rank", yaxis_title="Peak reserved (MiB)",
        )
        graphs.extend([
            html.H3("Peak by rank"),
            html.P(
                "Rank peaks can occur at different times and are not additive."
            ),
            dcc.Graph(figure=peak_fig),
        ])
    else:
        graphs.append(html.P(
            "Reserved capacity and rank peaks are unavailable: the trace "
            "does not establish a zero starting balance on every rank."
        ))
    return graphs


def register_shared_memory(app, get_trace):
    @app.callback(
        Output("shared-memory-content", "children"),
        Input("page", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"), Input("active-trace", "value"),
    )
    def draw(page, first, second, active):
        if page != "memory":
            return []
        path = first if active == 1 else second
        if not path:
            return html.P("Select a trace to see shared-memory activity.")
        try:
            return shared_memory_view(get_trace(path))
        except (ValueError, OSError) as exc:
            return html.P(str(exc))
