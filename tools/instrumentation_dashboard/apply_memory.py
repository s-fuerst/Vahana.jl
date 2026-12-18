"""Memory snapshots recorded at the end of each instrumented apply! call."""

from dash import Input, Output, State, dcc, html
from dash.exceptions import PreventUpdate
import h5py
import numpy as np
import pandas as pd
import plotly.graph_objects as go

from hdf5_reader import _resolve_files

DATASET = "instrumentation/apply_memory"
COLUMNS = ["rank", "node", "step", "transition_nr", "heap_bytes",
           "node_available_bytes"]


def load_apply_memory(path):
    """Read only the optional snapshots, from a shared file or rank files."""
    chunks = []
    for filename, _ in _resolve_files(path):
        with h5py.File(filename, "r") as handle:
            if DATASET in handle:
                rows = handle[DATASET]
                if not (isinstance(rows, h5py.Dataset)
                        and set(COLUMNS).issubset(rows.dtype.names or ())):
                    raise ValueError(
                        f"Invalid apply-memory dataset in {filename}",
                    )
                data = rows.fields(COLUMNS)[:]
                chunks.append(pd.DataFrame.from_records(data))
    return (pd.concat(chunks, ignore_index=True) if chunks
            else pd.DataFrame(columns=COLUMNS, dtype="int64"))


_GIB = 1024**3
_DEFAULT_NODES = 8


def apply_memory_layout():
    return html.Div([
        html.H2("Julia heap by rank"),
        html.P("Estimated Julia heap after each apply! call, not the process's "
               "resident memory. The band and median use the recorded ranks."),
        dcc.Dropdown(id="heap-ranks", options=[], value=[], multi=True,
                     placeholder="Overlay individual ranks", disabled=True),
        html.Div(id="heap-memory-content"),
        html.H2("Available RAM by node"),
        html.P("Available physical RAM for the entire node, not the job's "
               "memory limit. Values are sampled by one rank per node."),
        dcc.Dropdown(id="ram-nodes", options=[], multi=True,
                     placeholder="Select nodes", disabled=True),
        html.Div(id="node-ram-content"),
    ])


def _line(x, y, **style):
    x = np.asarray(x, dtype=np.int64)
    y = np.asarray(y, dtype=np.float64) / _GIB
    # Do not draw a line through transitions with no sample for this series.
    gaps = np.flatnonzero(np.diff(x) > 1) + 1
    return go.Scatter(
        x=np.insert(x, gaps, x[gaps] - 1), y=np.insert(y, gaps, np.nan),
        mode="lines+markers" if len(x) < 100 else "lines", **style,
    )


def _figure(traces, axis_title):
    fig = go.Figure(traces)
    fig.update_layout(xaxis_title="Transition number", yaxis_title=axis_title)
    return fig


def heap_figure(samples, ranks):
    measured = samples[samples.heap_bytes.ge(0)]
    summary = measured.groupby("transition_nr").heap_bytes.agg(
        ["min", "max", "median"],
    )
    traces = [
        _line(summary.index, summary["min"], line={"width": 0},
              marker={"size": 0}, showlegend=False, hoverinfo="skip"),
        _line(summary.index, summary["max"], name="Min–max across ranks",
              line={"width": 0}, marker={"size": 0}, fill="tonexty",
              fillcolor="rgba(9,105,96,0.2)", hoverinfo="skip"),
        _line(summary.index, summary["median"], name="Median across ranks",
              line={"color": "#096960", "width": 2}),
    ]
    for rank, rows in measured[measured["rank"].isin(ranks)].groupby("rank"):
        ordered = rows.sort_values("transition_nr")
        traces.append(_line(ordered.transition_nr, ordered.heap_bytes,
                            name=f"Rank {rank}"))
    return _figure(traces, "Estimated Julia heap (GiB)")


def node_figure(samples, nodes):
    measured = samples[samples.node_available_bytes.ge(0)]
    traces = []
    for node, rows in measured[measured.node.isin(nodes)].groupby("node"):
        ordered = rows.sort_values("transition_nr")
        traces.append(_line(ordered.transition_nr, ordered.node_available_bytes,
                            name=f"Node {node}"))
    return _figure(traces, "Available physical RAM (GiB)")


def _active_path(first, second, active):
    return second if active == 2 and second else first


def _options(values, label):
    return [{"value": value, "label": f"{label} {value}"} for value in values]


def register_apply_memory(app, get_samples):
    @app.callback(
        Output("heap-ranks", "options"), Output("heap-ranks", "value"),
        Output("heap-ranks", "disabled"), Output("ram-nodes", "options"),
        Output("ram-nodes", "value"), Output("ram-nodes", "disabled"),
        Input("page", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"), Input("active-trace", "value"),
        State("heap-ranks", "value"), State("ram-nodes", "value"),
    )
    def options(page, first, second, active, selected_ranks, selected_nodes):
        if page != "memory":
            raise PreventUpdate
        path = _active_path(first, second, active)
        ranks = nodes = []
        if path:
            try:
                rows = get_samples(path)
                heap = rows.loc[rows.heap_bytes.ge(0), "rank"]
                ram = rows.loc[rows.node_available_bytes.ge(0), "node"]
                ranks = sorted(set(heap))
                nodes = sorted(set(ram))
            except (ValueError, OSError):
                # The plot callback reports the read error to the user.
                pass
        rank_values = sorted(set(selected_ranks or []) & set(ranks))
        node_values = sorted(set(selected_nodes or []) & set(nodes))
        if selected_nodes is None or (selected_nodes and not node_values):
            node_values = nodes[:_DEFAULT_NODES] or None
        return (_options(ranks, "Rank"), rank_values, not ranks,
                _options(nodes, "Node"), node_values, not nodes)

    @app.callback(
        Output("heap-memory-content", "children"),
        Output("node-ram-content", "children"),
        Input("page", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"), Input("active-trace", "value"),
        Input("heap-ranks", "value"), Input("ram-nodes", "value"),
    )
    def draw(page, first, second, active, ranks, nodes):
        if page != "memory":
            raise PreventUpdate
        path = _active_path(first, second, active)
        if not path:
            return html.P("Select a trace to see memory measurements."), None
        try:
            rows = get_samples(path)
        except (ValueError, OSError) as exc:
            return html.P(f"Unable to load memory samples: {exc}"), None
        heap = html.P("Julia heap measurements are unavailable for this trace.")
        if rows.heap_bytes.ge(0).any():
            heap = dcc.Graph(figure=heap_figure(rows, ranks or []))
        ram = html.P("Node RAM measurements are unavailable for this trace.")
        if rows.node_available_bytes.ge(0).any():
            fig = node_figure(rows, nodes or [])
            ram = (dcc.Graph(figure=fig) if fig.data else
                   html.P("Select one or more nodes to see available RAM."))
        return heap, ram
