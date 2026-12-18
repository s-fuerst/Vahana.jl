"""Multi-page instrumentation dashboard with per-browser shared run selections."""
from __future__ import annotations

from functools import lru_cache
from pathlib import Path
from threading import Lock
import re
import h5py
import pandas as pd
from dash import Dash, Input, Output, State, dash_table, dcc, html, no_update
from dash.exceptions import PreventUpdate
from dash.dash_table.Format import Format, Group, Scheme

from analysis import (
    PHASES, PRE_PHASES, POST_PHASES, SHARES, TIMINGS, _selected_phase_rows,
    phases, phase_figure, phase_summary, selected_summary, step_figure,
    timing_shares, timing_totals, transition_summary, transition_totals,
)
from apply_memory import load_apply_memory, register_apply_memory
from explorer import explorer_layout, register_explorer
from filter_comparison import (
    comparison_mode, mode_options, peer_key, table_view, total_view,
)
from scaling import cached_measure
from scaling_view import page_options, register_scaling, scaling_layout
from run_comparison import comparison_layout, comparison_view, summarize
from trace_controls import (
    catalog_for, parameter_controls, register_selectors, source_controls,
)
from fast_reader import load_trace
from hdf5_reader import _resolve_files
from initialization import init_events
from initialization_view import initialization_layout, register_initialization
from shared_memory import register_shared_memory, shared_memory_layout
from gc_view import gc_layout, register_gc
from event_views import (
    align_event_timelines,
    event_table_frame,
    event_timeline,
    filter_events,
)

CARD = {"background": "white", "borderRadius": "12px"}
PAGES = ("Traces", "Filters", "Initialization", "Plots", "Scaling",
         "Timelines", "Explorer", "Events", "Agents", "Memory", "GC")


def parse_step_range(value: str | None) -> tuple[int, int] | None:
    """Parse an inclusive single step or range; None means no text filter."""
    if not value or not value.strip() or value.strip().lower() == "all":
        return None
    match = re.fullmatch(r"\s*(-?\d+)\s*(?:-\s*(-?\d+)\s*)?", value)
    if not match:
        raise ValueError("Enter all, a step, or an inclusive range such as 5-7.")
    start = int(match.group(1))
    end = int(match.group(2)) if match.group(2) is not None else start
    if start > end:
        raise ValueError("The first step must not exceed the last step.")
    return start, end


def scope_steps(events: pd.DataFrame, phase_data: pd.DataFrame, value: str | None) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Filter event and phase metrics to calls whose apply event has a selected step."""
    bounds = parse_step_range(value)
    if bounds is None:
        return events, phase_data
    calls = events.loc[(events.label == "apply_total") & events.step.between(*bounds), "transition_nr"].unique()
    return events[events.transition_nr.isin(calls)], phase_data[phase_data.transition_nr.isin(calls)]


def scan_directory(directory: str) -> tuple[list[dict], list[dict], str]:
    path = Path(directory).expanduser().resolve()
    if not path.is_dir():
        raise ValueError(f"Not a directory: {path}")
    folders = [{"label": "↰ Parent directory", "value": str(path.parent)}]
    folders += [{"label": p.name + "/", "value": str(p)} for p in sorted(path.iterdir()) if p.is_dir()]
    files = []
    for p in sorted(path.glob("*.h5")):
        try:
            with h5py.File(p, "r") as f:
                if "instrumentation/events" in f:
                    files.append({"label": p.name, "value": str(p)})
        except (OSError, ValueError):
            continue
    rank_candidates = {}
    all_candidates = {}
    for entry in files:
        candidate = Path(entry["value"])
        match = re.match(r"^(.*)_(\d+)\.h5$", candidate.name)
        if not match:
            continue
        all_candidates.setdefault(match.group(1), []).append(int(match.group(2)))
        try:
            with h5py.File(candidate, "r") as f:
                dataset = f["instrumentation/events"]
                counts = f["instrumentation"].attrs.get("n_events_per_rank", [])
                # A filename suffix alone may be an MPI size, not a rank.
                if len(counts) != 1 or "rank" not in (dataset.dtype.names or ()) or not len(dataset):
                    continue
                ranks = dataset.fields("rank")[:]
                rank = int(match.group(2))
                if not (ranks == rank).all():
                    continue
                rank_candidates.setdefault(match.group(1), []).append(rank)
        except (OSError, ValueError, TypeError):
            continue
    for base, ranks in sorted(rank_candidates.items()):
        if len(ranks) >= 2 and len(ranks) == len(set(ranks)) and sorted(ranks) == sorted(all_candidates[base]):
            files.append({"label": f"{base} (all rank files)", "value": str(path / base)})
    return folders, files, str(path)


def _signature(path: str) -> tuple[str, tuple[tuple[str, int, int], ...]]:
    requested = str(Path(path).resolve())
    files = []
    for p, _ in _resolve_files(requested):
        stat = p.stat()
        files.append((str(p), stat.st_mtime_ns, stat.st_size))
    return requested, tuple(files)


@lru_cache(maxsize=4)
def _cached_trace(path: str, files: tuple[tuple[str, int, int], ...]) -> pd.DataFrame:
    return load_trace(path)


# lru_cache alone allows concurrent callbacks to repeat a cold computation.
_trace_lock = Lock()
_phase_lock = Lock()
_init_lock = Lock()
_apply_memory_lock = Lock()


def get_trace(path: str) -> pd.DataFrame:
    signature = _signature(path)
    with _trace_lock:
        return _cached_trace(*signature)


@lru_cache(maxsize=4)
def _cached_phases(path: str, files: tuple[tuple[str, int, int], ...]) -> pd.DataFrame:
    with _trace_lock:
        events = _cached_trace(path, files)
    return phases(events)


@lru_cache(maxsize=4)
def _cached_init(path, files):
    with _trace_lock:
        events = _cached_trace(path, files)
    return init_events(events)


def get_init(path):
    with _init_lock:
        return _cached_init(*_signature(path))


@lru_cache(maxsize=4)
def _cached_apply_memory(path, files):
    return load_apply_memory(path)


def get_apply_memory(path):
    signature = _signature(path)
    with _apply_memory_lock:
        return _cached_apply_memory(*signature)


def get_phases(path: str) -> pd.DataFrame:
    signature = _signature(path)
    with _phase_lock:
        return _cached_phases(*signature)


def _names(*runs: pd.DataFrame) -> list[str]:
    return sorted({str(c) for run in runs for c in run.loc[run.label == "transition", "caller"] if str(c)})


def _filter_paths(first, second, active, mode):
    mode = comparison_mode(first, second, mode)
    path, other = (second, first) if active == 2 and second else (first, second)
    return path, other if mode != "active" else None, mode


def _scoped_trace(path, step_range):
    return scope_steps(get_trace(path), get_phases(path), step_range)


def create_dashboard(initial_directory: str | Path, initial_file: str | Path | None = None) -> Dash:
    app = Dash(__name__, title="Vahana instrumentation")
    initial_directory = str(Path(initial_directory).expanduser().resolve())
    initial_file = str(Path(initial_file).resolve()) if initial_file else None
    app.layout = html.Div([
        dcc.Store(id="initial-file", data=initial_file),
        dcc.Store(id="trace-preferences", storage_type="local"),
        dcc.Store(id="selection-state"),
        dcc.Store(id="phase-selection-state"),
        dcc.Store(id="rank-selection-state"),
        html.Aside([
            html.H2("Vahana"), html.P("Instrumentation"),
            html.Nav(dcc.RadioItems(
                id="page", value="traces",
                options=page_options(PAGES, False),
            ), **{"aria-label": "Dashboard pages"}),
        ]),
        dcc.Loading(
            delay_show=120,
            delay_hide=160,
            parent_className="workspace",
            overlay_style={"visibility": "visible"},
            custom_spinner=html.Div(
                html.Div("Loading and processing traces…", role="status"),
                className="busy",
            ),
            children=html.Main([
            html.H1("Instrumentation insights"),
            source_controls(initial_directory),
            parameter_controls(),
            html.Div(id="trace-summary"),
            comparison_layout(),
            html.Div(id="load-error", style={"color": "#a21d1d"}),
            html.Section(id="filters-page", children=[
                html.H2("Step selection"),
                html.Label("Step or inclusive range (tables and phase plot)"),
                dcc.Input(id="step-range", type="text", value="all", placeholder="all or 5-7", debounce=True),
                html.Div(id="step-range-error", style={"color": "#a21d1d"}),
                html.H2("Table values"),
                dcc.RadioItems(id="filter-table-mode", value="active",
                               options=mode_options(False), inline=True),
                html.P("Δ = Trace 2 minus Trace 1; Δ % is relative to Trace 1. "
                       "Shares use percentage points (pp) in Δ only. "
                       "Selected totals are calculated separately for each "
                       "trace before comparison."),
                html.H2("Phase selection"),
                html.P("All three tables show GC, compilation and "
                       "recompilation as shares of rank-local phase time. "
                       "Compilation includes recompilation. Shares are "
                       "duration-weighted. Blank values or dashes mean "
                       "unavailable, not zero."),
                html.P("Select one or more phases. Pre/Post select the named "
                       "individual phases; they do not reproduce the former "
                       "dynamically calculated local-work aggregates. Phase "
                       "metrics cover all transitions in the selected steps."),
                html.Button("Select all", id="phase-all", n_clicks=0),
                html.Button("Remove all", id="phase-none", n_clicks=0),
                html.Button("Pre-transition", id="phase-pre", n_clicks=0),
                html.Button("Post-transition", id="phase-post", n_clicks=0),
                dash_table.DataTable(id="phase-table", row_selectable="multi", selected_row_ids=[], data=[], columns=[], sort_action="native", style_table={"overflowX": "auto"}, style_cell={"padding": "7px", "textAlign": "left", "minWidth": "105px"}),
                html.Div(id="phase-total"),
                html.H2("Transition selection"),
                html.P("Select one or more transitions for both plots. "
                       "Phase metrics use the selected phases. Apply "
                       "sent/received covers the entire apply call."),
                html.Button("Select all", id="select-all", n_clicks=0),
                html.Button("Remove all", id="remove-all", n_clicks=0, style={"marginLeft": "8px"}),
                dash_table.DataTable(id="transition-table", row_selectable="multi", selected_row_ids=[], data=[], columns=[], sort_action="native", style_table={"overflowX": "auto"}, style_cell={"padding": "7px", "textAlign": "left", "minWidth": "105px"}),
                html.Div(id="transition-total"),
                html.P("Mean and max use the maximum rank duration per call. "
                       "Mean apply barrier time sums barriers per call and "
                       "rank, then averages across calls and ranks. It covers "
                       "the whole apply; missing barriers count as zero. "
                       "The total sums per-transition means and maxima, "
                       "which may occur in different calls. Bytes are volumes, "
                       "not necessarily physical traffic."),
                html.H2("Rank selection"),
                html.P("Rank selection affects the phase and agent plots. "
                       "The step comparison and other tables use all ranks. "
                       "Mean phase time sums selected phases per call, then "
                       "averages over calls. The total averages rank means. "
                       "Rank IDs come from the active trace and are matched "
                       "by number in comparisons."),
                html.Button("Select all", id="rank-all", n_clicks=0),
                html.Button("Remove all", id="rank-none", n_clicks=0, style={"marginLeft": "8px"}),
                dash_table.DataTable(id="rank-table", row_selectable="multi", selected_row_ids=[], data=[], columns=[], sort_action="native", style_table={"overflowX": "auto"}, style_cell={"padding": "7px", "textAlign": "left", "minWidth": "105px"}),
                html.Div(id="rank-total"),
            ], style={**CARD, "display": "none"}),
            initialization_layout(),
            shared_memory_layout(),
            gc_layout(),
            html.Section(id="plots-page", children=[
                html.H2("Duration over steps"),
                html.P("Solid lines show apply_total when all phases are "
                       "selected, otherwise the selected phases without "
                       "explicit barriers. Dashed lines show the selected "
                       "counter. Each line sums per-call rank maxima by step; "
                       "the maxima may come from different ranks. Compilation "
                       "includes recompilation. Missing measurements leave "
                       "gaps and interrupt cumulative totals."),
                html.Label("Dashed line and phase hatching"),
                dcc.RadioItems(id="plot-overlay", inline=True,
                               options={"none": "None", **TIMINGS},
                               value="compile"),
                html.Label("Duration display"),
                dcc.RadioItems(id="duration-mode", options=[{"label": "Per step", "value": "step"}, {"label": "Cumulative", "value": "cumulative"}], value="step", inline=True),
                dcc.Graph(id="step-plot"),
                html.H2("Phase comparison across ranks"),
                html.P("Hatching shows the selected counter, capped at the "
                       "bar height. Hover for full values. Synchronizing "
                       "phases can include waiting."),
                dcc.Graph(id="phase-plot"),
            ], style=CARD),
            scaling_layout(),
            html.Section(id="timelines-page", children=[
                html.H2("Event timelines"),
                html.P(
                    "Timelines use the global filters of the active trace. "
                    "Narrower bars indicate nesting inferred from visible "
                    "intervals; identical intervals can be ambiguous. Zoom in "
                    "to see short events. Time starts at each rank's first "
                    "selected apply; clocks are not globally synchronized. "
                    "Gray bars show apply_total for context. Hatching shows "
                    "the selected amount, not when it occurred, capped at "
                    "the bar width. Tooltips show full rank-local counters. "
                    "Parent events include nested events. Compilation includes "
                    "recompilation. Gaps need not mean idle time."
                ),
                html.Label("Hatching"),
                dcc.RadioItems(id="timeline-overlay", options=TIMINGS,
                               value="gc_pause", inline=True),
                html.H3("Trace 1"), dcc.Graph(id="timeline-event-plot"),
                html.Div([
                    html.H3("Trace 2"), dcc.Graph(id="timeline-event-plot-2"),
                ], id="timeline-second"),
            ], style={**CARD, "display": "none"}),
            explorer_layout(),
            html.Section(id="events-page", children=[
                html.H2("Events"),
                html.P(
                    "Active trace events filtered by step, transition, "
                    "phase and rank. With all transitions and phases selected, "
                    "all events are shown, including initialization. Selected "
                    "transitions limit events to those apply calls; selected "
                    "phases show their intervals and nested apply events. "
                    "Start times are relative to the minimum filtered start "
                    "before pagination. MPI clocks are rank-local and cannot "
                    "establish cross-rank order. Nanosecond fields are text "
                    "for precision. Compilation includes recompilation. "
                    "Blank compiler times are unavailable, not zero."
                ),
                html.Div(id="events-status"),
                dash_table.DataTable(id="events-table", data=[], columns=[], page_action="custom", page_current=0, page_size=50, page_count=0, sort_action="custom", sort_mode="single", sort_by=[], style_table={"overflowX": "auto"}, style_cell={"padding": "6px", "textAlign": "left", "minWidth": "110px"}),
            ], style={**CARD, "display": "none"}),
            html.Section(id="agents-page", children=[
                html.H2("Agent distribution"), html.P("Live agent counts at transition entry, per rank and agent type, for the active trace."),
                html.Label("Transition"), dcc.Dropdown(id="agent-transition", clearable=False),
                html.Label("Agent type"), dcc.Dropdown(id="agent-type", clearable=False),
                dcc.Graph(id="agent-plot"),
            ], style={**CARD, "display": "none"}),
            ]),
        ),
    ], className="dashboard")

    @app.callback(Output("step-range-error", "children"), Input("step-range", "value"))
    def validate_step_range(value):
        try:
            parse_step_range(value)
            return ""
        except ValueError as exc:
            return str(exc)

    @app.callback(Output("directory", "value"), Input("directories", "value"), prevent_initial_call=True)
    def browse(path):
        return path if path else no_update

    register_selectors(app)

    @app.callback(
        Output("run-comparison", "hidden"), Output("run-metrics", "children"),
        Input("page", "value"), Input("trace-1", "value"),
        Input("trace-2", "value"), Input("run-scope", "value"),
    )
    def run_metrics(page, first, second, scope):
        if page != "traces" or not first:
            return True, []
        try:
            runs = [summarize(get_trace(p), scope)
                    for p in (first, second) if p]
            return False, comparison_view(runs)
        except (ValueError, OSError) as exc:
            return False, str(exc)
    register_initialization(app, get_init)
    register_shared_memory(app, get_trace)
    register_apply_memory(app, get_apply_memory)
    register_gc(app, get_trace, parse_step_range)
    register_scaling(app, PAGES,
                     cached_measure(_signature, get_trace, get_phases),
                     parse_step_range)

    @app.callback(
        Output("directories", "options"), Output("catalog", "data"),
        Output("experiment", "options"), Output("experiment", "value"),
        Output("scan-status", "children"), Input("directory", "value"),
        Input("scan", "n_clicks"), State("initial-file", "data"),
        State("trace-preferences", "data"),
    )
    def scan(directory, clicks, initial, preferences):
        try:
            folders, files, resolved = scan_directory(directory or "")
            if initial and str(Path(initial).parent) == resolved and not any(f["value"] == initial for f in files):
                try:
                    _resolve_files(initial)
                except FileNotFoundError:
                    pass
                else:
                    files.append({"label": f"{Path(initial).name} (all rank files)", "value": initial})
            prefs = preferences or {}
            if (not isinstance(prefs, dict)
                    or prefs.get("directory") != resolved):
                prefs = {}
            paths = {f["value"] for f in files}
            first = prefs.get("trace1")
            catalog = catalog_for(
                files, resolved, first if first in paths else initial,
                prefs.get("trace2"), prefs.get("experiment"),
                prefs.get("variable"),
            )
            groups = catalog["groups"]
            options = [{"label": name, "value": name}
                       for name in sorted(groups)]
            options.append({"label": "All files · manual", "value": ""})
            unit = "experiment" if len(groups) == 1 else "experiments"
            traces = "trace" if len(files) == 1 else "traces"
            status = (f"{len(files)} {traces} · {len(groups)} {unit}"
                      if files else f"No instrumentation files in {resolved}")
            return folders, catalog, options, catalog["experiment"], status
        except (ValueError, OSError) as exc:
            return no_update, no_update, no_update, no_update, str(exc)

    @app.callback(
        [Output(f"{name.lower()}-page", "style") for name in PAGES],
        Input("page", "value"),
    )
    def page(value):
        return tuple(
            {**CARD, "display": "block" if value == name.lower() else "none"}
            for name in PAGES
        )

    @app.callback(
        Output("filter-table-mode", "options"),
        Output("filter-table-mode", "value"),
        Input("trace-1", "value"), Input("trace-2", "value"),
    )
    def filter_modes(path1, path2):
        comparable = bool(path1 and path2)
        return mode_options(comparable), no_update if comparable else "active"

    @app.callback(
        Output("phase-table", "data"), Output("phase-table", "columns"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"), Input("step-range", "value"),
        Input("filter-table-mode", "value"),
    )
    def phase_rows(path1, path2, active, step_range, mode="active"):
        path, other_path, mode = _filter_paths(path1, path2, active, mode)
        if not path:
            return [], []
        try:
            data = phase_summary(*_scoped_trace(path, step_range),
                                 rounded=mode == "active")
            other = None
            if other_path:
                other = phase_summary(*_scoped_trace(other_path, step_range),
                                      rounded=False)
            return table_view(data, list(data.columns), other, active, mode)
        except ValueError:
            return no_update, no_update
        except Exception:
            return [], []

    @app.callback(Output("phase-table", "selected_rows"), Output("phase-table", "selected_row_ids"),
                  Output("phase-selection-state", "data"),
                  Input("phase-all", "n_clicks"), Input("phase-none", "n_clicks"),
                  Input("phase-pre", "n_clicks"), Input("phase-post", "n_clicks"),
                  Input("phase-table", "data"), State("phase-table", "selected_row_ids"),
                  State("phase-selection-state", "data"))
    def select_phases(all_clicks, none_clicks, pre_clicks, post_clicks, data, selected, state):
        if not data:
            return [], [], None
        clicks = [all_clicks or 0, none_clicks or 0, pre_clicks or 0, post_clicks or 0]
        previous = state.get("clicks") if state else None
        if previous is None:
            chosen = set(PHASES)
        elif clicks[0] != previous[0]:
            chosen = set(PHASES)
        elif clicks[1] != previous[1]:
            chosen = set()
        elif clicks[2] != previous[2]:
            chosen = set(PRE_PHASES)
        elif clicks[3] != previous[3]:
            chosen = set(POST_PHASES)
        else:
            chosen = set(selected or [])
        indices = [i for i, row in enumerate(data) if row["id"] in chosen]
        return indices, [data[i]["id"] for i in indices], {"clicks": clicks}

    @app.callback(
        Output("phase-total", "children"),
        Output("transition-total", "children"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"),
        Input("phase-table", "selected_row_ids"),
        Input("transition-table", "selected_row_ids"),
        Input("step-range", "value"), Input("page", "value"),
        Input("filter-table-mode", "value"),
    )
    def totals(path1, path2, active, selected_phases, selected_names,
               step_range, page="filters", mode="active"):
        if page != "filters":
            raise PreventUpdate
        path, other_path, mode = _filter_paths(path1, path2, active, mode)
        common = ["Mean phase (ms)", "Max phase (ms)", *SHARES.values()]
        phase_cols = ["Phase", *common]
        transition_cols = ["Transition", *common, "Apply sent (MiB)",
                           "Apply received (MiB)", "Mean apply barrier (ms)"]

        def aggregate(trace_path):
            phase_total = transition_total = None
            if trace_path:
                events, data = _scoped_trace(trace_path, step_range)
                names = events.loc[events.label == "apply_total", "caller"]
                selected = selected_phases or []
                rounded = mode == "active"
                phase_total = selected_summary(
                    events, names.unique().tolist(), selected, data,
                    rounded=rounded,
                )
                transition_total = transition_totals(
                    events, selected_names or [], selected, data,
                    rounded=rounded,
                )
            return phase_total, transition_total

        try:
            phase, transition = aggregate(path)
            other_phase, other_transition = aggregate(other_path)
            return (
                total_view("Selected phases", phase_cols, phase, other_phase,
                           active, mode),
                total_view("Selected transitions", transition_cols, transition,
                           other_transition, active, mode),
            )
        except ValueError:
            return no_update, no_update
        except Exception as exc:
            return (html.P(f"Unable to calculate phase total: {exc}"),
                    html.P(f"Unable to calculate transition total: {exc}"))

    @app.callback(
        Output("transition-table", "data"),
        Output("transition-table", "columns"),
        Output("agent-transition", "options"),
        Output("agent-transition", "value"), Output("agent-type", "options"),
        Output("agent-type", "value"), Output("load-error", "children"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"),
        Input("phase-table", "selected_row_ids"),
        Input("step-range", "value"), Input("filter-table-mode", "value"),
        State("agent-transition", "value"), State("agent-type", "value"),
    )
    def load_controls(path1, path2, active, phase, step_range, mode="active",
                      current_transition=None, current_type=None):
        if not path1:
            return [], [], [], None, [], None, ""
        try:
            runs = {p: get_trace(p) for p in (path1, path2) if p}
            names = _names(*runs.values())
            path, other_path, mode = _filter_paths(path1, path2, active, mode)

            def summary(trace_path):
                events, phase_data = scope_steps(
                    runs[trace_path], get_phases(trace_path), step_range,
                )
                return transition_summary(
                    events, names, phase or [], phase_data,
                    rounded=mode == "active",
                )

            data = summary(path)
            other = summary(other_path) if other_path else None
            rows, columns = table_view(
                data, list(data.columns), other, active, mode,
            )
            events = runs[path]
            transitions = events[events.label == "transition"]
            nrs = sorted(int(x) for x in transitions.transition_nr.unique())
            types = sorted(str(x) for x in transitions["type"].unique() if str(x))
            nr = current_transition if current_transition in nrs else next(
                iter(nrs), None,
            )
            agent_type = current_type if current_type in types else next(
                iter(types), None,
            )
            nr_options = [{"label": str(n), "value": n} for n in nrs]
            type_options = [{"label": t, "value": t} for t in types]
            return rows, columns, nr_options, nr, type_options, agent_type, ""
        except ValueError as exc:
            return (*([no_update] * 6), str(exc))
        except Exception as exc:
            return [], [], [], None, [], None, f"Cannot load trace: {exc}"

    @app.callback(
        Output("transition-table", "selected_rows"), Output("transition-table", "selected_row_ids"),
        Output("selection-state", "data"),
        Input("select-all", "n_clicks"), Input("remove-all", "n_clicks"), Input("transition-table", "data"),
        State("transition-table", "selected_row_ids"), State("trace-1", "value"),
        State("trace-2", "value"), State("selection-state", "data"),
    )
    def select_all(clicks, remove_clicks, data, selected_ids, path1, path2, state):
        if not data or not path1:
            return [], [], None
        previous = state or {}
        paths = [path1, path2]
        if previous.get("paths") != paths:
            rows = list(range(len(data)))
        elif previous.get("remove_clicks", 0) != remove_clicks:
            rows = []
        elif previous.get("clicks", 0) != clicks:
            rows = list(range(len(data)))
        else:
            selected = set(selected_ids or [])
            rows = [i for i, row in enumerate(data) if row["id"] in selected]
        return rows, [data[i]["id"] for i in rows], {
            "paths": paths, "clicks": clicks, "remove_clicks": remove_clicks,
        }

    rank_columns = ["Rank", "Mean phase (ms)", *SHARES.values()]

    @app.callback(
        Output("rank-table", "data"), Output("rank-table", "columns"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"),
        Input("phase-table", "selected_row_ids"),
        Input("transition-table", "selected_row_ids"),
        Input("step-range", "value"), Input("filter-table-mode", "value"),
    )
    def rank_rows(path1, path2, active, selected_phases, selected_names,
                  step_range, mode="active"):
        path, other_path, mode = _filter_paths(path1, path2, active, mode)
        if not path:
            return [], []

        def summary(trace_path):
            all_events = get_trace(trace_path)
            ranks = sorted(int(r) for r in all_events["rank"].unique())
            events, phase_data = scope_steps(
                all_events, get_phases(trace_path), step_range,
            )
            calls = events.loc[
                events.label.eq("apply_total")
                & events.caller.isin(selected_names or []), "transition_nr",
            ].unique()
            rows = _selected_phase_rows(phase_data, selected_phases or [])
            rows = rows[rows.transition_nr.isin(calls)]
            totals = timing_totals(rows, "rank")
            summary = totals.join(timing_shares(totals))
            summary["_calls"] = rows.groupby("rank").transition_nr.nunique()
            summary = summary.rename_axis("Rank").reset_index().rename(
                columns={"duration_ms": "_duration"},
            )
            data = pd.DataFrame({"Rank": ranks}).merge(
                summary, on="Rank", how="left",
            )
            data["_mean"] = data["_duration"] / data["_calls"].replace(
                0, float("nan"),
            )
            data["Mean phase (ms)"] = data["_mean"]
            if mode == "active":
                share_columns = list(SHARES.values())
                data[share_columns] = data[share_columns].round(2)
                data["Mean phase (ms)"] = data["_mean"].map(
                    lambda value: round(float(value), 2),
                )
            return data

        try:
            data = summary(path)
            other = summary(other_path) if other_path else None
            return table_view(
                data, rank_columns, other, active, mode,
                peer_fields=("_duration", "_mean", *SHARES),
            )
        except ValueError:
            return no_update, no_update
        except Exception:
            return [], []

    @app.callback(Output("rank-table", "selected_rows"), Output("rank-table", "selected_row_ids"),
                  Output("rank-selection-state", "data"), Input("rank-all", "n_clicks"),
                  Input("rank-none", "n_clicks"), Input("rank-table", "data"),
                  State("rank-table", "selected_row_ids"), State("trace-1", "value"),
                  State("trace-2", "value"), State("active-trace", "value"), State("rank-selection-state", "data"))
    def select_ranks(all_clicks, none_clicks, data, selected, path1, path2, active, state):
        if not data:
            return [], [], None
        previous = state or {}
        path = path1 if active == 1 else path2
        if previous.get("path") != path or previous.get("all", 0) != all_clicks:
            indices = list(range(len(data)))
        elif previous.get("none", 0) != none_clicks:
            indices = []
        else:
            chosen = set(selected or [])
            indices = [i for i, row in enumerate(data) if row["id"] in chosen]
        return indices, [data[i]["id"] for i in indices], {"path": path, "all": all_clicks, "none": none_clicks}

    @app.callback(
        Output("rank-total", "children"),
        Input("rank-table", "data"), Input("rank-table", "selected_row_ids"),
        State("active-trace", "value"), State("filter-table-mode", "value"),
    )
    def rank_total(data, selected, active=1, mode="active"):
        chosen = set(selected or [])
        rows = [row for row in (data or []) if row["id"] in chosen]
        peer_duration = peer_key("_duration")
        comparing = mode != "active" and any(peer_duration in r for r in rows)

        def aggregate(peer=False):
            duration_key = peer_duration if peer else "_duration"
            mean_key = peer_key("_mean") if peer else "_mean"
            measured = [r for r in rows if r.get(duration_key) is not None]
            result = None
            if measured:
                duration = sum(r[duration_key] for r in measured)
                mean = sum(r[mean_key] for r in measured) / len(measured)
                result = {"Mean phase (ms)": mean}
                for column, title in SHARES.items():
                    key = peer_key(column) if peer else column
                    values = [r.get(key) for r in measured]
                    if duration and all(pd.notna(v) for v in values):
                        result[title] = 100 * sum(values) / duration
                if not comparing:
                    result = {c: round(v, 2) for c, v in result.items()}
            return result

        result = aggregate()
        other = aggregate(peer=True) if comparing else None
        if result is None and other is None:
            return html.P("Selected ranks: no phase data.")
        return total_view("Selected ranks (mean)", rank_columns, result, other,
                          active, mode if comparing else "active")

    @app.callback(
        Output("step-plot", "figure"), Output("phase-plot", "figure"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"),
        Input("phase-table", "selected_row_ids"),
        Input("step-range", "value"), Input("duration-mode", "value"),
        Input("transition-table", "selected_row_ids"),
        Input("rank-table", "selected_row_ids"), Input("page", "value"),
        Input("plot-overlay", "value"),
    )
    def plots(path1, path2, active, phase, step_range, mode, selected, ranks,
              page="plots", overlay="none"):
        if page != "plots":
            raise PreventUpdate
        import plotly.graph_objects as go
        if not path1:
            return go.Figure(), go.Figure()
        try:
            paths = [p for p in (path1, path2) if p]
            runs = [(f"Trace {i}: {Path(p).name}", get_trace(p))
                    for i, p in enumerate(paths, 1)]
            path = path2 if active == 2 and path2 else path1
            events = runs[-1 if active == 2 else 0][1]
            selected_phases = phase or []
            all_phases = set(selected_phases) == set(PHASES)
            run_phases = None if all_phases else [get_phases(p) for p in paths]
            overview = step_figure(
                runs,
                selected or [], mode == "cumulative",
                selected_phases=None if all_phases else selected_phases,
                phase_data=run_phases, overlay=overlay,
            )
            try:
                bounds = parse_step_range(step_range)
            except ValueError as exc:
                return overview, go.Figure().add_annotation(text=str(exc), showarrow=False)
            selected_steps = None if bounds is None else sorted(
                int(s) for s in events["step"].dropna().unique() if bounds[0] <= s <= bounds[1]
            )
            return overview, phase_figure(
                events, get_phases(path), selected or [], phase or [],
                selected_steps, Path(path).name, ranks or [], overlay,
            )
        except Exception as exc:
            error = go.Figure().add_annotation(text=f"Unable to render plots: {exc}", showarrow=False)
            return error, error

    def filtered_view(path1, path2, active, names, phase_names, ranks, step_range):
        path = path1 if active == 1 else path2
        if not path:
            raise ValueError("Select an active trace.")
        events = get_trace(path)
        filtered = filter_events(events, names or [], phase_names or [], ranks or [], parse_step_range(step_range))
        keys = filtered[["transition_nr", "rank"]].drop_duplicates()
        apply_events = events[events.label == "apply_total"].merge(keys, on=["transition_nr", "rank"], how="inner")
        return filtered, apply_events

    @app.callback(Output("timeline-event-plot", "figure"), Output("timeline-event-plot-2", "figure"),
                  Input("trace-1", "value"), Input("trace-2", "value"),
                  Input("transition-table", "selected_row_ids"), Input("phase-table", "selected_row_ids"),
                  Input("rank-table", "selected_row_ids"),
                  Input("step-range", "value"), Input("page", "value"),
                  Input("timeline-overlay", "value"))
    def timelines(path1, path2, names, selected_phases, ranks, step_range,
                  page="timelines", overlay="gc_pause"):
        if page != "timelines":
            raise PreventUpdate
        import plotly.graph_objects as go
        def render(path):
            if not path:
                return go.Figure().add_annotation(text="Select a trace.", showarrow=False)
            try:
                filtered, apply_events = filtered_view(path, None, 1, names, selected_phases, ranks, step_range)
                return event_timeline(filtered, apply_events,
                                      Path(path).name, overlay)
            except Exception as exc:
                return go.Figure().add_annotation(text=f"Unable to render timeline: {exc}", showarrow=False)
        first = render(path1)
        second = first if path1 == path2 else render(path2)
        align_event_timelines(first, second)
        return first, second

    @app.callback(Output("events-table", "page_current"),
                  Input("trace-1", "value"), Input("trace-2", "value"), Input("active-trace", "value"),
                  Input("transition-table", "selected_row_ids"), Input("phase-table", "selected_row_ids"),
                  Input("rank-table", "selected_row_ids"), Input("step-range", "value"), prevent_initial_call=True)
    def reset_event_page(*_):
        return 0

    @app.callback(Output("events-table", "data"), Output("events-table", "columns"), Output("events-table", "page_count"), Output("events-status", "children"),
                  Input("trace-1", "value"), Input("trace-2", "value"), Input("active-trace", "value"),
                  Input("transition-table", "selected_row_ids"), Input("phase-table", "selected_row_ids"),
                  Input("rank-table", "selected_row_ids"), Input("step-range", "value"),
                  Input("events-table", "page_current"),
                  Input("events-table", "page_size"),
                  Input("events-table", "sort_by"), Input("page", "value"))
    def events_page(path1, path2, active, names, selected_phases, ranks,
                    step_range, page, size, sort_by, view="events"):
        if view != "events":
            raise PreventUpdate
        try:
            events, _ = filtered_view(path1, path2, active, names, selected_phases, ranks, step_range)
            data = event_table_frame(events)
            count = len(data)
            if sort_by and sort_by[0].get("column_id") in data.columns:
                data = data.sort_values(sort_by[0]["column_id"], ascending=sort_by[0].get("direction") != "desc", kind="stable")
            else:
                data = data.sort_values(["transition_nr", "rank", "start_rel_ms"], kind="stable")
            numeric_columns = {c for c in data.columns if pd.api.types.is_numeric_dtype(data[c])}
            exact_text_columns = {
                c for c in data.columns
                if c.endswith("_ns") or c in ("agent_sum_sq_hi", "agent_sum_sq_lo")
                or (pd.api.types.is_integer_dtype(data[c]) and
                    (data[c].gt(2**53 - 1).any() or data[c].lt(-(2**53 - 1)).any()))
            }
            size = max(1, int(size or 50))
            data = data.iloc[max(0, int(page or 0)) * size : (max(0, int(page or 0)) + 1) * size].copy()
            for column in exact_text_columns:
                data[column] = data[column].map(lambda v: f"{int(v):,}" if pd.notna(v) else None)
            data = data.astype(object).where(pd.notna(data), None)
            columns = []
            for column in data.columns:
                config = {"name": column, "id": column}
                if column in numeric_columns and column not in exact_text_columns:
                    fmt = Format(group=Group.yes, group_delimiter=",")
                    if column.endswith("_ms"):
                        fmt = Format(group=Group.yes, group_delimiter=",", precision=6, scheme=Scheme.fixed)
                    config.update(type="numeric", format=fmt)
                columns.append(config)
            return data.to_dict("records"), columns, (count + size - 1) // size, f"{count:,} matching events"
        except Exception as exc:
            return [], [], 0, f"Unable to load events: {exc}"

    @app.callback(
        Output("agent-plot", "figure"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        Input("active-trace", "value"), Input("agent-transition", "value"),
        Input("agent-type", "value"), Input("rank-table", "selected_row_ids"),
        Input("page", "value"),
    )
    def agent_plot(path1, path2, active, transition, agent_type, ranks,
                   page="agents"):
        if page != "agents":
            raise PreventUpdate
        import plotly.graph_objects as go
        path = path1 if active == 1 else path2
        if not path:
            return go.Figure()
        try:
            events = get_trace(path)
            rows = events[(events.label == "transition") & (events.transition_nr == transition) & (events["type"] == agent_type) & events["rank"].isin(ranks or [])].sort_values("rank")
            fig = go.Figure(go.Bar(x=rows["rank"], y=rows["items"], name="Live agents"))
            fig.update_layout(title=f"Live agents — {agent_type} — {Path(path).name}", xaxis_title="Rank", yaxis_title="Live agents")
            return fig
        except Exception as exc:
            return go.Figure().add_annotation(text=f"Unable to render agent distribution: {exc}", showarrow=False)
    register_explorer(app, get_trace, get_phases, parse_step_range,
                      filtered_view)
    return app
