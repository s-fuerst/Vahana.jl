"""Per-browser trace selection, guided by filename parameters when possible."""
from pathlib import Path

from dash import ALL, Input, Output, State, ctx, dcc, html, no_update
from dash.exceptions import PreventUpdate

from experiments import (
    MANUAL, by_path, comparison_key, experiments, fixed_values, matching_runs,
    parameters, pick_run, run_options, values,
)


FIXED = {"type": "fixed-param", "key": ALL}
NONE = {"label": "No second trace", "value": ""}


def trace_picker(number):
    return html.Div([
        html.Label(f"Trace {number}", id=f"trace-{number}-label"),
        dcc.Dropdown(
            id=f"trace-{number}", clearable=False, searchable=True,
            maxHeight=520, optionHeight=40,
        ),
    ])


def source_controls(directory):
    return html.Section([
        html.H2("Trace selection"),
        dcc.Store(id="catalog"),
        html.Label("HDF5 directory", htmlFor="directory"),
        html.Div([
            dcc.Input(
                id="directory", value=directory, type="text", debounce=True,
                persistence=True, persistence_type="local",
            ),
            html.Button("Rescan", id="scan", n_clicks=0),
        ], className="path-row"),
        html.Details([
            html.Summary("Browse directories"),
            dcc.RadioItems(id="directories"),
        ]),
        html.Div(id="scan-status", role="status"),
        html.Div([
            html.Div([html.Label("Experiment"),
                      dcc.Dropdown(id="experiment", clearable=False)]),
            html.Div([
                html.Label("Compare parameter"),
                dcc.Dropdown(id="variable", clearable=False),
            ], id="variable-row"),
        ], className="parameter-grid"),
    ], id="traces-page", style={"background": "white"})


def parameter_controls():
    # The sidebar and Traces page share these exact controls and callbacks.
    return html.Section([
        html.Div([
            html.H3("Shared parameters"),
            html.P("Choose a value to update both traces. If the combination "
                   "is unavailable, other fields adjust to the nearest run."),
            html.Div(id="fixed-fields", className="parameter-grid"),
        ], id="fixed-panel"),
        html.Div([
            trace_picker(1), trace_picker(2),
            html.Div([
                html.Label("Active trace"),
                dcc.RadioItems(id="active-trace", value=1, persistence=True,
                               persistence_type="local"),
            ], title="Trace for single-run views"),
        ], className="traces"),
    ], id="parameter-controls", **{"aria-label": "Trace parameters"})


def fixed_fields(runs, config):
    return [html.Div([
        html.Label(key),
        dcc.Dropdown(
            id={"type": "fixed-param", "key": key}, value=value,
            clearable=False,
            options=[{"label": v or "Not set", "value": v}
                     for v in values(runs, key)],
        ),
    ]) for key, value in config.items()]


def catalog_for(files, directory, first, second, preferred=None, variable=None):
    groups = experiments(files)
    paths = [item["value"] for item in files]
    if first not in paths:
        if groups and preferred != MANUAL:
            first = groups[sorted(groups)[0]][0]["path"]
        else:
            first = next(iter(paths), None)
    second = second if second in paths else ""
    experiment = MANUAL
    if preferred != MANUAL:
        for name, runs in groups.items():
            a = by_path(runs, first)
            b = by_path(runs, second)
            if not a or (second and not b):
                continue
            keys = parameters(runs)
            if b and sum(a["params"].get(k) != b["params"].get(k)
                         for k in keys) > 1:
                continue
            experiment = name
            break
    return {
        "directory": directory, "files": files, "groups": groups,
        "first": first, "second": second, "experiment": experiment,
        "variable": variable,
    }


def guided_selection(runs, variable, first, second, fields, trigger):
    keys = parameters(runs)
    if variable not in keys:
        variable = comparison_key(runs, first, second, None)
    fixed = [key for key in keys if key != variable]
    seed = by_path(runs, first)
    requested = fixed_values(seed, fixed) if seed else {}
    changed = None
    if isinstance(trigger, dict) and set(fields) == set(fixed):
        changed = trigger["key"]
        requested = fields
    config, matches = matching_runs(
        runs, variable, requested, changed,
        maximize=trigger == "variable" or not seed,
    )
    options = run_options(matches, variable)
    comparing = bool(second and first != second)
    first = pick_run(matches, variable, first)
    second = pick_run(matches, variable, second, optional=True)
    if comparing and (second == first or not second):
        second = next((r["path"] for r in matches if r["path"] != first), "")
    return config, options, first, second


def register_selectors(app):
    @app.callback(
        Output("variable", "options"), Output("variable", "value"),
        Output("variable-row", "hidden"), Output("fixed-panel", "hidden"),
        Output("fixed-fields", "children"),
        Output("trace-1-label", "children"),
        Output("trace-2-label", "children"),
        Output("trace-1", "options"), Output("trace-2", "options"),
        Output("trace-1", "value"), Output("trace-2", "value"),
        Input("catalog", "data"), Input("experiment", "value"),
        Input("variable", "value"), Input(FIXED, "value"),
        State(FIXED, "id"), State("trace-1", "value"),
        State("trace-2", "value"),
    )
    def choose(catalog, experiment, variable, settings, ids, first, second):
        if catalog is None:
            raise PreventUpdate
        trigger = ctx.triggered_id
        fresh = "catalog.data" in ctx.triggered_prop_ids
        runs = catalog["groups"].get(experiment, [])
        if fresh or trigger is None:
            first, second = catalog["first"], catalog["second"]
            variable = catalog["variable"]
        if not runs:
            files = catalog["files"]
            return ([], None, True, True, [] if ids else no_update,
                    "Trace 1", "Trace 2", files, [NONE, *files], first, second)
        if fresh or trigger in (None, "experiment"):
            variable = comparison_key(runs, first, second, variable)
        fields = {i["key"]: v for i, v in zip(ids, settings)}
        config, options, first, second = guided_selection(
            runs, variable, first, second, fields, trigger,
        )
        children = no_update
        if fresh or trigger == "experiment" or config != fields:
            children = fixed_fields(runs, config)
        return (parameters(runs), variable, False, False, children,
                f"Trace 1 · {variable}", f"Trace 2 · {variable}",
                options, [NONE, *options], first, second)

    @app.callback(
        Output("trace-preferences", "data"),
        Input("trace-1", "value"), Input("trace-2", "value"),
        State("catalog", "data"), State("experiment", "value"),
        State("variable", "value"),
    )
    def remember_traces(first, second, catalog, experiment, variable):
        if not first or not catalog:
            raise PreventUpdate
        return {"directory": catalog["directory"], "trace1": first,
                "trace2": second or None, "experiment": experiment,
                "variable": variable}

    @app.callback(
        Output("active-trace", "options"), Output("active-trace", "value"),
        Output("timeline-second", "hidden"),
        Output("explorer-source", "options"),
        Output("explorer-source", "value"), Input("trace-2", "value"),
        State("active-trace", "value"), State("explorer-source", "value"),
    )
    def availability(second, active, source):
        options = [{"label": "Trace 1", "value": 1}]
        sources = {"active": "Active trace", "1": "Trace 1"}
        if second:
            options.append({"label": "Trace 2", "value": 2})
            sources["2"] = "Trace 2"
        selected = active if second and active else 1
        return (options, selected, not second, sources,
                source if source in sources else "active")

    @app.callback(Output("trace-summary", "children"),
                  Input("trace-1", "value"), Input("trace-2", "value"),
                  Input("active-trace", "value"))
    def summary(first, second, active):
        if not first:
            return "No files selected. Choose a directory on the Traces page."
        return [html.Div([
            html.Strong(f"Trace {i}" + (" · active" if i == active else "")),
            html.Span(Path(path).name),
        ]) for i, path in enumerate([first, second], 1) if path]
