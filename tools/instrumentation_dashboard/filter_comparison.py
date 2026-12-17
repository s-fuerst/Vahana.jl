"""Display one trace or compare matching rows in the Filters page."""

import pandas as pd
from dash import html
from dash.dash_table.Format import Format, Scheme, Sign

from analysis import SHARES
from run_comparison import change_value

MODES = {"active": "Active trace", "delta": "Δ", "relative": "Δ %"}


def mode_options(comparable):
    return [
        {"label": label, "value": mode,
         "disabled": mode != "active" and not comparable}
        for mode, label in MODES.items()
    ]


def comparison_mode(first, second, mode):
    return mode if first and second and mode in MODES else "active"


def metric_label(column, mode):
    label = column
    if mode == "relative":
        label = f"Δ {column.split(' (')[0]} (%)"
    elif mode == "delta":
        if column in SHARES.values():
            column = column.replace("(%)", "(pp)")
        label = f"Δ {column}"
    return label


def compare_metrics(row, other, metrics, active, mode):
    first, second = (other, row) if active == 2 else (row, other)
    return {
        c: change_value(
            first.get(c), second.get(c), relative=mode == "relative",
            share=c in SHARES.values(),
        )
        for c in metrics
    }


def _records(frame):
    return frame.astype(object).where(frame.notna(), None).to_dict("records")


def peer_key(field):
    return f"_other_{field.lstrip('_')}"


def table_view(frame, columns, other, active, mode, *, peer_fields=()):
    key, *metrics = columns
    records = _records(frame)
    for row in records:
        row["id"] = row[key]
    headers = [{"id": c, "name": c} for c in columns]
    if mode != "active":
        by_key = {row[key]: row for row in _records(other)}
        fmt = Format(precision=4, scheme=Scheme.decimal_or_exponent,
                     sign=Sign.positive, nully="—")
        headers[1:] = [
            {"id": c, "name": metric_label(c, mode), "type": "numeric",
             "format": fmt}
            for c in metrics
        ]
        for row in records:
            match = by_key.get(row[key], {})
            row.update(compare_metrics(row, match, metrics, active, mode))
            # Dash DataTable records accept only scalar cell values.
            row.update({peer_key(field): match.get(field)
                        for field in peer_fields})
    return records, headers


def total_view(label, columns, row, other=None, active=1, mode="active"):
    if row is None and (mode == "active" or other is None):
        return html.P(f"{label}: no selected data.")

    key, *metrics = columns
    values = row
    if mode != "active":
        values = compare_metrics(row or {}, other or {}, metrics, active, mode)

    def cell(column):
        value = values.get(column)
        if pd.isna(value):
            value = "—"
        elif mode != "active":
            value = f"{value:+.4g}"
        return html.Td(value)

    return html.Table([
        html.Thead(html.Tr([
            html.Th(key), *(html.Th(metric_label(c, mode)) for c in metrics),
        ])),
        html.Tbody(html.Tr([html.Td(label), *(cell(c) for c in metrics)])),
    ], style={"width": "100%", "textAlign": "left", "background": "#eef5f2",
              "marginBottom": "12px"})
