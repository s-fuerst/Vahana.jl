"""Whole-run comparison, independent of plot filters."""

import pandas as pd
from dash import dash_table, dcc, html


EXCHANGES = ('alltoall', 'alltoallv', 'allgather', 'allgatherv', 'allreduce')
METRICS = {
    'Wall time': 's',
    'Barrier share': '%',
    'GC share': '%',
    'GC time / rank': 's',
    'Compilation time / rank': 's',
    'Recompilation time / rank': 's',
    'Allocations total': 'B',
    'Allocations / rank': 'B',
    'Send time / rank': 's',
    'Total bytes sent': 'B',
}


def summarize(events, scope):
    """Use outermost intervals for inclusive counters, not MPI events."""
    if scope == 'init':
        events = events[events.context.isin(['setup', 'init'])]
    elif scope == 'simulation':
        events = events[events.context.isin(['apply', 'mapreduce'])]
    if events.empty:
        return {}

    index = events.sort_values(
        ['rank', 'start_ns', 'dur_ns'], ascending=[True, True, False],
    ).index
    start = events.start_ns.loc[index]
    end = start + events.dur_ns.loc[index]
    rank = events['rank'].loc[index]
    last_end = end.groupby(rank).cummax().groupby(rank).shift()
    outer = events.loc[index[last_end.isna() | (start >= last_end)]]
    spans = end.groupby(rank).max() - start.groupby(rank).min()
    ranks = len(spans)
    covered = outer.dur_ns.sum()

    def total(field):
        if field in outer and outer[field].ge(0).all():
            return outer[field].sum(skipna=False)
        return float('nan')

    gc = total('gc_pause_ns')
    allocated = total('allocated_bytes')
    barriers = events.loc[events.kind == 'barrier', 'dur_ns'].sum()
    sent = events.loc[events.kind.isin(EXCHANGES), 'dur_ns'].sum()
    return {
        'Wall time': spans.max() / 1e9,
        'Barrier share': 100 * barriers / spans.sum() if spans.sum() else None,
        'GC share': 100 * gc / covered if covered else None,
        'GC time / rank': gc / ranks / 1e9,
        'Compilation time / rank': total('compile_ns') / ranks / 1e9,
        'Recompilation time / rank': total('recompile_ns') / ranks / 1e9,
        'Allocations total': allocated,
        'Allocations / rank': allocated / ranks,
        'Send time / rank': sent / ranks / 1e9,
        'Total bytes sent': events.send_bytes.sum(),
    }


def display(value, unit, signed=False):
    if pd.isna(value):
        return '—'
    if unit == 'B':
        for unit in ('B', 'KiB', 'MiB', 'GiB', 'TiB', 'PiB'):
            if abs(value) < 1024:
                break
            value /= 1024
    elif unit == 's' and 0 < abs(value) < 1:
        value *= 1000
        unit = 'ms'
    sign = '+' if signed and value > 0 else ''
    return f'{sign}{value:.4g} {unit}'


def change_value(first, second, *, relative=False, share=False):
    """Use Trace 1 as the baseline; shares have no relative delta."""
    result = None
    if not (pd.isna(first) or pd.isna(second)):
        delta = second - first
        if not relative:
            result = delta
        elif not share and first != 0:
            result = 100 * delta / first
    return result


def comparison_layout():
    return html.Section([
        html.H2('Run comparison'),
        dcc.RadioItems(
            id='run-scope', value='full', inline=True,
            options={'full': 'Full run', 'init': 'Initialization',
                     'simulation': 'Simulation'},
        ),
        html.Div(id='run-metrics'),
    ], id='run-comparison', className='run-comparison')


def comparison_view(runs):
    headers = ['Metric', 'Trace 1']
    if len(runs) == 2:
        headers.extend(['Trace 2', 'Δ', 'Δ %'])
    rows, styles = [], []
    for name, unit in METRICS.items():
        values = [run.get(name) for run in runs]
        texts = [display(v, unit) for v in values]
        change = relative = '—'
        if len(runs) == 2 and not any(pd.isna(v) for v in values):
            a, b = values
            delta = change_value(a, b)
            change = display(delta, 'pp' if unit == '%' else unit, True)
            relative = display(
                change_value(a, b, relative=True, share=unit == '%'),
                '%', True,
            )
            if delta:
                styles.append({
                    'if': {'row_index': len(rows), 'column_id': ['Δ', 'Δ %']},
                    'color': '#087049' if delta < 0 else '#ad3827',
                })
        row = dict(zip(headers, [name, *texts]))
        if len(runs) == 2:
            row.update({'Δ': change, 'Δ %': relative})
        rows.append(row)
    return [
        dash_table.DataTable(
            id='run-table', data=rows,
            columns=[{'name': h, 'id': h} for h in headers],
            style_table={'overflowX': 'auto'},
            style_cell={'padding': '7px', 'textAlign': 'left',
                        'minWidth': '105px'},
            style_data_conditional=styles,
        ),
        html.P('Relative to Trace 1 · pp = percentage points · '
               '— = unavailable or not applicable. '
               'Send time includes receiving and waiting in MPI exchanges. '
               'Compilation includes recompilation.'),
    ]
