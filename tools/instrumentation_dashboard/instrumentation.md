# Instrumentation dashboard

The local Dash dashboard reads `/instrumentation/events` directly with `h5py`,
without a Julia process or intermediate export. From the repository root:

```bash
tools/instrumentation_dashboard/start.sh
# Or start in a particular directory:
tools/instrumentation_dashboard/start.sh /path/to/h5
```

Open the printed localhost URL. In the app, browse or enter a server-local
folder, scan for traces, select two runs and choose the active run for
single-run views. The sidebar separates the filters, the two-run step-duration
and rank-phase plots, rank-local timelines, a paginated event table, and the
agent-distribution page. Select multiple transition names, phase and step on
the Filters page.

The launcher uses Dash debug/hot reload by default; `--no-debug` disables it.
Do not expose this filesystem-browsing application to an untrusted network.
Selected files are cached by file metadata and reloaded when their size or
modification time changes. The cache is local to the server process.

See [README.md](README.md) for usage and [CONCEPT.md](CONCEPT.md) for the exact
measurement semantics and limitations. In particular, `apply_total` includes
synchronization, recorded communication bytes are not necessarily physical
network traffic, and agent counts refer to live agents at transition entry.

### NodeSharedCellList

The phase selector offers seven `cell_*` build phases individually.
When `prepare_spatial` is selected, its duration already includes those
phases; selecting both does not add their durations or GC time twice.

`cell_exchange` combines the logical sent and received bytes of counts,
headers, and records in one event per rank. `cell_layout_select` and
`cell_index_plan` report the payload of their respective size exchanges.
Byte counters include self and same-node destinations, not measured
network traffic. Window operations and synchronization are timed within
`cell_shared_alloc`, `cell_publish`, and `finish_spatial`; there are no
separate window-operation or publication-barrier events.

### RandomNeighborhood

`prepare_random` includes local filtering and projection, the `join_sizes`
count exchange, window allocation (`random_shared_alloc`), direct transfers
(`random_exchange_ids` and `random_exchange_projections`), and publication
(`random_shared_publish`). `random_collect_local` measures the local scan.
Selecting `prepare_random` and its subphases does not count them twice.

The transfers report logical elements and bytes per rank, including self
and same-node destinations. Only node leaders receive payload. There is no
projection transfer for a zero-byte projection. Serial preparation records
only the local scan under `prepare_random`.

Queries are part of `transition`; they do not have per-query events.
`finish_random` measures candidate-pool release and cache cleanup.
