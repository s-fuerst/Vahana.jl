# Geometric Neighborhoods: Selective Communication Implementation Plan

This plan follows Section 5.1.3 of `geometric_neighborhood.org` and the
[NodeSharedCellList plan](geometric_neighborhood_cell_list_implementation_plan.md).
It replaces the per-agent request/reply protocol with a selective cell halo.
The objective is to make the total bytes sent between nodes, including
routing metadata, sensitive to the geometric quality of the partition.
For a source-level account of the current code, see the
[CellHalo code walkthrough](cell_halo_code_walkthrough.md).

## Scope

Add an opt-in cell-list backend (`CellHalo`, working name). Keep
`SingleRankCellList` and `NodeSharedCellList` as the defaults on one
and multiple ranks, respectively. In the first version, the receiving
unit is an MPI rank and not a node. Build a fresh read-only snapshot
of its local neighbors and any remote candidates it needs for the
current `apply!` call.

The public iterator API stays unchanged. `geom_neighborids`,
`geom_neighborstates` and `geom_neighbors` must be called with the ID passed
to the current transition. Do not prepare for queries of other IDs or add
an assertion for this contract in this work package. Query and iteration
must not communicate or materialize per-agent result lists.

Do not implement node-shared halos, cross-call caching, automatic backend
selection or new partitioners in this work package.

## 1. Register the backend and reuse the cell-list infrastructure

- Add the backend and its registration hooks under `src/geom_backends/` and
  include it from `src/Vahana.jl`. Use the existing typed runtime and
  preparation hooks. Leave the existing backends' behavior unchanged.
- Reuse the common cell geometry, conservative stencils and record types.
  Support `cell_index=:auto` (the default), `:sparse`, and `:dense`
  from the first version. Both layouts use ordinary rank-local arrays.
  Reuse the local builder and the dense index size checks from
  `SingleRankCellList` without lifting that backend's single-rank
  restriction. Keep any extraction of shared helpers small.
- Reuse the current iterator, including exact distance checks and
  self-exclusion by ID. Preserve the existing zero-byte projection behavior
  (ID queries only).

**Gate:** Registration and typed runtime construction work for both layouts
on one and multiple ranks. Without remote records, both layouts produce
the same results as the existing backends.

## 2. Collect local demand and supply

- Make the normalized `call` types and `with_edge` available to halo
  preparation before callbacks, without changing the public `apply!` API.
  Only types present in both `call` and the registered query types can
  contribute demand.
- Without `with_edge`, collect origin cells of all live local agents of
  those types. With `with_edge`, iterate the target IDs in the same edge
  read view that the transition dispatcher uses, restricted to those types.
  Do not scan all query agents to test each one for an edge. In both paths,
  compute distinct origin cells from the prepared agent read snapshot.
- Expand the origin cells using the same stencil and boundary conventions
  as the iterator. Deduplicate the resulting target cells. A rank needs
  at most one subscription per target cell, regardless of how many local
  agents can search it. Do not send query positions.
- Collect supply independently: respect mortality, neighbor types and
  `neighbor_filter`, and group the resulting records by cell. Do not
  restrict supply by `call` or `with_edge`. An agent that does not run a
  transition can still be a neighbor, and a rank with no local callbacks
  can still supply records to other ranks.

**Gate:** Verify demand and supply independently, including filtered cells,
periodic seams and empty input. In actual `apply!` tests, cover both
`with_edge` paths and query types absent from `call`. Check that an excluded
query target contributes no additional subscriptions but can still appear as
an eligible neighbor when the types overlap. Include a rank with no selected
callbacks that supplies a remote hit. Every exact hit for a selected callback
must lie in its rank's demand set.

## 3. Match cells and exchange the halo

The roles are defined per cell and per neighborhood:

- **Provider:** a rank that owns at least one live agent in this cell whose
  type is in `neighbor_types` and that passes `neighbor_filter`, if set.
  Neither `call` nor `with_edge` restricts which agents the provider offers.
  The provider holds these agent records and can send them.
- **Subscriber:** a rank whose local query agents might find neighbors in
  this cell, so the cell is in that rank's demand set from step 2.
- **Destination rank:** the subscriber in a planned transfer from a
  different rank. If a subscriber is itself a provider for the cell, it
  already has its own records and only receives records from other providers.
- **Directory rank:** the rank assigned to match providers and subscribers
  for this cell. It handles metadata, not agent records.

1. Providers send offers and subscribers send requests to the directory
   rank for each cell. Each message contains a cell key and role, not an
   agent record. Use a deterministic hash to assign the directory rank.
   Keep this assignment separate from matching and record exchange.
   Do not broadcast the complete occupancy information.
2. The directory rank matches every provider with every other subscriber
   for that cell. It tells **each provider** the cell key and the
   destination ranks to send to. It does not forward these instructions
   to the subscribers.
3. Each provider sends the cell's records **directly to the destination
   ranks**, once per record and destination. Each record includes position
   and ID, and the projection if it takes up space. Each destination merges
   those records with its own records and builds the selected local index
   layout. The layout does not affect demand, supply or record routing.

Use a common count exchange and the existing `_mpi_alltoallv!` path for
variable-length buffers, including its MPI 3.1 fallback. Check sizes and
use element displacements. Empty ranks participate in the same collective
sequence. Follow the existing backend's MPI preparation failure handling.
Publish the completed snapshot before transitions and release it through the
existing `apply!` lifecycle. No shared windows are needed in this version.

**Gate:** Check the expected routes and received IDs with several ranks on
one host. Include multiple requesters for a cell, multiple providers,
empty ranks and a globally empty snapshot. No duplicate record arrives at
a destination, and no record is sent to a rank that did not subscribe.

## 4. Validate search results and communication costs

- In actual `apply!` callbacks, compare IDs and projections against
  `NodeSharedCellList` and a brute-force reference on small fixtures. Ignore
  result order. Check both halo index layouts. Cover overlapping types,
  co-located agents, exact-radius hits, the supported spaces and metrics,
  periodic seams, zero-byte projections and repeated preparation after
  agents move between cells.
- Instrument directory announcements, route replies, counts and record
  traffic separately. Count logical sends once, excluding self, and split
  same-node from inter-node traffic. Measure wall time and peak staging
  memory separately from logical bytes; do not treat logical bytes as NIC
  counters or assume that sparse payloads imply sparse count exchange.
- Run on at least two physical nodes, initially with one rank per node.
  Use the same positions, projections, workload, rank placement and halo
  index layout with spatially mixed, compact and graph-based assignments.
  Measure the geometric phase separately from graph communication and total
  apply time. Use `finish_init!` with an explicit partition for controlled
  comparisons; the new partitioners are not prerequisites.
- Keep stress cases with little reuse or high metadata cost. The single-host
  MPI prototype found 11.48 MB versus 0.28 MB of total halo traffic for
  mixed versus compact assignments in the same dense workload. It also
  found cases where fine cell grids made metadata alone more expensive than
  full replication. Treat these as hypotheses to test, not performance
  guarantees or measurements of network traffic on physical nodes.

**Done:** The supported queries match the reference, the backend leaves the
existing defaults unchanged, and physical multi-node measurements show when
better partitioning reduces total geometric communication and when metadata
or extra candidates outweigh the savings.

## 5. CellHalo performance tuning

These are internal implementation notes and single-host measurements, not
public API guarantees or a substitute for the multi-node gate in step 4.
`CellHalo` is the tuning target. `CellHaloDirectory` was an independent
comparison implementation; `NodeSharedCellList` is the node-shared baseline.

### Benchmark fixture and interpretation

- One agent at each site of a periodic 512 by 512 grid (262,144 agents).
  All agents both query and supply records. The Chebyshev radius is 2,
  giving 24 exact neighbors per agent after self-exclusion. The projection
  is the unique integer `x + 512 * y`.
- Compare 4 and 8 ranks on one host. With `P` ranks, zero-based ownership
  is `div(x * P, 512)` for compact stripes and `mod(x + 3 * y, P)` for the
  spatially mixed partition. Both have the same number of agents per rank.
  Positions, projections, and layout stay fixed within each comparison.
- Time snapshot preparation and release after a barrier, excluding setup,
  callbacks, and iteration. Report the median of the slowest rank per
  sample, usually over 24 samples after 5 or 6 warm-up runs with backend
  order alternated. The three-backend runs checked 1,046 queries per case
  and backend against the exact stencil in real `apply!` callbacks.
- Julia allocations are cumulative bytes summed across ranks, not peak
  memory. MPI shared windows are reported separately. Record and route
  payload sizes are not network-interface counters. Repeated mixed runs
  had substantial wall-time variation; use paired comparisons and give
  more weight to reproducible allocation changes than to isolated medians.

Representative 8-rank medians in milliseconds, after flat record packing
but before merge reservation, subscriber-only matching, masks, and direct
scatter. These are historical baselines, not current benchmark results.

| Layout | Partition | CellHalo | CellHaloDirectory | NodeSharedCellList |
| --- | --- | ---: | ---: | ---: |
| Sparse | Compact | 4.44 | 5.11 | 14.41 |
| Sparse | Mixed | 184.72 | 270.04 | 14.56 |
| Dense | Compact | 4.05 | 5.50 | 11.29 |
| Dense | Mixed | 221.90 | 262.71 | 13.69 |

At 8 ranks the selective halo received 16,384 remote records in the
compact fixture and 1,835,008 in the mixed fixture for either layout.
That is 0.5 MiB versus 56 MiB of record payload at 32 bytes per record.
In the mixed fixture each rank effectively gets a full copy. In contrast,
`NodeSharedCellList` stores one set of 262,144 records on this host. Its
shared windows occupied 8.50 MiB (dense) or 9.06 MiB (sparse), in addition
to the Julia allocations. An 8-rank dense allocation trace for `CellHalo`
before the later tuning found the following costs:

| Phase | Compact (MiB) | Mixed (MiB) |
| --- | ---: | ---: |
| Demand and supply collection | 20.7 | 70.7 |
| Directory claims and route replies | 26.8 | 264.5 |
| Record packing and exchange | 1.8 | 158.0 |
| Merge into local staging arrays | 26.3 | 204.4 |
| Final cell index | 12.6 | 68.1 |
| Total | 88.1 | 765.7 |

### Changes kept in CellHalo

1. **Pack records directly into flat MPI buffers.** The first version
   built an index of local records by cell, copied payloads into per-peer
   arrays, and used `reduce(vcat, …; init=…)` to flatten them. The updated
   path computes counts from the existing cell slots and fills one flat
   send buffer at the computed displacements. In a separate Julia probe
   with 256 buffers of 1,000 integers, flattening with `init` allocated
   about 265 MB versus 2.05 MB without it because of repeated copies of
   growing intermediates. The new CellHalo revision reduced snapshot
   allocations by 22–40% in the fixture; that comparison also included
   other changes, so it does not isolate the effect of flat packing.
2. **Use a typed merge and reserve the staging arrays.** An in-memory
   control replaced only the inline merge of `CellHaloDirectory` with the
   specialized `_cell_halo_merge!` used by CellHalo. Julia did not infer a
   concrete record type in the inline loop. At 8 mixed ranks the control
   reduced allocations from about 1,059 to 747 MiB and the median from
   345 to 145 ms, with identical snapshots. Separately, reserving room in
   the record and slot vectors for local plus received records saved 59
   and 77 MiB per mixed snapshot at 4 and 8 ranks, respectively. It did not
   change allocations in the compact fixture. Skip reservation for empty
   receives. The reservation remains in the merge-based path.
3. **Match against subscribers only.** A fixed SplitMix64 finalizer maps
   cell keys to directory ranks. Claims are already stored in the received
   buffer. Index the subscribers, scan provider claims again,
   and avoid building a second provider map. With individual routes,
   delaying default vector creation helped the mixed fixture but did
   little for compact ownership. Removing the provider map as well cut
   8-rank route-phase allocations from 16.2 to 8.2 MiB (compact) and from
   216.6 to 182.7 MiB (mixed), with identical routes and snapshots. The
   grouped-mask version retains the subscriber-only matching strategy.
4. **Group destinations into 64-rank blocks.** The directory emits one
   route entry per supplied cell, provider, and nonempty destination block,
   after removing the provider itself. Rank numbering is one-based
   internally: block 0 covers ranks 1–64 and block 1 covers ranks 65–128.
   Destinations 2, 64, and 65 set bits 1 and 63 in block 0 and bit 0 in
   block 1. Up to 64 ranks the block number is implicit; above 64 an
   explicit block number is sent. The Julia layouts occupy 16 and 24
   bytes per entry, respectively, including any padding.

   The directory stores only nonempty subscriber blocks in a flat array,
   linked per cell. Claims arrive in sender rank order, so only the
   newest block for a cell can match the current sender. The reply masks
   for a cell and provider are contiguous: there is one directory per
   cell and it emits the whole group together. The provider saves that
   range and walks set bits directly while counting and packing records.
   There is no expansion back to a list of individual routes.

   The earlier one-word prototype changed the 8-rank mixed fixture from
   1,835,008 to 262,144 route entries (28 to 4 MiB of route entries,
   including self sends) and from about 656 to 457 MiB in total Julia
   allocations. Qwen's mixed runs at 4, 8, and 12 ranks with that prototype
   reproduced the reduction: 589,824 to 196,608, 1,835,008 to 262,144,
   and 2,883,584 to 262,144 entries, respectively. Total preparation
   allocations fell by about 17%, 30%, and 33% in those runs.

   With compact ownership at 8 ranks, the route count stayed at 4,096:
   one destination per cell was already enough. Grouping does not change
   how many copies of the agent records are sent. Multiple destinations
   in one block are what save entries; geometric rank numbering affects
   whether neighboring destinations share a block. The numbers here are
   for the one-word prototype, not a benchmark of the final multi-block
   representation.
5. **Scatter directly into the dense snapshot (Qwen session).** Use the
   dense offset array first to count cells, prefix-sum it, then scatter
   both local and received records into the final array. This avoids
   inserting remote records into the local hash and growing the merge
   arrays when the selected layout is dense, including `:auto` when it
   selects dense. Sparse still uses the typed merge and local index build.
   Preserve local collection order followed by receive order within each
   cell. The direct-vs-merge equivalence test compares records and offsets;
   it caught an off-by-one error from the one-based offset array.

   Qwen reran the 8-rank benchmark on the direct-scatter revision using
   individual routes and the one-word mask prototype:

   | Partition | Individual routes, merge → direct | Mask, merge → direct |
   | --- | ---: | ---: |
   | Compact | 80.2 → 58.0 MiB | 74.9 → 52.7 MiB |
   | Mixed | 655.2 → 534.1 MiB | 456.7 → 332.6 MiB |

   These are summed Julia allocations. Snapshot equality and the empty
   case held; median wall times were too noisy for a firm conclusion.


### Verification and remaining measurements

- The integrated mask layout passed the CellHalo MPI test with 1, 2, and
  5 ranks, and the same five-rank test with the block-number format forced.
  A synthetic 130-rank fixture checked ranks 64 and 65, a skipped block,
  and the exclusion of a provider from its own destinations. The installed
  code has not yet been measured with more than 64 live MPI ranks.
- Benchmark the final multi-block representation with more than 64 ranks.
  Count destinations per occupied block and singleton blocks, and compare
  spatially ordered and permuted rank numbering. Measure the larger entry
  format separately from any change in route count. Keep the compact and
  mixed fixtures, plus controlled multi-node cases from step 4, to
  distinguish rank-local staging costs from inter-node communication.
- Other candidates not included in the measurements above: a packed claim
  encoding that combines provider and subscriber roles when they overlap,
  explicit byte counters for each MPI exchange phase, and skipping local
  packing work when a rank has no outgoing routes while still joining
  the collective. Any narrower encoding must preserve the supported cell
  key range or have a fallback. Flat sorted matching is another candidate
  to test against the current subscriber-block index.
