# Geometric Neighborhoods: Selective Communication Implementation Plan

This plan follows Section 5.1.3 of `geometric_neighborhood.org` and the
[NodeSharedCellList plan](geometric_neighborhood_cell_list_implementation_plan.md).
It replaces the per-agent request/reply protocol with a selective cell halo.
The objective is to make the total bytes sent between nodes, including
routing metadata, sensitive to the geometric quality of the partition.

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
