# CellHalo code walkthrough

This note follows the current `Vahana.CellHalo` source from registration to
iteration. `CellHaloDirectory` is a separate comparison backend and is not
covered here. For design decisions and benchmark results, see the
[selective communication implementation plan][plan]. Source links below
point to line ranges in the working-tree implementation.

## 1. Registration, static data, and the `apply!` entry point

- [CellHalo.jl:1–72][registration] defines the options, validates the
  backend, and selects the type of the prepared snapshot. Dense and sparse
  snapshots both contain the same concrete record type. `:auto` can admit
  both snapshot layouts; the dense size and node memory checks can rule out
  dense before preparation.
- [GeometricNeighborhood.jl:67–110][runtime] defines `NeighborhoodRuntime`
  and the generated per-neighborhood field in the simulation. The runtime
  holds `registration`, `static_data`, and `prepared`. Model construction
  resolves the field types; simulation construction computes the static
  value. [CellList.jl:236–250][static] builds the cell geometry and stencil
  for the runtime, with `cuts = nothing` for the rank-local halo.
- [Simulation.jl:797–840][apply-selection] resolves the selected neighborhood
  names, normalizes `call`, and adds the registered query and neighbor types
  to `prepared_read`. The callback's own `read` argument is not widened.
  [Simulation.jl:857–878][apply-prepare] prepares the edge views first and
  the agent views second, then calls `geom_prepare!(sim, runtime, call,
  with_edge)` and stores its result in `runtime.prepared` before callbacks.
- [CellHalo.jl:493–529][prepare] is the backend entry point. It collects the
  inputs and, for multiple ranks, calls `_cell_halo_claims`,
  `_cell_halo_routes`, and `_cell_halo_records` in that order. It then builds
  the snapshot. A single rank skips all three exchanges and builds from
  its own supply. On a preparation failure the multi-rank path logs the
  exception and calls `MPI.Abort` rather than leaving peers waiting.

## 2. What preparation puts in memory

**Demand.** [CellHalo.jl:86–126][demand] intersects `call` with the
registered query types. Without `with_edge` it scans the local read arrays
and skips dead agents ([CellHalo.jl:74–84][origins]). With `with_edge` it
iterates `edgeread`, keeps target IDs of the selected types, and reads their
positions with `agentstate_flexible`. The two paths correspond to the
callback dispatch at [Simulation.jl:902–922][dispatch].

A set deduplicates origin cells before stencil expansion. For each origin
and precomputed stencil offset, the demand function calls
[`_stencil_key`, CellStencils.jl:27–50][stencil-key] to wrap periodic axes,
reject out-of-bounds cells, and compute the zero-based linear key. A second
set, `Set{UInt64}`, deduplicates the valid demanded keys. This demand set is
independent of the final index layout.

**Supply.** [CellHalo.jl:128–138][inputs] checks read access, collects demand,
and calls `_cell_list_collect` separately for supply. The supply loops at
[CellList.jl:361–418][supply] scan the registered neighbor types, skip dead
agents and apply `neighbor_filter`. They do not restrict supply by `call`
or `with_edge`. Each kept position determines a cell key; the record
stores the position, ID, and projection. The concrete record type omits
the projection field entirely for zero-byte projections
([CellList.jl:275–309][record]).

[`NodeCellLocal`, CellList.jl:333–359][local] stores the records in collection
order and one cell slot per record. Its `buckets` map goes from cell key to
slot; `keys` and `counts` give the key and population of each occupied
slot. The exchange and index builders use these arrays rather than
building separate lists of agents per cell.

## 3. The three MPI exchanges

All three phases use [`_cell_halo_exchange`, CellHalo.jl:212–255][exchange].
It flattens per-peer metadata batches or accepts a callback to fill the
flat record buffer directly. It exchanges element counts with `Alltoall`
then transfers the typed payload with `_mpi_alltoallv!`. Buffer bounds and
zero-based **element** displacements come from
[NodeSharedCellList.jl:186–202][layout-check]. The shared MPI helper uses
MPI 4 large counts when available; the MPI 3.1 path checks `Cint` limits
collectively before the exchange ([MPI.jl:607–633][alltoallv]). Empty peers
still take part in the same sequence.

1. **Claims.** [CellHalo.jl:264–280][claims] creates a `CellHaloClaim` for
   every demanded key and every occupied supply key. The record contains
   just the key and a provider flag ([CellHalo.jl:148–153][claim-type]). The
   fixed hash at [CellHalo.jl:197–201][hash] selects the directory peer.
   `_cell_halo_peer_range` recovers the sender from the receive block, so
   the claim does not carry a sender ID.
2. **Replies.** [CellHalo.jl:282–306][subscriber-masks] walks the subscriber
   claims in rank order. It builds a flat array of nonempty blocks linked
   per cell by `heads` and `previous`. Because sender peers are visited in
   order, adding a new subscriber only needs to check the latest block
   for that key. [CellHalo.jl:308–348][replies] then walks provider claims,
   clears the provider's own bit in its block, and emits all remaining
   masks for the cell together. The reply element omits the block number
   up to 64 ranks; above 64 it carries a `UInt32` block number. Rank
   numbers are one-based in these loops. The iterator at
   [CellHalo.jl:155–188][mask-type] yields the destination ranks directly
   from the set bits.
3. **Records.** [CellHalo.jl:357–390][records] maps each routed cell to its
   local supply slot and saves the contiguous range of masks for that
   slot. Contiguity holds because each key has one directory and its masks
   are emitted together. The first pass sums each slot's record count for
   every destination with checked addition. The packer then walks local
   records in collection order and writes each one into the flat buffer
   at the cursor for each destination. It does not expand the masks into
   individual route records. The returned array contains the remote
   records in sender-block order.

## 4. Building the index

[CellHalo.jl:469–482][build] chooses the layout using the combined local and
received record count. When the static layout is still `:auto`, the rule at
[CellList.jl:256–265][adaptive] selects dense if the record count is at least
half the number of cells, rounded up. It does not count occupied cells.
The layout does not change claims or routes.

- **Dense with MPI:** [CellHalo.jl:423–460][dense] counts both sources in
  the offset array. A zero-based cell key maps to slot `key + 1`; the
  prefix sum starts at 1 and leaves a final sentinel. The builder writes
  local records first, then uses a separate cursor array for the received
  records. It recomputes each remote cell key from the stored position.
  There is no insertion of remote records into `NodeCellLocal` on this
  path. Within each cell, local collection order precedes remote receive
  order.
- **Sparse with MPI:** [CellHalo.jl:398–413][merge] reserves space in the
  record and slot vectors, then appends the received records to the local
  staging structure. [CellList.jl:537–585][local-builder] sorts the
  occupied keys, builds offsets and the optional prefix directory, and
  scatters records into cell order. This also covers `:auto` when it
  chooses sparse.
- **Single rank:** [CellHalo.jl:67–72][local-build] calls the common local
  builder without any remote records. Both layouts use ordinary rank-local
  arrays; the backend allocates no MPI shared windows.

## 5. Querying and releasing the snapshot

[GeometricMethods.jl:13–30][query-entry] reads the querying agent's state and
position and forwards to [`geom_results`, CellList.jl:790–798][query-results].
The iterator must be requested for the ID passed to the current callback:
remote demand was derived only from the selected callbacks. The query checks
the prepared runtime and registered type when assertions are enabled, but
does not check that the ID is the current callback's ID.

[CellList.jl:837–871][iterator-construction] selects precomputed contiguous
runs for interior queries and individual stencil offsets near boundaries.
[CellList.jl:599–652][lookup] finds the candidate record range using dense
offsets or a search in sorted sparse keys. The loop at
[CellList.jl:731–783][iterate] excludes the query ID, checks the exact distance
against the radius, and yields in the requested mode. No query or iterator
step sends MPI messages or constructs a per-agent result list. A zero-byte
projection supports only the ID mode ([CellList.jl:654–670][result-type]).

After callbacks, [Simulation.jl:927–939][release] calls `geom_release!` and
clears `runtime.prepared`. The CellHalo release hook itself is a no-op
([CellHalo.jl:531][halo-release]); there are no windows to free.

## 6. Tests to read alongside the implementation

- [test/cell_halo.jl:43–150][local-tests] covers layout parity and checks
  the demand/supply inputs with and without `with_edge`, including
  excluded query targets and the demand keys at the periodic seam.
- [test/mpi/test_cell_halo.jl:45–133][mpi-test] runs the five-rank fixture:
  two providers, two subscribers, and one empty rank. It checks which
  records reach subscribers, compares dense direct scatter with merge plus
  build using fabricated receive records, and runs an actual `apply!`.
  [test/mpi/test_cell_halo.jl:135–156][mpi-empty] covers a globally empty
  snapshot.

[plan]: geometric_neighborhood_selective_communication_implementation_plan.md
[registration]: ../src/geom_backends/CellHalo.jl#L1-L72
[runtime]: ../src/GeometricNeighborhood.jl#L67-L110
[static]: ../src/geom_backends/CellList.jl#L236-L250
[apply-selection]: ../src/Simulation.jl#L797-L840
[apply-prepare]: ../src/Simulation.jl#L857-L878
[prepare]: ../src/geom_backends/CellHalo.jl#L493-L529
[demand]: ../src/geom_backends/CellHalo.jl#L86-L126
[origins]: ../src/geom_backends/CellHalo.jl#L74-L84
[dispatch]: ../src/Simulation.jl#L902-L922
[stencil-key]: ../src/geom_backends/CellStencils.jl#L27-L50
[inputs]: ../src/geom_backends/CellHalo.jl#L128-L138
[supply]: ../src/geom_backends/CellList.jl#L361-L418
[record]: ../src/geom_backends/CellList.jl#L275-L309
[local]: ../src/geom_backends/CellList.jl#L333-L359
[exchange]: ../src/geom_backends/CellHalo.jl#L212-L255
[layout-check]: ../src/geom_backends/NodeSharedCellList.jl#L186-L202
[alltoallv]: ../src/MPI.jl#L607-L633
[claims]: ../src/geom_backends/CellHalo.jl#L264-L280
[claim-type]: ../src/geom_backends/CellHalo.jl#L148-L153
[hash]: ../src/geom_backends/CellHalo.jl#L197-L201
[subscriber-masks]: ../src/geom_backends/CellHalo.jl#L282-L306
[replies]: ../src/geom_backends/CellHalo.jl#L308-L348
[mask-type]: ../src/geom_backends/CellHalo.jl#L155-L188
[records]: ../src/geom_backends/CellHalo.jl#L357-L390
[build]: ../src/geom_backends/CellHalo.jl#L469-L482
[adaptive]: ../src/geom_backends/CellList.jl#L256-L265
[dense]: ../src/geom_backends/CellHalo.jl#L423-L460
[merge]: ../src/geom_backends/CellHalo.jl#L398-L413
[local-builder]: ../src/geom_backends/CellList.jl#L537-L585
[local-build]: ../src/geom_backends/CellHalo.jl#L67-L72
[query-entry]: ../src/GeometricMethods.jl#L13-L30
[query-results]: ../src/geom_backends/CellList.jl#L790-L798
[iterator-construction]: ../src/geom_backends/CellList.jl#L837-L871
[lookup]: ../src/geom_backends/CellList.jl#L599-L652
[iterate]: ../src/geom_backends/CellList.jl#L731-L783
[result-type]: ../src/geom_backends/CellList.jl#L654-L670
[release]: ../src/Simulation.jl#L927-L939
[halo-release]: ../src/geom_backends/CellHalo.jl#L531
[local-tests]: ../test/cell_halo.jl#L43-L150
[mpi-test]: ../test/mpi/test_cell_halo.jl#L45-L133
[mpi-empty]: ../test/mpi/test_cell_halo.jl#L135-L156
