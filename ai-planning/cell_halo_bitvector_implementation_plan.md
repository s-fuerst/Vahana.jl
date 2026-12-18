# CellHaloBitVector: sparse demand bitvectors and selectable record packing

**Status:** Steps 1–5 are implemented, including both packing strategies,
the preparation and query lifecycle, and instrumentation.
Step 6 (permanent correctness and regression tests) is next.
End-to-end performance and memory evaluation are still pending.

## Goal and scope

Implement a separate backend alongside `CellHalo`. Instead of sending claims
and directory replies, the new backend exchanges sparse demand bitvectors
once. Each provider determines its destinations locally. Keep the existing
`CellHalo` implementation, public options, tests and instrumentation intact
so the same checkout can run all three variants:

- `CellHalo` with its existing directory routing (baseline).
- `CellHaloBitVector` with direct packing (new default for this backend).
- `CellHaloBitVector` with primary/secondary packing.

The [CellHalo walkthrough](cell_halo_code_walkthrough.md) describes the
baseline. Follow its registration and preparation lifecycle (section 1),
demand and supply semantics (section 2), and index and query paths (sections
4 and 5). Only the new backend takes a different communication path from
section 3. Do not change `CellHaloDirectory` or `NodeSharedCellList`.
The [earlier implementation plan][old] provides historical benchmarks, not
timings for the proposed exchange. Defer any consolidation to section 8.

[old]: geometric_neighborhood_selective_communication_implementation_plan.md

## 1. Register a separate backend and define sparse cell masks

Define and export `CellHaloBitVector` in
`src/geom_backends/CellHaloBitVector.jl`. Include it after `CellHalo.jl` in
`src/Vahana.jl`. Use a separate `CellListBackend` subtype, registration and
runtime dispatch. Match the `CellHalo` defaults and validation for
`cell_index`, `cell_size_factor` and `adjust_cell_size`, including the dense
memory checks and adaptive layout policy. Keep existing backend defaults
unchanged. Add `packing` only to the new backend:

- `:direct` (default): write each record directly to every destination.
- `:primary_secondary`: group each exported record once in its first
  destination's send range, then copy complete cell blocks to other peers.

Validate the option at registration. Select the strategy once per
preparation, before local matching: it determines both the routing data
in step 3 and the packer in step 4. Keep it independent of `cell_index`.
Support more than 64 ranks without an automatic selection heuristic.
Document each new function in English, independently of the baseline.

Use the same sparse bitvector representation for three distinct cell sets.
Only `demand` is exchanged between ranks.

| Bitvector | Set bit means |
| --- | --- |
| `origins` | At least one selected query agent occupies this cell. |
| `demand` | This rank needs records from this cell, including the halo. |
| `supply_mask` | This rank has at least one supply record in this cell. |

Map each nonempty 64-cell block to a `UInt64` mask. For cell key `k`, the
block is `k ÷ 64` and the bit position is `k % 64`. Set bits by OR and
preserve the full `UInt64` key range. Never allocate a global dense vector.

## 2. Collect demand and supply

### Precompute 64 bit stencils for interior cells

Support any dimension `N` accepted by the existing cell geometry. Build the
bit stencils once per static geometry, not on each `geom_prepare!`. Reuse
`CellListStaticData` from `src/geom_backends/CellList.jl`:

- `stencil` contains the original N-dimensional offsets for the boundary path.
- `run_reach` gives the maximum absolute offset on each axis.
- `runs` contains inclusive linear offset ranges along the first axis, which
  varies fastest. Use these ranges directly, without deriving a second
  linearization or assuming a particular dimension, metric or stencil shape.

Keep the table in backend-specific static data alongside the original
`CellListStaticData`. Specialize the static type and construction hooks for
this backend only. Pass the original data to existing build and query helpers;
keep the shared static data type and other backends unchanged.

1. If any axis has no interior coordinate, leave all 64 stencil vectors
   empty and use the boundary path everywhere. Otherwise, each axis admits
   an index `i` satisfying `reach <= i < count - reach`.
2. With an interior, relative run endpoints fit in `Int64`. Reinterpret
   their modular `UInt64` representation as signed `Int64`, then widen to
   `Int128` before adding the bit position. Never narrow absolute cell keys.
3. For each origin bit position `p` from 0 to 63, add `p` to both signed
   endpoints of every run. Split the inclusive result at 64-bit boundaries
   using floor division and nonnegative remainders, also for negative values.
   Emit masks for the first and last blocks and all ones for full blocks.
   Handle single-block runs and bit 63 without shifting by the word width.
4. OR masks with the same relative block offset in a temporary dictionary.
   `CellHaloBitVectorStaticData` holds the original cell data in `cells`
   and the 64 variable-length stencils in `masks`, an
   `SVector{64,Vector{Tuple{Int64,UInt64}}}`. Each pair is a signed block
   offset and a nonzero mask.

### Expand demand during preparation

1. Set `origins` bits using `_cell_key` instead of inserting coordinates into
   a set. Keep selection by `call`, query types, live agents and `with_edge`.
2. Visit each set bit once using `trailing_zeros` and clearing the lowest set
   bit. Recover the zero-based coordinates from the linear key, first axis
   first, using `N - 1` divisions. Apply the same per-axis `run_reach` test
   as `_node_cell_query`. Classify each origin, not its entire 64-cell block.
3. **Interior:** select the vector for the origin's bit position. Add each
   signed block offset to the origin block and OR its mask into `demand`.
   No per-neighbor coordinate calculations or boundary checks are needed.
4. **Boundary:** apply `_stencil_key` to each original geometric offset.
   Preserve periodic wrapping and reject out-of-bounds nonperiodic cells.
   A linear block crossing alone is not a geometric boundary.
5. Keep `demand` separate so halo bits neither trigger expansion nor suppress
   another origin's stencil. After expansion, clear `origins` and reuse its
   storage for `supply_mask`. Only two cell masks need to be live at once.

**Supply remains independent.** Keep `_cell_list_collect`, the existing
neighbor types, liveness checks, `neighbor_filter`, and record projection.
Keep `NodeCellLocal` in collection order with its existing `keys`, `counts`,
`slots`, `buckets` and `records`. Neither packer requires sorting records,
a second agent scan, or repeated evaluation of user functions.

## 3. Exchange demand and match it locally in one pass

### Gather nonempty blocks in place

1. Use `MPI.Allgather` to exchange the number of local dictionary entries.
   Each `Pair{UInt64,UInt64}` is a block number and a nonzero cell mask
   (16 bytes). Each rank contributes a given block at most once.
2. Use `_node_cell_recv_layout` to check the buffer size and compute
   zero-based displacements in pairs. Check both counts and displacements
   with `_fits_mpi_cint` before allocating the payload or converting to
   `Cint`. Every rank has the same layout and must reject overflow alike.
3. Copy the local dictionary entries directly into this rank's section of
   the receive vector. Use in-place `MPI.Allgatherv!` with `MPI.VBuffer`.
   No separate send vector, rank field or block sorting is needed. Retain
   the received items, counts and displacements for matching.

The demand exchange deliberately uses the standard `Cint` interface even
on MPI 4. Keep large-count support for the **record exchange**. All ranks
participate even with empty demand, empty supply or both. Preserve the
single-rank shortcut and collective preparation failure policy in step 5.
The normal multi-rank path uses Allgather, Allgatherv, Alltoall and
Alltoallv, excluding any collective safety checks. No directory messages.

### Match remote requests and count outgoing records

A **slot** is the local index of an occupied cell in `supply.keys`.
`supply.buckets` maps a cell key to its slot; `supply.slots` maps each
record to its slot. A **peer** is a one-based Julia index (MPI rank + 1).

Walk the gathered sections in ascending peer order, skipping local demand.
Intersect each requested block with the corresponding local `supply_mask`
word from step 2. Visit only set bits of the intersection, recover each
`UInt64` key and look up its slot. For each match, add the slot population
to the peer's checked `MPI_Count` record count and update the selected
routing data below. The same peer cannot request a slot twice.

Both strategies traverse demand **once**. Only the routing data, outgoing
counts and local supply are needed for packing. Let the gathered demand
and local masks go out of scope before allocating record buffers.

### Direct: count destinations per slot

Use one flat Julia `BitVector` with one bit per (slot, peer). Each slot
occupies exactly `nranks` consecutive bits, with no padding or sentinel.
Check the product of slot and rank counts before allocation. Set the bit
at `(slot - 1) * nranks + peer` and increment `npeers[slot]` (`UInt32`).
This counts **destinations**, not records. Zero means no export. No extra
active mask or hand-written rank-word iterator is needed.

### Primary/secondary: cache only additional destinations

- Store the first requesting peer per slot in `firstpeer` (`Vector{Int}`),
  using zero for unrequested slots. The first peer is the lowest requesting
  remote rank in one-based indexing.
- For each later request for the same slot, append only the slot index to
  a flat `secondary` vector of `Int`. Do not store a peer ID per entry.
- After every peer, including self and empty peers, set `stops[peer]` to
  the cumulative number of secondary entries. Equal successive stops mean
  an empty section. The final stop equals the length of `secondary`.

This strategy needs neither a rank bitvector nor a second demand scan.

## 4. Pack records into one flat MPI send buffer

Both methods use the same send counts and zero-based element displacements.
Allocate exactly the sum of the counts in records. Keep the existing flat
buffer exchange helper and its count exchange, receive layout and typed
Alltoallv. Do not build per-peer record vectors or concatenate them.

### Direct

Initialize peer cursors from the displacements. Walk records once in
collection order. Skip slots with zero destinations. Starting at the first
bit of the slot, call `findnext` exactly `npeers[slot]` times, resuming just
past each hit. Subtract the slot's bit offset to get the peer and append
at its cursor. Never search for an extra hit beyond the last destination.

### Primary/secondary

Split each peer's send range into a primary prefix and secondary suffix.
Use `firstpeer`, `secondary` and `stops` from step 3.

1. **Reserve primary blocks.** Start one cursor per peer at its displacement.
   For every exported slot, save its primary cursor and advance the peer
   cursor by the slot population. The resulting peer cursors now point to
   the beginning of each secondary suffix.
2. **Fill primary blocks.** Walk records once in collection order. Skip
   unrouted slots. Write each exported record once using its slot cursor.
   The completed cursor minus the population gives the block's zero-based
   start. No separate grouped record array is needed.
3. **Copy secondary blocks.** For each peer, visit the cached slot indices
   from the previous stop (initially zero) plus one through the current
   stop. Copy each complete primary block with `copyto!` into that peer's
   suffix and advance its cursor by the population. Source and destination
   must not overlap. No mask or dictionary lookups are needed here.

Check that each peer cursor ends at its displacement plus its count.
The two send buffers may differ in cell order. They must agree on the
ordered records within each cell and destination. The final index must
preserve local records first, then remote sender order, as before.

## 5. Integrate preparation and instrumentation

- Implement `geom_prepare!` and `geom_release!` for the new runtime only.
  Keep the directory path in `src/geom_backends/CellHalo.jl` unchanged.
  Reuse `_cell_halo_build!` for local preparation and
  `_cell_halo_build_direct!` for received records, including its sparse
  `_cell_halo_merge!` path. Forward `geom_results` to `_node_cell_query`
  with the enclosed `CellListStaticData` to preserve query semantics.
- Reuse the flat `_cell_halo_exchange` helper for records where compatible.
  Account for the events it already emits; do not double-count traffic.
  Avoid refactoring the baseline to introduce a shared abstraction before
  the comparison. If a helper couples routing or instrumentation to the
  baseline, isolate the difference in the new backend.
- Reuse the standard `join_sizes` and `join_values` events for demand
  communication. Preserve their existing volume accounting conventions.
- Reuse `cell_halo_records` and the instrumentation provided by
  `_cell_halo_exchange` for record communication, including the
  intranode and internode traffic measurements.
- Add only three new local phase events: `cell_halo_expand`,
  `cell_halo_match` and `cell_halo_pack`.
- Limit the lifetime of temporary demand data to the routing phase.
  On a single rank, collect supply directly without constructing
  demand masks or routing information.
- Document the new backend and its communication path separately. Keep the
  existing walkthrough as documentation of the directory implementation.

## 6. Verify against the existing backend

Keep `test/cell_halo.jl` and `test/mpi/test_cell_halo.jl` unchanged. Run them
as regression tests. Wire the new tests into the corresponding test suites.

- In `test/cell_halo_bitvector.jl`, check the default and invalid packing
  options at registration. Compare decoded demand against expected cell keys.
  Check repeated origins, adjacent origins inside each other's halo, and
  that reused storage retains no origin bits in `supply_mask`.
  Cover keys 0, 63, 64, a high sparse key, overlapping stencils, periodic
  seams, filtered supply, `call`, and `with_edge`.
- Compare decoded bit-stencil expansion with an independent loop over the
  original offsets using `_stencil_key`. Exercise all 64 interior positions,
  negative shifts, runs crossing zero, full and partial blocks, multiple runs
  sharing a block, and valid keys above `typemax(Int64)`. Include unequal
  axis lengths not divisible by 64, mixed periodicity, interior and boundary
  origins in one block, and geometries without an interior. Test grid and
  continuous spaces, including 1D, 2D and at least one 4D case.
- Test matching and both packers with synthetic peers across rank boundaries
  63/64 and 127/128 (zero-based), self exclusion, zero, one and many
  destinations, interleaved records and unequal slot populations. Check
  each peer against an independent per-cell reference. Include zero-byte
  projections and check that all peer cursors finish at their expected ends.
- For direct packing, check the per-slot bit count against `npeers`,
  including unaligned slot boundaries and long runs of empty slots. Check
  that the last hit cannot cross into the next slot.
- For primary/secondary, check the first peer and each cached section
  against the reference, including repeated stops for empty peers and self.
  Verify disjoint primary and secondary ranges and no copies for cells with
  just one destination. Test count, displacement and allocation overflow
  using synthetic sizes without allocating oversized buffers.
- In `test/mpi/test_cell_halo_bitvector.jl`, run the baseline and both new
  variants on identical inputs. Reproduce the five-rank provider/subscriber/
  empty-rank fixture and the globally empty case. Check one- and two-rank
  paths too. Compare dense and sparse snapshots, ordering within cells and
  real `apply!` results. Check the new instrumentation and verify that the
  new path does not send directory messages. Use synthetic tests for large
  rank counts until a larger MPI allocation is available.

## 7. Evaluate in real workloads

### Evidence from local prototypes

The latest in-memory comparison measured local matching through the filled
send buffer, not MPI communication or full preparation. Julia 1.12.6, one
thread on a Ryzen 9 7900X, 65,536 occupied cells, four shuffled 24-byte
records per cell, 10% exported cells and three destinations per exported
cell. Medians in milliseconds over 24 runs with rotating execution order:

| Simulated ranks | Unmatched blocks | Direct | Two scans | Cached slots |
| ---: | ---: | ---: | ---: | ---: |
| 64 | 32,768 | 1.066 | 1.488 | 1.004 |
| 1,024 | 32,768 | 1.551 | 1.547 | 1.041 |
| 1,024 | 1,047,552 | 7.502 | 12.079 | 6.665 |

Direct uses the counted `BitVector`. The last two columns compare
primary/secondary with a second demand scan versus cached `Int` slots.
Implement only the cached version. `UInt32` slots saved space but were
usually no faster and would require a slot limit or fallback. Direct still
won at one record per cell in the 64- and 1,024-rank cases with 32,768
unmatched blocks. These prototypes are not permanent tests or grounds for
changing the default.

### End-to-end evaluation

Run all three variants from the same checkout with identical inputs,
partitioning, cell geometry, layout and rank placement. Rotate execution
order across repetitions. Include compact and mixed ownership, real models,
and cases where only 1%, 5%, 10% or 50% of local supply cells are exported.
Record the observed population and fanout distributions, including unrouted
slots. Vary the number of unmatched demand blocks independently of rank
count. Compare matching and packing together and separately, then compare
full preparation against the unchanged `CellHalo` baseline.

Report median slowest-rank time after warm-up, phase times, allocation
volume, peak memory, nonempty block counts, and remote record counts and
bytes. Check identical query results and record traffic before interpreting
timings. Separate single-host results from multi-node measurements.

Measure one-time bit-stencil construction cost and table size separately
from origin collection and per-preparation expansion. Compare expansion
against `_stencil_key` alone on identical origins. Vary dimension, stencil
size and the fraction of boundary origins. Report affected blocks per
interior origin to show how many dictionary updates the masks save.

**Scaling limit:** If rank `r` requests `B_r` nonempty blocks, every rank
receives a buffer of `16 × sum(B_r)` bytes including its own contribution.
Sparse encoding avoids storage proportional to empty space, but does not
remove global replication. Fully occupied blocks cost twice the payload
of a dense bitvector. Measure this separately from local routing storage.

For `S` occupied slots, `P` ranks and `K` secondary entries, the routing
payloads on a 64-bit host, excluding shared costs such as send buffers,
peer record counts and peer cursors, are:

- Direct: `8 × ceil(S × P / 64) + 4 × S` bytes for bits and counts.
- Primary/secondary: `16 × S + 8 × K + 8 × P` bytes for primary peers,
  slot cursors, cached slot indices and stops. Each exported slot with
  `f` destinations contributes `f - 1` entries to `K`. Measure vector
  growth and spare capacity separately from this logical payload.

## 8. Decide whether to retain both backends

After correctness and performance evaluation, summarize where each backend
wins or reaches a memory or scaling limit. Weigh those differences against
the maintenance cost of two implementations. Recommend retaining both if
there are distinct useful regimes, or consolidating on one if the evidence
supports it. Identify any missing measurements that prevent a decision.

Do not remove, deprecate or change the default of either backend as part of
this implementation. Any consolidation requires a separate decision and a
follow-up plan covering compatibility, documentation and tests.
