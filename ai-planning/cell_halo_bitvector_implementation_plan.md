# CellHalo: sparse demand bitvectors and selectable record packing

**Status:** Proposed implementation plan. No backend changes yet.

## Goal and scope

Replace the distributed claim and subscriber directory in `CellHalo` with
one exchange of sparse demand bitvectors. Each provider then determines
its destinations locally. Send the same records as before, and offer two
packing methods so users can compare them in real models without changing
routing, partitioning, or the final cell index.

The [current walkthrough](cell_halo_code_walkthrough.md) is the baseline.
Keep the registration and preparation lifecycle in section 1, the semantics
of demand and supply in section 2, and the index and query paths in sections
4 and 5. Replace section 3. Do not change `CellHaloDirectory` or
`NodeSharedCellList`. The [earlier implementation plan][old] provides
historical benchmarks, not timings for the proposed exchange.

[old]: geometric_neighborhood_selective_communication_implementation_plan.md

## 1. Expose a controlled comparison

Add a `packing` option to `CellHalo` in `src/geom_backends/CellHalo.jl`.

- `:direct` (default): write each record directly to every destination.
- `:primary_secondary`: group each exported record once in its first
  destination's send range, then copy complete cell blocks to other peers.

Validate the option at registration. Select the packer once per preparation,
not per record. Keep the choice independent of `cell_index`. Do not add an
automatic heuristic: the purpose is to let users run the same model twice
with only this option changed. Both methods must support more than 64 ranks.

## 2. Collect demand and supply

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

1. Set `origins` bits instead of inserting coordinates into a set. Keep the
   existing selection by `call`, query types, live agents and `with_edge`.
2. Visit each set bit in `origins` once. Recover the cell coordinates and
   apply the existing stencil, including periodic wrapping and out-of-bounds
   rejection. Set the resulting bits in a separate `demand` vector. A halo
   bit must neither trigger expansion nor suppress another origin's stencil.
3. After expansion, release `origins` or clear it and reuse its storage for
   `supply_mask`. Only two cell bitvectors need to be live at once.

**Supply remains independent.** Keep `_cell_list_collect`, the existing
neighbor types, liveness checks, `neighbor_filter`, and record projection.
Keep `NodeCellLocal` in collection order with its existing `keys`, `counts`,
`slots`, `buckets` and `records`. Neither packer requires sorting records,
a second agent scan, or repeated evaluation of user functions.

## 3. Exchange only nonempty demand blocks

Flatten local demand into one contiguous array of pairs, each containing a
`UInt64` block number and a nonzero `UInt64` mask (16 bytes per pair).
Emit each block at most once per rank. No rank ID is needed in the pair.

1. Allgather the number of pairs from each rank.
2. Compute checked element displacements and allocate the receive buffer.
3. Allgatherv the pairs in rank order. Receive boundaries identify the
   requesting rank. Block ordering within a rank is irrelevant.

Use the MPI conventions in `src/MPI.jl`: large counts where supported,
checked conversions on MPI 3.1, and consistent decisions on all ranks.
Check element counts, byte sizes and displacements before allocation or
conversion. All ranks participate, even with no demand, no supply, or both.
Keep the single-rank shortcut and the existing preparation failure policy.

This replaces the claims and replies exchanges, not the record exchange.
The normal multi-rank path has four data/count collectives: Allgather,
Allgatherv, Alltoall, Alltoallv, excluding any collective safety checks.

## 4. Match demand locally and count outgoing records

Keep **cell masks** on the wire distinct from **rank masks** on the
provider. A cell-mask bit selects a cell; a rank-mask bit selects a peer.

Proposed first matching algorithm:

1. Set `supply_mask` bits from `supply.keys` without halo expansion.
2. Walk the gathered demand blocks by source rank, skipping the local rank.
   Look up the corresponding supply mask and intersect the two masks.
3. Visit only set bits in the intersection. Recover the cell key and use
   `supply.buckets` to find its local slot. Set the requesting rank's bit
   for that slot and add `supply.counts[slot]` to its checked send count.
4. Release temporary demand and supply-block data before record packing
   where possible. Retain the slot destinations and per-peer counts.

Use one `UInt64` destination word per local supply slot up to 64 ranks.
For larger jobs use successive 64-rank words per slot, with an explicit
mapping between zero-based MPI ranks and one-based Julia peer indices.
Iterate peers in ascending rank order in both packers. A slot with no remote
destinations contributes no records. No peer receives a slot twice.

The sparse supply mask is a local optimization, not another message.
Measure its construction cost. If substantial, compare against visiting
demand bits and looking up the keys directly in the existing buckets.

## 5. Pack records into one flat MPI send buffer

Both methods use the same send counts and zero-based element displacements.
Allocate exactly the sum of the counts in records. Keep the existing flat
buffer exchange helper and its count exchange, receive layout and typed
Alltoallv. Do not build per-peer record vectors or concatenate them.

### Direct

Initialize one write cursor per peer from the displacements. Walk the
records in collection order. For each record, use its slot to enumerate
all destination bits and append the record at each peer's cursor.

### Primary/secondary

Split each peer's send range into a primary prefix and secondary suffix.
The first set destination bit of a slot determines its primary peer.

1. **Reserve primary blocks.** Start one cursor per peer at its displacement.
   For every exported slot, save its primary cursor and advance the peer
   cursor by the slot population. The resulting peer cursors now point to
   the beginning of each secondary suffix.
2. **Fill primary blocks.** Walk records once in collection order. Skip
   unrouted slots. Write each exported record once using its slot cursor.
   The completed cursor minus the population gives the block's zero-based
   start. No separate grouped record array is needed.
3. **Copy secondary blocks.** Walk exported slots, omit the primary bit,
   and use `copyto!` once per remaining destination for the entire block.
   Advance the secondary cursor by the population. Never overwrite a
   primary source block. A single-destination slot needs no block copy.

Check that each peer cursor ends at its displacement plus its count.
The two send buffers may differ in cell order. They must agree on the
ordered records within each cell and destination. The final index must
preserve local records first, then remote sender order, as before.

## 6. Integrate and verify

- Replace the directory calls in `geom_prepare!`. Remove obsolete claim,
  subscriber and reply machinery from `CellHalo` once parity is confirmed.
  Keep dense direct scatter, sparse merge, query and release unchanged.
- Update instrumentation in `src/Instrumentation.jl` and the backend.
  Distinguish demand exchange, local matching, packing and record exchange.
  Report actual collective kinds and separate demand bytes from record
  bytes. Preserve historical event identifiers when changing phase names.
- In `test/cell_halo.jl`, compare decoded demand against expected cell keys.
  Check repeated origins, adjacent origins inside each other's halo, and
  that reused storage retains no origin bits in `supply_mask`.
  Cover keys 0, 63, 64, a high sparse key, overlapping stencils, periodic
  seams, filtered supply, `call`, and `with_edge`.
- Test matching and both packers with synthetic peers across rank boundaries
  63/64 and 127/128 (zero-based), empty intermediate words, self exclusion,
  zero, one and many destinations, interleaved records and unequal slot
  populations. Check each peer against an independent per-cell reference,
  not just one packer against the other. Include zero-byte projections.
- In `test/mpi/test_cell_halo.jl`, run both methods on the existing five-rank
  provider/subscriber/empty-rank fixture and the globally empty case. Check
  one- and two-rank paths too. Compare dense and sparse snapshots and real
  `apply!` results, and update instrumentation assertions. Use synthetic
  tests for large rank counts until a larger MPI allocation is available.
- Update the walkthrough to describe the new exchange after implementation.

## 7. Evaluate in real workloads

The [packing microbenchmark](../tools/benchmark_cell_halo_packing.jl)
measures packing only. Direct won at one record per cell in the initial
run; primary/secondary benefited most from grouped records and moderate
fanout. Every synthetic slot had a destination. These results do not
establish a default crossover for real simulations.

Run paired preparations with identical inputs and alternate packer order.
Include compact and mixed ownership, real models, and cases where only
1%, 5%, 10% or 50% of local supply cells are exported. Record the observed
population and fanout distributions, including unrouted slots. Compare
both packers on the new routing, and compare the entire preparation with
the pre-change directory revision separately.

Report median slowest-rank time after warm-up, phase times, allocation
volume, peak memory, nonempty block counts, and remote record counts and
bytes. Check identical query results and record traffic before interpreting
timings. Separate single-host results from multi-node measurements.

**Scaling limit:** If rank `r` requests `B_r` nonempty blocks, every rank
receives a buffer of `16 × sum(B_r)` bytes including its own contribution.
Sparse encoding avoids storage proportional to empty space, but does not
remove global replication. Fully occupied blocks cost twice the payload
of a dense bitvector. Dense destination words also cost
`8 × occupied local slots × ceil(ranks / 64)` bytes per rank. Measure both
costs before considering a dense wire format, sparse destination words or
a different routing strategy. None is required for the initial comparison.
