# Work Package E: NodeSharedCellList Implementation Plan

The [cell-list concept](geometric_neighborhood_cell_list_concept.md) is the design reference. This plan specifies the implementation order and the checks required to move between stages. It supersedes the leader-only construction proposal for E in the [general implementation plan](geometric_neighborhood_implementation_plan.md#8-later-work-package-e-node-local-shared-cell-list).

## Scope

Add `NodeSharedCellList` as an opt-in backend. Keep `ReplicatedKDTree` as the default and keep the existing six query functions. Each `geom_prepare!` rebuilds one shared, read-only snapshot per node. Each node receives the complete filtered snapshot. Cell owners receive their portions through `MPI_Alltoallv_c` and place records in parallel into final shared ranges without sorting the agent payload. Queries do not communicate.

Implement contiguous ownership ranges and require equal numbers of ranks per node initially, checked once in `mpiinit`; later steps rely on `mpi.shmsize` and do not re-check. Do not implement the two leader-based benchmark variants, an exchange selector, selective communication, or cross-call caching. Reusing a future partitioner's mapping is an extension, not a dependency for the first implementation. Keep agent IDs in the first implementation for self-exclusion and ID-returning queries. An `ignore_ids` mode is only a possible later optimization.

## 1. Define configuration and geometry

- Add `src/geom_backends/NodeSharedCellList.jl`, include it in `src/Vahana.jl`, and export the backend alongside `ReplicatedKDTree`. Implement `geom_validate_backend`, `geom_static_type`, and `geom_static_data` through the registration and generated-runtime hooks. Keep the static data type concrete. Define `geom_prepared_type` with the shared index in step 4.
- At backend registration, validate `cell_index` (`:dense`, `:sparse`, or `:auto`) and the concrete `isbits` projection type. Validate the neighborhood radius independently: it must be finite and non-negative for `GridSpace` and finite and strictly positive for `ContinuousSpace`.
- The `GeometricNeighborhood` constructor validates and stores an explicit
  `cell_size` (finite and strictly positive). If omitted, it stores the radius
  or `1.0` for zero-radius `GridSpace`. During `create_simulation`, build the
  radius-independent cell geometry from `definition.space` and
  `definition.cell_size`. Store it in `runtime.static_data` and reuse it during
  preparation. For both spaces, also store a vector of candidate cell offsets
  computed from the geometry, space, and `definition.radius`. Use conservative
  bounds on rounding errors for continuous cell assignment and displacement.
- Implement cell assignment separately for `GridSpace` and `ContinuousSpace`, using the concept's cell-count, effective-width, and boundary rules. Use zero-based `UInt64` cell IDs in Julia array order for both layouts and owner ranges. Check the maximum ID when initializing the static geometry; reject a grid with more than `2^64 - 1` cells and tell the user to increase `cell_size`. Enforce the grid bound range `[-2^30, 2^30)` at that point even with assertions disabled. Deriving query candidate ranges is part of step 5, not static geometry.
- Resolve fixed layout choices from the grid size during static initialization. Implement and test the overflow-safe density decision for the remaining `:auto` case using the global live count of the registered neighbor types, without applying `neighbor_filter`. Keep the thresholds internal and provisional. An unrepresentable dense layout is a valid reason for `:auto` to choose sparse, but an explicit dense request must not silently change layouts.
- Check RAM only at registration for explicit `cell_index=:dense`, once per shared-memory node. Warn if the dense index alone needs at least 5% of reported free RAM; reject it if it exceeds reported total RAM. This check neither changes the layout nor runs again during allocation.

**Gate:** Registration and geometry tests pass without building an MPI index. Cover inclusive grid bounds, continuous upper faces, periodic seams, cell-count limits, zero and subunit grid radii, and rejection of zero continuous radius even with an explicit width. Check the omitted and explicit size paths independently, including an override at zero grid radius. Check the common cell order, the largest ID for exactly `2^64 - 1` cells, and rejection of a grid with `2^64` cells. Exercise the automatic selection arithmetic without allocating huge arrays.

## 2. Collect rank-local cell vectors

- Iterate over the local neighbor agents. Use the per-type collection logic in `src/GeometricMethods.jl` as the semantic reference for mortality, filters, projection, and IDs. For each surviving neighbor, evaluate `position_func` once, compute its cell, and `push!` its record into that cell's typed vector. Allocate vectors only for occupied cells.
- `(position, ID, projection)` is the full record shape, not an unconditional storage format. Omit the projection field when the registered projection type has zero size, including `Nothing`; the query API still returns the corresponding typed value. Keep the ID field in every record.
- The result is a set of rank-local cell vectors keyed by cell. Do not flatten or sort the records, compute index offsets, or build the dense or sparse published index at this stage.

**Gate:** Check the keys and contents of the local cell vectors, including filtered and empty input, multiple neighbor types, and distinct agents sharing a position.

## 3. Route cell contributions

- Under the equal-ranks requirement checked at `mpiinit`, map world rank `w` to local rank `w % mpi.shmsize` without collectives. Choose one deterministic set of contiguous cuts in the common cell order, independent of index layout. Represent ownership ranges as half-open intervals with `UInt64` cuts. The last cut is the number of cells and fits in `UInt64` because the grid has at most `2^64 - 1` cells. Allow ranks with empty ownership ranges.
- Pack contributions into a header buffer of `(cell key, record count)` pairs and a matching record buffer. Pack one bundle per local owner and reuse its send displacement for the corresponding rank on each node. Do not copy the bundle separately for every destination. The record type omits the projection field when the projection has zero size.
- Exchange peer counts, then use `MPI_Alltoallv_c`. Use `MPI_Count` and `MPI_Aint`; displacements are in datatype extent units. Build receive displacements in sender order and send displacements in packed-bundle order, with checked sizes and conversions. Empty senders and receivers participate in the same collective sequence.
- Return the received headers and records to each owner. Do not compute shared buffer sizes, index offsets, or placement ranges at this stage.

**Gate:** Verify that each owner receives exactly the expected cell contributions. Include repeated cell keys from different senders, empty ranks, more ranks than cells, and asymmetric populations. Test MPI count and displacement arithmetic near the `Cint` range without allocating large payloads. Use several ranks on one node and, if helpful for debugging, simulated node groups; neither replaces the physical multi-node gate.

## 4. Allocate, populate, and release shared windows

- Define the concrete prepared index type and implement `geom_prepared_type`, with a bounded choice of Dense and Sparse representations for `cell_index=:auto`. Verify that the generated runtime is initialized through `create_model` and `create_simulation`.
- Derive shared buffer sizes and owner write ranges from the headers and records received in step 3. Each owner totals record counts per cell. Exchange owner totals on `mpi.shmcomm` and use prefix sums to determine each owner's shared record range and, for sparse, its key and offset ranges. Dense owners derive their offset ranges directly from the cell cuts. These shared ranges are distinct from the MPI transfer displacements.
- Allocate typed shared windows collectively on `mpi.shmcomm`. A single rank can supply the storage, while each owner writes its disjoint record and index ranges. Keep the windows alongside the typed views in the prepared state.
- Populate the index in cell order: dense stores one offset per cell, including empty cells; sparse stores sorted occupied keys and one offset per key. Both use the same prefix-sum rule, and one designated rank writes the single final offset sentinel. Copy each received cell contribution into its final shared range without sorting the records.
- Publish the completed snapshot using the tested window synchronization protocol: shared-window access epoch, writer sync, node barrier, reader sync. Do not allow callbacks to read the arrays before publication. Keep any zero-length shortcuts collective; a rank's local emptiness alone must not change the call sequence.
- Wire `geom_prepare!` and `geom_release!` into the existing
  `src/Simulation.jl` lifecycle. All MPI ranks must select the same
  neighborhoods in the same order. Vahana does not check this requirement at
  runtime. Check the required read permissions locally before backend
  collectives. Preparation precedes `prepare_write!`; release follows the
  callbacks and clears `runtime.prepared`. Explicitly close and free all
  windows in the same node-local order.
- Report fatal preparation errors and abort the MPI job on multi-rank runs;
  propagate the exception in single-process runs. Do not introduce
  failure-agreement collectives. Keep structural checks for safe buffer sizes
  active even when model-input assertions are disabled. Do not query or check
  available or total RAM at this stage, including when `:auto` selects Dense.

**Gate:** Verify shared buffer sizes, disjoint owner ranges, and the expected offsets and sentinel for both layouts, including repeated cell contributions and empty owners. Exercise real `apply!` calls with one rank and multiple ranks on one physical node. Inspect the published index in test callbacks without calling the query API. Check repeated prepare/release and identity and custom projection snapshots. Use a subprocess for MPI abort tests. Verify that ranks can read other owners' shared ranges and that no rank maintains a private global replica as part of the prepared state.

## 5. Implement and test neighborhood queries

- For both spaces, traverse the precomputed stencil relative to the query
  cell. Skip offsets outside non-periodic axes and wrap offsets on periodic
  axes without visiting any cell twice. Cover zero and subunit grid radii,
  exact-radius continuous hits near cell boundaries, and full-axis coverage.
- Define the limits of query arithmetic before implementing the fast path;
  use `@mayassert` for unsupported query preconditions, not slower fallbacks.
- Implement `geom_results(runtime, id, position, mode)` against the published `runtime.prepared` state. Select the representation and result mode once per query. In one lazy traversal, exclude the querying agent by ID, filter by `geom_distance <= definition.radius`, and yield the requested ID, projection, or pair directly without a hit-index vector. An empty index yields a correctly typed empty iterator for supported modes. With a zero-byte projection, only ID queries are supported; projection and pair queries throw `ArgumentError`.
- Query exceptions propagate normally. Do not add MPI collectives or
  fallback searches to queries.

**Gate:** Exercise all six public query forms with a nonzero-byte projection in real `apply!` callbacks against a brute-force reference, irrespective of result order. With a zero-byte projection, check that both ID forms work and the other four forms throw `ArgumentError`. Verify self-exclusion with overlapping types and preservation of distinct agents at the same position. Cover both layouts and `:auto`, all three metrics, mixed periodicity, boundary hits, co-located distinct agents, multiple neighbor types, and empty results. At a fixed radius and snapshot, require equal hit sets with widths smaller than, equal to, and larger than the radius. Include exact-radius hits beyond adjacent cells and periodic full-axis coverage without duplicates. At a fixed explicit width, vary the radius and verify that geometry is unchanged while hits match the new brute-force reference. Compare with `ReplicatedKDTree` on inputs it supports (currently Euclidean). Check inference for literal-name calls with and without hits and verify that the iterator materializes neither a hit-index vector nor a result buffer on the normal path.

## 6. Multi-node acceptance and performance

- Extend the serial and MPI spatial tests under `test/` and `test/mpi/`, reusing model fixtures and the reference search where practical. Run the existing geometric and spatial suites to protect the KD-tree path; include the new tests in the normal test entry points.
- Run on at least two physical nodes with equal ranks per node and a placement supported by Vahana's MPI initialization. Include uneven input volumes, an empty rank, a node with no locally owned neighbors, and a globally empty snapshot. Validate all searching ranks and repeated prepare/release with both layouts.
- Measure actual-field workloads with assertions disabled after warm-up. Separate collection/grouping, pack, MPI exchange, shared placement/publication, query, and release. Report shared bytes per node and peak private staging by rank. Compare with `ReplicatedKDTree` across cell densities, query volumes, projection sizes, ranks per node, and skewed owner workloads. Sweep `cell_size` at fixed radius and radius at fixed `cell_size`, recording visited cells and candidate records separately. Use those measurements to tune `:auto` and decide whether block copies or other optimizations are worth adding.

**Done:** The backend passes the reference and MPI tests on physical nodes, the shared snapshot is published and released correctly, and measurements confirm there is no private global replica on every rank. Record single-host and multi-node results separately.

## 7. Reassess the single-rank fast path

- Revisit the direct single-rank builder after the neighborhood queries in
  step 5 are implemented. The build-only benchmark does not establish a
  speedup for the full `apply!` lifecycle.
- Compare the current one-rank MPI path with a prototype that builds the same
  index directly in Julia arrays, without packing, routing, or shared windows.
  Measure total `apply!` time and the separate collection, index build, query,
  and release phases for both layouts across representative snapshot sizes
  and query volumes. Use identical inputs and verify equivalent query results.
- Decide whether to add the fast path based on the end-to-end improvement,
  not the isolated build speedup.

### Benchmark result

One MPI rank and one Julia thread (Julia 1.12.6, MPICH 4.3.1, Ryzen 9 7900X).
The workload was a nonperiodic 2D `GridSpace` (`0:127` on each axis), with
Euclidean distance, radius 3, and cell width 4. Positions were sampled
uniformly with replacement using `MersenneTwister(0x7e11)`; all variants used
identical input prefixes. Every agent queried and consumed all matching
`(ID, UInt64 projection)` pairs, excluding itself. Sorted results matched an
independent lattice reference for every query, including coincident agents.

The out-of-tree prototype used the production collector and query iterator,
but wrote the final dense offsets or sparse keys and offsets and their
records directly into Julia arrays. It skipped packing, routing, and shared
MPI windows, and its release hook was a no-op. Both paths ran the real,
read-only `apply!` lifecycle, including its barriers. Prepared creation
was timed separately around `geom_prepare!` after read setup; queries were
measured separately using the same transition loop and callbacks over an
already prepared snapshot. Validation ran with assertions on; timing used
assertions and instrumentation off, ten warmup cycles, and 61 trials per
variant and size, with randomized variant order.

Median times in µs, **current one-rank MPI → direct**:

| Agents | Layout | Full `apply!` | Prepared creation | Query phase |
|---:|:---|---:|---:|---:|
| 100 | Dense | 51.85 → 39.05 | 42.15 → 31.39 | 3.86 → 3.92 |
| 100 | Sparse | 58.53 → 42.54 | 43.22 → 31.17 | 7.15 → 6.71 |
| 1,000 | Dense | 541.39 → 446.04 | 354.96 → 275.87 | 149.78 → 148.45 |
| 1,000 | Sparse | 766.41 → 635.27 | 369.99 → 283.44 | 325.12 → 320.59 |
| 10,000 | Dense | 10594.84 → 10430.69 | 2835.97 → 2731.47 | 7709.03 → 7702.53 |
| 10,000 | Sparse | 12849.52 → 12771.98 | 2937.92 → 2702.86 | 9930.89 → 9981.00|

Defer integration, but keep the fast path in mind for small simulations
that rebuild often: full `apply!` was 17–27% faster at 100–1,000 agents.
At 10,000 agents the query phase dominated, and the 0.6–1.5% differences in
full time had overlapping interquartile ranges. This benchmark did not show
an end-to-end gain beyond measurement variation for that workload.
