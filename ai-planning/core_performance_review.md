# Vahana.jl core performance review

**Scope:** Agent transitions, graph mutation, MPI state publication, and HDF5 edge snapshots. Spatial neighborhood search and its backends are out of scope. The review used the local working tree at base commit `aee6ce2` and Julia 1.12.6. No library changes were made for the measurements.

## Priorities

| Workload | First change to investigate | Evidence |
|---|---|---|
| Frequent edge removal and reinsertion | Keep the reverse index proportional to the current graph | One live edge produced 1,001 reverse entries after 1,000 steps. |
| Sparse edits to an edge type that is also read | Avoid copying every target's edge container up front | An empty transition allocated 23.54 MB on a 200,000-edge graph. |
| Frequent edge snapshots | Pack the on-disk records directly from concrete edge storage | Packing the same records took 3.05 ms instead of 18.03 ms, excluding I/O. |
| Repeated distributed agent updates | Separate state publication from MPI window allocation | The normal path reallocates shared windows even at constant population; the isolated cost still needs measurement. |

The timings below are warmed-up microbenchmarks, not application-level speedups. Allocation figures are Julia-allocated bytes in decimal units; they do not measure peak resident memory or MPI-managed memory.

## 1. Edge churn grows the reverse index

[Edge insertion](../src/EdgeMethods.jl#L379) appends the target to `agentsontarget` for a mortal source. [Explicit edge removal](../src/EdgeMethods.jl#L552) removes the forward edge without removing the corresponding reverse entry. With `add_existing`, the reverse index persists across transitions. When the source dies, [source cleanup](../src/EdgeMethods.jl#L616) visits every recorded target, including stale duplicates.

**Reproduction:** On one rank, create two mortal agents and one stateful edge between them. In each of 1,000 transitions, remove and reinsert that same edge with `add_existing` enabled. The graph still contained one edge, but the source's reverse list contained 1,001 entries. Both memory use and eventual cleanup work can therefore depend on the number of past edits rather than the size of the live graph.

**Recommendation:** Maintain the reverse index on removal. Define its invariant before choosing a representation: cleanup needs to find every target that still has an edge from a source, but need not visit the same target repeatedly. Account for parallel edges, whole-target removal, and the rank that owns the edge. Use the two-agent reproduction as a regression test; also verify that source death removes all remaining parallel edges and leaves unrelated edges intact.

## 2. Reading and retaining a writable edge type copies the entire container

In [`prepare_write!`](../src/EdgeMethods.jl#L639), an edge type in `read`, `write`, and `add_existing` takes the `deepcopy` path before the first transition callback. The cost depends on the size of the existing graph, not the number of targets edited.

**Measurement:** One rank, 50,000 agents, four incoming stateful edges per target, default dictionary-backed storage. Both calls had an empty `call` list, the same edge type in `write` and `add_existing`, and no graph edits. The only difference was whether the edge type was declared readable. Median of 11 calls after warm-up:

| Edge type in `read` | Time per `apply!` | Julia allocations |
|---|---:|---:|
| Yes | 16.27 ms | 23.54 MB |
| No | 0.0031 ms | 2.1 kB |

**Recommendation:** Models that do not read an edge type can already avoid the copy by leaving it out of `read`. For models that genuinely need both views, benchmark copy-on-write per target or a write overlay. A shallow dictionary copy on its own is insufficient: mutating an aliased target vector would change the read snapshot. Measure zero, sparse, and dense edits; test insertion, removal, and agent death while the old view is still readable.

## 3. HDF5 edge snapshots materialize two representations

For ordinary stateful edges, [`write_edges`](../src/HDF5.jl#L622) collects the generic edge iterator and then maps the result into `CompleteEdge{T}` records. The first collection is not needed by HDF5.

**Measurement:** Same single-rank graph as above. Timed only the conversion to the final records, not dataset creation, compression, or disk I/O. Median of 11 calls after warm-up:

| Packing method | Time | Julia allocations |
|---|---:|---:|
| Existing iterator collection followed by `map` | 18.03 ms | 32.00 MB |
| Count records, allocate one typed output vector, fill it directly from the dictionary and its target vectors | 3.05 ms | 4.80 MB |

The output vectors compared equal, including order. A typed comprehension over the **existing iterator** was slower than the baseline in a separate trial: eliminating the intermediate vector syntactically did not reproduce the benefit of traversing concrete storage.

**Recommendation:** Start with a dedicated packer for the measured storage layout. Keep the file format unchanged. Before extending it to other edge hints, check empty ranks, record order, and snapshot round trips, and measure end-to-end snapshot time on the intended filesystem.

## 4. Stable agent populations still incur MPI window allocation

In [`finish_write!`](../src/AgentMethods.jl#L326), `must_copy_mem` is always true for a non-`:Independent` type, yet the decision is reduced across all ranks. For a stateful type on that path, the code [frees the previous shared window, allocates a new one, copies the state, fences, and rebuilds the views](../src/AgentMethods.jl#L392). Mortal types also recreate the death-flag window on every `finish_write!`.

**Measurement:** Two ranks on one node, 50,000 immortal agents of each tested type per rank, constant population, and an identity transition. The normal stateful type took **0.375 ms per step**; the otherwise comparable `:Independent` type took **0.140 ms**. Each sample timed ten steps and used the slower rank; figures are medians of 11 samples after warm-up. This compares complete update paths, **not** window allocation in isolation. `:Independent` changes update semantics and is not a general substitute.

**Recommendation:** First avoid the decision reduction where the answer is fixed by type on every rank. Then measure `:win_shmstate`, `:win_shmdied`, and `:allreduce_mustcopy` separately on a representative cluster run. If window management dominates, test reusing windows while sizes remain stable. Preserve read/write snapshot isolation and MPI visibility; all ranks in a window's communicator must agree on whether to reallocate. Include a test where only one rank grows.

## 5. Smaller, lower-risk changes

- **Count live agents without scanning death flags at stable boundaries.** [`num_agents`](../src/Agent.jl#L333) scans the death flags for mortal types. [The instrumentation helper](../src/Instrumentation.jl#L409) already computes the local count in constant time from the state length and reusable-slot count. Share that logic for initialized simulations outside a transition; do not assume the same invariant during initialization, death, or slot reuse within a transition.
- **Skip single-rank edge exchange, not bookkeeping.** [`apply!`](../src/Simulation.jl#L901) invokes both the removal and addition exchange for every writable edge type. Each exchange uses a count `Alltoall` and a payload `Alltoallv!`, even on a single rank where no remote destination exists. A single-rank fast path can avoid these calls while preserving queue cleanup and metadata such as `last_transmit`. Do not generalize this to a local empty-buffer check in multi-rank runs: a rank with nothing to send can still receive data.
