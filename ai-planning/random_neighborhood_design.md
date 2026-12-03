# RandomNeighborhood design

This note records the design discussion. It does not specify an implementation
patch. The public API below is the current proposal unless noted otherwise.

## Scope and public API

`RandomNeighborhood` describes a sample of agents, not a spatial index or a
set of stored edges. A sample is prepared once per calling agent, neighborhood,
and `apply!` invocation. Repeated lookups in the same transition see the same
sample. There is no `space`, `position_func`, or `query_types` configuration.

The definition takes exactly one candidate type and stores the following
fields in this order:

| Field | Role |
| --- | --- |
| `neighbor_type` | Agent type eligible to appear as a neighbor. |
| `count` | Nonnegative number of draws requested per calling agent. |
| `neighbor_filter` | Predicate on candidate state; `nothing` accepts all. |
| `project` | Maps candidate state to the returned value; defaults to `identity`. |
| `projection_type` | Concrete result type inferred from `project`. |
| `replace` | Draw with replacement; defaults to `false`. |
| `rng` | RNG template, or `nothing` to create a fresh generator. |

`projection_type` is inferred from the candidate type without evaluating
`project` on actual agent instances. The proposed first version requires a
concrete `isbits` result type for MPI transfer. For ID-only use,
`project = _ -> nothing` avoids transmitting projection data.

Register a definition with either of these forms:

```julia
register_random_neighborhood!(model_types, name, definition)
register_random_neighborhood!(
    model_types, name, neighbor_type; kwargs...,
)
```

The second form constructs a `RandomNeighborhood` from `neighbor_type` and
the constructor keyword arguments before registering it. Both forms also
have pipeable variants without the `model_types` argument, analogous to
`register_geom_neighborhood!`.

Reuse `apply!(…; neighborhoods=…)` to select named neighborhoods, including a
mix of geometric and random ones. Names should be unique across both kinds.

The candidate type does not have to be listed explicitly in `read`.
For every selected random neighborhood, `apply!` automatically includes its
`neighbor_type` in the types prepared for reading, analogous to geometric
neighborhoods. The caller's explicitly supplied `read` argument remains
distinct from this internally extended set.

The neighborhood imposes no extra read requirement on the calling type.
When `with_edge` is specified, prepare samples only for the local callers
that the callback loop selects using that edge restriction, not for every
local agent of the types in `call`. Without `with_edge`, prepare samples
for all local callers selected by the callback loop. This restriction
applies to callers only; it does not restrict the candidate pool.

The proposed lookup functions are `random_neighbors(sim, id, name)` for
`(AgentID, projection)` tuples, `random_neighborids` for IDs, and
`random_neighborstates` for projections. All read the same prepared sample in
its original draw order. `random_neighborids` and `random_neighborstates`
return the stored vectors directly; callers must not modify them.
`random_neighbors_iter` combines the vectors without collecting them, while
`random_neighbors` collects the pairs into a new vector. For a zero-byte
projection type, only `random_neighborids` is supported.

## Sampling semantics

- Draw uniformly from the pool of living candidates of `neighbor_type`
  across all MPI ranks. Ranks with more candidates get proportionally more
  draws.
- Evaluate the filter on the candidate's read state at step `t`, before any
  callbacks. Evaluate `project` on the same step's state for selected candidates.
  The prepared results do not change as step `t+1` is computed.
- Exclude the caller if it belongs to the filtered pool. All other candidates
  remain eligible regardless of the caller's type.
- Without replacement, return at most `count` distinct candidates.
- With replacement, return exactly `count` draws if any candidate is eligible.
- An empty eligible pool or `count == 0` produces an empty result.

Use the existing `StatsBase.sample` dependency with the simulation-local RNG,
`replace`, and a range of global candidate ordinal positions. Do not
materialize the range.

If the caller is in the candidate pool, exclude it by redrawing. With
replacement, redraw each occurrence of the caller individually. Without
replacement, discard and redraw the entire sample if it contains the caller.
Before drawing, determine the number of eligible candidates. Without
replacement, limit the sample size to that number. With replacement,
draw `count` times if the eligible pool is nonempty.

## Distributed preparation and lookup

1. Build the rank-local candidate mapping and exchange candidate counts only.
   Prefix offsets define a virtual global list with one contiguous segment
   per rank.
2. Each rank draws for its own callbacks. Map the sampled global ordinals to
   owning ranks and rank-local ordinals. Keep each caller's draw order, including
   duplicates, in the local result layout.
3. Resolve local draws immediately and write them to their original draw
   positions. For remote draws, batch rank-local ordinals by owning rank,
   with one request per draw and no deduplication. On the requesting rank,
   keep a parallel list of caller IDs and draw positions for each batch.
   Owners resolve the ordinals, evaluate `project`, and return the selected
   IDs and projections in request order. The requesting rank uses its local
   list to write each response to the original draw position. Caller IDs
   and draw positions are not transmitted. For a zero-byte projection
   type, responses contain only neighbor IDs.
4. Store the results for local lookup until `apply!` finishes. The callbacks and
   their lookups perform no MPI communication. Release the prepared data after
   the callback phase.

All ranks must activate the same neighborhoods in the same order and take part
in the collective phases, including ranks with no candidates or no callers.
Do not add a separate rank-wide exception propagation protocol for errors in
user functions such as `neighbor_filter` or `project`.

There is one implementation, with no public backend selection. A replicated
pool and a lazy replicated lookup were considered and rejected. If preparing
unused samples becomes a problem for rare events, an explicit subset of local
callers could later restrict the same preparation path. No API for that is
planned now.

## Rank-local candidate mappings

When `neighbor_filter` is active, scan the live read slots and record the
`AgentNr`s of candidates passing the filter. With no filter, use a separate path
for each rank:

- **Immortal:** Local ordinal and `AgentNr` are identical; no ID vector is
  needed.
- **Mortal, empty `reuseable` vector:** Use the same direct mapping.
- **Mortal, no live candidates:** No mapping is needed.
- **Mortal, relatively few dead slots:** Sort a copy of the `reuseable`
  vector once; do not sort the simulation's vector in place. If `d[j]` is
  the `j`th dead slot, `d[j] - j` is the number of live slots before it.
  This value is monotone, so binary search counts the dead slots satisfying
  `d[j] - j < k`. Add that count to `k` to find the `k`th live slot.
- **Mortal, otherwise:** Scan the slots once, collect only the live
  `AgentNr`s, and map ordinals by direct indexing.

The mapping must also support finding the ordinal of a caller that is in the
candidate pool, for self-exclusion. The threshold between the sorted dead-slot
mapping and the live-slot vector is an internal heuristic to be determined
by measurement. It should account for both construction cost and lookup cost,
including the expected number of draws. A condition such as
`4 * dead < live` is a possible starting point, not a settled threshold.
Changing the heuristic must not change sampling semantics.

## RNG ownership and documentation

Each simulation owns its RNG for each registered random neighborhood. An
explicit `rng` is a template copied when the simulation is created; draws in
`apply!` advance only the simulation's copy. With `rng=nothing`, simulation
creation provides a fresh generator rather than reusing the task RNG for
sampling. `copy_simulation` copies the current RNG state independently, so
`apply` does not advance the original simulation's RNG.

Document these rules in the constructor docstring and the user guide. Explain
that simulations created from the same template start with the same RNG state
but do not share mutable state. Include an MPI example deriving distinct rank
seeds from a fixed base seed. A fixed seed targets reproducibility for the same
rank layout and traversal order, not identical results after changing the rank
count or repartitioning the agents. Do not silently reseed a supplied template.

## Verification priorities

- Cover empty pools, zero draws, self-exclusion, filtering and projection, both
  replacement modes, and repeated lookup of the same prepared sample.
- Verify that the candidate type is prepared when omitted from `read`.
- Compare the unfiltered immortal and mortal mappings with explicit live-list
  ground truth, including unsorted and clustered dead slots and the threshold
  boundary. Check the `with_edge` caller subset.
- Run an MPI case with strongly uneven candidate counts and at least one rank
  with no candidates. Also exercise a rank with no callers that must still
  provide candidates. Check duplicates survive batched exchange in draw order.
- Verify RNG independence between simulations from one model and that `apply`
  does not advance the original simulation's RNG.
