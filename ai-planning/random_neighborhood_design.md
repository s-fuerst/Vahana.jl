# RandomNeighborhood design

This note records the design discussion. It does not specify an implementation
patch. The public API below is the current proposal unless noted otherwise.

## Scope and public API

`RandomNeighborhood` describes a sample of agents, not a spatial index or a
set of stored edges. A sample is prepared once per calling agent, neighborhood,
and `apply!` invocation. Repeated lookups in the same transition see the same
sample. There is no `space`, `position_func`, or `query_types` configuration.

The definition takes a single candidate type or a collection of types, and
stores the following fields in this order:

| Field | Role |
| --- | --- |
| `neighbor_types` | `Vector{DataType}` of eligible candidate types. |
| `count` | Nonnegative number of draws requested per calling agent. |
| `neighbor_filter` | Predicate on candidate state; `nothing` accepts all. |
| `project` | Maps candidate state to the returned value; defaults to `identity`. |
| `projection_type` | Common concrete type inferred from `project`. |
| `replace` | Draw with replacement; defaults to `false`. |
| `rng` | RNG template, or `nothing` to create a fresh generator. |

`projection_type` is inferred from the candidate types without evaluating
`project` on actual agent instances. The proposed first version requires a
common concrete `isbits` result type for MPI transfer. For mixed candidate
states, the user may need to supply a common projection explicitly. For ID-only
use, `project = _ -> nothing` avoids transmitting projection data.

Register a definition with `register_random_neighborhood!(model, name, def)`.
Reuse `apply!(…; neighborhoods=…)` to select named neighborhoods, including a
mix of geometric and random ones. Names should be unique across both kinds.
Candidate types must be in `read`; the neighborhood imposes no extra read
requirement on the calling type. `apply!` already knows the calling agents from
`call` and, when present, `with_edge`. Preparation must use the same caller
selection as the callback loop, not all agents of the types in `call`.

The proposed lookup functions are `random_neighbors(sim, id, name)` for
`(AgentID, projection)` tuples, `random_neighborids` for IDs, and
`random_neighborstates` for projections. All read the same prepared sample in
its original draw order. Do not expose the mutable cache directly.

## Sampling semantics

- Draw uniformly from the combined pool of living candidates across all MPI
  ranks and types. Ranks with more candidates get proportionally more draws.
- Evaluate the filter on the candidate's read state at step `t`, before any
  callbacks. Evaluate `project` on the same step's state for selected candidates.
  The prepared results do not change as step `t+1` is computed.
- Exclude the caller if it belongs to the filtered pool. All other candidates
  remain eligible regardless of the caller's type.
- Without replacement, return at most `count` distinct candidates. With
  replacement, return exactly `count` draws if any candidate is eligible.
  Duplicate draws are preserved even if the transfer is deduplicated.
- An empty eligible pool or `count == 0` produces an empty result.

Use the existing `StatsBase.sample` dependency with the simulation-local RNG,
`replace`, and a range of eligible ordinal positions. Do not materialize the
range. If the caller is in the pool, draw from a range shortened by one and
shift every result at or above the caller's ordinal up by one. This excludes
self without making a new candidate list or retrying draws.

## Distributed preparation and lookup

1. Build rank-local candidate mappings and exchange candidate counts only.
   Prefix offsets define a virtual global list with one contiguous segment per
   rank. A rank can also keep local offsets for its candidate types.
2. Each rank draws for its own callbacks. Map the sampled global ordinals to
   owning ranks and rank-local ordinals. Keep each caller's draw order, including
   duplicates, in the local result layout.
3. Batch requests by owning rank. Resolve local draws directly and deduplicate
   remote requests for the same candidate from a given requesting rank. Owners
   resolve the local ordinals, evaluate `project`, and return only the selected
   IDs and projections. Reconstruct the ordered samples on the requesting rank.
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
for each type and rank:

- **Immortal:** Local ordinal and `AgentNr` are identical; no ID vector is
  needed.
- **Mortal, no deaths:** Use the same direct mapping.
- **Mortal, no live candidates:** No mapping is needed.
- **Mortal, fewer dead than live slots:** Sort a copy of the `reuseable` vector
  once; do not sort the simulation's vector in place. If `d[j]` is the `j`th
  dead slot, `d[j] - j` is the number of live slots before it. This value is
  monotone, so binary search counts the dead slots satisfying `d[j] - j < k`.
  Add that count to `k` to find the `k`th live slot.
- **Mortal, at least as many dead as live slots:** Scan the slots once, collect
  only the live `AgentNr`s, and map ordinals by direct indexing.

The mapping must also support finding the ordinal of a caller that is in the
candidate pool, for self-exclusion. The dead/live threshold is an internal
starting heuristic: it caps stored entries at the smaller of the two
populations, but the live vector can pay off earlier if there are many draws.
Tune only after measurement, without changing sampling semantics.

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
- Compare the unfiltered immortal and mortal mappings with explicit live-list
  ground truth, including unsorted and clustered dead slots and the threshold
  boundary. Check the `with_edge` caller subset.
- Run an MPI case with strongly uneven candidate counts and at least one rank
  with no candidates. Also exercise a rank with no callers that must still
  provide candidates. Check duplicates survive batched exchange in draw order.
- Verify RNG independence between simulations from one model and that `apply`
  does not advance the original simulation's RNG.
