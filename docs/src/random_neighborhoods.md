# Random Neighborhoods

A [`RandomNeighborhood`](@ref) samples agents of one or more registered
agent types for the caller of an `apply!` callback. By default,
`exclude_self=true` excludes the caller. Use `exclude_self=false` to let the
caller be drawn if otherwise eligible. `neighbor_filter` selects eligible
agents and `project` maps their states to the values returned by queries.

Register the neighborhood before creating the model:

```julia
register_random_neighborhood!(
    types, :contacts, Person; project=person -> person.age,
)
```

This requests one neighbor per caller by default; pass `count` to change it.
To sample across types, pass a tuple or vector such as `[Person, Household]`.
Every eligible agent belongs to one common pool, with equal weight regardless
of type; `count` applies to the whole pool, not to each type. The filter and
projection must accept each candidate type. All projected values share one
concrete isbits type; pass `project_type` explicitly if inference cannot find
it.

## Preparation and memory

At the start of `apply!`, each rank filters and projects its living local
candidates. IDs and projections are gathered directly into one shared
candidate pool per MPI node. Ranks on the same node read the same pool; they
do not allocate separate copies of the global candidate data. For zero-byte
projections, only IDs are gathered and `project` is not called. In serial,
the pool uses local vectors and does not allocate MPI windows.

By default, `reuse_memory=true` keeps the shared candidate memory between
`apply!` calls. The candidate data are rebuilt each time, but capacity is
retained and grows only as needed. This avoids allocating and freeing
shared memory on every call, at the cost of keeping that memory reserved
until the simulation ends. Leave reuse enabled unless you need to reclaim
that memory between calls; in that case, set `reuse_memory=false` when
registering the neighborhood. The option has no effect in serial runs.

## Query a sample

List the registered name in the `neighborhoods` argument to `apply!` and
query with the caller's ID from the transition function. Queries and
iteration do not communicate via MPI. The iterator is only valid until
the transition function returns. If you need the results later, call
`collect` before returning.

Without caching, use the iterator once. Random draws occur as you
iterate, so stopping early draws fewer neighbors. With a fixed seed,
the results depend on the order in which the iterators are advanced.

With `cache=true`, the first query for a caller draws a complete sample.
The ID, projection, and pair queries for that caller share it until
`apply!` ends. With a fixed seed, the results depend on the order of
those first queries.

Without caching, separate calls to [`random_neighborids`](@ref) and
[`random_neighborstates`](@ref) draw separate samples. Use
[`random_neighbors`](@ref) to get matching IDs and projections from
the same draw.

## Inspect the last draw in the REPL

Call [`keep_random_cache(true)`](@ref keep_random_cache) before `apply!`.
This enables caching even for neighborhoods registered with `cache=false`.
`show_agent(sim, id)` shows the last drawn IDs for that agent on the current
rank. Only agents that queried the neighborhood have a sample. The cache
is replaced the next time that neighborhood is prepared, and enabling this
option keeps the sampled vectors in memory in the meantime.

```@docs
RandomNeighborhood
register_random_neighborhood!
random_neighborids
random_neighborstates
random_neighbors
```
