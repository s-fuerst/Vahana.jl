# Graph neighborhood iterator migration for Vahana 3.0

## Release decision

Vahana 2.0 introduces iterator-only geometric and random neighborhood queries
without changing the public explicit-graph neighborhood contracts from 1.x.
The explicit-graph migration is deferred to 3.0 and should be coordinated with
the other breaking changes planned for that release. This is a design note,
not an implementation or a commitment to remove all graph storage APIs.

## Findings in the current implementation

- The generated graph methods in `src/EdgeMethods.jl` do not merely offer an
  eager and a lazy spelling. Depending on edge hints and whether an adjacency
  container exists, the current methods can return `nothing`, a scalar, a
  new vector, a generator, or the backing adjacency container. In particular,
  stateless neighbor IDs can already be returned without making a copy.
- `neighborids_iter`, `neighborstates_iter`, and `edgestates_iter` currently
  reject `:SingleEdge` in their respective generated methods. Replacing
  non-iterator calls with their existing iterator counterparts is therefore
  not a valid general migration.
- `neighborstates_flexible_iter` in `src/Edge.jl` calls `neighborids`, not
  `neighborids_iter`. For stateful multi-edge adjacency, it can materialize
  an ID vector before iterating states. Flexible state access also remains
  dynamically typed when the source agent type is not known.
- An empty adjacency container and a missing container are not always
  represented identically today. Callers use `nothing` checks and the
  `checked` helper in `src/Helpers.jl`; these are observable API contracts.
- There are real random-access callers: `docs/examples/tutorial1.jl` and
  `test/mpi/test_edgetypes.jl` use `rand` on neighbor results, and
  `test/edges.jl` indexes results. `src/optional/GraphMakieSupport.jl` uses
  container operations on edge results. Iterator-only migration needs to
  update these callers explicitly.

## Recommended 3.0 contract

1. Use one canonical iterable result for each supported local adjacency
   query. With concrete simulation, edge and agent types, aim for a concrete
   iterator type that covers zero, one and many results. Empty should mean an
   empty iterator, and `:SingleEdge` should yield zero or one element without
   a temporary vector. Preserve the existing meaning of edge multiplicity.
2. Distinguish an empty result from unavailable data. An ID query for
   `:IgnoreFrom` and an edge-state query for `:Stateless` must not silently
   return empty results. Keep typed and flexible agent-state queries
   distinct. Audit `:SingleType` and supported hint combinations separately.
3. Document the lifetime and ownership of the result. A lazy traversal can
   read from the current graph read phase, and agent-state lookup can happen
   on consumption. Preserve read permissions and the read/write separation of
   `apply!`. Do not add collective communication to `iterate`. A caller that
   needs a stored snapshot should collect during the valid read phase.
4. Keep direct existence and cardinality queries such as `has_edge` and
   `num_edges` where supported. Do not promise indexing or constant-time
   `length` for every iterator. If direct storage access is still needed,
   give it an explicit contract rather than exposing it incidentally through
   a neighborhood query.
5. Keep local adjacency separate from global edge traversal, the Graphs.jl
   adapter, serialization, and graph export. In particular, do not change
   `edges_iterator` in `src/EdgeIterator.jl` just to align local API names.
   Those features may legitimately need materialized results.

## Migration and validation

- Inventory callers that expect scalars, `nothing`, aliasing, indexing,
  sorting, filtering, random selection, or values that outlive a read phase.
  Migrate ordinary traversal directly; materialize explicitly where needed.
- If efficient random selection from explicit adjacency is a demonstrated
  need, specify its distribution and empty behavior before adding an API.
  Uniform sampling over edges is not uniform sampling over distinct neighbors
  in the presence of parallel edges.
- Test supported and unsupported hint combinations, typed empty results,
  `:SingleEdge`, parallel edges, heterogeneous source types, remote agent
  states, and read-phase permissions. Cover serial and MPI runs. Check
  inference and steady-state allocations for stateless and stateful adjacency
  instead of assuming that every iterator is faster than a stored vector.
- Publish the 3.0 migration guide with the API change. Do not deprecate or
  alter the published graph API as part of the 2.0 neighborhood work.
