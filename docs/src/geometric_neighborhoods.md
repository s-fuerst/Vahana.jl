```@meta
CurrentModule = Vahana
```

# Geometric Neighborhoods

Geometric neighborhoods find agents within a radius without creating graph
edges. Unlike a [raster](raster.md), the geometric space does not add agents
to the model. Positions come from existing agent states.

## Define and register a neighborhood

```@docs
GeometricNeighborhood
register_geom_neighborhood!
```

Register the agent types first, then register the neighborhood under a unique
symbol before calling [`create_model`](@ref). The second form constructs the
neighborhood for you, passing all keywords except `backend` to
`GeometricNeighborhood`. Omit `types` to use either form in a pipeline:

```julia
types |> register_geom_neighborhood!(name, definition; backend)
types |> register_geom_neighborhood!(
    name, space, query_types, neighbor_types; backend, kwargs...,
)
```

- `position_func(state)` returns the position of a querying or neighboring
  agent. It defaults to `state -> state.pos`. Pass `position_func=...` when
  coordinates are stored elsewhere or need to be computed.
- `query_types` and `neighbor_types` each accept a single agent type or a
  vector of agent types. An agent type with the `:Independent` hint cannot appear
  in both.
- `radius` is inclusive: agents at exactly that distance are included.
  The querying agent itself is excluded.
- `neighbor_filter(state)` optionally selects eligible neighbors before
  `project(state)` computes the value returned for each one. With the default
  `project=identity`, that value is the whole neighbor state. The projection
  must have a common concrete `isbits` type. Supply `project_type` if it
  cannot be inferred.
- `weight` is a relative partitioning weight; it does not change results.

## Query during a transition

Pass a symbol or a vector of symbols as `neighborhoods` to [`apply!`](@ref).
All MPI ranks must select the same neighborhoods in the same order.

The neighbor snapshot is prepared before the transition functions run.
Queries and iteration do not communicate via MPI. The iterator is only
valid until the transition function returns. If you need the results
later, call `collect` before returning. Result order is unspecified.

| Query | Result element |
|:--|:--|
| `geom_neighborids(sim, id, name)` | Neighbor ID |
| `geom_neighborstates(sim, id, name)` | Projected neighbor state |
| `geom_neighbors(sim, id, name)` | `(neighbor_id, projection)` |

```@docs
geom_neighborids
geom_neighborstates
geom_neighbors
```

### Example

Here, `Walker` is an already registered agent type with a homogeneous
two-coordinate floating-point `pos` field. Register the neighborhood
before creating the model:

```julia
space = ContinuousSpace(((0.0, 100.0), (0.0, 100.0)); periodic=true)
register_geom_neighborhood!(
    types, :nearby, space, Walker, Walker; radius=2.0, project=w -> w.pos,
)
```

After initializing `sim`, the transition can visit nearby walkers without
collecting the results into a vector:

```julia
apply!(sim, Walker, Walker, []; neighborhoods=:nearby) do _, id, sim
    for (neighbor_id, position) in geom_neighbors(sim, id, :nearby)
        # Use the neighbor's ID and position here.
    end
    nothing
end
```

## Spaces and distance

```@docs
GridSpace
ContinuousSpace
```

Both are `GeometricSpace` types. Specify one `(lower, upper)` pair per axis.
`periodic` can be a single Boolean or one Boolean per axis. `GridSpace`
uses signed integer coordinates and includes both bounds. `ContinuousSpace`
uses floating-point coordinates; its upper bound is excluded on periodic axes
and included on nonperiodic axes. Metrics are specified by the symbols
`:euclidean`, `:manhattan`, or `:chebyshev`. `:manhatten` is an alias
for `:manhattan`. The three-argument positional constructors also require
a metric symbol.

The metric belongs to the space: both `geom_distance` and geometric
neighborhood searches use it. Neighborhoods that share a space therefore
also share its metric. To use different metrics for neighborhoods over
the same bounds, create separate spaces with the desired metrics.

| Helper | Purpose |
|:--|:--|
| `geom_isvalidposition(space, pos)` | Check whether a position lies within the space. |
| `geom_wrap(space, pos, clamp_nonperiodic=false)` | Wrap periodic axes; clamp nonperiodic axes if requested, otherwise reject out-of-bounds positions. |
| `geom_move(space, pos, move_vector)` | Move along a vector, wrapping periodic axes and stopping at nonperiodic boundaries. |
| `geom_displacement(space, from, to)` | Compute the displacement, using the shortest displacement along each periodic axis. |
| `geom_distance(space, a, b)` | Measure the displacement with the space's metric. |

```@docs
geom_isvalidposition
geom_wrap
geom_move
geom_displacement
geom_distance
```

## Cell-list backend

On one MPI rank, the default is `SingleRankCellList()`, which builds the
index in local arrays without MPI windows or record exchange. On multiple
ranks, the default is `NodeSharedCellList()`, which shares its index and
neighbor records among ranks on the same node. Both support all three
metrics and both space types.
Use a positive radius in continuous space; grid neighborhoods may use
radius zero to find other agents at the same position.

To scale the target cell width, set `cell_size_factor` on the backend:

```julia
types |> register_geom_neighborhood!(
    :nearby, space, QueryAgent, NeighborAgent;
    radius=1.0, backend=NodeSharedCellList(cell_size_factor=0.5),
)
```

The factor defaults to `1`. The target width is `radius * cell_size_factor`,
or `cell_size_factor` for a zero-radius grid neighborhood. To migrate a
previous absolute `cell_size`, divide it by the radius (or by `1` for a
zero-radius grid neighborhood). For continuous spaces the backend can
enlarge the cells to avoid extra stencil offsets. Set
`adjust_cell_size=false` on the backend to disable this adjustment.

When migrating from the removed replicated KD-tree backend, omit the
`backend` keyword to use the default cell list.

Both backends accept the same layout and cell-size options. On one rank,
you can explicitly select `NodeSharedCellList` instead. Registration rejects
`SingleRankCellList` on more than one MPI rank.

```@docs
NodeSharedCellList
SingleRankCellList
```
