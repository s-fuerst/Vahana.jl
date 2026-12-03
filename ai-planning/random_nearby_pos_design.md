# Random nearby positions in geometric spaces

## Proposed API

```julia
random_nearby_pos([rng], space, current_pos, radius;
                  exclude_origin=false, clamp_nonperiodic=false)
```

The first argument is a geometric space, not a neighborhood definition.
The name distinguishes a local draw from the existing raster `random_pos`
API. The function returns an `SVector` and does not move an agent. The RNG
is optional; omitting it uses Julia's default RNG.

## Sampling semantics

- Use the space's Chebyshev, Manhattan, or Euclidean metric. By default,
  draw uniformly over eligible lattice points in `GridSpace` and uniformly
  by volume in `ContinuousSpace`, subject to floating-point rounding.
- The radius must be finite and nonnegative. On each periodic axis it
  must be strictly less than half the period, so wrapping does not map
  distinct eligible offsets to the same target. The period is
  `upper - lower + 1` for grids and `upper - lower` for continuous spaces.
  Nonperiodic axes do not enter this radius constraint.
- Include the start by default; a zero radius leaves it unchanged.
  `exclude_origin=true` is supported only on grids and excludes the final
  position, even after clamping. If no other grid point is reachable,
  or if the option is used in a continuous space, throw `ArgumentError`.
- By default, nonperiodic boundaries truncate the sampling region.
  With `clamp_nonperiodic=true`, sample from the full metric ball first
  and clamp on nonperiodic axes. Periodic axes still wrap. Clamping does
  not preserve uniformity over target positions: several offsets can map
  to one boundary position.

## Implementation in the proposed patch

**Grid.** Cache eligible offsets by metric, dimensionality, and effective
radius. The cache is thread-safe, shared by compatible spaces within a
process, and bounded to 16 lists. Only enclosing boxes with at most 4,096
candidate offsets can enter the cache. Use a box draw with a metric check
for larger regions or when a boundary-truncated box is cheaper. Chebyshev
needs no metric rejection in this path. Manhattan and Euclidean use exact
integer budgets to avoid rounding errors in metric membership and overflow
when accumulating large distances.

**Continuous.** Draw Chebyshev coordinates independently from the relevant
intervals. For Euclidean, normalize independent Gaussian components and
scale the direction by `radius * u^(1/N)` for uniform `u` and dimension
`N`; this samples the ball volume, not just its surface. For Manhattan,
normalize independent exponential draws, including an extra draw for the
unused distance budget, then assign independent signs. When nonperiodic
boundaries clip the Euclidean or Manhattan ball, use the smaller of the
ball and its clipped bounding box as the proposal, then reject points
outside the intersection. Continuous results use `Float64` coordinates.

## Comparison with Agents.jl

Agents.jl's [`random_nearby_position` for grids][agents-grid] also caches
metric-filtered offsets. It excludes the origin by default and uses
unique periodic representatives, so it does not need the half-period
restriction used here. Its continuous [`randomwalk!`][agents-walk] draws
an isotropic direction, moves by a fixed distance, and clamps on
nonperiodic axes. That is a surface draw before boundary handling, not
uniform sampling inside the ball. We adopt offset caching and offer
clamping as an option without changing the default uniform target draw.

## Status

The complete implementation and tests are in
[`random_nearby_pos.patch`](random_nearby_pos.patch). The patch is not
applied to the repository. In a temporary copy, 541 geometric-space
checks passed, plus a separate four-thread cache check. The stored patch
also passed `git apply --check`. Applying it awaits explicit approval.

[agents-grid]: https://github.com/JuliaDynamics/Agents.jl/blob/main/src/spaces/grid_general.jl
[agents-walk]: https://github.com/JuliaDynamics/Agents.jl/blob/main/src/spaces/walk.jl
