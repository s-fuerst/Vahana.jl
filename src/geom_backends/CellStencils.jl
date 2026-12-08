"""
Map an axial reach to relative cell offsets. On periodic axes, keep only
one shortest representative per target cell, preferring the positive
half-turn for even cell counts.
"""
function _stencil_axis_range(reach::Int64, cells::Int64, periodic::Bool)
    if periodic
        lo = -min(reach, (cells - 1) ÷ 2)
        hi = min(reach, cells ÷ 2)
        lo:hi
    else
        reach = min(reach, cells - 1)
        -reach:reach
    end
end

"""
    _stencil_key(counts, periodic, origin, offset)

Apply a precomputed stencil offset to the zero-based cell indices in
`origin`. Return the zero-based linear cell ID with the first axis
varying fastest, or `nothing` if the offset leaves a nonperiodic axis.

Stencil offsets have magnitude less than the cell count on each axis,
so a periodic axis needs at most one wrap.
"""
@inline function _stencil_key(
    counts, periodic, origin::NTuple{N,Int64}, offset::NTuple{N,Int64},
) where {N}
    key = UInt64(0)
    valid = true
    for axis in N:-1:1
        count = counts[axis]
        index = origin[axis] + offset[axis]

        if periodic[axis]
            if index < 0
                index += count
            elseif index >= count
                index -= count
            end
        elseif !(0 <= index < count)
            valid = false
            break
        end

        key = key * UInt64(count) + UInt64(index)
    end
    valid ? key : nothing
end

### Grid stencil

"""
    _grid_axis_gap(k, sites, cells)

Return a lower bound, in lattice steps, on the distance along one axis
between buckets separated by offset `k`. The bound is zero for the same
bucket and one for immediate neighbors. For larger offsets, add the
combined width of the intervening buckets, rounded down to account for
buckets that contain different numbers of sites.
"""
@inline function _grid_axis_gap(k, sites, cells)
    k == 0 ? Int64(0) : 1 + ((abs(k) - 1) * sites) ÷ cells
end

"""
    _grid_stencil_ranges(geometry, space, radius)

Return a tuple of integer offset ranges, one per axis, that contains
all candidate buckets relative to the querying agent's bucket. A
movement of at most `steps` lattice steps can cross at most
`cld(steps * cells, sites)` bucket boundaries, regardless of the starting
site within the bucket.

On a periodic axis, keep at most one shortest offset per target bucket.
If the axis has an even number of buckets, keep the positive half-turn
when it is reachable. For example, four buckets with full coverage use
`-1:2` rather than `-2:2`, because `-2` and `2` wrap to the same bucket.
"""
function _grid_stencil_ranges(
    geometry::GridCellGeometry{N}, space, radius,
) where {N}
    ntuple(Val(N)) do axis
        sites = geometry.site_counts[axis]
        cells = geometry.cell_counts[axis]

        # Convert the largest possible lattice displacement to buckets.
        steps = floor(Int64, min(radius, sites - 1))
        reach = cld(steps * cells, sites)

        _stencil_axis_range(reach, cells, space.periodic[axis])
    end
end

"""
    _grid_stencil_offsets(geometry, space, radius)

Return a vector of candidate bucket offsets relative to the querying
agent's bucket. Apply `space.metric` to the lower bounds from
[`_grid_axis_gap`](@ref) and compare with the original radius. A fractional
Euclidean radius can include diagonals, so do not round it down.

The zero offset lets queries find other agents at the same site. Queries
must still check the actual distance to each candidate.
"""
function _grid_stencil_offsets(
    geometry::GridCellGeometry{N}, space, radius,
) where {N}
    ranges = _grid_stencil_ranges(geometry, space, radius)
    offsets = NTuple{N,Int64}[]

    for offset in Iterators.product(ranges...)
        gaps = ntuple(Val(N)) do axis
            _grid_axis_gap(
                offset[axis],
                geometry.site_counts[axis],
                geometry.cell_counts[axis],
            )
        end

        if _geom_distance(space.metric, SVector{N,Int64}(gaps)) <= radius
            push!(offsets, offset)
        end
    end
    offsets
end

### Continuous stencil

function _continuous_component_limit(
    ::Union{Manhattan,Chebyshev}, radius::Float64,
)
    radius
end

"""
Bound the magnitude of an axial component accepted by the Euclidean
distance calculation, including underflow when squaring the component.
"""
function _continuous_component_limit(::Euclidean, radius::Float64)
    # Positive finite Float64 bit patterns have the same ordering as
    # their numeric values. The rounded predicate is monotone.
    lo = UInt64(0)
    hi = reinterpret(UInt64, floatmax(Float64))
    while lo < hi
        mid = lo + ((hi - lo + UInt64(1)) >> 1)
        component = reinterpret(Float64, mid)
        if sqrt(abs2(component)) <= radius
            lo = mid
        else
            hi = mid - UInt64(1)
        end
    end
    reinterpret(Float64, lo)
end

"""
Bound the Float64 errors in cell assignment and displacement on one
axis. Keep the bounds exact for both reach and gap calculations.
"""
function _continuous_axis_bounds(
    geometry::ContinuousCellGeometry, axis::Int,
    cells::Int64=geometry.cell_counts[axis],
)
    lo = geometry.lower[axis]
    hi = geometry.upper[axis]
    extent = hi - lo
    width = cells == geometry.cell_counts[axis] ?
        geometry.widths[axis] : extent / cells

    exact(x) = Rational{BigInt}(x)
    exact_extent = exact(hi) - exact(lo)
    exact_width = exact(width)
    ideal_width = exact_extent / cells
    subtraction_error = exact(eps(extent))

    # Account for rounding of x - lo, the stored width, and the division.
    width_error = abs(exact_extent - cells * exact_width)
    division_error = exact(eps(extent / width))
    cell_error = (subtraction_error + width_error) / exact_width +
        division_error

    # Periodic displacement also uses a rounded period and can perform
    # one more rounded subtraction when taking the shorter route.
    displacement_error = if geometry.periodic[axis]
        3 * subtraction_error
    else
        subtraction_error
    end

    (; extent, ideal_width, cell_error, displacement_error)
end

"""
Bound the axial cell offset between any pair accepted by geom_distance.
"""
function _continuous_axis_reach(
    bounds, cells::Int64, periodic::Bool, component_limit::Float64,
)
    computed_limit = Rational{BigInt}(min(component_limit, bounds.extent))
    distance_limit = computed_limit + bounds.displacement_error

    # Both endpoints contribute cell-coordinate error. Converting their
    # coordinates to integer cell indices can add up to one more cell.
    span = distance_limit / bounds.ideal_width + 2 * bounds.cell_error
    max_offset = periodic ? cells ÷ 2 : cells - 1
    min(max_offset, floor(Int64, min(span, max_offset)) + 1)
end

"""
Reduce the cell count on each axis until its conservative stencil reach
fits the reach implied by the requested cell size.
"""
function _adjust_continuous_cell_geometry(
    geometry::ContinuousCellGeometry{N}, space::ContinuousSpace{N},
    cell_size::Float64, radius::Float64,
) where {N}
    target_reach = max(1.0, ceil(radius / cell_size))
    component_limit = _continuous_component_limit(space.metric, radius)

    counts = ntuple(Val(N)) do axis
        cells = geometry.cell_counts[axis]
        periodic = geometry.periodic[axis]
        while _continuous_axis_reach(
            _continuous_axis_bounds(geometry, axis, cells),
            cells, periodic, component_limit,
        ) > target_reach
            cells -= 1
        end
        cells
    end

    widths = map(
        (lo, hi, cells) -> (hi - lo) / cells,
        geometry.lower, geometry.upper, counts,
    )
    ContinuousCellGeometry(
        geometry.lower, geometry.upper, widths, counts,
        geometry.periodic, _max_cell_id(counts),
    )
end

"""
Return a lower bound on the magnitude of the computed displacement
component between cells separated by the given offset magnitude.
"""
function _continuous_axis_gap(bounds, magnitude::Int64)
    gap_in_cells = max(0, magnitude - 1 - 2 * bounds.cell_error)
    gap = max(
        0, gap_in_cells * bounds.ideal_width - bounds.displacement_error,
    )

    # Both conversions round down, so neither can raise the bound.
    Float64(BigFloat(gap, RoundDown; precision=64), RoundDown)
end

"""
Return candidate offsets within conservative axial ranges. For Manhattan
and Euclidean, prune an offset when its lower-bound displacement exceeds
the radius under the same distance calculation used by queries.
"""
function _continuous_stencil_offsets(
    geometry::ContinuousCellGeometry{N}, space::ContinuousSpace{N},
    radius::Float64,
) where {N}
    metric = space.metric
    component_limit = _continuous_component_limit(metric, radius)
    bounds = ntuple(Val(N)) do axis
        _continuous_axis_bounds(geometry, axis)
    end
    ranges = ntuple(Val(N)) do axis
        cells = geometry.cell_counts[axis]
        periodic = geometry.periodic[axis]
        reach = _continuous_axis_reach(
            bounds[axis], cells, periodic, component_limit,
        )
        _stencil_axis_range(reach, cells, periodic)
    end

    # A gap depends only on the axis and offset magnitude. Compute it
    # once, not for each offset in the Cartesian product.
    gap_tables = if metric isa Chebyshev
        nothing
    else
        map(bounds, ranges) do axis_bounds, range
            limit = max(abs(first(range)), last(range))
            [_continuous_axis_gap(axis_bounds, k) for k in 0:limit]
        end
    end

    offsets = NTuple{N,Int64}[]
    for offset in Iterators.product(ranges...)
        keep = if gap_tables === nothing
            true
        else
            gaps = ntuple(Val(N)) do axis
                gap_tables[axis][abs(offset[axis]) + 1]
            end
            _geom_distance(metric, SVector{N,Float64}(gaps)) <= radius
        end
        if keep
            push!(offsets, offset)
        end
    end
    offsets
end
