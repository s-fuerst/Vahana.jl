"""
Prepared geometry for an inclusive integer grid. `site_counts` counts valid
positions per axis; `cell_counts` counts search cells. Geometry depends on
the target cell size, not on the search radius.
"""
struct GridCellGeometry{N}
    # Inclusive lower coordinate bound on each axis.
    lower::NTuple{N,Int64}
    # Number of valid integer positions on each axis, including both bounds.
    site_counts::NTuple{N,Int64}
    # Number of search cells on each axis.
    cell_counts::NTuple{N,Int64}
    # Largest zero-based linear cell ID, with the first axis varying fastest.
    max_cell_id::UInt64
end

function GridCellGeometry(space::GridSpace{N}, cell_size::Float64) where {N}
    if !(isfinite(cell_size) && cell_size > 0)
        throw(ArgumentError("Cell size must be finite and positive."))
    end

    # At most 2^31 sites per axis and no more cells than sites.
    # The largest offset times the cell count is therefore below 2^62.
    bound_limit = Int64(1) << 30
    lower = ntuple(axis -> Int64(space.bounds[axis][1]), Val(N))
    site_counts = ntuple(Val(N)) do axis
        lo = lower[axis]
        hi = Int64(space.bounds[axis][2])
        if lo < -bound_limit || hi >= bound_limit
            throw(ArgumentError(
                "Grid bounds on axis $axis must be in [-2^30, 2^30).",
            ))
        end
        hi - lo + 1
    end

    cell_counts = if cell_size <= 1
        site_counts
    else
        map(site_counts) do site_count
            max(Int64(1), Int64(div(Float64(site_count), cell_size)))
        end
    end

    GridCellGeometry(lower, site_counts, cell_counts, _max_cell_id(cell_counts))
end

"""
Return the largest zero-based `UInt64` cell ID, with the first axis varying
fastest. At most `2^64 - 1` cells are supported so that the exclusive upper
bound also fits in `UInt64`.
"""
function _max_cell_id(cell_counts::NTuple{N,Int64}) where {N}
    max_supported_id = typemax(UInt64) - UInt64(1)
    max_cell_id = UInt64(0)
    for count in reverse(cell_counts)
        radix = UInt64(count)
        digit = radix - UInt64(1)
        if max_cell_id > (max_supported_id - digit) ÷ radix
            throw(ArgumentError(
                "The grid has more than 2^64 - 1 cells; increase cell_size.",
            ))
        end
        max_cell_id = max_cell_id * radix + digit
    end

    max_cell_id
end

"""
Map an in-bounds integer position to a zero-based linear cell ID, with
the first axis varying fastest.
"""
function _grid_cell_key(
    geometry::GridCellGeometry{N},
    position::SVector{N,T},
) where {N,T<:SupportedGridCoordinate}
    cell_id = UInt64(0)
    for axis in N:-1:1
        index = _cell_axis_index(geometry, position, axis)
        cell_id = cell_id * UInt64(geometry.cell_counts[axis]) + UInt64(index)
    end
    cell_id
end

function _grid_cell_key(
    geometry::GridCellGeometry{N},
    position::NTuple{N,T},
) where {N,T<:SupportedGridCoordinate}
    _grid_cell_key(geometry, SVector{N,T}(position))
end


"""
Prepared geometry for a continuous space. `widths` holds the effective cell
widths after dividing each axis into equal cells. `cell_counts` and
`max_cell_id` use the same linear indexing convention as `GridCellGeometry`.
"""
struct ContinuousCellGeometry{N}
    # Lower coordinate bound on each axis.
    lower::NTuple{N,Float64}
    # Upper coordinate bound on each axis.
    upper::NTuple{N,Float64}
    # Effective cell width on each axis after subdivision.
    widths::NTuple{N,Float64}
    # Number of search cells on each axis.
    cell_counts::NTuple{N,Int64}
    # Whether each axis wraps from the upper bound to the lower bound.
    periodic::NTuple{N,Bool}
    # Largest zero-based linear cell ID, with the first axis varying fastest.
    max_cell_id::UInt64
end

function ContinuousCellGeometry(
    space::ContinuousSpace{N}, cell_size::Float64,
) where {N}
    if !(isfinite(cell_size) && cell_size > 0)
        throw(ArgumentError("Cell size must be finite and positive."))
    end

    lower = ntuple(axis -> Float64(space.bounds[axis][1]), Val(N))
    upper = ntuple(axis -> Float64(space.bounds[axis][2]), Val(N))
    extents = ntuple(Val(N)) do axis
        lo, hi = space.bounds[axis]
        extent = upper[axis] - lower[axis]
        if !(lower[axis] == lo && upper[axis] == hi &&
             isfinite(extent) && extent > 0)
            throw(ArgumentError(
                "Continuous bounds on axis $axis must be exactly " *
                "representable in Float64 and have a finite positive extent.",
            ))
        end
        extent
    end

    cell_counts = ntuple(Val(N)) do axis
        # Floor the rounded Float64 quotient: for example, 100.0 / 0.2
        # gives 500 cells. The cap keeps the cell count exact in Float64.
        quotient = extents[axis] / cell_size
        if quotient > 2.0^53
            throw(ArgumentError(
                "Continuous axis $axis would have more than 2^53 cells; " *
                "increase cell_size.",
            ))
        end
        max(Int64(1), floor(Int64, quotient))
    end

    widths = map(/, extents, cell_counts)
    ContinuousCellGeometry(
        lower, upper, widths, cell_counts, space.periodic,
        _max_cell_id(cell_counts),
    )
end

"""
    _cell_axis_index(geometry, position, axis)

Return the zero-based cell index along `axis` for an in-bounds position.
For continuous geometry, the upper endpoint maps to the first cell on a
periodic axis and to the last cell otherwise.
"""
@inline function _cell_axis_index(
    geometry::GridCellGeometry, position, axis,
)
    x = Int64(position[axis])
    lo = geometry.lower[axis]
    sites = geometry.site_counts[axis]
    cells = geometry.cell_counts[axis]

    @mayassert lo <= x <= lo + (sites - 1) (
        "Grid position is outside the space."
    )

    ((x - lo) * cells) ÷ sites
end

@inline function _cell_axis_index(
    geometry::ContinuousCellGeometry, position, axis,
)
    x = Float64(position[axis])
    lo = geometry.lower[axis]
    hi = geometry.upper[axis]
    cells = geometry.cell_counts[axis]

    @mayassert lo <= x <= hi "Continuous position is outside the space."

    if x == hi
        geometry.periodic[axis] ? Int64(0) : cells - 1
    else
        min(cells - 1, floor(Int64, (x - lo) / geometry.widths[axis]))
    end
end

"""
Map an in-bounds continuous position to a zero-based linear cell ID, with
the first axis varying fastest. Use the same endpoint convention as
[`_cell_axis_index`](@ref).
"""
function _continuous_cell_key(
    geometry::ContinuousCellGeometry{N},
    position::SVector{N,T},
) where {N,T<:SupportedContinuousCoordinate}
    cell_id = UInt64(0)
    for axis in N:-1:1
        index = _cell_axis_index(geometry, position, axis)
        cell_id = cell_id * UInt64(geometry.cell_counts[axis]) + UInt64(index)
    end
    cell_id
end

function _continuous_cell_key(
    geometry::ContinuousCellGeometry{N},
    position::NTuple{N,T},
) where {N,T<:SupportedContinuousCoordinate}
    _continuous_cell_key(geometry, SVector{N,T}(position))
end

"""
Map an in-bounds position to its zero-based linear cell ID, dispatching on
the layout's geometry type.
"""
_cell_key(geometry::GridCellGeometry, position) = _grid_cell_key(geometry, position)
_cell_key(geometry::ContinuousCellGeometry, position) =
    _continuous_cell_key(geometry, position)
