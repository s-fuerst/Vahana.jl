export Euclidean, Manhattan, Chebyshev
export GeometricSpace, GridSpace, ContinuousSpace
export geom_isvalidposition, geom_wrap, geom_move, geom_displacement, geom_distance

using StaticArrays: SVector

abstract type GeometricMetric end

struct Euclidean <: GeometricMetric end
struct Manhattan <: GeometricMetric end
struct Chebyshev <: GeometricMetric end

function _geom_metric(metric)
    if metric === :euclidean
        Euclidean()
    elseif metric === :manhattan || metric === :manhatten
        Manhattan()
    elseif metric === :chebyshev
        Chebyshev()
    else
        throw(ArgumentError(
            "Metric must be :euclidean, :manhattan, :manhatten, " *
            "or :chebyshev.",
        ))
    end
end

const SupportedGridCoordinate = Union{Int8,Int16,Int32,Int64}
const SupportedContinuousCoordinate = Union{Float16,Float32,Float64}
const SupportedBound = Union{
    SupportedGridCoordinate,
    SupportedContinuousCoordinate,
}

abstract type GeometricSpace end

"""
    GridSpace(bounds; periodic=false, metric=:chebyshev)

Create a discrete geometric space.

`bounds` is a tuple or vector containing one `(lower, upper)` tuple per
axis, for example `((0, 100), (0, 50))`. Bounds use signed integer
coordinates and are inclusive.

`periodic` may be a Boolean applied to every axis or a Boolean per axis.

`metric` must be `:chebyshev`, `:euclidean`, or `:manhattan`. The legacy
spelling `:manhatten` is also accepted.

Grid geometric functions accept positions as tuples, vectors, or
`CartesianIndex` values. Movement vectors may also be `CartesianIndex`
values. Position and displacement results are static vectors.
"""
struct GridSpace{N,B,M<:GeometricMetric} <: GeometricSpace
    bounds::NTuple{N,Tuple{B,B}}
    periodic::NTuple{N,Bool}
    metric::M

    function GridSpace(
        bounds::NTuple{N,Tuple{B,B}},
        periodic::NTuple{N,Bool},
        metric,
    ) where {N,B}
        metric_value = _geom_metric(metric)
        _validate_geom_space(bounds, metric_value, true)
        _validate_grid_periods(bounds, periodic)
        new{N,B,typeof(metric_value)}(bounds, periodic, metric_value)
    end
end

function GridSpace(
    bounds;
    periodic=false,
    metric=:chebyshev,
)
    bounds_normalized = _geom_bounds(bounds)
    periodic_normalized = _geom_periodic(periodic, length(bounds_normalized))

    GridSpace(bounds_normalized, periodic_normalized, metric)
end

"""
    ContinuousSpace(bounds; periodic=false, metric=:euclidean)

Create a continuous geometric space.

`bounds` is a tuple or vector containing one `(lower, upper)` tuple per
axis, for example `((0.0, 100.0), (0.0, 50.0))`. Bounds may use signed
integers or floating-point values. The upper bound is excluded on
periodic axes and included on nonperiodic axes.

`periodic` may be a Boolean applied to every axis or a Boolean per axis.

`metric` must be `:euclidean`, `:manhattan`, or `:chebyshev`. The legacy
spelling `:manhatten` is also accepted.
"""
struct ContinuousSpace{N,B,M<:GeometricMetric} <: GeometricSpace
    bounds::NTuple{N,Tuple{B,B}}
    periodic::NTuple{N,Bool}
    metric::M

    function ContinuousSpace(
        bounds::NTuple{N,Tuple{B,B}},
        periodic::NTuple{N,Bool},
        metric,
    ) where {N,B}
        metric_value = _geom_metric(metric)
        _validate_geom_space(bounds, metric_value, false)
        _validate_continuous_periods(bounds, periodic)
        new{N,B,typeof(metric_value)}(bounds, periodic, metric_value)
    end
end

function ContinuousSpace(
    bounds;
    periodic=false,
    metric=:euclidean,
)
    bounds_normalized = _geom_bounds(bounds)
    periodic_normalized = _geom_periodic(periodic, length(bounds_normalized))

    ContinuousSpace(bounds_normalized, periodic_normalized, metric)
end

function _geom_bounds(bounds)
    if !(bounds isa Union{Tuple,AbstractVector})
        throw(ArgumentError(
            "Bounds must be a tuple or vector of pairs."
        ))
    end

    if isempty(bounds)
        throw(ArgumentError(
            "A geometric space needs at least one dimension."
        ))
    end

    for (axis, pair) in enumerate(bounds)
        if !(pair isa Tuple)
            throw(ArgumentError(
                "Bounds on axis $axis must be a tuple (lower, upper)."
            ))
        end

        if length(pair) != 2
            throw(ArgumentError(
                "Bounds on axis $axis must contain exactly two values."
            ))
        end

        for value in pair
            if !(value isa SupportedBound)
                throw(ArgumentError(
                    "Unsupported bound type on axis $axis: $(typeof(value))."
                ))
            end
        end
    end

    bound_type = promote_type(
        (typeof(value) for pair in bounds for value in pair)...
    )

    bounds_normalized = Tuple(map(bounds) do pair
        map(pair) do value
            value_normalized = convert(bound_type, value)

            if !isequal(value_normalized, value)
                throw(ArgumentError(
                    "Converting bounds to $bound_type would lose precision."
                ))
            end

            value_normalized
        end
    end)

    bounds_normalized
end

function _geom_periodic(periodic, dimensions::Int)
    if periodic isa Bool
        periodic_normalized = ntuple(_ -> periodic, dimensions)
    elseif periodic isa Tuple
        if length(periodic) != dimensions
            throw(ArgumentError(
                "Periodicity must contain $dimensions values."
            ))
        end

        if !all(value -> value isa Bool, periodic)
            throw(ArgumentError(
                "Periodicity values must be Bool."
            ))
        end

        periodic_normalized = periodic
    else
        throw(ArgumentError(
            "Periodicity must be a Bool or a tuple of Bool values."
        ))
    end

    periodic_normalized
end

_geom_coordinates(pos) = pos
_geom_coordinates(pos::CartesianIndex) = Tuple(pos)

"""
    geom_wrap(space, pos, clamp_nonperiodic=false)

Wrap the coordinates of `pos` on periodic axes of `space`.

On nonperiodic axes, an out-of-bounds coordinate raises an `ArgumentError`
unless `clamp_nonperiodic` is `true`, in which case it is clamped to the
nearest bound.

Returns the resulting position as a static vector.
"""
function geom_wrap(space::GridSpace{N,B}, pos, clamp_nonperiodic::Bool=false) where {N,B}
    pos = _geom_coordinates(pos)
    T = eltype(pos)

    @mayassert length(pos) == N
    @mayassert T <: Union{SupportedGridCoordinate,Int128}

    R = promote_type(T, B)

    coordinates = ntuple(N) do axis
        lo = R(space.bounds[axis][1])
        hi = R(space.bounds[axis][2])
        coordinate = R(pos[axis])

        if space.periodic[axis]
            period = hi - lo + one(R)
            offset = mod(coordinate, period) - mod(lo, period)

            if offset < zero(R)
                offset += period
            end

            T(lo + offset)
        elseif clamp_nonperiodic
            T(clamp(coordinate, lo, hi))
        else
            if !(lo <= coordinate <= hi)
                throw(ArgumentError(
                    "Position exceeds nonperiodic bounds on axis $axis."
                ))
            end

            T(coordinate)
        end
    end

    SVector{N,T}(coordinates)
end

function _geom_continuous_bounds_fit(space, ::Type{T}) where {T}
    all(space.bounds) do (lo, hi)
        isequal(T(lo), lo) && isequal(T(hi), hi)
    end
end

@inline function _geom_wrap_continuous_axis(
    space, axis, value, ::Type{T}, clamp_nonperiodic::Bool,
) where {T}
    lo, hi = space.bounds[axis]
    lo = Float64(lo)
    hi = Float64(hi)
    coordinate = Float64(value)

    periodic = space.periodic[axis]
    if T === Float64 && periodic && lo < coordinate < hi
        coordinate
    elseif periodic
        period = hi - lo
        offset = mod(coordinate, period) - mod(lo, period)

        if offset < 0
            offset += period
        end

        wrapped = T(lo + offset)

        # Conversion to T can round up to the excluded upper bound.
        # Use the periodically equivalent lower bound in that case.
        if wrapped >= hi
            T(lo)
        else
            wrapped
        end
    elseif clamp_nonperiodic
        T(clamp(coordinate, lo, hi))
    else
        if !(lo <= coordinate <= hi)
            throw(ArgumentError(
                "Position exceeds nonperiodic bounds on axis $axis."
            ))
        end

        value
    end
end

function geom_wrap(
    space::ContinuousSpace{N}, pos, clamp_nonperiodic::Bool=false,
) where {N}
    T = eltype(pos)

    @mayassert length(pos) == N
    @mayassert T <: SupportedContinuousCoordinate
    @mayassert _geom_continuous_bounds_fit(space, T)

    coordinates = ntuple(N) do axis
        _geom_wrap_continuous_axis(
            space, axis, pos[axis], T, clamp_nonperiodic,
        )
    end

    SVector{N,T}(coordinates)
end

"""
    geom_move(space, pos, move_vector)

Move from the valid position `pos` along `move_vector`.

On periodic axes, the resulting position wraps around. If the movement
would cross a nonperiodic boundary, the entire movement is shortened to
stop at the first such boundary. Grid coordinates are rounded to the
nearest integer.

Returns the resulting position as a static vector.
"""
function geom_move(space::GridSpace{N,B}, pos, move_vector) where {N,B}
    pos = _geom_coordinates(pos)
    move_vector = _geom_coordinates(move_vector)
    T = eltype(pos)
    R = widen(B)

    @mayassert T <: SupportedGridCoordinate
    @mayassert geom_isvalidposition(space, pos)
    @mayassert length(move_vector) == N

    t = 1.0

    for axis in 1:N
        if !space.periodic[axis]
            lo, hi = space.bounds[axis]
            coordinate = Float64(pos[axis])
            movement = Float64(move_vector[axis])

            if movement > 0
                t = min(t, (Float64(hi) - coordinate) / movement)
            elseif movement < 0
                t = min(t, (Float64(lo) - coordinate) / movement)
            end
        end
    end

    travel_fraction = t

    target = SVector{N,R}(ntuple(N) do axis
        target_coordinate = muladd(
            travel_fraction,
            Float64(move_vector[axis]),
            Float64(pos[axis]),
        )
        rounded = round(target_coordinate, RoundNearest)

        if rounded != target_coordinate
            @warn "Grid movement requires rounding." maxlog=1
        end

        R(rounded)
    end)

    SVector{N,T}(geom_wrap(space, target, true))
end

function geom_move(space::ContinuousSpace{N}, pos, move_vector) where {N}
    T = eltype(pos)

    @mayassert geom_isvalidposition(space, pos)
    @mayassert length(move_vector) == N

    t = 1.0

    for axis in 1:N
        if !space.periodic[axis]
            lo, hi = space.bounds[axis]
            coordinate = Float64(pos[axis])
            movement = Float64(move_vector[axis])

            if movement > 0
                t = min(t, (Float64(hi) - coordinate) / movement)
            elseif movement < 0
                t = min(t, (Float64(lo) - coordinate) / movement)
            end
        end
    end

    travel_fraction = t

    @mayassert _geom_continuous_bounds_fit(space, Float64)

    normalized = ntuple(Val(N)) do axis
        coordinate = muladd(
            travel_fraction,
            Float64(move_vector[axis]),
            Float64(pos[axis]),
        )
        _geom_wrap_continuous_axis(
            space, axis, coordinate, Float64, true,
        )
    end

    result = SVector{N,T}(normalized)

    @mayassert geom_isvalidposition(space, result) (
        "Movement result is invalid after conversion to $T. " *
        "Use a higher-precision position coordinate type, " *
        "for example Float64 instead of Float32."
    )

    result
end

"""
    geom_displacement(space, from, to)

Return the displacement vector from `from` to `to` in `space`.

On periodic axes, use the shortest displacement along each axis. The result
is a static vector.
"""
function geom_displacement(space::GridSpace{N,B}, from, to) where {N,B}
    from = _geom_coordinates(from)
    to = _geom_coordinates(to)
    @mayassert length(from) == N && length(to) == N
    @mayassert eltype(from) <: SupportedGridCoordinate
    @mayassert eltype(to) <: SupportedGridCoordinate

    R = widen(promote_type(eltype(from), eltype(to), B))

    coordinates = ntuple(N) do axis
        delta = R(to[axis]) - R(from[axis])

        if space.periodic[axis]
            lo, hi = space.bounds[axis]
            period = R(hi) - R(lo) + one(R)
            reduced = rem(delta, period)
            half_period = period ÷ 2

            if reduced > half_period
                reduced - period
            elseif reduced < -half_period
                reduced + period
            else
                reduced
            end
        else
            delta
        end
    end

    SVector{N,R}(coordinates)
end

@inline function geom_displacement(
    space::ContinuousSpace{N}, from, to,
) where {N}
    @mayassert length(from) == N && length(to) == N
    @mayassert eltype(from) <: SupportedContinuousCoordinate
    @mayassert eltype(to) <: SupportedContinuousCoordinate

    coordinates = ntuple(N) do axis
        delta = Float64(to[axis]) - Float64(from[axis])

        if space.periodic[axis]
            lo, hi = space.bounds[axis]
            period = Float64(hi) - Float64(lo)
            reduced = abs(delta) < period ? delta : rem(delta, period)
            half_period = period / 2

            if reduced > half_period
                reduced - period
            elseif reduced < -half_period
                reduced + period
            else
                reduced
            end
        else
            delta
        end
    end

    SVector{N,Float64}(coordinates)
end

"""
    geom_distance(space, a, b)

Return the distance between positions `a` and `b`, using the metric of
`space` and the shortest displacement along periodic axes.
"""
function geom_distance(space::GeometricSpace, a, b)
    _geom_distance(space.metric, geom_displacement(space, a, b))
end

function _geom_distance(::Euclidean, delta)
    sqrt(sum(abs2, Float64.(delta)))
end

function _geom_distance(::Manhattan, delta)
    sum(abs, delta)
end

function _geom_distance(::Manhattan, delta::SVector{N,T}) where {N,T<:Integer}
    distance = zero(T)

    for component in delta
        magnitude = abs(component)

        @mayassert distance <= typemax(T) - magnitude (
            "Manhattan distance exceeds the integer result type $T."
        )

        distance += magnitude
    end

    distance
end

function _geom_distance(::Chebyshev, delta)
    maximum(abs, delta)
end

"""
    geom_isvalidposition(space, pos)

Check whether `pos` is a valid position in `space`.

A position must have one coordinate per axis and lie within the bounds.
For periodic axes of a continuous space, the upper bound is excluded.
"""
function geom_isvalidposition(space::GridSpace{N}, pos) where {N}
    pos = _geom_coordinates(pos)
    @mayassert length(pos) == N
    @mayassert all(value -> value isa SupportedGridCoordinate, pos)

    valid = true

    @inbounds for axis in 1:N
        lo, hi = space.bounds[axis]
        coordinate = pos[axis]

        valid &= lo <= coordinate <= hi
    end

    valid
end

function geom_isvalidposition(space::ContinuousSpace{N}, pos) where {N}
    @mayassert length(pos) == N
    @mayassert all(value -> value isa SupportedContinuousCoordinate, pos)

    valid = true

    @inbounds for axis in 1:N
        lo, hi = space.bounds[axis]
        coordinate = pos[axis]

        if space.periodic[axis]
            inside = lo <= coordinate < hi
        else
            inside = lo <= coordinate <= hi
        end

        valid &= inside
    end

    valid
end

function _validate_geom_space(bounds, metric, grid::Bool)
    if isempty(bounds)
        throw(ArgumentError(
            "A geometric space needs at least one dimension."
        ))
    end

    if !(metric isa Union{Euclidean,Manhattan,Chebyshev})
        throw(ArgumentError(
            "Supported metrics are Euclidean, Manhattan and Chebyshev."
        ))
    end

    for (axis, (lo, hi)) in enumerate(bounds)
        if grid
            if !(lo isa SupportedGridCoordinate &&
                 hi isa SupportedGridCoordinate)
                throw(ArgumentError(
                    "Grid bounds on axis $axis must use supported signed integers."
                ))
            end
        else
            if !(lo isa SupportedBound && hi isa SupportedBound)
                throw(ArgumentError(
                    "Continuous bounds on axis $axis must use supported real types."
                ))
            end
        end

        if !(isfinite(lo) && isfinite(hi))
            throw(ArgumentError(
                "Bounds on axis $axis must be finite."
            ))
        end

        if grid
            if lo > hi
                throw(ArgumentError(
                    "Grid bounds on axis $axis require lower <= upper."
                ))
            end
        else
            if lo >= hi
                throw(ArgumentError(
                    "Continuous bounds on axis $axis require lower < upper."
                ))
            end
        end
    end

    nothing
end

function _validate_grid_periods(
    bounds::NTuple{N,Tuple{B,B}},
    periodic::NTuple{N,Bool},
) where {N,B}
    R = widen(B)

    for axis in 1:N
        if periodic[axis]
            lo, hi = bounds[axis]
            period = R(hi) - R(lo) + one(R)

            if period > typemax(B)
                throw(ArgumentError(
                    "Grid period on axis $axis is not representable as $B."
                ))
            end
        end
    end

    nothing
end

function _validate_continuous_periods(bounds, periodic)
    for axis in eachindex(bounds)
        if periodic[axis]
            lo, hi = bounds[axis]
            period = Float64(hi) - Float64(lo)

            if !(isfinite(period) && period > 0)
                throw(ArgumentError(
                    "Continuous period on axis $axis must be " *
                    "positive and finite in Float64."
                ))
            end
        end
    end

    nothing
end
