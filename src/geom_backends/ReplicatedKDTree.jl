export ReplicatedKDTree

"""
    ReplicatedKDTree(; leafsize=25, reorder=true)

Configure a geometric neighborhood backend that replicates its search data
on every MPI rank and indexes it with a KD-tree from NearestNeighbors.jl.

`leafsize` sets the maximum leaf size and must be positive. `reorder`
controls whether the KD-tree reorders its data. The backend supports
Euclidean, Manhattan, and Chebyshev metrics.

Coordinates are converted to `Float64` for the index. Rounding, especially
for large integers or points near the radius boundary, can make query
results differ from calculations in the original coordinate type.

For a zero-byte projection type, only `geom_neighborids` and
`geom_neighborids_iter` are supported.

# See also
[`register_geom_neighborhood!`](@ref), [`NodeSharedCellList`](@ref).
"""
Base.@kwdef struct ReplicatedKDTree <: GeometricBackend
    leafsize::Int = 25
    reorder::Bool = true
end

import NearestNeighbors

_kd_metric(::Euclidean) = NearestNeighbors.Euclidean()
_kd_metric(::Manhattan) = NearestNeighbors.Cityblock()
_kd_metric(::Chebyshev) = NearestNeighbors.Chebyshev()

struct KDBatch{T,K}
    ids::Vector{AgentID}
    projections::Vector{T}
    tree::Union{Nothing,K}
end

struct ReplicatedKDPrepared{T,B}
    neighbors::B
end

const ReplicatedKDRuntime = NeighborhoodRuntime{
    <:GeometricRegistration{<:GeometricNeighborhood,ReplicatedKDTree},
}

function geom_validate_backend(
    registration::GeometricRegistration{D,ReplicatedKDTree},
) where {D}
    if registration.backend.leafsize < 1
        throw(ArgumentError("ReplicatedKDTree requires a positive leafsize."))
    end
    if !isbitstype(registration.project_type)
        throw(ArgumentError(
            "ReplicatedKDTree requires a bits-type projection for " *
            "neighborhood $(registration.name).",
        ))
    end
    nothing
end

function geom_prepared_type(
    registration::GeometricRegistration{D,ReplicatedKDTree},
) where {D}
    N = length(registration.definition.space.bounds)
    W = SVector{N,Float64}
    M = typeof(_kd_metric(registration.definition.space.metric))
    K = NearestNeighbors.KDTree{W,M,Float64,W}
    P = if any(registration.definition.space.periodic)
        NearestNeighbors.PeriodicTree{W,M,K,N,Float64}
    else
        K
    end
    T = registration.project_type
    B = KDBatch{T,P}
    multiple_batches = length(registration.definition.neighbor_types) != 1
    Batches = multiple_batches ? Vector{B} : B
    ReplicatedKDPrepared{T,Batches}
end

function _kd_collect_batch(sim, registration, agent_type)
    failure = nothing
    local_data = try
        geom_collect_local_neighbors(sim, registration, agent_type)
    catch exception
        failure = exception
        nothing
    end

    if mpi.active
        failed = MPI.Allreduce(Int(failure !== nothing), max, mpi.comm)
        if failed != 0 && failure === nothing
            throw(ErrorException(
                "Could not collect neighbors for $(registration.name) " *
                "on another rank.",
            ))
        end
    end
    if failure !== nothing
        throw(failure)
    end

    positions, ids, projections = local_data
    if mpi.active
        count = MPI.Allreduce(Int64(length(ids)), +, mpi.comm)
        if count > typemax(Int32)
            throw(ArgumentError(
                "Too many neighbors for the MPI join in $(registration.name).",
            ))
        end

        positions = join(
            positions; sim, label=:join_spatial_poss, type=agent_type,
        )
        ids = join(ids; sim, label=:join_spatial_ids, type=agent_type)
        projections = if sizeof(eltype(projections)) == 0
            similar(projections, length(ids))
        else
            join(projections; sim, label=:join_spatial_edges, type=agent_type)
        end
    elseif projections === simfield(sim, agent_type).read.state &&
           has_hint(sim, agent_type, :Independent, :Agent)
        projections = copy(projections)
    end

    (positions, ids, projections)
end

function _kd_prepare_batch(
    ::Type{B}, sim, registration, agent_type,
) where {B<:KDBatch}
    positions, ids, projections = _inst_phase(
        sim, :spatial_collect, agent_type,
    ) do
        _kd_collect_batch(sim, registration, agent_type)
    end
    space = registration.definition.space
    tree = if isempty(positions)
        nothing
    else
        _inst_phase(sim, :spatial_kdtree, agent_type) do
            points = _kd_points(space, positions)
            kd = NearestNeighbors.KDTree(
                points, _kd_metric(space.metric);
                leafsize=registration.backend.leafsize,
                reorder=registration.backend.reorder,
            )
            if any(space.periodic)
                lower = map(periodic -> periodic ? 0.0 : -Inf, space.periodic)
                upper = map(space.bounds, space.periodic) do bounds, periodic
                    periodic ? _kd_period(space, bounds) : Inf
                end
                NearestNeighbors.PeriodicTree(kd, lower, upper)
            else
                kd
            end
        end
    end
    B(ids, projections, tree)
end

function geom_prepare!(
    sim, runtime::NeighborhoodRuntime{R,ReplicatedKDPrepared{T,B}},
) where {
    R<:GeometricRegistration{<:GeometricNeighborhood,ReplicatedKDTree},T,B
}
    registration = runtime.registration
    types = registration.definition.neighbor_types
    neighbors = if B <: KDBatch
        _kd_prepare_batch(B, sim, registration, only(types))
    else
        Batch = eltype(B)
        Batch[
            _kd_prepare_batch(Batch, sim, registration, agent_type)
            for agent_type in types
        ]
    end
    ReplicatedKDPrepared{T,B}(neighbors)
end

function _kd_points(space, positions::Vector{SVector{N,T}}) where {N,T}
    if T === Float64 && !any(space.periodic)
        positions
    else
        [_kd_point(space, position) for position in positions]
    end
end

_kd_period(::GridSpace, (lo, hi)) = Float64(Int128(hi) - Int128(lo) + 1)
_kd_period(::ContinuousSpace, (lo, hi)) = Float64(hi) - Float64(lo)

function _kd_point(space, position)
    coordinates = map(
        space.bounds, space.periodic, Tuple(position),
    ) do bounds, periodic, x
        if periodic
            mod(Float64(x) - Float64(first(bounds)), _kd_period(space, bounds))
        else
            Float64(x)
        end
    end
    SVector(coordinates)
end

function _kd_batch_hits(batch::KDBatch, id, point, radius)::Vector{Int}
    tree = batch.tree
    hits = if tree === nothing
        Int[]
    else
        NearestNeighbors.inrange(tree, point, radius)
    end
    if tree !== nothing && type_nr(first(batch.ids)) == type_nr(id)
        filter!(i -> batch.ids[i] != id, hits)
    end
    hits
end

struct KDResultIterator{T,B,H,M}
    # Neighbor batches in traversal order.
    batches::B
    # Exact hit indices for each batch.
    indices::H
    # Result mode selected by the public query.
    mode::M
end

KDResultIterator{T}(batches::B, indices::H, mode::M) where {T,B,H,M} =
    KDResultIterator{T,B,H,M}(batches, indices, mode)

Base.IteratorSize(::Type{<:KDResultIterator}) = Base.SizeUnknown()
Base.IteratorEltype(::Type{<:KDResultIterator}) = Base.HasEltype()
Base.eltype(::Type{<:KDResultIterator{T}}) where {T} = T

@inline _kd_result(batch, i, ::Val{:id}) = batch.ids[i]
@inline _kd_result(batch, i, ::Val{:projection}) = batch.projections[i]
@inline _kd_result(batch, i, ::Val{:pair}) =
    (batch.ids[i], batch.projections[i])

@inline function Base.iterate(iter::KDResultIterator, (batch, offset)=(1, 1))
    while batch <= length(iter.indices) && offset > length(iter.indices[batch])
        batch += 1
        offset = 1
    end
    if batch <= length(iter.indices)
        i = iter.indices[batch][offset]
        (_kd_result(iter.batches[batch], i, iter.mode), (batch, offset + 1))
    else
        nothing
    end
end

_kd_batches(batch::KDBatch) = (batch,)
_kd_batches(batches::Vector{<:KDBatch}) = batches

_kd_result_type(::ReplicatedKDPrepared, ::Val{:id}) = AgentID

function _kd_result_type(
    ::ReplicatedKDPrepared{T}, mode::Union{Val{:projection},Val{:pair}},
) where {T}
    if sizeof(T) == 0
        throw(ArgumentError(
            "KD-tree queries with a zero-byte projection support only " *
            "geom_neighborids and geom_neighborids_iter.",
        ))
    end
    mode isa Val{:projection} ? T : Tuple{AgentID,T}
end

function geom_results(runtime::ReplicatedKDRuntime, id, position, mode)
    definition = runtime.registration.definition
    prepared = runtime.prepared
    T = _kd_result_type(prepared, mode)
    point = _kd_point(definition.space, position)
    batches = _kd_batches(prepared.neighbors)
    indices = map(batches) do batch
        _kd_batch_hits(batch, id, point, definition.radius)
    end
    KDResultIterator{T}(batches, indices, mode)
end

geom_release!(sim, runtime::ReplicatedKDRuntime) = nothing
