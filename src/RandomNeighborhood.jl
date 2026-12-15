export RandomNeighborhood
export random_neighbors, random_neighborids, random_neighborstates

import StatsBase: sample

# Public definition and queries

"""
    RandomNeighborhood(
        neighbor_types;
        count=1, neighbor_filter=nothing, project=identity,
        project_type=nothing, replace=false, exclude_self=true,
        cache=false, reuse_memory=true, rng=nothing,
    )

Define a random sample from a registered agent type or a nonempty collection
of registered agent types `neighbor_types`.
`count` is the nonnegative number of requested draws per caller (default 1)
across all candidate types, not per type. Duplicate types are ignored.

`neighbor_filter` selects eligible candidate states. `project` maps each
eligible state to its returned value. All candidate types must share a
concrete isbits projection type; provide `project_type` if it cannot be
inferred.

With `replace=true`, candidates may be drawn more than once. By default,
`exclude_self=true` excludes the caller. Set `exclude_self=false` to let
the caller be drawn if it is otherwise eligible.

`rng` is an optional random generator template. Each simulation copies the
template and advances only its own generator. With `rng=nothing`, each
simulation receives a fresh generator. Copying a simulation independently
copies its current generator state.

A fixed seed makes results reproducible for the same rank layout and
sampling order, not necessarily after changing the rank count or agent
partitioning. For MPI runs, use distinct seeds on different ranks.

Before callbacks, each MPI node receives one shared pool of eligible IDs
and projections. Filtering and projection run on the owning rank.

Each query draws locally. With `cache=true`, the first sample per caller
is reused until the end of `apply!`; otherwise every query draws again.
[`keep_random_cache`](@ref) overrides that option for REPL inspection.

With `reuse_memory=true` (default), the shared candidate memory remains
allocated between calls and grows only when needed. The pool contents
are rebuilt each time. Leave reuse enabled unless you need that memory
back between calls; `reuse_memory=false` frees it after each `apply!`.
This option has no effect in serial runs.
"""
struct RandomNeighborhood{
    NF<:Union{Nothing,Function},
    P<:Function,
    R<:Union{Nothing,Random.AbstractRNG},
}
    # Unique agent types eligible to appear as neighbors.
    neighbor_types::Vector{DataType}
    # Number of requested draws per caller.
    count::Int
    # Predicate applied to candidate states; nothing accepts all.
    neighbor_filter::NF
    # Maps a candidate state to the returned value.
    project::P
    # Concrete isbits projection result type.
    projection_type::DataType
    # Whether candidates can be drawn more than once.
    replace::Bool
    # Whether to exclude the caller from its own sample.
    exclude_self::Bool
    # Whether to reuse the first sample per caller within an apply! call.
    cache::Bool
    # Whether to keep the shared candidate memory between apply! calls.
    reuse_memory::Bool
    # Template copied into each simulation, or nothing for a fresh RNG.
    rng::R
end

function RandomNeighborhood(
    neighbor_types::Union{DataType,Tuple,AbstractVector};
    count::Integer=1,
    neighbor_filter::Union{Nothing,Function}=nothing,
    project::Function=identity,
    project_type::Union{Nothing,DataType}=nothing,
    replace::Bool=false,
    exclude_self::Bool=true,
    cache::Bool=false,
    reuse_memory::Bool=true,
    rng::Union{Nothing,Random.AbstractRNG}=nothing,
)
    if count < 0
        throw(ArgumentError("count must be nonnegative"))
    end

    types = if neighbor_types isa DataType
        DataType[neighbor_types]
    else
        if isempty(neighbor_types) || !all(T -> T isa DataType, neighbor_types)
            throw(ArgumentError("neighbor_types must contain agent types"))
        end
        unique(DataType[neighbor_types...])
    end
    projection_type = if project_type === nothing
        first_type = Core.Compiler.return_type(project, Tuple{first(types)})
        for T in @view types[2:end]
            if Core.Compiler.return_type(project, Tuple{T}) !== first_type
                throw(ArgumentError(
                    "Cannot infer a common projection type; specify " *
                    "project_type",
                ))
            end
        end
        first_type
    else
        project_type
    end

    if !(projection_type isa DataType &&
         isconcretetype(projection_type) &&
         isbitstype(projection_type))
        throw(ArgumentError(
            "The projection type must be a concrete isbits type; " *
            "specify project_type if it cannot be inferred",
        ))
    end

    RandomNeighborhood(
        types,
        Int(count),
        neighbor_filter,
        project,
        projection_type,
        replace,
        exclude_self,
        cache,
        reuse_memory,
        rng,
    )
end

# Select lazy pool indices or indices into the shared cached sample.
@inline function _random_iter_sources(runtime, id, name)
    if runtime.samples === nothing
        prepared = runtime.prepared
        @mayassert prepared !== nothing """
        Random neighborhood $name was not prepared for this apply! call.
        """
        definition = runtime.registration.definition
        plan = _random_draw_plan(definition, prepared, id)
        mode = if plan.draws > 1 && !definition.replace
            _RandomShuffle
        else
            _RandomDirect
        end
        indices = _RandomPoolIndices(
            runtime.rng, plan.eligible, plan.draws, plan.self, mode,
        )
        ids, projections = prepared.pool
        (indices, ids, projections)
    else
        ids, projections = _random_sample(runtime, id, name)
        draws = length(ids)
        indices = _RandomPoolIndices(
            runtime.rng, draws, draws, 0, _RandomCached,
        )
        (indices, ids, projections)
    end
end

"""
    random_neighborids(sim, id, name)

Iterate over sampled neighbor IDs. If no neighbors are sampled, the
iterator is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.

Without caching, use the iterator once. Random draws occur as you
iterate, so stopping early draws fewer neighbors. With caching, the
queries for IDs, projections, and pairs share the same sample.

See also [`random_neighborstates`](@ref), [`random_neighbors`](@ref),
and [`apply!`](@ref).
"""
@inline function random_neighborids(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    indices, ids, _ = _random_iter_sources(runtime, id, name)
    Base.Generator(i -> ids[i], indices)
end

"""
    random_neighborstates(sim, id, name)

Iterate over sampled neighbor projections. If no neighbors are sampled,
the iterator is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.

Without caching, use the iterator once. Random draws occur as you
iterate, so stopping early draws fewer neighbors. With caching, the
queries for IDs, projections, and pairs share the same sample.

See also [`random_neighborids`](@ref), [`random_neighbors`](@ref),
and [`apply!`](@ref).
"""
@inline function random_neighborstates(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    _random_check_projection_avail(runtime)
    indices, _, projections = _random_iter_sources(runtime, id, name)
    states = projections::Vector
    Base.Generator(i -> states[i], indices)
end

"""
    random_neighbors(sim, id, name)

Iterate over sampled `(neighbor_id, projection)` pairs. Both values in
a pair come from the same draw. If no neighbors are sampled, the iterator
is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.

Without caching, use the iterator once. Random draws occur as you
iterate, so stopping early draws fewer neighbors. With caching, the
queries for IDs, projections, and pairs share the same sample.

See also [`random_neighborids`](@ref), [`random_neighborstates`](@ref),
and [`apply!`](@ref).
"""
@inline function random_neighbors(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    _random_check_projection_avail(runtime)
    indices, ids, projections = _random_iter_sources(runtime, id, name)
    states = projections::Vector
    Base.Generator(i -> (ids[i], states[i]), indices)
end

# Registration and simulation state

struct RandomRegistration{D<:RandomNeighborhood}
    # Name used to select this neighborhood.
    name::Symbol
    # Registered random neighborhood definition.
    definition::D
end

const RandomSample{P} = Tuple{Vector{AgentID},Union{Nothing,Vector{P}}}

struct RandomPreparedPool{P}
    # Aligned candidate IDs and projections in world rank and slot order.
    pool::RandomSample{P}
    # Shared windows owning the pool; empty when using local storage.
    windows::Union{Tuple{},Tuple{MPI.Win},Tuple{MPI.Win,MPI.Win}}
    # Zero-based rank boundaries for multi-type MPI self exclusion.
    rank_offsets::Union{Nothing,Vector{MPI.API.MPI_Aint}}
end

# Owns the backing storage retained across apply! calls.
mutable struct RetainedRandomStorage{P}
    # Physical ID window and rank-zero capacity view, if allocated.
    ids::Union{Nothing,SharedBuffer{AgentID}}
    # Physical projection window, absent for zero-byte projections.
    projections::Union{Nothing,SharedBuffer{P}}
end

# An independent simulation copies RNG/registration but starts without windows.
Base.deepcopy_internal(::RetainedRandomStorage{P}, ::IdDict) where {P} =
    RetainedRandomStorage{P}(nothing, nothing)

mutable struct RandomNeighborhoodRuntime{D<:RandomRegistration,R,P,S,SingleType}
    # Registration shared by simulations of the same model.
    registration::D
    # Simulation-local random generator.
    rng::R
    # Candidate snapshot for the current apply! call.
    prepared::Union{Nothing,RandomPreparedPool{P}}
    # Sample per caller, or nothing when caching is disabled or not prepared.
    samples::Union{Nothing,Dict{AgentID,RandomSample{P}}}
    # Retained backing storage, or nothing when reuse is disabled.
    storage::S
end

function _random_rng(registration::RandomRegistration)
    template = registration.definition.rng
    template === nothing ? Random.Xoshiro() : copy(template)
end

function _construct_random_fields(registrations, simsymbol)
    randomsymbol = Symbol("RandomNeighborhoods_", simsymbol)
    fields = map(registrations) do registration
        D = typeof(registration)
        template = registration.definition.rng
        R = template === nothing ? Random.Xoshiro : typeof(copy(template))
        P = registration.definition.projection_type
        S = registration.definition.reuse_memory ?
            RetainedRandomStorage{P} : Nothing
        single_type = length(registration.definition.neighbor_types) == 1
        F = RandomNeighborhoodRuntime{D,R,P,S,single_type}

        storage = S === Nothing ? :(nothing) : :($S(nothing, nothing))
        registered = QuoteNode(registration)
        :($(registration.name)::$F = $F(
            $registered,
            _random_rng($registered),
            nothing,
            nothing,
            $storage,
        ))
    end

    strukt = Expr(:struct, false, randomsymbol, Expr(:block, fields...))
    eval(:(Base.@kwdef $strukt))
    randomsymbol
end

# Candidate pool and shared-memory lifecycle

_random_instrument_type(types) = length(types) == 1 ? only(types) : Nothing

"""
    _random_prepare!(sim, runtime)

Prepare the shared candidate pool before callbacks run. All MPI ranks must
participate, even without local callers or candidates. No samples are drawn.
"""
function _random_prepare!(
    sim, runtime::RandomNeighborhoodRuntime{D,R,P},
) where {D,R,P}
    definition = runtime.registration.definition
    types = definition.neighbor_types
    event_type = _random_instrument_type(types)
    _inst_phase(sim, :prepare_random, event_type) do
        runtime.samples = if definition.cache || config.keep_random_cache
            Dict{AgentID,RandomSample{P}}()
        else
            nothing
        end
        runtime.prepared = _random_prepare_pool(
            sim, types, event_type, P, definition, runtime.storage,
        )
    end
    nothing
end

function _random_prepare_pool(
    sim, types, T, ::Type{P}, definition, storage=nothing,
) where {P}
    try
        ids, projections = _inst_phase(sim, :random_collect_local, T) do
            _random_collect_local(sim, types, P, definition)
        end
        if mpi.active
            rank_lookup = length(types) > 1 && definition.exclude_self
            _node_shared_random_pool(
                sim, T, P, ids, projections, storage, rank_lookup,
            )
        else
            RandomPreparedPool{P}((ids, projections), (), nothing)
        end
    catch err
        if mpi.active
            details = (err, catch_backtrace())
            @error(
                "Node-shared random preparation failed",
                rank=mpi.rank, exception=details,
            )
            MPI.Abort(mpi.comm, 1)
        end
        rethrow()
    end
end

function _random_collect_local(sim, types, ::Type{P}, definition) where {P}
    ids = AgentID[]
    projections = sizeof(P) == 0 ? nothing : P[]

    if length(types) == 1
        _random_append_local!(ids, projections, sim, only(types), definition)
    else
        # Within each rank, IDs must be sorted by type and then by slot.
        for T in sort(types; by=T -> type_nr(sim, T))
            _random_append_local!(ids, projections, sim, T, definition)
        end
    end
    ids, projections
end

# Filter and project living candidates on the rank that owns them.
function _random_append_local!(
    ids, projections, sim, ::Type{T}, definition,
) where {T}
    (; neighbor_filter, project) = definition
    states = readstate(sim, T)::Vector{T}
    immortal = has_hint(sim, T, :Immortal, :Agent)::Bool
    died = immortal ? nothing : readdied(sim, T)
    for i in eachindex(states)
        if !immortal && died[i]
            continue
        end
        if neighbor_filter !== nothing && !neighbor_filter(states[i])
            continue
        end
        push!(ids, agent_id(sim, AgentNr(i), T))
        if projections !== nothing
            push!(projections, project(states[i]))
        end
    end
    nothing
end

# Allocate one pool per node and gather directly into the leader's windows.
function _node_shared_random_pool(
    sim, T, ::Type{P}, local_ids, local_projections, storage, rank_lookup,
) where {P}
    sizes = _join_sizes(Int64(length(local_ids)), sim, T)
    counts, displs, total = _join_layout(sizes)

    _check_shared_window_size(AgentID, total)
    if local_projections !== nothing
        _check_shared_window_size(P, total)
    end

    comm = mpi.shmcomm
    ids, projections = _inst_phase(sim, :random_shared_alloc, T) do
        _random_shared_buffers(storage, P, total, comm, local_projections; sim)
    end

    # MPIinit.jl guarantees world ranks are contiguous within each node.
    # Every leader receives the same contribution from this rank, starting
    # at offset zero in both local payload vectors.
    send_counts = zeros(MPI.API.MPI_Count, mpi.size)
    send_counts[1:mpi.shmsize:end] .= counts[mpi.rank + 1]
    send_displs = zeros(MPI.API.MPI_Aint, mpi.size)
    leader = mpi.shmrank == 0
    recv_counts = leader ? counts : zeros(MPI.API.MPI_Count, mpi.size)
    recv_displs = leader ? displs : send_displs

    _node_shared_random_exchange!(
        local_ids, leader ? ids.values : nothing,
        send_counts, send_displs, recv_counts, recv_displs,
        sim, T, :random_exchange_ids,
    )
    if projections !== nothing
        _node_shared_random_exchange!(
            local_projections, leader ? projections.values : nothing,
            send_counts, send_displs, recv_counts, recv_displs,
            sim, T, :random_exchange_projections,
        )
    end

    windows = if projections === nothing
        (ids.window,)
    else
        (ids.window, projections.window)
    end
    _inst_phase(sim, :random_shared_publish, T) do
        _publish_shared_windows(sim, windows, comm)
    end
    pool = (ids.values, projections === nothing ? nothing : projections.values)
    rank_offsets = rank_lookup ? displs : nothing
    RandomPreparedPool{P}(
        pool, storage === nothing ? windows : (), rank_offsets,
    )
end

function _node_shared_random_exchange!(
    send::Vector{V}, recv, send_counts, send_displs, recv_counts, recv_displs,
    sim, T, label::Symbol,
) where {V}
    datatype = MPI.Datatype(V)
    sent = length(send) * (mpi.size ÷ mpi.shmsize)
    received = recv === nothing ? 0 : length(recv)
    _inst_diag_barrier(sim)
    _inst_phase(sim, label, T; kind=:alltoallv, si=sent, ri=received,
                sb=sent * sizeof(V), rb=received * sizeof(V)) do
        _mpi_alltoallv!(
            send, send_counts, send_displs,
            recv, recv_counts, recv_displs, datatype, mpi.comm,
        )
    end
    nothing
end

@inline function _random_shared_buffers(
    ::Nothing, ::Type{P}, total, comm, local_projections; sim=nothing,
) where {P}
    ids = _allocate_shared_buffer(AgentID, total, comm; sim)
    projections = if local_projections !== nothing
        _allocate_shared_buffer(P, total, comm; sim)
    end
    ids, projections
end

function _random_logical_buffer(buffer::SharedBuffer{T}, n) where {T}
    values = buffer.values
    if n == length(values)
        buffer
    else
        # Non-owning Vector header only, so MPI and sampling see exact length.
        logical = GC.@preserve values unsafe_wrap(
            Array, pointer(values), n; own=false,
        )
        SharedBuffer(buffer.window, logical)
    end
end

function _random_shared_buffers(
    storage::RetainedRandomStorage{P}, ::Type{P}, total, comm, projections;
    sim=nothing,
) where {P}
    # All ranks already know the same total from Allgather; they necessarily
    # make the same decision. On growth, replace with exact capacity.
    if storage.ids === nothing || length(storage.ids.values) < total
        _free_retained_storage!(storage; sim)
        storage.ids = _allocate_shared_buffer(AgentID, total, comm; sim)
        if projections !== nothing
            storage.projections = _allocate_shared_buffer(P, total, comm; sim)
        end
    end
    ids = _random_logical_buffer(storage.ids, total)
    values = if storage.projections !== nothing
        _random_logical_buffer(storage.projections, total)
    end
    ids, values
end

"""
    _random_release!(runtime)

Discard the active pool while preserving the RNG state. Clear cached
samples unless kept for inspection. Free transient windows and finish
reading any retained shared windows.
"""
function _random_release!(runtime::RandomNeighborhoodRuntime; sim=nothing)
    prepared = runtime.prepared
    if prepared !== nothing
        foreach(win -> _free_shared_window(win; sim), prepared.windows)
        _random_end_retained_read!(runtime.storage)
    end
    runtime.prepared = nothing
    if !config.keep_random_cache
        runtime.samples = nothing
    end
    nothing
end

_random_end_retained_read!(::Nothing) = nothing

function _random_end_retained_read!(storage::RetainedRandomStorage)
    # The next pool build Allgathers sizes before writing and therefore
    # cannot write until all ranks have finished these window-local fences.
    if storage.ids !== nothing
        MPI.Win_sync(storage.ids.window)
    end
    if storage.projections !== nothing
        MPI.Win_sync(storage.projections.window)
    end
    nothing
end

function _free_retained_storage!(storage::RetainedRandomStorage; sim=nothing)
    if storage.ids !== nothing
        _free_shared_window(storage.ids.window; sim)
        storage.ids = nothing
    end
    if storage.projections !== nothing
        _free_shared_window(storage.projections.window; sim)
        storage.projections = nothing
    end
    nothing
end
_free_retained_storage!(::Nothing; sim=nothing) = nothing

# Sampling

"""
    _random_check_projection_avail(runtime)

Throw an `ArgumentError` for a zero-byte projection. Call before sampling
so an invalid query cannot advance the RNG or populate the sample cache.
"""
@inline function _random_check_projection_avail(
    ::RandomNeighborhoodRuntime{D,R,P},
) where {D,R,P}
    if sizeof(P) == 0
        throw(ArgumentError(
            "Random neighborhood queries with a zero-byte projection " *
            "support only random_neighborids.",
        ))
    end

    nothing
end

"""
    _random_sample(runtime, id, name)

Return one sample for caller `id` as aligned IDs and projections.
The projection component is `nothing` for zero-byte projections.
If caching is enabled, reuse the first sample for this caller.
"""
function _random_sample(
    runtime::RandomNeighborhoodRuntime{D,R,P,S,true}, id, name::Symbol,
) where {D,R,P,S}
    prepared = runtime.prepared
    @mayassert prepared !== nothing """
    Random neighborhood $name was not prepared for this apply! call.
    """

    ids, projections = prepared.pool
    samples = runtime.samples
    if samples === nothing
        _random_draw_pool(runtime, ids, projections, id)
    else
        get!(samples, id) do
            _random_draw_pool(runtime, ids, projections, id)
        end
    end
end

function _random_draw_pool(runtime, ids, projections, id)
    definition = runtime.registration.definition
    self = if definition.exclude_self
        # IDs are sorted by rank and then by agent number.
        index = searchsortedfirst(ids, id)
        index <= length(ids) && ids[index] == id ? index : 0
    else
        0
    end
    ordinals = _random_ordinals(
        runtime.rng, length(ids), definition.count, definition.replace, self,
    )
    ids[ordinals], projections === nothing ? nothing : projections[ordinals]
end

function _random_sample(
    runtime::RandomNeighborhoodRuntime{D,R,P,S,false}, id, name::Symbol,
) where {D,R,P,S}
    prepared = runtime.prepared
    @mayassert prepared !== nothing """
    Random neighborhood $name was not prepared for this apply! call.
    """

    samples = runtime.samples
    if samples === nothing
        _random_draw_pool(runtime, prepared, id)
    else
        get!(samples, id) do
            _random_draw_pool(runtime, prepared, id)
        end
    end
end

function _random_self_ordinal(ids, id, rank_offsets)
    if rank_offsets === nothing
        index = searchsortedfirst(ids, id)
        index <= length(ids) && ids[index] == id ? index : 0
    else
        rank_index = Int(process_nr(id)) + 1
        if rank_index > length(rank_offsets)
            0
        else
            lo = Int(rank_offsets[rank_index]) + 1
            hi = if rank_index < length(rank_offsets)
                Int(rank_offsets[rank_index + 1])
            else
                length(ids)
            end
            index = lo - 1 + searchsortedfirst(@view(ids[lo:hi]), id)
            index <= hi && ids[index] == id ? index : 0
        end
    end
end

# Determine the draw count without advancing the RNG.
@inline function _random_draw_plan(definition, prepared, id)
    ids, _ = prepared.pool
    self = if definition.exclude_self
        _random_self_ordinal(ids, id, prepared.rank_offsets)
    else
        0
    end

    eligible = length(ids) - (self != 0)
    draws = if definition.replace && eligible > 0
        definition.count
    else
        min(definition.count, eligible)
    end

    (; eligible, draws, self)
end

# Map an eligible ordinal to the pool, skipping the caller's slot.
@inline function _random_pool_index(ordinal::Int, self::Int)
    ordinal + (self != 0 && ordinal >= self)
end

@enum _RandomIndexMode::UInt8 begin
    _RandomDirect
    _RandomShuffle
    _RandomCached
end

struct _RandomPoolIndices{R}
    # Simulation-local random generator.
    rng::R
    # Number of eligible pool slots.
    eligible::Int
    # Number of indices this iterator yields.
    draws::Int
    # Pool slot to skip, or zero if none is excluded.
    self::Int
    # How indices are produced.
    mode::_RandomIndexMode
end

struct _RandomIndexState
    # Number of indices still to yield.
    remaining::Int
    # Number of active slots in the eligible range.
    active::Int
    # Virtual slot swaps, allocated only for shuffle mode.
    swaps::Union{Nothing,Dict{Int,Int}}
end

Base.length(indices::_RandomPoolIndices) = indices.draws
Base.isempty(indices::_RandomPoolIndices) = indices.draws == 0
Base.eltype(::Type{<:_RandomPoolIndices}) = Int

# Remove one slot from the virtual active array.
@inline function _random_take_slot!(swaps, slot, active)
    chosen = get(swaps, slot, slot)
    if slot != active
        swaps[slot] = get(swaps, active, active)
    end
    delete!(swaps, active)
    chosen
end

@inline function Base.iterate(indices::_RandomPoolIndices)
    swaps = if indices.mode === _RandomShuffle
        Dict{Int,Int}()
    else
        nothing
    end
    state = _RandomIndexState(indices.draws, indices.eligible, swaps)
    iterate(indices, state)
end

@inline function Base.iterate(
    indices::_RandomPoolIndices, state::_RandomIndexState,
)
    if state.remaining == 0
        nothing
    else
        active = state.active
        swaps = state.swaps

        index, next_active = if indices.mode === _RandomCached
            (indices.draws - state.remaining + 1, active)
        else
            slot = rand(indices.rng, 1:active)
            chosen, next_active = if swaps === nothing
                (slot, active)
            else
                (_random_take_slot!(swaps, slot, active), active - 1)
            end
            (_random_pool_index(chosen, indices.self), next_active)
        end

        next_state = _RandomIndexState(
            state.remaining - 1, next_active, swaps,
        )
        (index, next_state)
    end
end

function _random_draw_pool(runtime, prepared, id)
    ids, projections = prepared.pool
    definition = runtime.registration.definition
    self = if definition.exclude_self
        _random_self_ordinal(ids, id, prepared.rank_offsets)
    else
        0
    end
    ordinals = _random_ordinals(
        runtime.rng, length(ids), definition.count, definition.replace, self,
    )
    ids[ordinals], projections === nothing ? nothing : projections[ordinals]
end

"""
    _random_ordinals(rng, pool_size, count, replace, self_ordinal)

Draw uniformly from the one-based pool positions. A nonzero
`self_ordinal` excludes that position. Use `self_ordinal=0` to exclude
nothing, either because the caller is absent or because sampling the
caller is allowed.

Without replacement, cap the draw count at the number of eligible
positions. An empty eligible pool always yields an empty sample.
"""
function _random_ordinals(rng, pool_size::Int, count::Int, replace::Bool,
                         self_ordinal::Int)
    @mayassert pool_size >= 0
    @mayassert count >= 0
    @mayassert 0 <= self_ordinal <= pool_size

    eligible = pool_size
    if self_ordinal != 0
        eligible -= 1
    end

    draws = if replace && eligible > 0
        count
    else
        min(count, eligible)
    end

    ordinals = sample(rng, 1:pool_size, draws; replace)

    if self_ordinal != 0
        if replace
            for i in eachindex(ordinals)
                while ordinals[i] == self_ordinal
                    ordinals[i] = rand(rng, 1:pool_size)
                end
            end
        else
            while self_ordinal in ordinals
                ordinals = sample(rng, 1:pool_size, draws; replace)
            end
        end
    end

    ordinals
end
