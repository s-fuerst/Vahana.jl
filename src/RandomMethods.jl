export random_neighbors, random_neighbors_iter
export random_neighborids, random_neighborstates

import StatsBase: sample

abstract type RandomCandidateMapping end

struct RandomDirectMapping <: RandomCandidateMapping
    # Number of candidates; ordinal and AgentNr are identical.
    count::Int
end

struct RandomLiveMapping <: RandomCandidateMapping
    # Agent numbers in ascending order.
    agents::Vector{AgentNr}
end

struct RandomExcludedSlotsMapping <: RandomCandidateMapping
    # Sorted copy of the reusable agent numbers.
    excluded::Vector{AgentNr}
    # Number of live candidates.
    count::Int
end

_random_candidate_count(mapping::RandomDirectMapping) = mapping.count
_random_candidate_count(mapping::RandomLiveMapping) = length(mapping.agents)
_random_candidate_count(mapping::RandomExcludedSlotsMapping) = mapping.count

function _random_agent_nr(mapping::RandomDirectMapping, ordinal::Int)
    @mayassert 1 <= ordinal <= mapping.count
    AgentNr(ordinal)
end

function _random_agent_nr(mapping::RandomLiveMapping, ordinal::Int)
    @mayassert 1 <= ordinal <= length(mapping.agents)
    mapping.agents[ordinal]
end

function _random_agent_nr(mapping::RandomExcludedSlotsMapping, ordinal::Int)
    @mayassert 1 <= ordinal <= mapping.count

    lo = 1
    hi = length(mapping.excluded)

    while lo <= hi
        mid = (lo + hi) ÷ 2
        live_before = Int(mapping.excluded[mid]) - mid

        if live_before < ordinal
            lo = mid + 1
        else
            hi = mid - 1
        end
    end

    AgentNr(ordinal + hi)
end

function _random_local_ordinal(mapping::RandomDirectMapping, nr::AgentNr)
    if 1 <= nr <= mapping.count
        Int(nr)
    else
        0
    end
end

function _random_local_ordinal(mapping::RandomLiveMapping, nr::AgentNr)
    index = searchsortedfirst(mapping.agents, nr)

    if index <= length(mapping.agents) && mapping.agents[index] == nr
        index
    else
        0
    end
end

function _random_local_ordinal(mapping::RandomExcludedSlotsMapping, nr::AgentNr)
    index = searchsortedfirst(mapping.excluded, nr)
    slots = mapping.count + length(mapping.excluded)

    if nr == 0 || nr > slots
        0
    elseif index <= length(mapping.excluded) && mapping.excluded[index] == nr
        0
    else
        Int(nr) - (index - 1)
    end
end

function _random_candidate_mapping(sim, ::Type{T}, neighbor_filter) where T
    states = readstate(sim, T)
    immortal = has_hint(sim, T, :Immortal, :Agent)

    mapping = if neighbor_filter !== nothing
        agents = AgentNr[]
        died = immortal ? nothing : readdied(sim, T)

        for i in eachindex(states)
            if !immortal && died[i]
                continue
            end

            if neighbor_filter(states[i])
                push!(agents, AgentNr(i))
            end
        end

        RandomLiveMapping(agents)
    elseif immortal
        RandomDirectMapping(length(states))
    else
        reusable = readreuseable(sim, T)
        live_count = length(states) - length(reusable)

        if isempty(reusable) || live_count == 0
            RandomDirectMapping(live_count)
        elseif 4 * length(reusable) < live_count
            RandomExcludedSlotsMapping(sort(reusable), live_count)
        else
            agents = AgentNr[]
            died = readdied(sim, T)

            for i in eachindex(states)
                if !died[i]
                    push!(agents, AgentNr(i))
                end
            end

            RandomLiveMapping(agents)
        end
    end

    mapping
end

"""
    RandomCandidatePool

Represent the candidate pool of one random neighborhood on one MPI rank.

`local_mapping` maps rank-local candidate ordinals to agent numbers.
`rank_offsets` contains one prefix offset per rank, followed by the total
candidate count. For rank `r`, which is zero-based, its local ordinal `k`
corresponds to global ordinal `rank_offsets[r + 1] + k`.
"""
struct RandomCandidatePool{M<:RandomCandidateMapping}
    # Mapping for candidates owned by this rank.
    local_mapping::M
    # Number of candidates preceding each rank, plus the total at the end.
    rank_offsets::Vector{Int}
end

"""
    _random_candidate_pool(sim, definition)

Build the local candidate mapping and exchange candidate counts across ranks.

All ranks must call this function collectively for the same neighborhood.
Ranks without local candidates participate with a count of zero.
"""
function _random_candidate_pool(sim, definition::RandomNeighborhood)
    mapping = _random_candidate_mapping(
        sim, definition.neighbor_type, definition.neighbor_filter,
    )

    local_count = _random_candidate_count(mapping)
    counts = MPI.Allgather(local_count, mpi.comm)

    offsets = Int[0]
    for count in counts
        push!(offsets, offsets[end] + count)
    end

    RandomCandidatePool(mapping, offsets)
end

_random_candidate_count(pool::RandomCandidatePool) = pool.rank_offsets[end]

"""
    _random_candidate_owner(pool, ordinal)

Return `(rank, local_ordinal)` for a global candidate ordinal.

`rank` is zero-based, while `ordinal` and `local_ordinal` are one-based.
Ranks with no candidates have empty segments and are skipped.
"""
function _random_candidate_owner(pool::RandomCandidatePool, ordinal::Int)
    @mayassert 1 <= ordinal <= _random_candidate_count(pool)

    index = searchsortedlast(pool.rank_offsets, ordinal - 1)
    rank = index - 1
    local_ordinal = ordinal - pool.rank_offsets[index]

    rank, local_ordinal
end

"""
    _random_self_ordinal(sim, definition, pool, id)

Return the global candidate ordinal of local caller `id`, or `0` if the
caller is not in the candidate pool.

A caller can be absent because its type differs from `neighbor_type` or
because it did not pass the neighborhood filter. The caller must be local
to this rank.
"""
function _random_self_ordinal(
    sim,
    definition::RandomNeighborhood,
    pool::RandomCandidatePool,
    id::AgentID,
)
    @mayassert process_nr(id) == mpi.rank

    ordinal = 0

    if type_nr(id) == type_nr(sim, definition.neighbor_type)
        local_ordinal = _random_local_ordinal(
            pool.local_mapping, agent_nr(id),
        )

        if local_ordinal != 0
            ordinal = pool.rank_offsets[mpi.rank + 1] + local_ordinal
        end
    end

    ordinal
end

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

function _random_callers_for_type(sim, T, ::Nothing)
    indices = eachindex(readstate(sim, T))

    if has_hint(sim, T, :Immortal, :Agent)
        (agent_id(sim, AgentNr(i), T) for i in indices)
    else
        died = readdied(sim, T)
        (
            agent_id(sim, AgentNr(i), T)
            for i in indices if !died[i]
        )
    end
end

function _random_callers_for_type(sim, T, with_edge::DataType)
    tnr = type_nr(sim, T)
    (id for (id, _) in edgeread(sim, with_edge) if type_nr(id) == tnr)
end

"""
    RandomRemoteRequests

Store the requests sent to one owner rank. Each ordinal has a matching
`(caller_id, draw_position)` in `destinations`. Only the ordinals are sent;
the destinations stay on the requesting rank until the replies arrive.
Repeated draws produce separate entries in both vectors.
"""
struct RandomRemoteRequests
    # Owner-local candidate ordinals in request order.
    ordinals::Vector{Int}
    # Caller ID and draw position for each request; kept on this rank.
    destinations::Vector{Tuple{AgentID,Int}}
end

"""
    _random_stage_draws!(sim, runtime, pool, call, with_edge)

Draw a sample for each selected local caller and allocate its result
vectors. Resolve local draws immediately and group remote draws by owner
rank. The batch at index `r + 1` is for the zero-based MPI rank `r`.

Result slots for remote draws remain uninitialized until the replies are
stored by `_random_prepare!`. Callbacks must not run in between.
"""
function _random_stage_draws!(
    sim,
    runtime::RandomNeighborhoodRuntime{D,R,P},
    pool::RandomCandidatePool,
    call,
    with_edge,
) where {D,R,P}
    requests = [
        RandomRemoteRequests(Int[], Tuple{AgentID,Int}[])
        for _ in 1:mpi.size
    ]

    neighbor_ids = Dict{AgentID,Vector{AgentID}}()
    runtime.neighbor_ids = neighbor_ids
    empty!(runtime.projections)

    definition = runtime.registration.definition
    for T in unique(call)
        _random_stage_draws_for_type!(
            sim, runtime, pool, requests, neighbor_ids,
            definition.neighbor_type, T, with_edge,
        )
    end

    requests
end

function _random_stage_draws_for_type!(
    sim,
    runtime::RandomNeighborhoodRuntime{D,R,P},
    pool::RandomCandidatePool,
    requests::Vector{RandomRemoteRequests},
    neighbor_ids::Dict{AgentID,Vector{AgentID}},
    ::Type{N},
    ::Type{T},
    with_edge,
) where {D,R,P,N,T}
    definition = runtime.registration.definition
    pool_size = _random_candidate_count(pool)
    states = readstate(sim, N)

    for caller in _random_callers_for_type(sim, T, with_edge)
        self = _random_self_ordinal(sim, definition, pool, caller)
        ordinals = _random_ordinals(
            runtime.rng, pool_size, definition.count, definition.replace,
            self,
        )

        ids = Vector{AgentID}(undef, length(ordinals))
        neighbor_ids[caller] = ids

        projections = if sizeof(P) != 0
            values = Vector{P}(undef, length(ordinals))
            runtime.projections[caller] = values
            values
        else
            nothing
        end

        for (position, ordinal) in enumerate(ordinals)
            rank, local_ordinal = _random_candidate_owner(pool, ordinal)

            if rank == mpi.rank
                nr = _random_agent_nr(pool.local_mapping, local_ordinal)
                ids[position] = agent_id(sim, nr, N)
                if sizeof(P) != 0
                    projections[position] = definition.project(states[nr])
                end
            else
                batch = requests[rank + 1]
                push!(batch.ordinals, local_ordinal)
                push!(batch.destinations, (caller, position))
            end
        end
    end

    nothing
end

"""
    _random_exchange(sim, label, neighbor_type, sendbuf, recvbuf)

Exchange rank-grouped buffers and record logical item and byte counts.
The receive buffer is grouped by source rank.
"""
function _random_exchange(
    sim, label::Symbol, neighbor_type::DataType,
    sendbuf::MPI.VBuffer, recvbuf::MPI.VBuffer,
)
    _inst_phase(
        sim, label, neighbor_type; kind=:alltoallv,
        si=length(sendbuf.data), ri=length(recvbuf.data),
        sb=sizeof(sendbuf.data), rb=sizeof(recvbuf.data),
    ) do
        MPI.Alltoallv!(sendbuf, recvbuf, mpi.comm)
    end
    recvbuf.data
end

"""
    _random_make_replies(sim, runtime, pool, ordinals, neighbor_type)

Resolve owner-local ordinals in input order. For zero-byte projection
types, return only neighbor IDs and do not call `project`.
"""
function _random_make_replies(
    sim,
    runtime::RandomNeighborhoodRuntime{D,R,P},
    pool::RandomCandidatePool,
    ordinals::Vector{Int},
    ::Type{N},
) where {D,R,P,N}
    if sizeof(P) == 0
        ids = Vector{AgentID}(undef, length(ordinals))
        for i in eachindex(ordinals)
            nr = _random_agent_nr(pool.local_mapping, ordinals[i])
            ids[i] = agent_id(sim, nr, N)
        end
        ids
    else
        project = runtime.registration.definition.project
        states = readstate(sim, N)
        replies = Vector{Tuple{AgentID,P}}(undef, length(ordinals))

        for i in eachindex(ordinals)
            nr = _random_agent_nr(pool.local_mapping, ordinals[i])
            replies[i] = (agent_id(sim, nr, N), project(states[nr]))
        end
        replies
    end
end

function _random_store_reply!(runtime, caller, position, id::AgentID)
    runtime.neighbor_ids[caller][position] = id
    nothing
end

function _random_store_reply!(runtime, caller, position, reply::Tuple)
    id, projection = reply
    runtime.neighbor_ids[caller][position] = id
    runtime.projections[caller][position] = projection
    nothing
end

"""
    _random_pack_requests(requests)

Exchange per-rank request counts and build the ordinal buffers.
Only ordinals are sent; draw destinations stay on the requesting rank.
"""
function _random_pack_requests(requests::Vector{RandomRemoteRequests})
    send_counts = Cint[length(batch.ordinals) for batch in requests]
    recv_counts = MPI.Alltoall(MPI.UBuffer(send_counts, 1), mpi.comm)

    outgoing = Vector{Int}(undef, sum(send_counts))
    offset = 0
    for batch in requests
        n = length(batch.ordinals)
        copyto!(outgoing, offset + 1, batch.ordinals, 1, n)
        offset += n
    end

    incoming = Vector{Int}(undef, sum(recv_counts))
    MPI.VBuffer(outgoing, send_counts), MPI.VBuffer(incoming, recv_counts)
end

"""
    _random_prepare!(sim, runtime, call, with_edge)

Prepare complete samples before any callbacks run. All MPI ranks must
participate, even if they have no local callers or candidates.
"""
function _random_prepare!(
    sim, runtime::RandomNeighborhoodRuntime, call, with_edge,
)
    definition = runtime.registration.definition
    T = definition.neighbor_type

    _inst_phase(sim, :prepare_random, T) do
        pool, requests, sendbuf, recvbuf = _inst_phase(
            sim, :random_before_request, T,
        ) do
            pool = _random_candidate_pool(sim, definition)
            requests = _random_stage_draws!(
                sim, runtime, pool, call, with_edge,
            )
            sendbuf, recvbuf = _random_pack_requests(requests)
            pool, requests, sendbuf, recvbuf
        end

        incoming = _random_exchange(
            sim, :random_request_exchange, T, sendbuf, recvbuf,
        )

        replies = _random_make_replies(sim, runtime, pool, incoming, T)

        # Reverse the request counts to return replies in request order.
        reply_send = MPI.VBuffer(replies, recvbuf.counts)
        reply_data = similar(replies, length(sendbuf.data))
        reply_recv = MPI.VBuffer(reply_data, sendbuf.counts)
        answers = _random_exchange(
            sim, :random_reply_exchange, T, reply_send, reply_recv,
        )

        _inst_phase(sim, :random_after_reply, T; items=length(answers)) do
            destinations = Iterators.flatten(
                batch.destinations for batch in requests
            )
            @mayassert length(answers) == length(sendbuf.data)
            for ((caller, position), reply) in zip(destinations, answers)
                _random_store_reply!(runtime, caller, position, reply)
            end
        end
    end
    nothing
end

function _random_release!(runtime::RandomNeighborhoodRuntime)
    runtime.neighbor_ids = nothing
    empty!(runtime.projections)
    nothing
end

@inline function _random_neighborids(runtime, id, name::Symbol)
    neighbor_ids = runtime.neighbor_ids

    @mayassert neighbor_ids !== nothing """
    Random neighborhood $name was not prepared for this apply! call.
    """

    @mayassert haskey(neighbor_ids, id) """
    No sample was prepared for caller $id in neighborhood $name.
    """

    neighbor_ids[id]
end

@inline function _random_projections(
    runtime::RandomNeighborhoodRuntime{D,R,P},
    id,
    name::Symbol,
) where {D,R,P}
    if sizeof(P) == 0
        throw(ArgumentError(
            "Random neighborhood queries with a zero-byte projection " *
            "support only random_neighborids.",
        ))
    end

    @mayassert runtime.neighbor_ids !== nothing """
    Random neighborhood $name was not prepared for this apply! call.
    """

    @mayassert haskey(runtime.projections, id) """
    No sample was prepared for caller $id in neighborhood $name.
    """

    runtime.projections[id]
end

"""
    random_neighborids(sim, id, name)

Return the IDs of neighbors selected for agent `id` by the random
neighborhood `name`.

Use this function inside an `apply!` callback, with `name` included in
the `neighborhoods` argument. The returned vector is internal and must
not be modified.

There is no separate iterator variant: the returned vector is already
iterable and does not require collecting or allocating a new result.

See also [`RandomNeighborhood`](@ref), [`random_neighbors_iter`](@ref),
[`random_neighbors`](@ref), and [`random_neighborstates`](@ref).
"""
function random_neighborids(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    _random_neighborids(runtime, id, name)
end

"""
    random_neighborstates(sim, id, name)

Return the projections of neighbors selected for agent `id` by the
random neighborhood `name`.

Use this function inside an `apply!` callback, with `name` included in
the `neighborhoods` argument. The returned vector is internal and must
not be modified.

If the projection type has zero size, use [`random_neighborids`](@ref)
instead; this function throws an `ArgumentError`.

There is no separate iterator variant: the returned vector is already
iterable and does not require collecting or allocating a new result.

See also [`RandomNeighborhood`](@ref), [`random_neighbors_iter`](@ref),
[`random_neighbors`](@ref), and [`random_neighborids`](@ref).
"""
function random_neighborstates(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    _random_projections(runtime, id, name)
end

"""
    random_neighbors_iter(sim, id, name)

Iterate over `(neighbor_id, projection)` pairs selected for agent `id`
by the random neighborhood `name`.

Use this function inside an `apply!` callback, with `name` included in
the `neighborhoods` argument. If the projection type has zero size, use
[`random_neighborids`](@ref) instead; this function throws an
`ArgumentError`.

See also [`RandomNeighborhood`](@ref), [`random_neighbors`](@ref),
[`random_neighborids`](@ref), and [`random_neighborstates`](@ref).
"""
function random_neighbors_iter(sim, id, name::Symbol)
    runtime = getfield(sim.random_neighborhoods, name)
    projections = _random_projections(runtime, id, name)
    ids = _random_neighborids(runtime, id, name)
    zip(ids, projections)
end

"""
    random_neighbors(sim, id, name)

Return a vector of `(neighbor_id, projection)` pairs selected for agent
`id` by the random neighborhood `name`.

Use this function inside an `apply!` callback, with `name` included in
the `neighborhoods` argument. The returned vector is a new allocation.
Use [`random_neighbors_iter`](@ref) to iterate without collecting it.

If the projection type has zero size, use [`random_neighborids`](@ref)
instead; this function throws an `ArgumentError`.

See also [`RandomNeighborhood`](@ref), [`random_neighborids`](@ref), and
[`random_neighborstates`](@ref).
"""
function random_neighbors(sim, id, name::Symbol)
    collect(random_neighbors_iter(sim, id, name))
end
