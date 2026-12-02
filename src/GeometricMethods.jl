export geom_neighbors, geom_neighbors_iter
export geom_neighborstates, geom_neighborstates_iter
export geom_neighborids, geom_neighborids_iter

# Return a typed iterator over exact results in the requested mode:
# Val(:id), Val(:projection), or Val(:pair). The iterator must have the
# correct element type even when empty. Neither the query nor iteration
# may communicate via MPI.
function geom_results end

@inline function _geom_query_iter(sim, id, name::Symbol, mode)
    runtime = getfield(sim.geom_neighborhoods, name)

    @mayassert runtime.prepared !== nothing """
    Geometric neighborhood $name was not prepared for this apply! call.
    """

    definition = runtime.registration.definition
    agent_type = type_of(sim, id)

    @mayassert agent_type in definition.query_types """
    Agent type $agent_type cannot query geometric neighborhood $name.
    """

    state = agentstate(sim, id, agent_type)
    position = definition.position_func(state)
    geom_results(runtime, id, position, mode)
end

"""
    geom_neighborids_iter(sim, id, name)

Iterate over the IDs of neighbors of agent `id` in the geometric
neighborhood `name`.

If no neighbors are found, the result is an empty iterator.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborstates_iter`](@ref), [`geom_neighbors_iter`](@ref),
[`geom_neighborids`](@ref), [`geom_neighborstates`](@ref),
[`geom_neighbors`](@ref), [`apply!`](@ref).
"""
@inline geom_neighborids_iter(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:id))

"""
    geom_neighborstates_iter(sim, id, name)

Iterate over the projected states of neighbors of agent `id` in the
geometric neighborhood `name`.

If no neighbors are found, the result is an empty iterator.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborids_iter`](@ref), [`geom_neighbors_iter`](@ref),
[`geom_neighborids`](@ref), [`geom_neighborstates`](@ref),
[`geom_neighbors`](@ref), [`apply!`](@ref).
"""
@inline geom_neighborstates_iter(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:projection))

"""
    geom_neighbors_iter(sim, id, name)

Iterate over `(neighbor_id, projection)` pairs for agent `id` in the
geometric neighborhood `name`.

If no neighbors are found, the result is an empty iterator.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborids_iter`](@ref), [`geom_neighborstates_iter`](@ref),
[`geom_neighborids`](@ref), [`geom_neighborstates`](@ref),
[`geom_neighbors`](@ref), [`apply!`](@ref).
"""
@inline geom_neighbors_iter(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:pair))

"""
    geom_neighborids(sim, id, name)

Return a vector containing the IDs of neighbors of agent `id` in the
geometric neighborhood `name`.

If no neighbors are found, the result is an empty vector.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborids_iter`](@ref), [`geom_neighborstates_iter`](@ref),
[`geom_neighbors_iter`](@ref), [`geom_neighborstates`](@ref),
[`geom_neighbors`](@ref), [`apply!`](@ref).
"""
@inline geom_neighborids(sim, id, name::Symbol) =
    collect(geom_neighborids_iter(sim, id, name))

"""
    geom_neighborstates(sim, id, name)

Return a vector containing the projected states of neighbors of agent `id`
in the geometric neighborhood `name`.

If no neighbors are found, the result is an empty vector.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborids_iter`](@ref), [`geom_neighborstates_iter`](@ref),
[`geom_neighbors_iter`](@ref), [`geom_neighborids`](@ref),
[`geom_neighbors`](@ref), [`apply!`](@ref).
"""
@inline geom_neighborstates(sim, id, name::Symbol) =
    collect(geom_neighborstates_iter(sim, id, name))

"""
    geom_neighbors(sim, id, name)

Return a vector containing `(neighbor_id, projection)` pairs for agent `id`
in the geometric neighborhood `name`.

If no neighbors are found, the result is an empty vector.

Use this function only inside an `apply!` callback, with `name` included
in the `neighborhoods` argument of that `apply!` call. The result order
is unspecified.

# See also
[`geom_neighborids_iter`](@ref), [`geom_neighborstates_iter`](@ref),
[`geom_neighbors_iter`](@ref), [`geom_neighborids`](@ref),
[`geom_neighborstates`](@ref), [`apply!`](@ref).
"""
@inline geom_neighbors(sim, id, name::Symbol) =
    collect(geom_neighbors_iter(sim, id, name))

# Optional helpers for backend preparation; not part of the backend contract.

# Collect one local neighbor type before transition callbacks run. The three
# vectors share a batch index, which need not equal the original agent slot.
# An identity projection may alias read.state: the backend must not mutate it
# and must copy it if that storage can change during the query phase.
function geom_collect_local_neighbors(sim, registration, ::Type{T}) where {T}
    definition = registration.definition
    N = length(definition.space.bounds)
    V = SVector{N,registration.coordinate_type}
    P = registration.project_type
    read = simfield(sim, T).read
    agent_type_id = typeid(sim, T)

    if has_hint(sim, T, :Immortal, :Agent)
        _geom_collect_immortal_neighbors(read.state, agent_type_id, definition, V, P)
    else
        _geom_collect_mortal_neighbors(read, agent_type_id, definition, V, P)
    end
end

function _geom_collect_mortal_neighbors(
    read, agent_type_id, definition, ::Type{V}, ::Type{P},
) where {V,P}
    positions = V[]
    ids = AgentID[]
    projections = P[]
    filter = definition.neighbor_filter

    if filter === nothing
        capacity = length(read.state)
        sizehint!(positions, capacity)
        sizehint!(ids, capacity)
        sizehint!(projections, capacity)
    end

    for i in eachindex(read.state)
        if !read.died[i]
            state = read.state[i]
            if filter === nothing || filter(state)
                push!(positions, definition.position_func(state))
                push!(ids, agent_id(agent_type_id, AgentNr(i)))
                push!(projections, definition.project(state))
            end
        end
    end
    (positions, ids, projections)
end

function _geom_collect_immortal_neighbors(
    states::Vector{T}, agent_type_id, definition, ::Type{V}, ::Type{P},
) where {T,V,P}
    filter = definition.neighbor_filter
    project = definition.project
    base_id = agent_id(agent_type_id, AgentNr(0))

    if filter === nothing
        positions = V[definition.position_func(state) for state in states]
        ids = collect(base_id .+ (1:length(states)))
        projections = if project === identity && T === P
            states
        else
            P[project(state) for state in states]
        end
    else
        positions = V[]
        ids = AgentID[]
        projections = P[]
        for i in eachindex(states)
            state = states[i]
            if filter(state)
                push!(positions, definition.position_func(state))
                push!(ids, base_id + i)
                push!(projections, project(state))
            end
        end
    end
    (positions, ids, projections)
end
