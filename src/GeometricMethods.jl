export geom_neighbors, geom_neighborstates, geom_neighborids

# Return a typed iterator over exact results in the requested mode:
# Val(:id), Val(:projection), or Val(:pair). The iterator must have the
# correct element type even when empty. Neither the query nor iteration
# may communicate via MPI.
function geom_results end

# Backends that do not use transition selection keep their existing hook.
geom_prepare!(sim, runtime::NeighborhoodRuntime, call, with_edge) =
    geom_prepare!(sim, runtime)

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
    geom_neighborids(sim, id, name)

Iterate over the IDs of neighbors of agent `id` in the geometric
neighborhood `name`. If no neighbors are found, the iterator is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.
Result order is unspecified.

See also [`geom_neighborstates`](@ref), [`geom_neighbors`](@ref),
and [`apply!`](@ref).
"""
@inline geom_neighborids(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:id))

"""
    geom_neighborstates(sim, id, name)

Iterate over the projected states of neighbors of agent `id` in the
geometric neighborhood `name`. If no neighbors are found, the iterator
is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.
Result order is unspecified.

See also [`geom_neighborids`](@ref), [`geom_neighbors`](@ref),
and [`apply!`](@ref).
"""
@inline geom_neighborstates(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:projection))

"""
    geom_neighbors(sim, id, name)

Iterate over `(neighbor_id, projection)` pairs for agent `id` in the
geometric neighborhood `name`. If no neighbors are found, the iterator
is empty.

Call this function from a transition function passed to `apply!` and
include `name` in the `neighborhoods` argument to `apply!`.

The iterator is only valid until the transition function returns.
If you need the results later, call `collect` before returning.
Result order is unspecified.

See also [`geom_neighborids`](@ref), [`geom_neighborstates`](@ref),
and [`apply!`](@ref).
"""
@inline geom_neighbors(sim, id, name::Symbol) =
    _geom_query_iter(sim, id, name, Val(:pair))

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
