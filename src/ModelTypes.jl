export ModelTypes
export register_agenttype!, register_edgetype!, register_param!, register_global!
export register_geom_neighborhood!
export register_random_neighborhood!


Base.@kwdef struct Param{T}
    name::Symbol
    default_value::T
end

Base.@kwdef struct Global{T}
    name::Symbol
    init_value::T
end

#Param(name, default::T) where T = Param{T}(name, default, default)


"""
    ModelTypes

This struct stores all (internal) information about the agent and edge
types of the model and is therefore the starting point of the model
definition. 

Call the ModelType constructor without parameters, and then use the
created object as the first parameter in [`register_agenttype!`](@ref)
and [`register_edgetype!`](@ref), whereby the |> operator can be used to
concatenate these registrations.

See also [`create_model`](@ref),
"""
Base.@kwdef struct ModelTypes
    edges_attr = Dict{DataType, Dict{Symbol, Any}}()
    edges_types = Vector{DataType}()
    nodes_attr = Dict{DataType, Dict{Symbol, Any}}()
    nodes_types = Vector{DataType}()
    nodes_type2id::Dict{DataType, TypeID} = Dict{DataType, TypeID}()
    nodes_id2type::Vector{DataType} = Vector{DataType}(undef, MAX_TYPES)
    params::Vector{Param} = Vector{Param}()
    globals::Vector{Global} = Vector{Global}()
    geom_neighborhoods::Vector{GeometricRegistration} = GeometricRegistration[]
    # Registered random neighborhood definitions.
    random_neighborhoods::Vector{RandomRegistration} = RandomRegistration[]
    assymbol::Dict{DataType, Symbol} = Dict{DataType, Symbol}()
end

"""
    Model

A Model instance is created by [`create_model`](@ref) and can then be
used to create one or multiple simulations via [`create_simulation`](@ref).
"""
struct Model
    types::ModelTypes
    name::String
    immortal::Vector{Bool}
end

"""
    register_agenttype!(types::ModelTypes, ::Type{T}, [hints...]) 

Register an additional agent type to `types`. 

An agent type is a struct that define the state space for agents of type `T`.
These structs must be "bits types", meaning the type is immutable and
contains only primitive types and other bits types.

By default, it is assumed that an agent can die (be removed from the
simulation) by returning `nothing` in the transition function (see
[`apply!`](@ref). In the case that agents are never removed, the hint
:Immortal can be given to improve the performance of the simulation.

If agents of this type never access the state of other agents of the
same type in a transition function (e.g., via agentstate or neighborstates
calls), then the :Independent hint can be given. This avoids
unnecessary copies of the agents.

A pipeable version of `register_agenttype!` is also available,
enabling the construction of a Model via a sequence of `register_*`
calls. This pipeline starts with `ModelTypes()` as the source and
terminates in the [`create_model`](@ref) function as the destination.

See also [`add_agent!`](@ref) and [`add_agents!`](@ref) 
"""
function register_agenttype!(types::ModelTypes, ::Type{T}, hints...) where T
    @assert !(Symbol(T) in types.nodes_types) "Type $T is already registered"
    @assert isbitstype(T) "Agenttypes $T must be bitstypes"
    type_number = length(types.nodes_type2id) + 1
    @assert type_number < MAX_TYPES "Can not add new type, 
                                maximal number of types already registered"
    push!(types.nodes_types, T)
    types.nodes_type2id[T] = type_number
    types.assymbol[T] = Symbol(T)
    types.nodes_id2type[type_number] = T

    types.nodes_attr[T] = Dict{Symbol,Any}()

    hints = Set{Symbol}(hints)
    for hint in hints
        @assert hint in [:Immortal, :Independent] """\n
        The agent type hint $hint is unknown for type $T. The following hints are
        supported: 
            :Immortal
            :Independent
        """
    end

    types.nodes_attr[T][:hints] = hints
    
    types
end

register_agenttype!(t::Type{T}) where T = types -> register_agenttype!(types, t) 

register_agenttype!(t::Type{T}, hints...; kwargs...) where T =
    types -> register_agenttype!(types, t, hints...; kwargs...) 


"""
    register_edgetype!(types::ModelTypes, ::Type{T}, [hints...; kwargs...])  

Register an additional edge type to `types`. 

An edge type T is a structure that defines the state (field) of
[`Edge{T}`](@ref).  These structs must be "bit types", that is, the
type is immutable and contains only primitive types and other bit
types. Often these types T are stateless, in which case they are used
as a tag to distinguish between the existing types of edges of the
model.

The internal data structures used to store the graph in memory can be modified by 
the hints parameters:

- `:IgnoreFrom`: The ID of the source agent is not stored. This
  implies that the state of the agents on the source of the edge is
  not accessible via e.g. the [`neighborstates`](@ref) function.
- `:Stateless`: Store only the ID of the source agent. 
- `:SingleType`: All target agents have the same type, needs also keyword
  `target` (see below).
- `:SingleEdge`: Each agent can be the target for max. one edge.
- `:IgnoreSourceState`: The ID of the source agent is not used to
  access the state of the agent with this ID.
- `:NumEdgesOnly`: Combines `:IgnoreFrom` and `:Stateless`
- `:HasEdgeOnly`: Combines `:IgnoreFrom`, `:Stateless` and `:SingleEdge`

If `:SingleType` is set, the keyword argument `target` must be
added. The value of this argument must be the type of the target
node. If the `target` keyword exists, but the `:SingleType` hint is
not explicitly specified, it will be set implicitly

If it is known how many agents of this type exist, this can also be
specified via the optional `size` keyword. This can improve
performance, but can also increase the memory usage.

A pipeable version of `register_edgetype!` is also available,
enabling the construction of a Model via a sequence of `register_*`
calls. This pipeline starts with `ModelTypes()` as the source and
terminates in the [`create_model`](@ref) function as the destination.

See also [Edge Hints](./performance.md#Edge-Hints), [`add_edge!`](@ref) and 
[`add_edges!`](@ref) 
"""
function register_edgetype!(types::ModelTypes, ::Type{T}, hints...;
                     kwargs...)  where T
    @assert !(T in types.edges_types) "Type $T is already registered"
    @assert isbitstype(T) "Edgetypes $T must be bitstypes"
    push!(types.edges_types, T)
    types.edges_attr[T] = kwargs
    types.assymbol[T] = Symbol(T)
    hints = Set{Symbol}(hints)
    for hint in hints
        @assert hint in [:Stateless, :IgnoreFrom, :SingleEdge, :SingleType,
                         :NumEdgesOnly, :HasEdgeOnly, :IgnoreSourceState] """

        The edge type hint $hint is unknown for type $T. The following hints are
        supported: 
            :Stateless
            :IgnoreFrom
            :SingleEdge
            :SingleType  
            :NumEdgesOnly (which is equal to :Stateless & :IgnoreFrom)
            :HasEdgeOnly (which is equal to :Stateless & :IgnoreFrom & :SingleEdge)
            :IgnoreSourceState
    
        """
    end
    if :NumEdgesOnly in hints
        union!(hints, Set([:Stateless, :IgnoreFrom]))
    end
    if :HasEdgeOnly in hints
        union!(hints, Set([:Stateless, :IgnoreFrom, :SingleEdge]))
    end
    if :SingleType in hints
        @assert haskey(kwargs, :target) """

        For type $T the :SingleType hint is set, but in this
        case the agent type must also be specified via the
        target keyword.

        """
    end
    if haskey(kwargs, :target) && !(:SingleType in hints)
        if ! config.quiet
            @rootonly printstyled("""

            Since the `target` keyword exists for type $T, the :SingleType hint is added for this type.

            """; color = :red)
        end

        push!(hints, :SingleType)
    end
    if fieldcount(T) == 0 && !(:Stateless in hints)
        if config.detect_stateless
            union!(hints, Set([:Stateless]))
        elseif ! config.quiet
            @rootonly printstyled("""

        Edgetype $T is a struct without any field, so you can increase the
        performance by setting the :Stateless hint. You can also
        calling detect_stateless() before calling register_edgetype!, 
        then the :Stateless hint will be set automatically for structs without
        a field.

        """; color = :red)
        end
    end
    @assert !(:SingleType in hints && :SingleEdge in hints &&
        !(:Stateless in hints && :IgnoreFrom in hints)) """\n
        The hints :SingleEdge and :SingleType can be only combined
        when the type $T has also the hints :Stateless and :IgnoreFrom.
        """
    
    types.edges_attr[T][:hints] = hints
    types
end

register_edgetype!(t::Type{T}, props...; kwargs...) where T =
    types -> register_edgetype!(types, t, props...; kwargs...) 

has_hint(sim, T::DataType, hint::Symbol, ge = :Edge) =
    has_hint(sim.typeinfos, T, hint, ge)

has_hint(types::ModelTypes, T::DataType, hint::Symbol, ge = :Edge) =
    if ge == :Edge
        hint in types.edges_attr[T][:hints]
    elseif ge == :Agent
        hint in types.nodes_attr[T][:hints]
    else
        @error "Unknown graph element, use :Agent or :Edge"
    end

"""
    register_param!(types::ModelTypes, name::Symbol, default_value::T)

There are two ways to set up parameters for a simulation. Either the
instance of a struct defined by the modeler must be passed via the `param`
argument to [`create_simulation`](@ref), or the individual parameters
are passed using `register_param!` before [`create_model`](@ref) is
called. The parameters can also be set after
[`create_simulation`](@ref) and before [`finish_init!`](@ref) is
called.

A pipeable version of `register_param!` is also available,
enabling the construction of a Model via a sequence of `register_*`
calls. This pipeline starts with `ModelTypes()` as the source and
terminates in the [`create_model`](@ref) function as the destination.
"""
function register_param!(types::ModelTypes, name::Symbol, default_value::T) where T
    push!(types.params, Param{T}(name, default_value))
    types
end

register_param!(name, default_value::T) where T =
    types -> register_param!(types, name, default_value) 

"""
    register_global!(types::ModelTypes, name::Symbol, default_value::T)

There are two ways to set up globals for a simulation. Either the
instance of a struct defined by the modeler must be passed via the `globals`
argument to [`create_simulation`](@ref), or the individual parameters
are passed using `register_global!` before [`create_model`](@ref) is
called. 

A pipeable version of `register_global!` is also available,
enabling the construction of a Model via a sequence of `register_*`
calls. This pipeline starts with `ModelTypes()` as the source and
terminates in the [`create_model`](@ref) function as the destination.
"""
function register_global!(types::ModelTypes, name::Symbol, init_value::T) where T
    push!(types.globals, Global{T}(name, init_value))
    types
end

register_global!(name, init_value::T) where T =
    types -> register_global!(types, name, init_value) 

"""
    register_geom_neighborhood!(
        types, name, definition; backend=ReplicatedKDTree(),
    )
    register_geom_neighborhood!(
        types, name, space, query_types, neighbor_types;
        backend=ReplicatedKDTree(), kwargs...,
    )

Register a geometric neighborhood under the symbol `name` and return `types`.

The first form registers a [`GeometricNeighborhood`](@ref) definition.
The second constructs one from `space`, `query_types`, `neighbor_types`, and
the optional keyword arguments described below. Register all involved agent
types first, and register the neighborhood before calling
[`create_model`](@ref).

The optional `backend` selects the search implementation and defaults to
[`ReplicatedKDTree`](@ref). It can be specified with either form.

In the second form, `position_func` maps an agent state to its position and
defaults to `state -> state.pos`. The optional `neighbor_filter` selects
eligible neighbor states; by default, no filter is applied. The `radius`
sets the maximum neighbor distance and defaults to `1`.

The optional `project` function maps an eligible neighbor state to the
value returned by a query. It defaults to `identity`. If a common concrete
projection result type cannot be inferred, it can be specified with
`project_type`.

The optional `cell_size` sets the target cell width for cell-based search.
By default, it is set to `radius`, or to `1` for a zero-radius grid
neighborhood. The optional `weight` sets a relative partitioning weight
and does not change query results. It defaults to `1.0`. These options are
passed to the [`GeometricNeighborhood`](@ref) constructor.

A pipeable version of `register_geom_neighborhood!` is also available,
enabling the construction of a Model via a sequence of `register_*`
calls. This pipeline starts with `ModelTypes()` as the source and
terminates in the [`create_model`](@ref) function as the destination.

See also [`GeometricNeighborhood`](@ref) and [`apply!`](@ref).
"""
function register_geom_neighborhood!(
    types::ModelTypes,
    name::Symbol,
    definition::T;
    backend::GeometricBackend=ReplicatedKDTree(),
) where {T<:GeometricNeighborhood}
    @assert !(name in (registration.name for registration in types.geom_neighborhoods)) (
        "Geometric neighborhood $name is already registered"
    )
    @assert !(name in (
        registration.name for registration in types.random_neighborhoods
    )) "Neighborhood $name is already registered as random"

    inferred_type(f, agent_type) =
        Core.Compiler.return_type(f, Tuple{agent_type})

    agent_types = unique(vcat(
        definition.query_types,
        definition.neighbor_types,
    ))

    coordinate_types = DataType[]
    supported_coordinates = definition.space isa GridSpace ?
        SupportedGridCoordinate : SupportedContinuousCoordinate

    for agent_type in agent_types
        @assert agent_type in types.nodes_types (
            "Agent type $agent_type is not registered"
        )

        if agent_type in definition.query_types &&
           agent_type in definition.neighbor_types &&
           has_hint(types, agent_type, :Independent, :Agent)
            throw(ArgumentError(
                "Geometric neighborhood $name cannot use :Independent agent type " *
                "$agent_type as both a query and a neighbor type."
            ))
        end

        position_type = inferred_type(definition.position_func, agent_type)

        @assert isconcretetype(position_type) (
            "Cannot infer position type for $agent_type in neighborhood $name"
        )

        coordinate_type = eltype(position_type)

        @mayassert !(position_type <: Tuple) ||
            all(T -> T === coordinate_type, fieldtypes(position_type)) """
        All coordinates returned by position_func for $agent_type in \
        neighborhood $name must have the same type.
        """

        @assert coordinate_type <: supported_coordinates (
            "Unsupported coordinate type $coordinate_type in neighborhood $name"
        )

        push!(coordinate_types, coordinate_type)
    end

    coordinate_type = promote_type(coordinate_types...)

    @assert isconcretetype(coordinate_type) (
        "Cannot determine coordinate type for neighborhood $name"
    )

    project_type = definition.project_type

    if project_type === nothing
        project_types = unique([
            inferred_type(definition.project, agent_type)
            for agent_type in definition.neighbor_types
        ])

        @assert length(project_types) == 1 && isconcretetype(only(project_types)) (
            "Cannot infer a common concrete projection type for neighborhood $name; " *
            "specify project_type"
        )

        project_type = only(project_types)
    end

    registration = GeometricRegistration(
        name,
        definition,
        backend,
        coordinate_type,
        project_type,
    )
    geom_validate_backend(registration)
    push!(types.geom_neighborhoods, registration)

    types
end

register_geom_neighborhood!(
    name::Symbol, definition::T; kwargs...
) where {T<:GeometricNeighborhood} =
    types -> register_geom_neighborhood!(types, name, definition; kwargs...)

function register_geom_neighborhood!(
    types::ModelTypes,
    name::Symbol,
    space::GeometricSpace,
    query_types,
    neighbor_types;
    backend::GeometricBackend=ReplicatedKDTree(),
    kwargs...,
)
    definition = GeometricNeighborhood(
        space, query_types, neighbor_types; kwargs...,
    )
    register_geom_neighborhood!(types, name, definition; backend)
end

register_geom_neighborhood!(
    name::Symbol,
    space::GeometricSpace,
    query_types,
    neighbor_types;
    kwargs...,
) = types -> register_geom_neighborhood!(
    types, name, space, query_types, neighbor_types; kwargs...,
)

"""
    register_random_neighborhood!(types, name, definition)
    register_random_neighborhood!(types, name, neighbor_types; kwargs...)

Register a random neighborhood under `name` and return `types`.

The first form registers a `RandomNeighborhood` definition. The second
constructs one from `neighbor_types` and the constructor keyword arguments.
Register all candidate agent types first, and register the neighborhood
before calling `create_model`.

Neighborhood names must be unique across random and geometric neighborhoods.
Both forms also have pipeable variants without the `types` argument.

See also [`RandomNeighborhood`](@ref) and [`apply!`](@ref).
"""
function register_random_neighborhood!(
    types::ModelTypes,
    name::Symbol,
    definition::RandomNeighborhood,
)
    @assert !(name in (
        registration.name for registration in types.random_neighborhoods
    )) "Random neighborhood $name is already registered"

    @assert !(name in (
        registration.name for registration in types.geom_neighborhoods
    )) "Neighborhood $name is already registered as geometric"

    for agent_type in definition.neighbor_types
        @assert agent_type in types.nodes_types (
            "Agent type $agent_type is not registered"
        )
    end

    push!(
        types.random_neighborhoods,
        RandomRegistration(name, definition),
    )

    types
end

register_random_neighborhood!(
    name::Symbol,
    definition::RandomNeighborhood,
) = types -> register_random_neighborhood!(types, name, definition)

function register_random_neighborhood!(
    types::ModelTypes,
    name::Symbol,
    neighbor_types::Union{DataType,Tuple,AbstractVector};
    kwargs...,
)
    definition = RandomNeighborhood(neighbor_types; kwargs...)
    register_random_neighborhood!(types, name, definition)
end

register_random_neighborhood!(
    name::Symbol,
    neighbor_types::Union{DataType,Tuple,AbstractVector};
    kwargs...,
) = types -> register_random_neighborhood!(
    types, name, neighbor_types; kwargs...,
)


