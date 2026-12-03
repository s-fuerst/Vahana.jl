export RandomNeighborhood

"""
    RandomNeighborhood(
        neighbor_type;
        count, neighbor_filter=nothing, project=identity,
        project_type=nothing, replace=false, rng=nothing,
    )

Define a random sample from the registered agent type `neighbor_type`.
`count` is the nonnegative number of requested draws per caller.

`neighbor_filter` selects eligible candidate states. `project` maps each
selected state to its returned value. The projection result must have a concrete isbits type; provide
`project_type` if it cannot be inferred.

With `replace=true`, candidates may be drawn more than once. The caller
is excluded from its own sample.

`rng` is an optional random generator template. Each simulation copies the
template and advances only its own generator. With `rng=nothing`, each
simulation receives a fresh generator. Copying a simulation independently
copies its current generator state.

A fixed seed makes results reproducible for the same rank layout and
traversal order, not necessarily after changing the rank count or agent
partitioning. For MPI runs, use distinct seeds on different ranks.
"""
struct RandomNeighborhood{
    NF<:Union{Nothing,Function},
    P<:Function,
    R<:Union{Nothing,Random.AbstractRNG},
}
    # Agent type eligible to appear as a neighbor.
    neighbor_type::DataType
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
    # Template copied into each simulation, or nothing for a fresh RNG.
    rng::R
end

struct RandomRegistration{D<:RandomNeighborhood}
    # Name used to select this neighborhood.
    name::Symbol
    # Registered random neighborhood definition.
    definition::D
end

mutable struct RandomNeighborhoodRuntime{D<:RandomRegistration,R,P}
    # Registration shared by simulations of the same model.
    registration::D
    # Simulation-local random generator.
    rng::R
    # Drawn IDs per caller, or nothing if not prepared.
    neighbor_ids::Union{Nothing,Dict{AgentID,Vector{AgentID}}}
    # Projected values per caller; empty for zero-byte projections.
    projections::Dict{AgentID,Vector{P}}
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
        F = RandomNeighborhoodRuntime{D,R,P}

        registered = QuoteNode(registration)
        :($(registration.name)::$F = $F(
            $registered,
            _random_rng($registered),
            nothing,
            Dict{AgentID,Vector{$P}}(),
        ))
    end

    strukt = Expr(:struct, false, randomsymbol, Expr(:block, fields...))
    eval(:(Base.@kwdef $strukt))
    randomsymbol
end

function RandomNeighborhood(
    neighbor_type::DataType;
    count::Integer,
    neighbor_filter::Union{Nothing,Function}=nothing,
    project::Function=identity,
    project_type::Union{Nothing,DataType}=nothing,
    replace::Bool=false,
    rng::Union{Nothing,Random.AbstractRNG}=nothing,
)
    if count < 0
        throw(ArgumentError("count must be nonnegative"))
    end

    projection_type = if project_type === nothing
        Core.Compiler.return_type(project, Tuple{neighbor_type})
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
        neighbor_type,
        Int(count),
        neighbor_filter,
        project,
        projection_type,
        replace,
        rng,
    )
end
