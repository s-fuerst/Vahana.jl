export GeometricNeighborhood

struct GeometricNeighborhood{
    S<:GeometricSpace,
    F<:Function,
    NF<:Union{Nothing,Function},
    P<:Function,
}
    # Coordinate bounds, periodicity, and distance metric.
    space::S
    # Maps a readable agent state to its position.
    posfunc::F
    # Agent types allowed to query this neighborhood.
    query_types::Vector{DataType}
    # Agent types eligible to appear as neighbors.
    neighbor_types::Vector{DataType}
    # Predicate applied before projection; nothing accepts all eligible agents.
    neighbor_filter::NF
    # Maximum distance at which a neighbor matches.
    radius::Float64
    # Target cell width for cell-based search and partitioning.
    cell_size::Float64
    # Maps an eligible neighbor's state to the value returned by a query.
    project::P
    # Explicit projection result type; nothing lets registration infer it.
    project_type::Union{Nothing,DataType}
    # Relative weight for partitioning; does not affect search results.
    weight::Float64
end

abstract type GeometricBackend end

struct GeometricRegistration{D<:GeometricNeighborhood,B<:GeometricBackend}
    # Name used to select this neighborhood in queries.
    name::Symbol
    # Neighborhood definition shared by all backends.
    definition::D
    # Selected backend and its configuration.
    backend::B
    # Common coordinate type promoted from the registered position types.
    coordinate_type::DataType
    # Projection result type, specified explicitly or inferred at registration.
    project_type::DataType
end

mutable struct NeighborhoodRuntime{R<:GeometricRegistration,P,S}
    registration::R
    # Snapshot and resources for the current apply! call.
    prepared::Union{Nothing,P}
    # Backend data derived once per simulation from the registration.
    static_data::S
end

# Model creation asks only for the field type. Simulation creation evaluates
# the value hook once per runtime. Neither hook reads agent state or calls MPI.
geom_static_type(::GeometricRegistration) = Nothing
geom_static_data(::GeometricRegistration) = nothing

function construct_geom_fields(registrations, simsymbol)
    geomsymbol = Symbol("GeomNeighborhoods_", simsymbol)
    fields = map(registrations) do registration
        R = typeof(registration)
        P = geom_prepared_type(registration)
        S = geom_static_type(registration)
        F = NeighborhoodRuntime{R,P,S}

        # Embed the registration, but defer the static-data call to construction.
        # Each simulation gets its own runtime, with no prepared snapshot yet.
        registered = QuoteNode(registration)
        :($(registration.name)::$F = $F($registered, nothing, geom_static_data($registered)))
    end

    strukt = Expr(:struct, false, geomsymbol, Expr(:block, fields...))
    eval(:(Base.@kwdef $strukt))
    geomsymbol
end

function GeometricNeighborhood(
    space::GeometricSpace,
    posfunc::Function,
    query_types,
    neighbor_types;
    neighbor_filter::Union{Nothing,Function}=nothing,
    radius::Real=1,
    cell_size::Union{Nothing,Real}=nothing,
    project::Function=identity,
    project_type::Union{Nothing,DataType}=nothing,
    weight::Real=1.0,
)
    query_types = applicable(iterate, query_types) ? query_types : [query_types]
    neighbor_types = applicable(iterate, neighbor_types) ? neighbor_types :
        [ neighbor_types ]

    search_radius = Float64(radius)
    width = if cell_size !== nothing
        explicit_width = Float64(cell_size)
        if !(isfinite(explicit_width) && explicit_width > 0)
            throw(ArgumentError("cell_size must be finite and positive."))
        end
        explicit_width
    elseif space isa GridSpace && search_radius == 0
        1.0
    else
        search_radius
    end

    GeometricNeighborhood(
        space,
        posfunc,
        query_types,
        neighbor_types,
        neighbor_filter,
        search_radius,
        width,
        project,
        project_type,
        Float64(weight),
    )
end
