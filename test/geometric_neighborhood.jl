using Vahana, StaticArrays, Test

struct A
    pos::SVector{2,Float32}
end

struct B
    pos::Tuple{Float64,Float64}
end

struct G
    pos::Tuple{Int16,Int16}
end

position(a::Union{A,B,G}) = a.pos
projection(a::Union{A,B}) = (; x=Float64(a.pos[1]))

space = ContinuousSpace([(0,10),(0,10)])

@testset "Geometric registration" begin
    types = ModelTypes() |> register_agenttype!(A) |> register_agenttype!(B)
    d = GeometricNeighborhood(space, position, A, [A, B]; project=projection)
    @test register_geom_neighborhood!(types, :nearby, d) === types
    r = only(types.geom_neighborhoods)
    # A and B use different position types, but projection gives both the same result type.
    @test r.coordinate_type === Float64
    @test r.project_type === NamedTuple{(:x,),Tuple{Float64}}
    @test_throws AssertionError register_geom_neighborhood!(types, :nearby, d)

    @test (types |> register_geom_neighborhood!(:second, d; backend=ReplicatedKDTree(leafsize=8))) === types
    @test last(types.geom_neighborhoods).backend.leafsize == 8

    # The default identity projection returns A for A and B for B, not one common type.
    identity_definition = GeometricNeighborhood(space, position, A, [A, B])
    @test_throws AssertionError register_geom_neighborhood!(types, :identity, identity_definition)

    # Hide the return type from inference to exercise the explicit project_type path.
    explicit = GeometricNeighborhood(
        space, position, A, B;
        project=a -> Base.inferencebarrier(projection(a)),
        project_type=NamedTuple{(:x,),Tuple{Float64}},
    )
    register_geom_neighborhood!(types, :explicit, explicit)
    @test last(types.geom_neighborhoods).project_type === NamedTuple{(:x,),Tuple{Float64}}

    missing = ModelTypes() |> register_agenttype!(A)
    @test_throws AssertionError register_geom_neighborhood!(missing, :missing, d)

    gridtypes = ModelTypes() |> register_agenttype!(G)
    grid = GeometricNeighborhood(GridSpace([(0,10),(0,10)]), position, G, G)
    register_geom_neighborhood!(gridtypes, :grid, grid)
    # The coordinate type comes from the Int16 position, not the grid bounds.
    @test only(gridtypes.geom_neighborhoods).coordinate_type === Int16
    @test only(gridtypes.geom_neighborhoods).project_type === G

    mixed_position(g::G) = (Int8(g.pos[1]), g.pos[2])
    mixed = GeometricNeighborhood(grid.space, mixed_position, G, G)
    @test_throws AssertionError register_geom_neighborhood!(gridtypes, :mixed, mixed)
end

@testset "Geometric neighborhood cell size" begin
    default_width = GeometricNeighborhood(space, position, A, A; radius=2)
    @test default_width.radius === 2.0
    @test default_width.cell_size === 2.0

    for width in (0.5, 2.0, 8.0)
        definition = GeometricNeighborhood(space, position, A, A; radius=2, cell_size=width)
        @test definition.radius === 2.0
        @test definition.cell_size === width
    end

    grid_space = GridSpace(((0, 9), (0, 9)))
    grid = GeometricNeighborhood(grid_space, position, G, G; radius=0)
    @test grid.radius === 0.0
    @test grid.cell_size === 1.0

    for invalid_width in (0.0, -1.0, Inf, NaN)
        @test_throws ArgumentError GeometricNeighborhood(
            space, position, A, A; cell_size=invalid_width,
        )
    end
end

@testset "NodeSharedCellList registration and geometry" begin
    types = ModelTypes() |> register_agenttype!(A) |> register_agenttype!(G)

    continuous = GeometricNeighborhood(space, position, A, A; radius=2)
    @test register_geom_neighborhood!(
        types, :default_width, continuous; backend=NodeSharedCellList(),
    ) === types
    registration = last(types.geom_neighborhoods)
    static = @inferred Vahana.geom_static_data(registration)
    @test typeof(static) === Vahana.geom_static_type(registration)
    @test registration.backend.cell_index === :auto
    @test static.layout === :dense
    @test static.geometry.cell_counts == (5, 5)
    @test_throws ArgumentError Vahana.geom_prepared_type(registration)

    explicit = GeometricNeighborhood(space, position, A, A; radius=2, cell_size=4)
    @test (types |> register_geom_neighborhood!(
        :explicit_width, explicit; backend=NodeSharedCellList(cell_index=:sparse),
    )) === types
    registration = last(types.geom_neighborhoods)
    @test registration.definition.radius === 2.0
    @test Vahana.geom_static_data(registration).geometry.cell_counts == (2, 2)

    grid_space = GridSpace(((0, 9), (0, 9)))
    grid = GeometricNeighborhood(
        grid_space, position, G, G; radius=0, cell_size=2, project=_ -> nothing,
    )
    register_geom_neighborhood!(types, :grid, grid; backend=NodeSharedCellList(cell_index=:dense))
    registration = last(types.geom_neighborhoods)
    @test registration.project_type === Nothing
    @test Vahana.geom_static_data(registration).geometry.cell_counts == (5, 5)

    for radius in (0.0, -1.0, Inf, NaN)
        invalid = GeometricNeighborhood(space, position, A, A; radius, cell_size=1.0)
        @test_throws ArgumentError register_geom_neighborhood!(
            types, :invalid_radius, invalid; backend=NodeSharedCellList(),
        )
    end

    @test_throws ArgumentError register_geom_neighborhood!(
        types, :invalid_layout, continuous; backend=NodeSharedCellList(cell_index=:other),
    )

    nonbits = GeometricNeighborhood(space, position, A, A; project=a -> [a.pos[1]])
    @test_throws ArgumentError register_geom_neighborhood!(
        types, :invalid_projection, nonbits; backend=NodeSharedCellList(),
    )
end

@testset "NodeSharedCellList static layout" begin
    auto = NodeSharedCellList()
    dense = NodeSharedCellList(cell_index=:dense)
    sparse = NodeSharedCellList(cell_index=:sparse)
    layout(backend, cells) = Vahana._node_cell_layout(backend, UInt64(cells - 1))

    @test layout(auto, 65_536) === :dense
    @test layout(auto, 65_537) === :auto
    @test layout(auto, 127_999_999) === :auto
    @test layout(auto, 128_000_000) === :auto
    @test layout(dense, 128_000_000) === :dense
    @test layout(sparse, 1) === :sparse
    @test Vahana._node_cell_layout(auto, typemax(UInt64)) === :sparse
    @test_throws ArgumentError Vahana._node_cell_layout(dense, typemax(UInt64))
end

@testset "NodeSharedCellList dense memory check" begin
    last_id = UInt64(3)
    required_bytes = 5 * sizeof(Int)
    free_bytes = 20 * required_bytes
    total_bytes = 2 * free_bytes

    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, total_bytes, free_bytes + 1)
    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, required_bytes, 0)
    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, 0, 0)

    warning = "Geometric neighborhood 'nearby' may use a significant amount of memory on this node: " *
              "at least $required_bytes bytes with the current settings, with $free_bytes bytes currently free. " *
              "To reduce memory use, increase cell_size or set cell_index=:sparse."
    @test_logs (:warn, warning) Vahana._check_dense_index_memory(
        :nearby, last_id, total_bytes, free_bytes,
    )

    too_little_ram = required_bytes - 1
    message = "Geometric neighborhood 'nearby' cannot fit in RAM on this node with the current settings. " *
              "It requires at least $required_bytes bytes, but this node reports only $too_little_ram bytes of total RAM. " *
              "Increase cell_size or set cell_index=:sparse."
    @test_throws ArgumentError(message) Vahana._check_dense_index_memory(
        :nearby, last_id, too_little_ram, 0,
    )
end

@testset "NodeSharedCellList adaptive layout" begin
    space = GridSpace(((0, 65_536),))
    geometry = Vahana.GridCellGeometry(space, 1.0)
    layout = Vahana._node_cell_layout(NodeSharedCellList(), geometry.max_cell_id)
    static_data = Vahana.NodeCellStaticData(geometry, layout)

    @test layout === :auto
    @test Vahana._node_cell_layout(static_data, 0) === :sparse
    @test Vahana._node_cell_layout(static_data, 16_384) === :sparse
    @test Vahana._node_cell_layout(static_data, 16_385) === :dense
    @test Vahana._node_cell_layout(static_data, typemax(Int)) === :dense

    dense = Vahana.NodeCellStaticData(geometry, :dense)
    sparse = Vahana.NodeCellStaticData(geometry, :sparse)
    @test Vahana._node_cell_layout(dense, 0) === :dense
    @test Vahana._node_cell_layout(sparse, typemax(Int)) === :sparse
end

@testset "Independent agents in geometric neighborhoods" begin
    types = ModelTypes() |> register_agenttype!(A, :Independent) |> register_agenttype!(B)

    overlapping = GeometricNeighborhood(space, position, A, [A, B]; project=projection)
    @test_throws ArgumentError register_geom_neighborhood!(types, :overlapping, overlapping)
    @test isempty(types.geom_neighborhoods)

    query_only = GeometricNeighborhood(space, position, A, B)
    @test register_geom_neighborhood!(types, :query_only, query_only) === types

    neighbor_only = GeometricNeighborhood(space, position, B, A)
    @test register_geom_neighborhood!(types, :neighbor_only, neighbor_only) === types
end

struct GeomTestEdge
    value::Int
end

# create_simulation currently expects edge storage methods to have been generated.
geom_test_types() = ModelTypes() |> register_agenttype!(A) |> register_edgetype!(GeomTestEdge)

const geom_model = geom_test_types() |>
    register_geom_neighborhood!(:nearby, GeometricNeighborhood(space, position, A, A)) |>
    register_geom_neighborhood!(
        :projected, GeometricNeighborhood(space, position, A, A; project=projection),
    ) |>
    create_model("GeomTestModel")
const geom_empty_model = create_model(geom_test_types(), "GeomTestEmptyModel")

# Put the literal lookup inside the function so inference sees the field name.
geom_test_nearby(sim) = sim.geom_neighborhoods.nearby

@testset "Generated geometric neighborhood fields" begin
    sim = create_simulation(geom_model)
    other = create_simulation(geom_model)
    empty_sim = create_simulation(geom_empty_model)

    @test fieldtype(typeof(sim), :geom_neighborhoods) === typeof(sim.geom_neighborhoods)
    nearby = @inferred geom_test_nearby(sim)
    @test fieldtype(typeof(nearby), :static_data) === Nothing
    @test nearby.static_data === nothing
    @test nearby !== other.geom_neighborhoods.nearby
    @test nearby.prepared === nothing
    @test other.geom_neighborhoods.nearby.prepared === nothing
    @test isempty(propertynames(empty_sim.geom_neighborhoods))
end

@testset "Copying geometric simulations" begin
    sim = create_simulation(geom_model)
    add_agent!(sim, A(SVector(1f0, 2f0)))
    finish_init!(sim)

    copied = copy_simulation(sim)
    @test copied.geom_neighborhoods.nearby !== sim.geom_neighborhoods.nearby
    @test copied.geom_neighborhoods.nearby.prepared === nothing
    finish_simulation!(copied)
    finish_simulation!(sim)

    # Even without registered neighborhoods, copying during a transition is invalid.
    empty_sim = create_simulation(geom_empty_model)
    add_agent!(empty_sim, A(SVector(1f0, 2f0)))
    finish_init!(empty_sim)
    apply!(empty_sim, A, A, A) do state, _, current_sim
        @test_throws ErrorException("Cannot copy a simulation during a transition.") copy_simulation(current_sim)
        state
    end
    finish_simulation!(empty_sim)
end
