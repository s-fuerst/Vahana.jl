using Vahana, StaticArrays, Test

include("node_cell_fixtures.jl")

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
    d = GeometricNeighborhood(space, A, [A, B]; project=projection)
    @test register_geom_neighborhood!(types, :nearby, d) === types
    r = only(types.geom_neighborhoods)
    # A and B use different position types, but projection gives both the same result type.
    @test r.coordinate_type === Float64
    @test r.project_type === NamedTuple{(:x,),Tuple{Float64}}
    @test_throws AssertionError register_geom_neighborhood!(types, :nearby, d)

    @test (types |> register_geom_neighborhood!(
        :second, d; backend=NodeSharedCellList(cell_size_factor=8),
    )) === types
    @test last(types.geom_neighborhoods).backend.cell_size_factor === 8.0

    # The default identity projection returns A for A and B for B, not one common type.
    identity_definition = GeometricNeighborhood(space, A, [A, B])
    @test_throws AssertionError register_geom_neighborhood!(types, :identity, identity_definition)

    # Hide the return type from inference to exercise the explicit project_type path.
    explicit = GeometricNeighborhood(
        space, A, B;
        project=a -> Base.inferencebarrier(projection(a)),
        project_type=NamedTuple{(:x,),Tuple{Float64}},
    )
    register_geom_neighborhood!(types, :explicit, explicit)
    @test last(types.geom_neighborhoods).project_type === NamedTuple{(:x,),Tuple{Float64}}

    missing = ModelTypes() |> register_agenttype!(A)
    @test_throws AssertionError register_geom_neighborhood!(missing, :missing, d)

    gridtypes = ModelTypes() |> register_agenttype!(G)
    grid = GeometricNeighborhood(GridSpace([(0,10),(0,10)]), G, G)
    register_geom_neighborhood!(gridtypes, :grid, grid)
    # The coordinate type comes from the Int16 position, not the grid bounds.
    @test only(gridtypes.geom_neighborhoods).coordinate_type === Int16
    @test only(gridtypes.geom_neighborhoods).project_type === G

    mixed_position(g::G) = (Int8(g.pos[1]), g.pos[2])
    mixed = GeometricNeighborhood(
        grid.space, G, G; position_func=mixed_position,
    )
    @test_throws AssertionError register_geom_neighborhood!(gridtypes, :mixed, mixed)
end

@testset "Register geometric neighborhood without a definition" begin
    types = ModelTypes() |> register_agenttype!(A)

    @test register_geom_neighborhood!(types, :direct, space, A, A) === types
    direct = only(types.geom_neighborhoods)
    default_backend = mpi.size == 1 ? SingleRankCellList : NodeSharedCellList
    @test direct.backend isa default_backend
    @test direct.backend.cell_size_factor === 1.0
    @test direct.definition.position_func(A(SVector(1f0, 2f0))) ==
          SVector(1f0, 2f0)

    @test register_geom_neighborhood!(types, :definition, direct.definition) ===
          types
    @test last(types.geom_neighborhoods).backend isa default_backend

    position_func = a -> reverse(a.pos)
    @test (types |> register_geom_neighborhood!(
        :piped, space, A, A;
        position_func, radius=2, project=projection,
        backend=NodeSharedCellList(cell_index=:sparse),
    )) === types
    piped = last(types.geom_neighborhoods)
    @test piped.definition.position_func === position_func
    @test piped.definition.radius == 2.0
    @test piped.definition.project === projection
    @test piped.backend isa NodeSharedCellList
    @test piped.backend.cell_index === :sparse
end

@testset "NodeSharedCellList cellsize factor validation" begin
    types = ModelTypes() |> register_agenttype!(A)
    for invalid_factor in (0.0, -1.0, Inf, NaN)
        @test_throws ArgumentError register_geom_neighborhood!(
            types, :invalid_factor, space, A, A;
            backend=NodeSharedCellList(cell_size_factor=invalid_factor),
        )
    end
end

@testset "NodeSharedCellList registration and geometry" begin
    types = ModelTypes() |> register_agenttype!(A) |> register_agenttype!(G)

    continuous = GeometricNeighborhood(space, A, A; radius=2)
    @test register_geom_neighborhood!(
        types, :default_width, continuous; backend=NodeSharedCellList(),
    ) === types
    registration = last(types.geom_neighborhoods)
    static = @inferred Vahana.geom_static_data(registration)
    @test typeof(static) === Vahana.geom_static_type(registration)
    expected = Set((dx, dy) for dx in -1:1 for dy in -1:1)
    @test Set(static.stencil) == expected
    @test registration.backend.cell_index === :auto
    @test static.layout === :dense
    @test static.geometry.cell_counts == (4, 4)
    @test static.cuts == Vahana._node_cell_cuts(UInt64(15), mpi.shmsize)

    explicit = GeometricNeighborhood(space, A, A; radius=2)
    @test (types |> register_geom_neighborhood!(
        :explicit_width, explicit;
        backend=NodeSharedCellList(cell_index=:sparse, cell_size_factor=2),
    )) === types
    registration = last(types.geom_neighborhoods)
    @test registration.definition.radius === 2.0
    @test Vahana.geom_static_data(registration).geometry.cell_counts == (2, 2)

    grid_space = GridSpace(((0, 9), (0, 9)))
    grid = GeometricNeighborhood(
        grid_space, G, G; radius=0, project=_ -> nothing,
    )
    register_geom_neighborhood!(types, :default_grid, grid)
    registration = last(types.geom_neighborhoods)
    @test Vahana.geom_static_data(registration).geometry.cell_counts == (10, 10)

    register_geom_neighborhood!(
        types, :grid, grid;
        backend=NodeSharedCellList(cell_index=:dense, cell_size_factor=2),
    )
    registration = last(types.geom_neighborhoods)
    @test registration.project_type === Nothing
    static = @inferred Vahana.geom_static_data(registration)
    @test typeof(static) === Vahana.geom_static_type(registration)
    @test static.geometry.cell_counts == (5, 5)
    @test static.stencil == [(0, 0)]

    for radius in (0.0, -1.0, Inf, NaN)
        invalid = GeometricNeighborhood(space, A, A; radius)
        @test_throws ArgumentError register_geom_neighborhood!(
            types, :invalid_radius, invalid; backend=NodeSharedCellList(),
        )
    end

    @test_throws ArgumentError register_geom_neighborhood!(
        types, :invalid_layout, continuous; backend=NodeSharedCellList(cell_index=:other),
    )

    nonbits = GeometricNeighborhood(space, A, A; project=a -> [a.pos[1]])
    @test_throws ArgumentError register_geom_neighborhood!(
        types, :invalid_projection, nonbits; backend=NodeSharedCellList(),
    )
end

@testset "NodeSharedCellList continuous cell size adjustment" begin
    types = ModelTypes() |> register_agenttype!(A)
    domain = ContinuousSpace(
        ((0.0, 1000.0), (0.0, 1000.0)); periodic=true,
    )
    definition = GeometricNeighborhood(
        domain, A, A; radius=1.0,
    )

    for (name, adjust, cells, offsets) in (
        (:adjusted, true, 1999, 25),
        (:original, false, 2000, 37),
    )
        register_geom_neighborhood!(
            types, name, definition;
            backend=NodeSharedCellList(
                cell_size_factor=0.5, adjust_cell_size=adjust,
            ),
        )
        static = Vahana.geom_static_data(last(types.geom_neighborhoods))
        @test static.geometry.cell_counts == (cells, cells)
        @test length(static.stencil) == offsets
    end
end

@testset "NodeSharedCellList static layout" begin
    auto = NodeSharedCellList()
    dense = NodeSharedCellList(cell_index=:dense)
    sparse = NodeSharedCellList(cell_index=:sparse)
    layout(backend, cells) = Vahana._node_cell_layout(backend, UInt64(cells - 1))

    @test layout(auto, 1_000_000) === :dense
    @test layout(auto, 1_000_001) === :auto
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
    free_bytes = 100 * required_bytes
    total_bytes = 2 * free_bytes

    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, total_bytes, free_bytes + 1)
    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, required_bytes, 0)
    @test_logs Vahana._check_dense_index_memory(:nearby, last_id, 0, 0)

    warning = """
    Geometric neighborhood 'nearby' may use a significant amount of memory
    on this node: at least $required_bytes bytes with the current
    settings, with $free_bytes bytes currently free.
    Increase cell_size_factor or use cell_index=:sparse to save memory.
    """
    @test_logs (:warn, warning) Vahana._check_dense_index_memory(
        :nearby, last_id, total_bytes, free_bytes,
    )

    too_little_ram = required_bytes - 1
    message = """
    Geometric neighborhood 'nearby' cannot fit in RAM on this node with the
    current settings. It requires at least $required_bytes bytes, but this
    node reports only $too_little_ram bytes of total RAM.
    Increase cell_size_factor or set cell_index=:sparse.
    """
    @test_throws ArgumentError(message) Vahana._check_dense_index_memory(
        :nearby, last_id, too_little_ram, 0,
    )
end

@testset "NodeSharedCellList adaptive layout" begin
    space = GridSpace(((0, 1_000_000),))
    geometry = Vahana.GridCellGeometry(space, 1.0)
    layout = Vahana._node_cell_layout(NodeSharedCellList(), geometry.max_cell_id)
    cuts = Vahana._node_cell_cuts(geometry.max_cell_id, mpi.shmsize)
    static_data = Vahana.NodeCellStaticData(
        geometry, layout, cuts, NTuple{1,Int64}[],
    )

    @test layout === :auto
    @test Vahana._node_cell_layout_adaptive(static_data, 0) === :sparse
    @test Vahana._node_cell_layout_adaptive(static_data, 500_000) === :sparse
    @test Vahana._node_cell_layout_adaptive(static_data, 500_001) === :dense
    @test Vahana._node_cell_layout_adaptive(static_data, typemax(Int)) === :dense

    dense = Vahana.NodeCellStaticData(
        geometry, :dense, cuts, NTuple{1,Int64}[],
    )
    sparse = Vahana.NodeCellStaticData(
        geometry, :sparse, cuts, NTuple{1,Int64}[],
    )
    @test Vahana._node_cell_layout_adaptive(dense, 0) === :dense
    @test Vahana._node_cell_layout_adaptive(sparse, typemax(Int)) === :sparse
end

@testset "NodeSharedCellList cell ownership" begin
    cuts = Vahana._node_cell_cuts(UInt64(9), 3)
    @test cuts == UInt64[0, 4, 7, 10]
    @test [Vahana._node_cell_owner(cuts, UInt64(k)) for k in 0:9] ==
        [0, 0, 0, 0, 1, 1, 1, 2, 2, 2]

    cuts = Vahana._node_cell_cuts(UInt64(1), 4)
    @test cuts == UInt64[0, 1, 2, 2, 2]
    @test Vahana._node_cell_owner(cuts, UInt64(0)) == 0
    @test Vahana._node_cell_owner(cuts, UInt64(1)) == 1

    max_key = typemax(UInt64) - UInt64(1)
    midpoint = UInt64(1) << 63
    cuts = Vahana._node_cell_cuts(max_key, 2)
    @test cuts == UInt64[0, midpoint, typemax(UInt64)]
    @test Vahana._node_cell_owner(cuts, midpoint - UInt64(1)) == 0
    @test Vahana._node_cell_owner(cuts, midpoint) == 1
    @test Vahana._node_cell_owner(cuts, max_key) == 1

    @test Vahana._node_cell_cuts(UInt64(0), 1) == UInt64[0, 1]
    @test_throws ArgumentError Vahana._node_cell_cuts(UInt64(0), 0)
end

@testset "Independent agents in geometric neighborhoods" begin
    types = ModelTypes() |> register_agenttype!(A, :Independent) |> register_agenttype!(B)

    overlapping = GeometricNeighborhood(space, A, [A, B]; project=projection)
    @test_throws ArgumentError register_geom_neighborhood!(types, :overlapping, overlapping)
    @test isempty(types.geom_neighborhoods)

    query_only = GeometricNeighborhood(space, A, B)
    @test register_geom_neighborhood!(types, :query_only, query_only) === types

    neighbor_only = GeometricNeighborhood(space, B, A)
    @test register_geom_neighborhood!(types, :neighbor_only, neighbor_only) === types
end

struct GeomTestEdge
    value::Int
end

# create_simulation currently expects edge storage methods to have been generated.
geom_test_types() = ModelTypes() |> register_agenttype!(A) |> register_edgetype!(GeomTestEdge)

const geom_model = geom_test_types() |>
    register_geom_neighborhood!(:nearby, GeometricNeighborhood(space, A, A)) |>
    register_geom_neighborhood!(
        :projected, GeometricNeighborhood(space, A, A; project=projection),
    ) |>
    create_model("GeomTestModel")
const geom_empty_model = create_model(geom_test_types(), "GeomTestEmptyModel")

const geom_cell_model = geom_test_types() |>
    register_geom_neighborhood!(
        :dense, GeometricNeighborhood(space, A, A; project=projection);
        backend=NodeSharedCellList(cell_index=:dense),
    ) |>
    register_geom_neighborhood!(
        :sparse, GeometricNeighborhood(space, A, A; project=_ -> nothing);
        backend=NodeSharedCellList(cell_index=:sparse),
    ) |>
    register_geom_neighborhood!(
        :auto, GeometricNeighborhood(space, A, A; project=_ -> nothing);
        backend=NodeSharedCellList(),
    ) |>
    create_model("GeomTestCellModel")

@testset "Generated NodeSharedCellList runtimes" begin
    sim = create_simulation(geom_cell_model)
    other = create_simulation(geom_cell_model)

    V = SVector{2,Float32}
    R = Vahana.NodeCellRecord{V,NamedTuple{(:x,),Tuple{Float64}}}
    R0 = Vahana.NodeCellRecord0{V}
    dense = Vahana.NodeCellDensePrepared{R}
    sparse = Vahana.NodeCellSparsePrepared{R0}
    adaptive = Union{Vahana.NodeCellDensePrepared{R0},sparse}

    for (name, P) in ((:dense, dense), (:sparse, sparse), (:auto, adaptive))
        runtime = getfield(sim.geom_neighborhoods, name)
        other_runtime = getfield(other.geom_neighborhoods, name)
        @test isconcretetype(typeof(runtime))
        @test fieldtype(typeof(runtime), :prepared) === Union{Nothing,P}
        @test runtime.prepared === nothing
        @test runtime.static_data.geometry.cell_counts == (9, 9)
        @test runtime.static_data.cuts !== other_runtime.static_data.cuts
    end
end

# Put the literal lookup inside the function so inference sees the field name.
geom_test_nearby(sim) = sim.geom_neighborhoods.nearby

@testset "Generated geometric neighborhood fields" begin
    sim = create_simulation(geom_model)
    other = create_simulation(geom_model)
    empty_sim = create_simulation(geom_empty_model)

    @test fieldtype(typeof(sim), :geom_neighborhoods) === typeof(sim.geom_neighborhoods)
    nearby = @inferred geom_test_nearby(sim)
    S = Vahana.geom_static_type(nearby.registration)
    @test fieldtype(typeof(nearby), :static_data) === S
    @test nearby.static_data.geometry.cell_counts == (9, 9)
    @test nearby.static_data.stencil !==
          other.geom_neighborhoods.nearby.static_data.stencil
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

struct CellCollectMortal
    pos::NTuple{2,Int}
    label::Int
end

struct CellCollectImmortal
    pos::NTuple{2,Int}
    label::Int
end

struct CellCollectEmptyProjection end

@testset "NodeSharedCellList rank-local collection" begin
    mortal, immortal = CellCollectMortal, CellCollectImmortal
    fixture_types() = ModelTypes() |>
        register_agenttype!(mortal) |>
        register_agenttype!(immortal, :Immortal) |>
        register_edgetype!(GeomTestEdge)

    # The shared index is not needed to exercise the local collection stage.
    model = create_model(fixture_types(), "CellCollectTestModel")
    types = fixture_types()
    grid = GridSpace(((0, 4 * mpi.size - 1), (0, 3)))
    position_calls = Int[]
    project_calls = Int[]
    position_func(a) = (push!(position_calls, a.label); a.pos)
    project(a) = (push!(project_calls, a.label); 10 * a.label)
    keep(a) = !(a.label in (4, 7))

    function register_collection(name, projection; neighbor_filter=nothing)
        definition = GeometricNeighborhood(
            grid, mortal, [mortal, immortal]; position_func=position_func,
            radius=1, project=projection, neighbor_filter,
        )
        register_geom_neighborhood!(
            types, name, definition;
            backend=NodeSharedCellList(cell_size_factor=2),
        )
        last(types.geom_neighborhoods)
    end

    projected = register_collection(:projected, project; neighbor_filter=keep)
    no_projection = register_collection(:no_projection, _ -> nothing)
    empty_projection = register_collection(:empty_projection, _ -> CellCollectEmptyProjection())
    geometry = Vahana.geom_static_data(projected).geometry
    function local_cells(sim, registration, T)
        R = Vahana._node_cell_record_type(registration)
        input = Vahana.NodeCellLocal(R)
        Vahana._node_cell_collect_local!(
            input, sim, registration, geometry, T,
        )
        cells = Dict{UInt64,Vector{R}}()
        for (slot, record) in zip(input.slots, input.records)
            push!(get!(Vector{R}, cells, input.keys[slot]), record)
        end
        cells
    end

    function check_cells(cells, expected)
        @test Set(keys(cells)) == Set(keys(expected))
        for (key, records) in cells
            if haskey(expected, key)
                wanted = expected[key]
                @test records isa Vector
                @test isconcretetype(eltype(records))
                @test fieldtypes(eltype(records)) === typeof.(first(wanted))
                @test length(records) == length(wanted)
                actual = Set(ntuple(i -> getfield(r, i), fieldcount(typeof(r))) for r in records)
                @test actual == Set(wanted)
            end
        end
    end

    empty_sim = create_simulation(model)
    finish_init!(empty_sim; distribute=false)
    @test isempty(local_cells(empty_sim, projected, mortal))
    @test isempty(local_cells(empty_sim, projected, immortal))
    @test isempty(position_calls)
    @test isempty(project_calls)
    finish_simulation!(empty_sim)

    sim = create_simulation(model)
    x = 4 * mpi.rank
    p, q, r = (x, 0), (x, 2), (x + 2, 0)
    first_id = add_agent!(sim, mortal(p, 1))
    second_id = add_agent!(sim, mortal(p, 2))
    add_agent!(sim, mortal(r, 3))
    add_agent!(sim, mortal((x + 2, 2), 4))
    upper_id = add_agent!(sim, mortal(q, 5))
    immortal_id = add_agent!(sim, immortal(p, 6))
    other_id = add_agent!(sim, immortal(r, 7))
    finish_init!(sim; distribute=false)
    apply!(sim, mortal, mortal, mortal) do state, _, _
        state.label == 3 ? nothing : state
    end

    # The first axis varies fastest; each rank owns two x cells in this fixture.
    key = UInt64(2 * mpi.rank)
    upper_key = key + UInt64(2 * mpi.size)
    vp, vq, vr = SVector(p), SVector(q), SVector(r)

    check_cells(local_cells(sim, projected, mortal), Dict(
        key => [(vp, first_id, 10), (vp, second_id, 20)],
        upper_key => [(vq, upper_id, 50)],
    ))
    check_cells(local_cells(sim, projected, immortal), Dict(
        key => [(vp, immortal_id, 60)],
    ))
    @test sort(position_calls) == [1, 2, 5, 6]
    @test sort(project_calls) == [1, 2, 5, 6]

    for registration in (no_projection, empty_projection)
        check_cells(local_cells(sim, registration, immortal), Dict(
            key => [(vp, immortal_id)],
            (key + UInt64(1)) => [(vr, other_id)],
        ))
    end
    finish_simulation!(sim)
end

@testset "NodeSharedCellList local packing" begin
    V2 = SVector{2,Float64}
    R = Vahana.NodeCellRecord{V2,Float64}
    R0 = Vahana.NodeCellRecord0{V2}
    rec(x, id) = R(SVector(x, 0.5), UInt64(id), Float64(id))
    rec0(x, id) = R0(SVector(x, 0.5), UInt64(id))

    @testset "one contribution per occupied cell" begin
        cuts = Vahana._node_cell_cuts(UInt64(9), 2)
        cells = Dict{UInt64,Vector{R}}()
        r1 = rec(0.0, 1); r2 = rec(0.0, 2); r3 = rec(9.0, 3)
        cells[UInt64(0)] = [r1, r2]
        cells[UInt64(7)] = [r3]

        packed = @inferred node_cell_fixture_pack(cuts, [cells])
        @test packed.header_starts == [1, 2, 3]
        @test packed.record_starts == [1, 3, 4]
        @test packed.headers == [(UInt64(0), UInt64(2)), (UInt64(7), UInt64(1))]
        @test packed.records == [r1, r2, r3]
    end

    @testset "distinct types sharing a cell keep record order" begin
        cuts = Vahana._node_cell_cuts(UInt64(9), 2)
        a = Dict{UInt64,Vector{R}}(UInt64(3) => [rec(3.0, 1), rec(3.0, 2)])
        b = Dict{UInt64,Vector{R}}(UInt64(3) => [rec(3.0, 3)])

        packed = node_cell_fixture_pack(cuts, [a, b])
        # One contribution per cell, with records in type order.
        @test packed.headers == [(UInt64(3), UInt64(3))]
        @test packed.record_starts == [1, 4, 4]
        @test packed.records[1:2] == a[UInt64(3)]
        @test packed.records[3] == b[UInt64(3)][1]
    end

    @testset "empty owners and empty input" begin
        cuts = Vahana._node_cell_cuts(UInt64(4), 3)
        cells = Dict{UInt64,Vector{R}}()
        cells[UInt64(0)] = [rec(0.0, 1)]
        cells[UInt64(4)] = [rec(4.0, 2), rec(4.0, 3)]
        cells[UInt64(2)] = [rec(2.0, 4)]

        packed = node_cell_fixture_pack(cuts, [cells])
        @test packed.header_starts == [1, 2, 3, 4]
        @test packed.record_starts == [1, 2, 3, 5]
        @test packed.headers == [(UInt64(0), UInt64(1)), (UInt64(2), UInt64(1)),
                                  (UInt64(4), UInt64(2))]
        @test packed.records == [cells[UInt64(0)][1], cells[UInt64(2)][1],
                                  cells[UInt64(4)]...]

        empty = Dict{UInt64,Vector{R}}()
        packed = node_cell_fixture_pack(cuts, [empty])
        @test isempty(packed.headers)
        @test isempty(packed.records)
        @test packed.header_starts == [1, 1, 1, 1]
        @test packed.record_starts == [1, 1, 1, 1]
    end

    @testset "zero-byte records" begin
        cuts = Vahana._node_cell_cuts(UInt64(9), 2)
        cells = Dict{UInt64,Vector{R0}}(UInt64(5) => [rec0(5.0, 1), rec0(5.0, 2)])
        packed = @inferred node_cell_fixture_pack(cuts, [cells])
        @test packed.headers == [(UInt64(5), UInt64(2))]
        @test packed.records == cells[UInt64(5)]
    end

    @testset "type order is preserved, record blocks align with headers" begin
        cuts = Vahana._node_cell_cuts(UInt64(9), 2)
        a = Dict{UInt64,Vector{R}}()
        a[UInt64(4)] = [rec(4.0, 1)]
        a[UInt64(1)] = [rec(1.0, 2)]
        b = Dict{UInt64,Vector{R}}()
        b[UInt64(2)] = [rec(2.0, 3)]

        packed = node_cell_fixture_pack(cuts, [a, b])
        # All contributions of type a precede those of type b.
        @test Set(packed.headers[1:2]) ==
            Set([(UInt64(4), UInt64(1)), (UInt64(1), UInt64(1))])
        @test packed.headers[3] == (UInt64(2), UInt64(1))
        # Each header must describe the record block at the current position.
        expected = merge(a, b)
        i = 1
        for (key, n) in packed.headers
            stop = i + Int(n) - 1
            @test packed.records[i:stop] == expected[key]
            i = stop + 1
        end
        @test i == length(packed.records) + 1
    end

    @testset "ownership boundaries at the largest cell IDs" begin
        mid = UInt64(1) << 63
        max_key = typemax(UInt64) - UInt64(1)
        cuts = Vahana._node_cell_cuts(max_key, 2)
        @test cuts == UInt64[0, mid, typemax(UInt64)]
        cells = Dict{UInt64,Vector{R}}()
        cells[UInt64(0)] = [rec(0.0, 1)]
        cells[mid - 1] = [rec(1.0, 2)]
        cells[mid] = [rec(2.0, 3)]
        cells[max_key] = [rec(3.0, 4)]

        packed = node_cell_fixture_pack(cuts, [cells])
        @test packed.header_starts == [1, 3, 5]
        @test packed.record_starts == [1, 3, 5]
        # Owner 0 receives the lower two cells, owner 1 the upper two.
        @test Set(packed.headers[1:2]) ==
            Set([(UInt64(0), UInt64(1)), (mid - 1, UInt64(1))])
        @test Set(packed.headers[3:4]) ==
            Set([(mid, UInt64(1)), (max_key, UInt64(1))])
    end

    @testset "packed records are copies" begin
        cuts = Vahana._node_cell_cuts(UInt64(9), 2)
        cells = Dict{UInt64,Vector{R}}(UInt64(0) => [rec(0.0, 1)])
        input = node_cell_fixture_input([cells])
        packed = Vahana._node_cell_pack_local!(cuts, input)
        input.records[1] = rec(0.0, 99)
        @test packed.records[1] == rec(0.0, 1)
    end
end

@testset "NodeSharedCellList receive layout" begin
    Aint = Vahana.MPI.API.MPI_Aint
    limit = typemax(Int) ÷ 8

    (displs, total) = Vahana._node_cell_recv_layout([3, 4, 0], 8)
    @test total == 7
    @test displs == [Aint(0), Aint(3), Aint(7)]

    # Valid at the representable boundary, without allocating payloads.
    (displs, total) = Vahana._node_cell_recv_layout([limit], 8)
    @test total == limit
    @test displs == [Aint(0)]

    @test_throws OverflowError Vahana._node_cell_recv_layout([limit + 1], 8)
    @test_throws OverflowError Vahana._node_cell_recv_layout([limit, 1], 8)
    @test_throws OverflowError Vahana._node_cell_recv_layout([1, -1], 8)
end

@testset "NodeSharedCellList owner counts and starts" begin
    @test Vahana._node_cell_owner_counts(NTuple{2,UInt64}[]) == Dict{UInt64,UInt64}()
    @test Vahana._node_cell_owner_counts([(UInt64(3), UInt64(2))]) ==
        Dict(UInt64(3) => UInt64(2))
    # Repeated keys aggregate to one entry.
    h = [(UInt64(5), UInt64(1)), (UInt64(2), UInt64(3)), (UInt64(5), UInt64(4))]
    @test Vahana._node_cell_owner_counts(h) ==
        Dict(UInt64(5) => UInt64(5), UInt64(2) => UInt64(3))

    @test Vahana._node_cell_owner_starts(Int[]) == [1]
    @test Vahana._node_cell_owner_starts([0]) == [1, 1]
    @test Vahana._node_cell_owner_starts([0, 2, 0]) == [1, 1, 3, 3]
    @test Vahana._node_cell_owner_starts([3, 1, 2]) == [1, 4, 5, 7]
end

@testset "NodeSharedCellList placement" begin
    V2 = SVector{2,Float64}
    R = Vahana.NodeCellRecord0{V2}
    rec(id) = R(SVector(0.0, 0.0), id)
    aggregate(headers) = Vahana._node_cell_owner_counts(headers)

    @testset "dense: empty cells keep equal offsets" begin
        # Four cells, one owner. Cell 1 has two records, cell 3 one.
        headers = [(UInt64(1), UInt64(2)), (UInt64(3), UInt64(1))]
        received = [rec(10), rec(11), rec(12)]
        records = Vector{R}(undef, 3)
        offsets = [0, 0, 0, 0, 99]   # slot 5 is the caller's sentinel
        Vahana._node_cell_place!(
            records, offsets, nothing, headers, received, aggregate(headers),
            UInt64(0), UInt64(4), 1, 1,
        )
        @test records == [rec(10), rec(11), rec(12)]
        @test offsets == [1, 1, 3, 3, 99]
    end

    @testset "dense: repeated key from several headers" begin
        # One cell, two agent types: the cell range fills in header order.
        headers = [(UInt64(2), UInt64(1)), (UInt64(2), UInt64(2))]
        received = [rec(1), rec(2), rec(3)]
        records = Vector{R}(undef, 3)
        offsets = [0, 0, 0]
        Vahana._node_cell_place!(
            records, offsets, nothing, headers, received, aggregate(headers),
            UInt64(0), UInt64(3), 1, 1,
        )
        @test records == [rec(1), rec(2), rec(3)]
        @test offsets == [1, 1, 1]
    end

    @testset "dense: multiple owners write disjoint ranges" begin
        # Four cells, cuts [0, 2, 4]: owner 1 owns cells 0-1, owner 2 cells 2-3.
        headers1 = [(UInt64(0), UInt64(1))]
        headers2 = [(UInt64(3), UInt64(2))]
        records = Vector{R}(undef, 3)
        offsets = [0, 0, 0, 0]
        Vahana._node_cell_place!(
            records, offsets, nothing, headers1, [rec(1)],
            aggregate(headers1), UInt64(0), UInt64(2), 1, 1,
        )
        Vahana._node_cell_place!(
            records, offsets, nothing, headers2, [rec(2), rec(3)],
            aggregate(headers2), UInt64(2), UInt64(4), 2, 3,
        )
        @test records == [rec(1), rec(2), rec(3)]
        @test offsets == [1, 2, 2, 2]
    end

    @testset "sparse: sorted keys, headers out of key order" begin
        # Keys {1: 2, 3: 1, 5: 1}; headers arrive as 3, 5, 1.
        headers = [(UInt64(3), UInt64(1)), (UInt64(5), UInt64(1)),
                   (UInt64(1), UInt64(2))]
        received = [rec(1), rec(2), rec(3), rec(4)]
        records = Vector{R}(undef, 4)
        offsets = [0, 0, 0, 99]   # slot 4 is the caller's sentinel
        cell_keys = Vector{UInt64}(undef, 3)
        Vahana._node_cell_place!(
            records, offsets, cell_keys, headers, received, aggregate(headers),
            UInt64(0), UInt64(0), 1, 1,
        )
        @test cell_keys == [UInt64(1), UInt64(3), UInt64(5)]
        @test offsets == [1, 3, 4, 99]
        @test records == [rec(3), rec(4), rec(1), rec(2)]
    end

    @testset "sparse: cursor survives interleaved headers" begin
        # Key 2 appears in headers 1 and 3; the third header must land at
        # position 2, not restart the key range.
        headers = [(UInt64(2), UInt64(1)), (UInt64(7), UInt64(1)),
                   (UInt64(2), UInt64(1))]
        received = [rec(1), rec(2), rec(3)]
        records = Vector{R}(undef, 3)
        offsets = [0, 0]
        cell_keys = Vector{UInt64}(undef, 2)
        Vahana._node_cell_place!(
            records, offsets, cell_keys, headers, received, aggregate(headers),
            UInt64(0), UInt64(0), 1, 1,
        )
        @test cell_keys == [UInt64(2), UInt64(7)]
        @test offsets == [1, 3]
        @test records == [rec(1), rec(3), rec(2)]
    end

    @testset "empty owner leaves the arrays untouched" begin
        records = Vector{R}()
        dense_offsets = fill(-7, 3)
        Vahana._node_cell_place!(
            records, dense_offsets, nothing, NTuple{2,UInt64}[], Vector{R}(),
            Dict{UInt64,UInt64}(), UInt64(2), UInt64(2), 1, 1,
        )
        @test dense_offsets == fill(-7, 3)

        sparse_offsets = fill(-7, 1)
        Vahana._node_cell_place!(
            records, sparse_offsets, Vector{UInt64}(), NTuple{2,UInt64}[],
            Vector{R}(), Dict{UInt64,UInt64}(), UInt64(2), UInt64(2), 1, 3,
        )
        @test sparse_offsets == fill(-7, 1)
    end

    @testset "dense and sparse group records identically" begin
        # Cells 2 and 5 occupied out of 8; key 2 has two contributions.
        headers = [(UInt64(2), UInt64(1)), (UInt64(5), UInt64(1)),
                   (UInt64(2), UInt64(1))]
        received = [rec(1), rec(2), rec(3)]
        aggregated = aggregate(headers)

        dense_records = Vector{R}(undef, 3)
        dense_offsets = Vector{Int}(undef, 8)
        Vahana._node_cell_place!(
            dense_records, dense_offsets, nothing, headers, received,
            aggregated, UInt64(0), UInt64(8), 1, 1,
        )
        sparse_records = Vector{R}(undef, 3)
        sparse_offsets = Vector{Int}(undef, 2)
        sparse_keys = Vector{UInt64}(undef, 2)
        Vahana._node_cell_place!(
            sparse_records, sparse_offsets, sparse_keys, headers, received,
            aggregated, UInt64(0), UInt64(0), 1, 1,
        )
        @test dense_records == sparse_records
        @test dense_records == [rec(1), rec(3), rec(2)]
        @test dense_offsets == [1, 1, 1, 3, 3, 3, 4, 4]
        @test sparse_keys == [UInt64(2), UInt64(5)]
        @test sparse_offsets == [1, 3]
        # The per-key ranges agree between the layouts.
        @test dense_records[dense_offsets[3]:dense_offsets[4] - 1] ==
              sparse_records[sparse_offsets[1]:sparse_offsets[2] - 1]
        @test dense_records[dense_offsets[6]:dense_offsets[7] - 1] == [rec(2)]
        @test sparse_records[sparse_offsets[2]:end] == [rec(2)]
    end
end

@testset "GridSpace stencil" begin
    @testset "Metric thresholds at width two" begin
        bounds = ((0, 9), (0, 9))
        manhattan = GridSpace(bounds; metric=:manhattan)
        euclidean = GridSpace(bounds; metric=:euclidean)
        geometry = Vahana.GridCellGeometry(manhattan, 2.0)
        offsets(grid, radius) =
            Vahana._grid_stencil_offsets(geometry, grid, radius)

        for radius in (0.0, 0.75)
            @test offsets(manhattan, radius) == [(0, 0)]
        end

        cross = Set(((0, 0), (-1, 0), (1, 0), (0, -1), (0, 1)))
        all_nine = Set(Iterators.product(-1:1, -1:1))
        @test Set(offsets(manhattan, 1.0)) == cross
        @test Set(offsets(manhattan, 2.0)) == all_nine
        diagonal = sqrt(2.0)
        @test Set(offsets(euclidean, prevfloat(diagonal))) == cross
        @test Set(offsets(euclidean, diagonal)) == all_nine

        # Offset (-2, 1) has axis gaps (3, 1) at this cell width.
        for (metric, threshold) in (
            (:manhattan, 4.0), (:euclidean, sqrt(10.0)), (:chebyshev, 3.0),
        )
            grid = GridSpace(bounds; metric)
            @test (-2, 1) ∉ offsets(grid, prevfloat(threshold))
            @test (-2, 1) in offsets(grid, threshold)
        end
        @test (3, 0) ∉ offsets(manhattan, prevfloat(5.0))
        @test (3, 0) in offsets(manhattan, 5.0)
    end

    @testset "Periodic representatives" begin
        grid = GridSpace(((0, 7), (0, 9)); periodic=true)
        geometry = Vahana.GridCellGeometry(grid, 2.0)
        # Four cells on x keep +2, not -2; five on y keep both.
        @test Vahana._grid_stencil_ranges(geometry, grid, 20.0) == (-1:2, -2:2)
        offsets = Vahana._grid_stencil_offsets(geometry, grid, 20.0)
        wrapped = Set((mod(dx, 4), mod(dy, 5)) for (dx, dy) in offsets)
        @test length(offsets) == length(wrapped) == 20
    end

    @testset "Uneven mixed-periodic coverage" begin
        bounds = ((-3, 5), (2, 8))
        periodic = (true, false)
        geometry = Vahana.GridCellGeometry(GridSpace(bounds; periodic), 2.0)
        columns = geometry.cell_counts[1]
        sites = collect(Iterators.product(-3:5, 2:8))
        buckets = map(sites) do site
            key = Int(Vahana._grid_cell_key(geometry, site))
            mod(key, columns), div(key, columns)
        end

        for metric in (:manhattan, :euclidean, :chebyshev)
            grid = GridSpace(bounds; periodic, metric)
            for radius in (1.0, 1.5, 3.0, 4.0)
                offsets = Vahana._grid_stencil_offsets(geometry, grid, radius)
                for i in eachindex(sites)
                    x, y = buckets[i]
                    reached = Set(
                        (mod(x + dx, columns), y + dy) for (dx, dy) in offsets
                    )
                    # False positives are allowed; missed neighbors are not.
                    @test all(eachindex(sites)) do j
                        geom_distance(grid, sites[i], sites[j]) > radius ||
                            buckets[j] in reached
                    end
                end
            end
        end
    end
end

@testset "ContinuousSpace stencil" begin
    @testset "Metric pruning" begin
        bounds = ((0.0, 6.0), (0.0, 6.0))
        for (metric, radius, keep_corner) in (
            (:manhattan, 1.5, false),
            (:euclidean, 1.25, false),
            (:chebyshev, 1.25, true),
        )
            space = ContinuousSpace(bounds; metric)
            geometry = Vahana.ContinuousCellGeometry(space, 1.0)
            offsets = Vahana._continuous_stencil_offsets(
                geometry, space, radius,
            )

            @test (0, 0) in offsets
            @test (1, 1) in offsets
            @test (2, 0) in offsets
            @test (0, 2) in offsets
            @test ((2, 2) in offsets) == keep_corner
        end
    end

    @testset "Rounded cell boundary" begin
        x = SVector(0.5555555555555555)
        y = SVector(0.7777777777777776)
        radius = y[1] - x[1]

        for metric in (:manhattan, :chebyshev, :euclidean)
            space = ContinuousSpace(((-1.0, 1.0),); metric)
            geometry = Vahana.ContinuousCellGeometry(space, 0.22)
            @test geometry.cell_counts == (9,)
            @test radius < geometry.widths[1]
            @test Vahana._continuous_cell_key(geometry, x) == 6
            @test Vahana._continuous_cell_key(geometry, y) == 8
            @test geom_distance(space, x, y) <= radius

            offsets = Vahana._continuous_stencil_offsets(
                geometry, space, radius,
            )
            @test (2,) in offsets
            @test (-2,) in offsets
        end
    end

    @testset "Euclidean underflow" begin
        space = ContinuousSpace(((0.0, 1e-199),))
        geometry = Vahana.ContinuousCellGeometry(space, 1e-200)
        x = SVector(0.0)
        y = SVector(8e-200)
        radius = 1e-250

        @test geom_distance(space, x, y) == 0.0
        key = Int64(Vahana._continuous_cell_key(geometry, y))
        @test key > 1

        offsets = Vahana._continuous_stencil_offsets(
            geometry, space, radius,
        )
        @test (key,) in offsets
    end

    @testset "Periodic seam and full coverage" begin
        space = ContinuousSpace(((0.0, 1.0),); periodic=true)
        geometry = Vahana.ContinuousCellGeometry(space, 0.25)
        x = SVector(0.99)
        y = SVector(0.01)
        radius = 0.03

        @test geom_distance(space, x, y) <= radius
        @test Vahana._continuous_cell_key(geometry, x) == 3
        @test Vahana._continuous_cell_key(geometry, y) == 0

        offsets = Vahana._continuous_stencil_offsets(
            geometry, space, radius,
        )
        @test (1,) in offsets

        full = Vahana._continuous_stencil_offsets(geometry, space, 1.0)
        @test full == [(-1,), (0,), (1,), (2,)]
    end
end

cell_query_test_position(a) = SVector{2,Float64}(position(a))

const cell_query_test_definition = GeometricNeighborhood(
    ContinuousSpace(((0, 10), (0, 10)); periodic=(true, false)),
    A, [A, B]; position_func=cell_query_test_position,
    radius=2.0, project=projection,
)

const cell_query_test_model = let
    types = geom_test_types() |> register_agenttype!(B)
    for layout in (:dense, :sparse, :auto)
        register_geom_neighborhood!(
            types, layout, cell_query_test_definition;
            backend=NodeSharedCellList(
                cell_index=layout, cell_size_factor=0.25,
            ),
        )
    end
    create_model(types, "GeomCellQueryTestModel")
end

cell_query_call(f::F, sim, id, ::Val{name}) where {F,name} =
    f(sim, id, name)

@testset "NodeSharedCellList serial queries" begin
    if mpi.size == 1
        sim = create_simulation(cell_query_test_model)
        queries = (
            A(SVector(0.25f0, 0.25f0)),
            A(SVector(0.25f0, 0.25f0)),
            A(SVector(5f0, 7f0)),
        )
        neighbors = (
            B((0.25, 0.25)), B((2.25, 0.25)), B((8.25, 0.25)),
            B((2.25, 2.25)), B((0.25, 9.25)),
        )
        records = [(add_agent!(sim, a), a) for a in (queries..., neighbors...)]
        finish_init!(sim; distribute=false)

        definition = cell_query_test_definition
        for name in (:dense, :sparse, :auto)
            query = Val(name)
            seen = Set{AgentID}()
            apply!(sim, A, [A, B], []; neighborhoods=name) do a, id, sim
                push!(seen, id)
                origin = cell_query_test_position(a)
                expected = [
                    (other_id, projection(other))
                    for (other_id, other) in records
                    if other_id != id && geom_distance(
                        definition.space, origin,
                        cell_query_test_position(other),
                    ) <= definition.radius
                ]
                @test length(expected) == (a.pos[2] == 7 ? 0 : 4)
                for (search, hits) in (
                    (geom_neighbors, expected),
                    (geom_neighborids, first.(expected)),
                    (geom_neighborstates, last.(expected)),
                )
                    # Adaptive iterators can have either prepared layout.
                    iter = if name === :auto
                        cell_query_call(search, sim, id, query)
                    else
                        @inferred cell_query_call(search, sim, id, query)
                    end
                    @test eltype(iter) === eltype(hits)
                    actual = collect(iter)
                    @test actual isa Vector{eltype(hits)}
                    @test sort!(actual) == sort(hits)
                end
                nothing
            end
            @test seen == Set(other_id for (other_id, a) in records if a isa A)
        end
        finish_simulation!(sim)
    end
end

struct CellQueryGridAgent
    # Position on the test lattice.
    pos::NTuple{2,Int16}
end

const grid_query_test_radius = 3.0

const grid_query_test_cases = [
    (; name=Symbol(metric, "_", width, "_", layout),
       space=GridSpace(((0, 11), (0, 11)); periodic=(true, false), metric),
       width, layout)
    for metric in (:euclidean, :manhattan, :chebyshev)
    for width in (1, 3, 6)
    for layout in (:dense, :sparse, :auto)
]

const grid_query_test_model = let
    T = CellQueryGridAgent
    types = ModelTypes() |> register_agenttype!(T)
    for (; name, space, width, layout) in grid_query_test_cases
        definition = GeometricNeighborhood(
            space, T, T; radius=grid_query_test_radius,
            project=_ -> nothing,
        )
        register_geom_neighborhood!(
            types, name, definition;
            backend=NodeSharedCellList(
                cell_index=layout,
                cell_size_factor=width / grid_query_test_radius,
            ),
        )
    end
    create_model(types, "GeomGridQueryTestModel")
end

@testset "NodeSharedCellList GridSpace queries" begin
    if mpi.size == 1
        sim = create_simulation(grid_query_test_model)
        sites = (
            (0, 0), (0, 0), (3, 0), (9, 0), (1, 2),
            (2, 2), (3, 1), (0, 11), (6, 6),
        )
        records = map(sites) do site
            state = CellQueryGridAgent(Int16.(site))
            (add_agent!(sim, state), state.pos)
        end
        finish_init!(sim; distribute=false)

        for (; name, space) in grid_query_test_cases
            @testset "$name" begin
                seen = Set{AgentID}()
                T = CellQueryGridAgent
                apply!(sim, T, T, []; neighborhoods=name) do state, id, sim
                    push!(seen, id)
                    expected = AgentID[
                        other_id for (other_id, pos) in records
                        if other_id != id &&
                           geom_distance(space, state.pos, pos) <=
                           grid_query_test_radius
                    ]
                    actual = collect(geom_neighborids(sim, id, name))
                    @test sort!(actual) == sort(expected)
                    nothing
                end
                @test seen == Set(first.(records))
            end
        end
        finish_simulation!(sim)
    end
end

@testset "NodeSharedCellList zero-byte query modes" begin
    if mpi.size == 1
        sim = create_simulation(geom_cell_model)
        near = A(SVector(1f0, 1f0))
        far = A(SVector(8f0, 8f0))
        near_ids = (add_agent!(sim, near), add_agent!(sim, near))
        add_agent!(sim, far)
        finish_init!(sim; distribute=false)

        for name in (:sparse, :auto)
            query = Val(name)
            apply!(sim, A, A, []; neighborhoods=name) do _, id, sim
                expected = id in near_ids ? filter(!=(id), near_ids) : ()
                iter = if name === :auto
                    cell_query_call(geom_neighborids, sim, id, query)
                else
                    @inferred cell_query_call(
                        geom_neighborids, sim, id, query,
                    )
                end
                @test eltype(iter) === AgentID
                @test collect(iter) == AgentID[expected...]

                for f in (geom_neighborstates, geom_neighbors)
                    @test_throws ArgumentError cell_query_call(f, sim, id, query)
                end
                nothing
            end
        end
        finish_simulation!(sim)
    end
end

struct EmptyGeomProjection end

const geom_zero_projection_model = let
    types = geom_test_types()
    for (name, project, backend) in (
        (:cell_nothing, _ -> nothing, NodeSharedCellList()),
        (:cell_empty, _ -> EmptyGeomProjection(), NodeSharedCellList()),
    )
        definition = GeometricNeighborhood(space, A, A; project)
        register_geom_neighborhood!(types, name, definition; backend)
    end
    create_model(types, "GeomZeroProjectionModel")
end

@testset "Zero-byte projection query modes" begin
    if mpi.size == 1
        sim = create_simulation(geom_zero_projection_model)
        near = A(SVector(1f0, 1f0))
        far = A(SVector(8f0, 8f0))
        near_ids = (add_agent!(sim, near), add_agent!(sim, near))
        far_id = add_agent!(sim, far)
        finish_init!(sim; distribute=false)

        for name in (:cell_nothing, :cell_empty)
            seen = Set{AgentID}()
            apply!(sim, A, A, []; neighborhoods=name) do _, id, sim
                push!(seen, id)
                expected = id in near_ids ? filter(!=(id), near_ids) : ()
                iter = geom_neighborids(sim, id, name)
                @test eltype(iter) === AgentID
                @test collect(iter) == AgentID[expected...]

                for f in (geom_neighborstates, geom_neighbors)
                    @test_throws ArgumentError f(sim, id, name)
                end
                nothing
            end
            @test seen == Set((near_ids..., far_id))
        end
        finish_simulation!(sim)
    end
end

include("geometric_query_regressions.jl")
include("single_rank_cell_list.jl")
include("cell_halo.jl")
include("cell_halo_bitvector.jl")
