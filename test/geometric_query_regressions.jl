function cell_query_oracle(records, id, pos, definition)
    expected = [
        (other_id, definition.project(other))
        for (other_id, other) in records
        if other_id != id && geom_distance(
            definition.space, pos, definition.position_func(other),
        ) <= definition.radius
    ]
    sort!(expected; by=first)
end

function cell_query_check_forms(sim, id, name, expected)
    pairs = collect(geom_neighbors(sim, id, name))
    ids = collect(geom_neighborids(sim, id, name))
    states = collect(geom_neighborstates(sim, id, name))

    @test sort!(pairs; by=first) == expected
    @test sort!(ids) == first.(expected)
    @test sort!(states) == sort(last.(expected))
end

const cell_query_multiple_types_model = let
    types = geom_test_types() |> register_agenttype!(B)
    definition = GeometricNeighborhood(
        ContinuousSpace(((0, 10), (0, 10))),
        [A, B], [A, B];
        position_func=cell_query_test_position,
        radius=1.0,
        project=projection,
    )
    for layout in (:dense, :sparse, :auto)
        register_geom_neighborhood!(
            types, layout, definition;
            backend=NodeSharedCellList(cell_index=layout),
        )
    end
    create_model(types, "GeomCellMultipleQueryTypesModel")
end

@testset "NodeSharedCellList multiple query types" begin
    if mpi.size == 1
        sim = create_simulation(cell_query_multiple_types_model)
        a_near = add_agent!(sim, A(SVector(1f0, 1f0)))
        a_far = add_agent!(sim, A(SVector(5f0, 1f0)))
        b_near = add_agent!(sim, B((1.5, 1.0)))
        b_far = add_agent!(sim, B((9.0, 1.0)))
        finish_init!(sim; distribute=false)

        expected = Dict(
            a_near => [(b_near, (x=1.5,))],
            a_far => Tuple{AgentID,NamedTuple{(:x,),Tuple{Float64}}}[],
            b_near => [(a_near, (x=1.0,))],
            b_far => Tuple{AgentID,NamedTuple{(:x,),Tuple{Float64}}}[],
        )

        for name in (:dense, :sparse, :auto)
            seen = Set{AgentID}()
            for T in (A, B)
                apply!(sim, T, [A, B], []; neighborhoods=name) do _, id, sim
                    push!(seen, id)
                    cell_query_check_forms(sim, id, name, expected[id])
                    nothing
                end
            end
            @test seen == Set(keys(expected))
        end
        finish_simulation!(sim)
    end
end

function cell_query_continuous_definition(domain, radius)
    GeometricNeighborhood(
        domain, B, B; position_func=cell_query_test_position,
        radius, project=projection,
    )
end

const cell_query_continuous_cases = let
    bounds = ((0.0, 8.0), (0.0, 8.0))
    cases = [
        (; name=Symbol(metric, "_", width, "_", layout),
           definition=cell_query_continuous_definition(
               ContinuousSpace(bounds; periodic=(true, false), metric),
               2.0,
           ), backend=NodeSharedCellList(
               cell_index=layout, cell_size_factor=width / 2.0,
           ))
        for metric in (:euclidean, :manhattan, :chebyshev)
        for width in (0.5, 2.0, 4.0)
        for layout in (:dense, :sparse, :auto)
    ]
    domain = ContinuousSpace(bounds; periodic=(true, false))
    for (name, radius) in ((:short, 0.75), (:long, 3.0))
        push!(cases, (;
            name, definition=cell_query_continuous_definition(
                domain, radius,
            ), backend=NodeSharedCellList(
                cell_index=:dense, cell_size_factor=2.0 / radius,
            ),
        ))
    end
    cases
end

const cell_query_continuous_model = let
    types = geom_test_types() |> register_agenttype!(B)
    for (; name, definition, backend) in cell_query_continuous_cases
        register_geom_neighborhood!(types, name, definition; backend)
    end
    create_model(types, "GeomCellContinuousRegressionModel")
end

@testset "NodeSharedCellList continuous metrics and cell widths" begin
    if mpi.size == 1
        sim = create_simulation(cell_query_continuous_model)
        positions = (
            (0.25, 0.25), (2.25, 0.25), (6.25, 0.25), (1.75, 1.75),
            (1.5, 0.75), (0.25, 7.25), (3.25, 0.25), (0.5, 0.25),
        )
        records = map(positions) do pos
            state = B(pos)
            (add_agent!(sim, state), state)
        end
        finish_init!(sim; distribute=false)

        runtimes = sim.geom_neighborhoods
        base = getproperty(runtimes, Symbol("euclidean_2.0_dense"))
        @test base.static_data.geometry.cell_counts == (3, 3)
        @test runtimes.short.static_data.geometry.cell_counts == (4, 4)
        @test runtimes.long.static_data.geometry.cell_counts == (4, 4)
        @test length(runtimes.short.static_data.stencil) <
              length(runtimes.long.static_data.stencil)

        for (; name, definition) in cell_query_continuous_cases
            @testset "$name" begin
                seen = Set{AgentID}()
                apply!(sim, B, B, []; neighborhoods=name) do state, id, sim
                    push!(seen, id)
                    pos = cell_query_test_position(state)
                    expected = cell_query_oracle(records, id, pos, definition)
                    if definition.space.metric isa Euclidean &&
                       id == first(first(records))
                        nhits = if name === :short
                            1
                        elseif name === :long
                            6
                        else
                            4
                        end
                        @test length(expected) == nhits
                    end
                    cell_query_check_forms(sim, id, name, expected)
                    nothing
                end
                @test seen == Set(first.(records))
            end
        end
        finish_simulation!(sim)
    end
end

cell_query_line_position(a::B) = SVector(a.pos[1])

const cell_query_round_x = 0.5555555555555555
const cell_query_round_y = 0.7777777777777776
const cell_query_round_radius = cell_query_round_y - cell_query_round_x

const cell_query_boundary_cases = let
    rounded = [
        (; name=Symbol(:rounded_, metric, :_, layout),
           definition=GeometricNeighborhood(
               ContinuousSpace(((-1.0, 1.0),); metric),
               B, B; position_func=cell_query_line_position,
               radius=cell_query_round_radius, project=projection,
           ), backend=NodeSharedCellList(
               cell_index=layout,
               cell_size_factor=0.22 / cell_query_round_radius,
           ))
        for metric in (:euclidean, :manhattan, :chebyshev)
        for layout in (:dense, :sparse)
    ]
    domain = ContinuousSpace(((-1.0, 1.0),); periodic=true)
    full = [
        (; name=Symbol(:full_, layout), definition=GeometricNeighborhood(
               domain, B, B; position_func=cell_query_line_position,
               radius=2.0, project=projection,
           ), backend=NodeSharedCellList(
               cell_index=layout, cell_size_factor=0.25,
           ))
        for layout in (:dense, :sparse, :auto)
    ]
    vcat(rounded, full)
end

const cell_query_boundary_model = let
    types = geom_test_types() |> register_agenttype!(B)
    for (; name, definition, backend) in cell_query_boundary_cases
        register_geom_neighborhood!(
            types, name, definition; backend,
        )
    end
    create_model(types, "GeomCellBoundaryRegressionModel")
end

@testset "NodeSharedCellList continuous exact and full-axis queries" begin
    if mpi.size == 1
        sim = create_simulation(cell_query_boundary_model)
        xs = (-1.0, -0.5, 0.0, cell_query_round_x, cell_query_round_y,
              nextfloat(cell_query_round_y), 1.0)
        records = map(xs) do x
            state = B((x, 0.0))
            (add_agent!(sim, state), state)
        end
        finish_init!(sim; distribute=false)

        for (; name, definition) in cell_query_boundary_cases
            @testset "$name" begin
                seen = Set{AgentID}()
                apply!(sim, B, B, []; neighborhoods=name) do state, id, sim
                    push!(seen, id)
                    pos = cell_query_line_position(state)
                    expected = cell_query_oracle(records, id, pos, definition)
                    if only(definition.space.periodic)
                        @test length(expected) == length(records) - 1
                    elseif only(pos) == cell_query_round_x
                        @test first.(expected) == [first(records[5])]
                    end
                    cell_query_check_forms(sim, id, name, expected)
                    nothing
                end
                @test seen == Set(first.(records))
            end
        end
        finish_simulation!(sim)
    end
end

const cell_query_small_grid_cases = let
    bounds = ((0, 7), (0, 7))
    [
        (; name=Symbol(metric, :_, suffix),
           definition=GeometricNeighborhood(
               GridSpace(bounds; periodic=true, metric),
               CellQueryGridAgent, CellQueryGridAgent;
               radius, project=a -> a.pos,
           ), backend=NodeSharedCellList(
               cell_index=layout, cell_size_factor=factor,
           ))
        for metric in (:euclidean, :manhattan, :chebyshev)
        for (suffix, radius, layout, factor) in (
            (:zero, 0.0, :dense, 2.0), (:subunit, 0.75, :sparse, 2.0 / 0.75),
        )
    ]
end

const cell_query_small_grid_model = let
    types = register_agenttype!(ModelTypes(), CellQueryGridAgent)
    for (; name, definition, backend) in cell_query_small_grid_cases
        register_geom_neighborhood!(
            types, name, definition; backend,
        )
    end
    create_model(types, "GeomCellSmallGridRegressionModel")
end

@testset "NodeSharedCellList Grid zero and subunit radii" begin
    if mpi.size == 1
        sim = create_simulation(cell_query_small_grid_model)
        T = CellQueryGridAgent
        sites = ((0, 0), (0, 0), (1, 0), (7, 0), (7, 7))
        records = map(sites) do site
            state = T(Int16.(site))
            (add_agent!(sim, state), state)
        end
        finish_init!(sim; distribute=false)

        for (; name, definition) in cell_query_small_grid_cases
            @testset "$name" begin
                seen = Set{AgentID}()
                apply!(sim, T, T, []; neighborhoods=name) do state, id, sim
                    push!(seen, id)
                    expected = cell_query_oracle(records, id, state.pos,
                                                 definition)
                    @test length(expected) == (state.pos == (0, 0) ? 1 : 0)
                    cell_query_check_forms(sim, id, name, expected)
                    nothing
                end
                @test seen == Set(first.(records))
            end
        end
        finish_simulation!(sim)
    end
end

const cell_query_adaptive_definition = GeometricNeighborhood(
    ContinuousSpace(((0.0, 2004.0), (0.0, 2002.0))),
    A, B; position_func=cell_query_test_position,
    radius=2.0, project=projection,
)

const cell_query_adaptive_model = let
    types = geom_test_types() |> register_agenttype!(B)
    for name in (:dense, :sparse, :auto)
        register_geom_neighborhood!(
            types, name, cell_query_adaptive_definition;
            backend=NodeSharedCellList(cell_index=name),
        )
    end
    create_model(types, "GeomCellAdaptiveRegressionModel")
end

const cell_query_typed_forms = (
    (geom_neighborids, AgentID),
    (geom_neighborstates, NamedTuple{(:x,),Tuple{Float64}}),
    (geom_neighbors, Tuple{AgentID,NamedTuple{(:x,),Tuple{Float64}}}),
)

function cell_query_check_storage(iter, runtime, has_hits)
    @test iter isa Vahana.NodeCellQuery
    @test iter.prepared === runtime.prepared
    @test iter.stencil === runtime.static_data.stencil
    @test iter.runs === nothing || iter.runs === runtime.static_data.runs
    @test all(fieldnames(typeof(iter))) do field
        field in (:prepared, :stencil, :runs) || isbits(getfield(iter, field))
    end
    item = iterate(iter)
    if has_hits
        @test item !== nothing && item[2] isa NTuple{3,Int}
    else
        @test item === nothing
    end
end

@testset "NodeSharedCellList empty snapshots and adaptive inference" begin
    if mpi.size == 1
        definition = cell_query_adaptive_definition
        observed = Dict{Tuple{Symbol,Int,Int},Type}()
        # 1001 × 1000 cells exceed the unconditional dense limit.
        dense_count = cld(1001 * 1000, 2)
        for (nneighbors, names) in ((0, (:dense, :sparse, :auto)),
                                    (1, (:auto,)), (dense_count, (:auto,)))
            sim = create_simulation(cell_query_adaptive_model)
            query_id = add_agent!(sim, A(SVector(1f0, 1f0)))
            records = map(1:nneighbors) do i
                neighbor = i <= 3 ? B((1.0, Float64(i))) : B((100.0, 100.0))
                (add_agent!(sim, neighbor), neighbor)
            end
            finish_init!(sim; distribute=false)

            for name in names
                @testset "$name with $nneighbors neighbors" begin
                    query = Val(name)
                    runtime = getproperty(sim.geom_neighborhoods, name)
                    use_dense = name === :dense || nneighbors == dense_count
                    layout = use_dense ? Vahana.NodeCellDensePrepared :
                             Vahana.NodeCellSparsePrepared
                    seen = AgentID[]
                    apply!(sim, A, [A, B], []; neighborhoods=name) do a, id, sim
                        push!(seen, id)
                        @test runtime.prepared isa layout
                        @test length(runtime.prepared.records.values) ==
                              nneighbors
                        counts = runtime.static_data.geometry.cell_counts
                        @test counts == (1001, 1000)
                        expected = cell_query_oracle(
                            records, id, cell_query_test_position(a),
                            definition,
                        )
                        @test length(expected) == min(nneighbors, 3)
                        cell_query_check_forms(sim, id, name, expected)
                        for (i, (search, T)) in
                            enumerate(cell_query_typed_forms)
                            iter = if name === :auto
                                cell_query_call(search, sim, id, query)
                            else
                                @inferred cell_query_call(
                                    search, sim, id, query,
                                )
                            end
                            @test eltype(iter) === T
                            @test collect(iter) isa Vector{T}
                            cell_query_check_storage(iter, runtime,
                                                     !isempty(expected))
                            observed[(name, nneighbors, i)] = typeof(iter)
                        end
                        nothing
                    end
                    @test seen == [query_id]
                    @test runtime.prepared === nothing
                end
            end
            finish_simulation!(sim)
        end

        sim = create_simulation(cell_query_adaptive_model)
        for (i, (search, _)) in enumerate(cell_query_typed_forms)
            dense = observed[(:dense, 0, i)]
            sparse = observed[(:sparse, 0, i)]
            @test observed[(:auto, 0, i)] === observed[(:auto, 1, i)] === sparse
            @test observed[(:auto, dense_count, i)] === dense
            sig = Tuple{typeof(search),typeof(sim),AgentID,Val{:auto}}
            inferred = only(Base.return_types(cell_query_call, sig))
            @test inferred === Union{dense,sparse}
        end
        finish_simulation!(sim)
    end
end

function cell_query_manhattan_guard_fixture()
    endpoint = (typemin(Int8), typemax(Int8))
    bounds = (ntuple(_ -> endpoint, 128)..., (typemin(Int8), Int8(126)))
    corner = ntuple(_ -> typemin(Int8), 128)
    at_limit = SVector((corner..., Int8(-1)))
    over_limit = SVector((corner..., Int8(0)))
    domain = GridSpace(bounds; metric=:manhattan)
    domain, at_limit, over_limit
end

@testset "NodeSharedCellList Grid Manhattan distance guard" begin
    domain, at_limit, over_limit = cell_query_manhattan_guard_fixture()
    # The first 128 axes contribute 128 * 255 = 32640 sites of reach.
    # The final axis can add 127 (fits Int16) or 128 (overflows Int16).
    @test Vahana._node_cell_check_distance(domain, at_limit) === nothing
    @test_throws AssertionError Vahana._node_cell_check_distance(
        domain, over_limit,
    )
    # Base reach 32700 plus 125 overflows, but plus half the period fits.
    bounds = (domain.bounds[1:128]..., (Int8(0), Int8(60)),
              (Int8(-63), Int8(62)))
    pos = SVector((Tuple(at_limit)[1:128]..., Int8(0), Int8(-63)))
    nonperiodic = GridSpace(bounds; metric=:manhattan)
    mixed = GridSpace(bounds; periodic=ntuple(i -> i == 130, 130),
                      metric=:manhattan)
    @test_throws AssertionError Vahana._node_cell_check_distance(
        nonperiodic, pos,
    )
    @test Vahana._node_cell_check_distance(mixed, pos) === nothing
end

@testset "NodeSharedCellList queries across two ranks on one host" begin
    if mpi.size == 2 && mpi.shmsize == 2
        sim = create_simulation(cell_query_adaptive_model)
        query_id = add_agent!(sim, A(SVector(1f0, 1f0)))
        sites = if mpi.rank == 0
            ((1.0, 1.0), (3.0, 1.0), (6.0, 6.0))
        else
            ((1.0, 1.0),)
        end
        local_records = Tuple{AgentID,B}[]
        for pos in sites
            state = B(pos)
            push!(local_records, (add_agent!(sim, state), state))
        end
        finish_init!(sim; distribute=false)
        records = Vahana.join(local_records)
        remote_ids = setdiff(first.(records), first.(local_records))
        definition = cell_query_adaptive_definition
        @test length(records) == 4

        for name in (:dense, :sparse, :dense)
            seen = AgentID[]
            apply!(sim, A, [A, B], []; neighborhoods=name) do a, id, sim
                push!(seen, id)
                expected = cell_query_oracle(
                    records, id, cell_query_test_position(a), definition,
                )
                @test length(expected) == 3
                @test any(in(remote_ids), first.(expected))
                cell_query_check_forms(sim, id, name, expected)
                nothing
            end
            @test seen == [query_id]
        end
        finish_simulation!(sim)
    end
end
