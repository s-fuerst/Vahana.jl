include("cell_halo_bitvector_fixture.jl")

const bv_local = let
    types = bv_types()
    space = GridSpace(((0, 127),); periodic=true)

    definition = GeometricNeighborhood(
        space, [BVQuery, BVValue], BVValue;
        radius=1, neighbor_filter=x -> x.label > 0,
    )

    register_geom_neighborhood!(
        types, :bits, definition; backend=CellHaloBitVector(),
    )

    create_model(types, "BVLocalModel")
end

@testset "Bitvector registration" begin
    types = bv_types()
    space = GridSpace(((0, 127),); periodic=true)
    definition = GeometricNeighborhood(
        space, BVQuery, BVValue; radius=1,
    )

    @test_throws ArgumentError register_geom_neighborhood!(
        types, :invalid, definition;
        backend=CellHaloBitVector(packing=:invalid),
    )

    register_geom_neighborhood!(
        types, :default, definition; backend=CellHaloBitVector(),
    )
    registration = last(types.geom_neighborhoods)
    @test registration.backend.packing === :direct

    register_geom_neighborhood!(
        types, :primary, definition;
        backend=CellHaloBitVector(packing=:primary_secondary),
    )
    registration = last(types.geom_neighborhoods)
    @test registration.backend.packing === :primary_secondary
end

"""
Construct a sparse cell mask from a sequence of integer keys.
"""
function bv_mask(keys)
    mask = BV.CellHaloMask()
    for key in keys
        BV._cell_halo_set_bit!(mask, UInt64(key))
    end
    mask
end

"""
Decode a sparse mask independently by inspecting all 64 bits.
"""
function bv_decode(mask)
    Set(
        64 * block + i
        for (block, bits) in mask
        for i in 0:63 if isodd(bits >> i)
    )
end

@testset "Sparse cell masks" begin
    high = typemax(UInt64)
    keys = UInt64[0, 1, 63, 64, 65, high - 1, high]

    mask = bv_mask(vcat(keys, keys))

    @test bv_decode(mask) == Set(keys)
    @test length(mask) == 3
    @test all(!iszero, values(mask))
    @test isempty(bv_decode(bv_mask(Int[])))
end

@testset "Demand and supply selection" begin
    sim = create_simulation(bv_local)

    a = add_agent!(sim, BVQuery((0,)))
    add_agent!(sim, BVQuery((0,)))
    b = add_agent!(sim, BVQuery((1,)))
    v = add_agent!(sim, BVValue((64,), 1))
    add_agent!(sim, BVValue((63,), -1))

    add_edge!(sim, b, a, BVEdge(1))
    add_edge!(sim, b, v, BVEdge(2))

    finish_init!(sim; distribute=false)

    runtime = sim.geom_neighborhoods.bits
    readable = DataType[BVEdge, BVQuery, BVValue]

    for T in readable
        BV.prepare_read!(sim, readable, T)
    end

    try
        cases = (
            ([BVQuery], nothing, [127, 0, 1, 2]),
            ([BVQuery], BVEdge, [127, 0, 1]),
            ([BVValue], BVEdge, [63, 64, 65]),
        )

        for (call, edge, expected) in cases
            input = BV._cell_halo_collect_inputs(
                sim, runtime, call, edge,
            )

            @test bv_decode(input.demand) == Set(expected)
            @test bv_decode(input.supply_mask) == Set([64])
            @test only(input.supply.records).id == v
        end
    finally
        for T in readable
            BV.finish_read!(sim, T)
        end
        finish_simulation!(sim)
    end
end

"""
Compare sparse demand expansion with an independent traversal of
the original geometric stencil for each supplied group of origins.

Return the static data for additional structural checks.
"""
function bv_check_stencil(space, radius, groups)
    geometry, offsets = if space isa GridSpace
        BV.GridCellGeometry(space, 1.0), BV._grid_stencil_offsets
    else
        BV.ContinuousCellGeometry(space, 1.0),
        BV._continuous_stencil_offsets
    end

    stencil = offsets(geometry, space, radius)
    cells = BV.CellListStaticData(
        geometry, :sparse, nothing, stencil,
    )
    data = BV._cell_halo_bit_stencils(cells)

    counts = geometry.cell_counts
    periodic = space.periodic
    zeroes = map(zero, counts)

    for origins in groups
        keys = [
            BV._stencil_key(counts, periodic, x, zeroes)
            for x in origins
        ]

        expected = Set{UInt64}()

        for x in origins, offset in stencil
            key = BV._stencil_key(counts, periodic, x, offset)

            if key !== nothing
                push!(expected, key)
            end
        end

        actual = BV._cell_halo_expand_demand(
            bv_mask(keys), data, periodic,
        )

        @test bv_decode(actual) == expected
    end

    data
end

@testset "Bit stencil expansion" begin
    # Every possible bit position, with runs spanning multiple blocks.
    line = GridSpace(((0, 320),))
    data = bv_check_stencil(
        line, 70.0, ([(x,)] for x in 128:191),
    )

    @test all(!isempty, data.masks)

    # Mixed periodicity and interior and boundary origins in one block.
    plane = ContinuousSpace(
        ((0.0, 17.0), (0.0, 11.0));
        periodic=(true, false),
    )

    bv_check_stencil(
        plane, 1.0,
        [
            [(0, 2), (4, 2)],
            [(16, 10)],
            [(5, 5)],
        ],
    )

    # No origin can use the interior fast path.
    tiny = GridSpace(((0, 1), (0, 1)))
    data = bv_check_stencil(tiny, 1.0, [[(0, 0)]])
    @test all(isempty, data.masks)

    # Valid four-dimensional keys beyond the signed integer range.
    large = GridSpace(ntuple(_ -> (0, 65534), 4))
    data = bv_check_stencil(
        large, 1.0,
        [
            [(1, 2, 3, 40000)],
            [(0, 0, 0, 65534)],
        ],
    )

    @test data.cells.geometry.max_cell_id > typemax(Int64)
end

@testset "Routing and packing" for R in (
    BV.NodeCellRecord0{SVector{1,Int}},
    BV.NodeCellRecord{SVector{1,Int},Int},
)
    supply = BV.NodeCellLocal(R)

    keys = [0, 63, 0, 64, 63, 0, (100:170)..., 900]

    for (i, key) in enumerate(keys)
        record = BV._node_cell_record(
            R, SVector(key), UInt64(i), i,
        )
        BV._node_cell_push_local!(supply, UInt64(key), record)
    end

    mask = bv_mask(keys)

    # Peer indices are one-based. Rank 65 is the local rank.
    requests = [Int[] for _ in 1:129]
    requests[1] = [0, 999]
    requests[64] = [0, 63]
    requests[65] = [0, 63, 64]
    requests[66] = [64, 100]
    requests[128] = [63]
    requests[129] = [0, 63, 900]

    blocks = [
        sort!(collect(bv_mask(xs)); by=first)
        for xs in requests
    ]

    counts = length.(blocks)
    incoming = (;
        items=vcat(blocks...),
        counts,
        displs=cumsum(counts) .- counts,
    )

    # Independent reference using ordinary membership tests.
    wanted = [
        p != 66 && key in requests[p]
        for p in 1:129, key in supply.keys
    ]

    firstpeer = [
        something(findfirst(column), 0)
        for column in eachcol(wanted)
    ]

    for packing in (:direct, :primary_secondary)
        routes = BV._cell_halo_match_demand(
            incoming, supply, mask, 65, packing,
        )

        displs, total = BV._node_cell_recv_layout(
            routes.counts, sizeof(R),
        )

        send = Vector{R}(undef, total)
        cursor = Int.(displs)

        BV._cell_halo_pack!(send, cursor, supply, routes)

        @test cursor == displs + routes.counts

        if packing === :direct
            @test routes.dest == vec(wanted)
            @test routes.npeers == vec(sum(wanted; dims=1))
        else
            @test routes.firstpeer == firstpeer
        end

        previous = 0

        for p in 1:129
            slots = findall(wanted[p, :])

            if packing === :direct
                selected = [
                    p != 66 && key in requests[p]
                    for key in keys
                ]
                expected = supply.records[selected]
            else
                primary = filter(i -> firstpeer[i] == p, slots)
                secondary = setdiff(slots, primary)

                section = (previous + 1):routes.stops[p]
                @test routes.secondary[section] == secondary

                previous = routes.stops[p]

                expected = R[
                    record
                    for i in vcat(primary, secondary)
                    for record in supply.records
                    if record.position[1] == supply.keys[i]
                ]
            end

            range = (displs[p] + 1):cursor[p]
            @test send[range] == expected
        end

        if packing === :primary_secondary
            @test previous == length(routes.secondary)
        end
    end

    # Synthetic overflow without allocating oversized record buffers.
    supply.counts[1] = typemax(Int)

    for packing in (:direct, :primary_secondary)
        @test_throws OverflowError BV._cell_halo_match_demand(
            incoming, supply, mask, 65, packing,
        )
    end
end

@testset "Exchange size limits" begin
    limit = Int(typemax(Cint))

    @test BV._fits_mpi_cint([0, limit])
    @test !BV._fits_mpi_cint([0, limit + 1])

    bytes = sizeof(Pair{UInt64,UInt64})
    capacity = typemax(Int) ÷ bytes

    @test_throws OverflowError BV._node_cell_recv_layout(
        [capacity + 1], bytes,
    )

    @test_throws OverflowError BV._node_cell_recv_layout(
        [capacity, 1], bytes,
    )
end
