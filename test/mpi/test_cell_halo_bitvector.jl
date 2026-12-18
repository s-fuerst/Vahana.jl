using MPI

include("../cell_halo_bitvector_fixture.jl")

enable_asserts(true)
suppress_warnings(true)

const bv_modes = (:baseline, :direct, :primary_secondary)
const bv_layouts = (:dense, :sparse, :auto)

const bv_mpi = let
    types = bv_types()
    space = GridSpace(((0, 31),); periodic=true)

    definition = GeometricNeighborhood(
        space, BVQuery, BVValue;
        radius=1, project=x -> x.label,
    )

    for packing in bv_modes, layout in bv_layouts
        backend = if packing === :baseline
            CellHalo(cell_index=layout)
        else
            CellHaloBitVector(
                cell_index=layout, packing=packing,
            )
        end

        register_geom_neighborhood!(
            types, Symbol(packing, layout), definition; backend,
        )
    end

    create_model(types, "BVMPIModel")
end

"""
Prepare a neighborhood and copy its ordered snapshot records before
releasing the runtime and its read views.
"""
function bv_snapshot(sim, runtime, readable)
    for T in readable
        BV.prepare_read!(sim, readable, T)
    end

    try
        runtime.prepared = BV.geom_prepare!(
            sim, runtime, [BVQuery], nothing,
        )
        copy(runtime.prepared.records)
    finally
        BV.geom_release!(sim, runtime)
        runtime.prepared = nothing

        for T in readable
            BV.finish_read!(sim, T)
        end
    end
end

"""
Check phase counts and logical communication volumes for one
instrumented neighborhood preparation.
"""
function bv_check_events(events, runtime, scenario)
    rank = mpi.rank
    n = mpi.size
    active = Int(mpi.active)

    phases = (
        BV.EL_cell_halo_expand,
        BV.EL_cell_halo_match,
        BV.EL_cell_halo_pack,
        BV.EL_cell_halo_records,
        BV.EL_cell_halo_count_exchange,
        BV.EL_cell_halo_payload_exchange,
    )

    for label in phases
        @test count(e -> e.label == label, events) == active
    end

    directory = (
        BV.EL_cell_halo_claims,
        BV.EL_cell_halo_routes,
    )

    @test !any(e -> e.label in directory, events)

    gather = filter(events) do e
        e.label in (BV.EL_join_sizes, BV.EL_join_values) &&
            String(e.type) == "Pair"
    end

    @test length(gather) == 2 * active

    traffic = filter(events) do e
        e.label in (
            BV.EL_cell_halo_intranode,
            BV.EL_cell_halo_internode,
        )
    end

    @test length(traffic) == 4 * active

    if mpi.active
        mixed = scenario === :mixed
        split = scenario === :split
        provider = split && rank in (0, 1)
        subscriber = split && rank in (2, 3)

        blocks = mixed ? 1 : Int(subscriber)
        total = mixed ? n : (split ? 2 : 0)

        sizes, values = gather

        @test sizes.label == BV.EL_join_sizes
        @test sizes.kind == BV.EK_allgather
        @test sizes.send_items == 1
        @test sizes.recv_items == n
        @test sizes.send_bytes == sizeof(Int)
        @test sizes.recv_bytes == n * sizeof(Int)

        bytes = sizeof(Pair{UInt64,UInt64})

        @test values.label == BV.EL_join_values
        @test values.kind == BV.EK_allgatherv
        @test values.send_items == blocks
        @test values.recv_items == total
        @test values.send_bytes == blocks * bytes
        @test values.recv_bytes == total * bytes

        counts = filter(e -> e.kind == BV.EK_alltoall, traffic)
        payload = filter(e -> e.kind == BV.EK_alltoallv, traffic)

        @test length(counts) == 2
        @test length(payload) == 2

        count_bytes = (n - 1) * sizeof(MPI.API.MPI_Count)

        @test sum(e -> e.send_bytes, counts) == count_bytes
        @test sum(e -> e.recv_bytes, counts) == count_bytes

        sent = mixed ? 3 * (n - 1) : 2 * Int(provider)
        received = mixed ? 3 * (n - 1) : 2 * Int(subscriber)

        R = BV._node_cell_record_type(runtime.registration)
        record_bytes = MPI.Types.size(MPI.Datatype(R))

        @test sum(e -> e.send_items, payload) == sent
        @test sum(e -> e.recv_items, payload) == received

        @test sum(e -> e.send_bytes, payload) ==
            sent * record_bytes
        @test sum(e -> e.recv_bytes, payload) ==
            received * record_bytes
    end

    nothing
end

"""
Compare ordered snapshots and all public query modes across packing
strategies and index layouts on identical distributed inputs.
"""
function bv_case(scenario, logging)
    sim = create_simulation(bv_mpi)
    rank = mpi.rank

    if scenario === :mixed
        add_agent!(sim, BVQuery((0,)))

        # Interleaved records, periodic neighbors and an unmatched cell.
        for (i, x) in enumerate((31, 0, 9, 0))
            add_agent!(sim, BVValue((x,), 10 * rank + i))
        end
    elseif scenario === :split
        if rank in (0, 1)
            add_agent!(sim, BVValue((5,), rank + 1))
        elseif rank in (2, 3)
            add_agent!(sim, BVQuery((6,)))
        end
        # Rank 4 remains completely empty.
    end

    finish_init!(sim; distribute=false)

    readable = DataType[BVQuery, BVValue]
    reference = nothing

    for packing in bv_modes, layout in bv_layouts
        name = Symbol(packing, layout)
        runtime = getproperty(sim.geom_neighborhoods, name)
        records = bv_snapshot(sim, runtime, readable)

        seen = Any[]
        start = length(sim.instrumentation.events) + 1

        apply!(sim, BVQuery, readable, [];
               neighborhoods=name) do _, id, sim
            pairs = collect(geom_neighbors(sim, id, name))
            ids = collect(geom_neighborids(sim, id, name))
            values = collect(geom_neighborstates(sim, id, name))

            push!(seen, (pairs, ids, values))
            nothing
        end

        if isnothing(reference)
            reference = (records, seen)
        end

        @test (records, seen) == reference
        @test isnothing(runtime.prepared)

        if scenario === :mixed
            @test length(records) == 3 * mpi.size + 1
            @test length(only(seen)[1]) == 3 * mpi.size

            expected = [
                10 * r + i
                for r in 0:(mpi.size - 1)
                for i in (1, 2, 4)
            ]

            @test sort(only(seen)[3]) == expected
        elseif scenario === :split && rank in (2, 3)
            @test only(seen)[3] == [1, 2]
        else
            @test isempty(seen)
            @test length(records) ==
                Int(scenario === :split && rank in (0, 1))
        end

        if logging && packing !== :baseline
            events = sim.instrumentation.events[start:end]
            bv_check_events(events, runtime, scenario)
            @test isempty(sim.instrumentation.stack)
        end
    end

    finish_simulation!(sim)
end

@testset "Bitvector snapshot and query parity" begin
    bv_case(:mixed, false)
end

enable_instrumentation(true)

@testset "Instrumented bitvector preparation" begin
    bv_case(:mixed, true)
    bv_case(:empty, true)

    if mpi.size == 5
        bv_case(:split, true)
    end
end

enable_instrumentation(false)
