using Test
using Vahana
using MPI
using StaticArrays

enable_asserts(true)
suppress_warnings(true)

struct HaloMPIQuery
    # Position on the periodic test lattice.
    pos::NTuple{1,Int}
    # Value used for projection comparison.
    label::Int
end

struct HaloMPINeighbor
    # Position on the periodic test lattice.
    pos::NTuple{1,Int}
    # Value used for projection comparison.
    label::Int
end

struct HaloMPIEdge
    # Edge payload; only the presence of an edge type matters here.
    label::Int
end

const halo_mpi_model = let
    types = ModelTypes() |>
        register_agenttype!(HaloMPIQuery) |>
        register_agenttype!(HaloMPINeighbor) |>
        register_edgetype!(HaloMPIEdge)
    space = GridSpace(((0, 31),); periodic=(true,))
    definition = GeometricNeighborhood(
        space, HaloMPIQuery, HaloMPINeighbor; radius=1,
        project=state -> state.label,
    )
    register_geom_neighborhood!(
        types, :halo, definition;
        backend=Vahana.CellHalo(; cell_index=:dense),
    )
    create_model(types, "HaloMPIModel")
end

@testset "CellHalo halo exchange routes and records" begin
    if mpi.size == 5
        sim = create_simulation(halo_mpi_model)
        if mpi.rank == 0
            add_agent!(sim, HaloMPINeighbor((5,), 1))
        elseif mpi.rank == 1
            add_agent!(sim, HaloMPINeighbor((5,), 2))
        elseif mpi.rank in (2, 3)
            add_agent!(sim, HaloMPIQuery((6,), 1))
        end
        # Rank 4 stays empty and must still join every collective.
        finish_init!(sim; distribute=false)

        # Phase 1: prepare manually and inspect the snapshot.
        readable = DataType[HaloMPIQuery, HaloMPINeighbor]
        for T in readable
            Vahana.prepare_read!(sim, readable, T)
        end
        runtime = sim.geom_neighborhoods.halo
        try
            # Equivalence of the direct and merge-based dense builds.
            static_data = runtime.static_data
            first = Vahana._cell_halo_collect_inputs(
                sim, runtime, [HaloMPIQuery], nothing,
            )
            second = Vahana._cell_halo_collect_inputs(
                sim, runtime, [HaloMPIQuery], nothing,
            )
            R = eltype(first.supply.records)
            fabricated = R[
                R(SVector{1,Int64}((5,)), UInt64(777), 31),
                R(SVector{1,Int64}((6,)), UInt64(888), 32),
                R(SVector{1,Int64}((7,)), UInt64(999), 33),
            ]
            direct = Vahana._cell_halo_build_direct!(
                first.supply, fabricated, static_data.geometry, static_data,
            )
            Vahana._cell_halo_merge!(
                second.supply, fabricated, static_data.geometry,
            )
            merged = Vahana._local_cell_build!(
                second.supply, static_data.geometry.max_cell_id, :dense,
            )
            @test direct.records == merged.records
            @test direct.offsets == merged.offsets

            prepared = Vahana.geom_prepare!(
                sim, runtime, [HaloMPIQuery], nothing,
            )
            runtime.prepared = prepared
            ids = [record.id for record in prepared.records]
            if mpi.rank in (2, 3)
                # Each subscriber receives both providers exactly once.
                @test length(ids) == 2
                @test length(unique(ids)) == 2
                @test sort(unique(Vahana.process_nr(id) for id in ids)) ==
                    [0, 1]
            else
                # Providers hold only their own records; rank 4 none.
                # No route reaches a rank that did not subscribe.
                @test all(id -> Vahana.process_nr(id) == mpi.rank, ids)
            end
        finally
            Vahana.geom_release!(sim, runtime)
            runtime.prepared = nothing
            for T in readable
                Vahana.finish_read!(sim, T)
            end
        end

        # Phase 2: end-to-end query through apply!.
        seen = Dict{Int,Vector{Int}}()
        apply!(sim, HaloMPIQuery, [HaloMPIQuery, HaloMPINeighbor], [];
               neighborhoods=:halo) do _, id, sim
            values = Int[]
            for (_, projection) in geom_neighbors(sim, id, :halo)
                push!(values, projection)
            end
            seen[mpi.rank] = sort(values)
            nothing
        end
        if mpi.rank in (2, 3)
            @test seen[mpi.rank] == [1, 2]
        else
            @test isempty(get(seen, mpi.rank, Int[]))
        end
        finish_simulation!(sim)
    end
end

@testset "CellHalo globally empty snapshot" begin
    sim = create_simulation(halo_mpi_model)
    finish_init!(sim; distribute=false)
    readable = DataType[HaloMPIQuery, HaloMPINeighbor]
    for T in readable
        Vahana.prepare_read!(sim, readable, T)
    end
    runtime = sim.geom_neighborhoods.halo
    try
        prepared = Vahana.geom_prepare!(
            sim, runtime, [HaloMPIQuery], nothing,
        )
        @test isempty(prepared.records)
        Vahana.geom_release!(sim, runtime)
    finally
        runtime.prepared = nothing
        for T in readable
            Vahana.finish_read!(sim, T)
        end
    end
    finish_simulation!(sim)
end

enable_instrumentation(true)

@testset "CellHalo instrumentation" begin
    sim = create_simulation(halo_mpi_model)
    add_agent!(sim, HaloMPIQuery((5,), 1))
    add_agent!(sim, HaloMPINeighbor((5,), 2))
    finish_init!(sim; distribute=false)

    readable = DataType[HaloMPIQuery, HaloMPINeighbor]
    apply!(sim, HaloMPIQuery, readable, []; neighborhoods=:halo) do _, _, _
        nothing
    end

    events = sim.instrumentation.events
    @test count(e -> e.label == Vahana.EL_prepare_spatial, events) == 1
    labels = (
        Vahana.EL_cell_halo_claims,
        Vahana.EL_cell_halo_routes,
        Vahana.EL_cell_halo_records,
    )
    for label in labels
        @test count(e -> e.label == label, events) == Int(mpi.active)
    end
    @test Vahana._cell_halo_traffic_by_node(
        [99, 2, 3, 4], [99, 5, 6, 7], 0, 2,
    ) == ((2, 5), (7, 13))

    R = Vahana._node_cell_record_type(
        sim.geom_neighborhoods.halo.registration,
    )
    for (label, peers) in (
        (Vahana.EL_cell_halo_intranode, mpi.shmsize - 1),
        (Vahana.EL_cell_halo_internode, mpi.size - mpi.shmsize),
    )
        traffic = filter(e -> e.label == label, events)
        counts = filter(e -> e.kind == Vahana.EK_alltoall, traffic)
        payload = filter(e -> e.kind == Vahana.EK_alltoallv, traffic)
        @test length(counts) == length(payload) == 3 * Int(mpi.active)
        @test all(counts) do e
            bytes = peers * sizeof(MPI.API.MPI_Count)
            e.send_items == e.recv_items == peers &&
                e.send_bytes == e.recv_bytes == bytes
        end

        records = filter(e -> String(e.type) == string(nameof(R)), payload)
        @test length(records) == Int(mpi.active)
        @test all(records) do e
            bytes = peers * MPI.Types.size(MPI.Datatype(R))
            e.send_items == e.recv_items == peers &&
                e.send_bytes == e.recv_bytes == bytes
        end
    end
    @test isempty(sim.instrumentation.stack)
    finish_simulation!(sim)
end

enable_instrumentation(false)