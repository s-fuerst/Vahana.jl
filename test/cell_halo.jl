struct HaloGateQuery
    # Position on the periodic test lattice.
    pos::NTuple{1,Int}
    # Value used for filtering and projection.
    label::Int
end

struct HaloGateNeighbor
    # Position on the periodic test lattice.
    pos::NTuple{1,Int}
    # Value used for filtering and projection.
    label::Int
end

struct HaloGateEdge
    # Edge payload; only the target ID matters in these tests.
    label::Int
end

const halo_gate_names = (:halo_dense, :halo_sparse, :halo_auto)

const halo_gate_model = let
    types = ModelTypes() |>
        register_agenttype!(HaloGateQuery) |>
        register_agenttype!(HaloGateNeighbor) |>
        register_edgetype!(HaloGateEdge)
    agents = [HaloGateQuery, HaloGateNeighbor]
    space = GridSpace(((0, 31),); periodic=(true,))
    definition = GeometricNeighborhood(
        space, agents, agents; radius=1,
        neighbor_filter=state -> state.label > 0,
        project=state -> state.label,
    )
    register_geom_neighborhood!(types, :reference, definition)
    for (name, layout) in zip(halo_gate_names, (:dense, :sparse, :auto))
        register_geom_neighborhood!(
            types, name, definition; backend=Vahana.CellHalo(cell_index=layout),
        )
    end
    create_model(types, "HaloGateModel")
end

@testset "CellHalo local query parity" begin
    if mpi.size in (1, 2)
        sim = create_simulation(halo_gate_model)
        origin = 16 * mpi.rank
        a = add_agent!(sim, HaloGateQuery((origin,), 1))
        b = add_agent!(sim, HaloGateNeighbor((origin,), 2))
        c = add_agent!(sim, HaloGateNeighbor((mod(origin - 1, 32),), 3))
        add_agent!(sim, HaloGateNeighbor((origin,), -1))
        finish_init!(sim; distribute=false)

        seen = AgentID[]
        apply!(sim, HaloGateQuery, [HaloGateQuery, HaloGateNeighbor], [];
               neighborhoods=:reference) do _, id, sim
            push!(seen, id)
            expected = sort([(b, 2), (c, 3)])
            reference = sort!(collect(geom_neighbors(sim, id, :reference)))
            @test reference == expected

            for name in halo_gate_names
                runtime = getproperty(sim.geom_neighborhoods, name)
                (; demand, supply) = Vahana._cell_halo_collect_inputs(
                    sim, runtime, [HaloGateQuery], nothing,
                )
                @test length(demand) == 3
                runtime.prepared = Vahana._cell_halo_build!(
                    supply, runtime.static_data,
                )
                try
                    actual = sort!(collect(geom_neighbors(sim, id, name)))
                    @test actual == reference
                finally
                    runtime.prepared = nothing
                end
            end
            nothing
        end
        @test seen == [a]
        finish_simulation!(sim)
    end
end

@testset "CellHalo demand and supply with edge selection" begin
    if mpi.size in (1, 2)
        sim = create_simulation(halo_gate_model)
        expected_offers = AgentID[]
        expected_callbacks = AgentID[]
        if mpi.rank == 0
            a = add_agent!(sim, HaloGateQuery((0,), 1))
            source = add_agent!(sim, HaloGateQuery((6,), 2))
            b = add_agent!(sim, HaloGateNeighbor((12,), 3))
            add_agent!(sim, HaloGateNeighbor((0,), -1))
            add_edge!(sim, source, a, HaloGateEdge(1))
            add_edge!(sim, source, b, HaloGateEdge(2))
            append!(expected_offers, (a, source, b))
            push!(expected_callbacks, a)
        end
        if mpi.rank == mpi.size - 1
            near = add_agent!(sim, HaloGateNeighbor((31,), 4))
            push!(expected_offers, near)
        end
        finish_init!(sim; distribute=false)

        # Prepare the same read views on all ranks, even without callbacks.
        readable = DataType[HaloGateEdge, HaloGateQuery, HaloGateNeighbor]
        for T in readable
            Vahana.prepare_read!(sim, readable, T)
        end
        try
            runtime = sim.geom_neighborhoods.halo_sparse
            selected = Vahana._cell_halo_collect_inputs(
                sim, runtime, [HaloGateQuery], HaloGateEdge,
            )
            all_queries = Vahana._cell_halo_collect_inputs(
                sim, runtime, [HaloGateQuery], nothing,
            )
            both_types = Vahana._cell_halo_collect_inputs(
                sim, runtime, [HaloGateQuery, HaloGateNeighbor], HaloGateEdge,
            )
            if mpi.rank == 0
                @test selected.demand == Set(UInt64[31, 0, 1])
                @test all_queries.demand == Set(UInt64[31, 0, 1, 5, 6, 7])
                @test both_types.demand == Set(UInt64[31, 0, 1, 11, 12, 13])
            else
                @test isempty(selected.demand)
                @test isempty(all_queries.demand)
                @test isempty(both_types.demand)
                @test length(expected_offers) == 1
            end
            for input in (selected, all_queries, both_types)
                ids = Set(record.id for record in input.supply.records)
                @test ids == Set(expected_offers)
            end
        finally
            for T in readable
                Vahana.finish_read!(sim, T)
            end
        end

        seen = AgentID[]
        apply!(sim, HaloGateQuery, readable, [];
               with_edge=HaloGateEdge) do _, id, sim
            push!(seen, id)
            nothing
        end
        @test seen == expected_callbacks
        finish_simulation!(sim)
    end
end
