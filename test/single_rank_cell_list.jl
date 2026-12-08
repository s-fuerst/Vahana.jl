@testset "SingleRankCellList" begin
    if mpi.size != 1
        types = ModelTypes() |> register_agenttype!(B)
        message = "SingleRankCellList requires exactly one MPI rank."
        @test_throws ArgumentError(message) register_geom_neighborhood!(
            types, :local_only, space, B, B; backend=SingleRankCellList(),
        )
    else
        @testset "Local and shared query parity" begin
            for metric in (:euclidean, :manhattan, :chebyshev)
                domain = ContinuousSpace(
                    ((0.0, 10.0), (0.0, 10.0)); periodic=(true, false), metric,
                )
                definition = GeometricNeighborhood(
                    domain, B, B; radius=1.0, project=projection,
                )
                types = ModelTypes() |> register_agenttype!(B)
                for (name, backend) in (
                    (:local_dense, SingleRankCellList(cell_index=:dense)),
                    (:local_sparse, SingleRankCellList(cell_index=:sparse)),
                    (:local_auto, SingleRankCellList()),
                    (:shared, NodeSharedCellList(cell_index=:dense)),
                )
                    register_geom_neighborhood!(types, name, definition;
                                                backend)
                end
                model = create_model(types, "GeomSingleRank_$metric")
                sim = create_simulation(model)
                sites = ((0.0, 0.0), (9.5, 0.0), (0.5, 1.0),
                         (4.0, 4.0), (4.0, 4.0), (5.0, 4.0))
                records = map(sites) do site
                    state = B(site)
                    (add_agent!(sim, state), state)
                end
                finish_init!(sim; distribute=false)

                names = (:local_dense, :local_sparse, :local_auto, :shared)
                for _ in 1:2
                    apply!(sim, B, B, []; neighborhoods=names) do state, id, sim
                        expected = cell_query_oracle(records, id, state.pos,
                                                     definition)
                        reference = collect(geom_neighbors(sim, id, :shared))
                        for name in (:local_dense, :local_sparse, :local_auto)
                            cell_query_check_forms(sim, id, name, expected)
                            @test collect(geom_neighbors(sim, id, name)) ==
                                  reference
                        end
                        runtimes = sim.geom_neighborhoods
                        dense = @inferred cell_query_call(
                            geom_neighbors, sim, id, Val(:local_dense),
                        )
                        sparse = @inferred cell_query_call(
                            geom_neighbors, sim, id, Val(:local_sparse),
                        )
                        @test dense.prepared === runtimes.local_dense.prepared
                        @test sparse.prepared === runtimes.local_sparse.prepared
                        @test dense.prepared.records isa Vector
                        @test sparse.prepared.keys isa Vector{UInt64}
                        @test runtimes.local_auto.prepared isa
                              Vahana.LocalCellDensePrepared
                        sig = Tuple{
                            typeof(geom_neighbors),typeof(sim),AgentID,
                            Val{:local_auto},
                        }
                        inferred = only(Base.return_types(cell_query_call, sig))
                        @test inferred === Union{typeof(dense),typeof(sparse)}
                        nothing
                    end
                    @test all(names) do name
                        getproperty(sim.geom_neighborhoods, name).prepared ===
                            nothing
                    end
                end
                finish_simulation!(sim)
            end
        end

        @testset "Adaptive sparse grid and zero-byte projections" begin
            T = CellQueryGridAgent
            types = ModelTypes() |> register_agenttype!(T)
            domain = GridSpace(((0, 1_000_000),))
            variants = ((:local_ids, nothing), (:local_empty, _ -> false))
            for (name, filter) in variants
                register_geom_neighborhood!(
                    types, name, domain, T, T;
                    radius=0, position_func=g -> (g.pos[1],),
                    project=_ -> nothing, neighbor_filter=filter,
                    backend=SingleRankCellList(),
                )
            end
            sim = create_simulation(create_model(types, "GeomSingleRankGrid"))
            a = add_agent!(sim, T((Int16(0), Int16(0))))
            b = add_agent!(sim, T((Int16(0), Int16(0))))
            finish_init!(sim; distribute=false)
            names = (:local_ids, :local_empty)
            apply!(sim, T, T, []; neighborhoods=names) do _, id, sim
                @test collect(geom_neighborids(sim, id, :local_ids)) ==
                      [id == a ? b : a]
                @test isempty(geom_neighborids(sim, id, :local_empty))
                rt = sim.geom_neighborhoods.local_ids
                @test rt.prepared isa Vahana.LocalCellSparsePrepared
                nothing
            end
            finish_simulation!(sim)
        end

        @testset "Local sparse prefix directory" begin
            function build(layout)
                input = Vahana.NodeCellLocal(Int)
                for key in 2048:-2:0
                    Vahana._node_cell_push_local!(input, UInt64(key), key)
                end
                Vahana._local_cell_build!(input, UInt64(4095), layout)
            end
            dense = build(:dense)
            sparse = build(:sparse)
            @test sparse.prefix_shift >= 0
            @test dense.records == sparse.records == collect(0:2:2048)
            for (lo, hi) in ((0, 5), (31, 35), (2047, 2050), (3999, 4095))
                keys = UInt64(lo), UInt64(hi)
                d = Vahana._node_cell_record_range(dense, keys...)
                s = Vahana._node_cell_record_range(sparse, keys...)
                @test dense.records[d] == sparse.records[s]
            end
        end
    end
end
