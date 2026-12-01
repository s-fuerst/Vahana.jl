using Vahana, StaticArrays, Test

enable_asserts(true)
suppress_warnings(true)

ranks_per_node = mpi.shmsize
if mpi.size ÷ ranks_per_node < 2 || ranks_per_node < 2
    error("Cell-list acceptance requires at least two nodes and two ranks each.")
end

struct MultinodeCellQuery
    # Position at which this agent queries the snapshot.
    pos::SVector{2,Int}
end

struct MultinodeCellNeighbor
    # Position contributed to the snapshot before filtering.
    pos::SVector{2,Int}
end

struct MultinodeCellEdge end

const multinode_cell_space = GridSpace(((0, 7), (0, 7)))
const multinode_cell_cases = (
    (:dense, :dense, false), (:sparse, :sparse, false),
    (:empty_dense, :dense, true), (:empty_sparse, :sparse, true),
)

const multinode_cell_model = let
    Q, B = MultinodeCellQuery, MultinodeCellNeighbor
    types = ModelTypes() |>
        register_agenttype!(Q) |>
        register_agenttype!(B) |>
        register_edgetype!(MultinodeCellEdge)
    for (name, layout, empty_snapshot) in multinode_cell_cases
        filter = empty_snapshot ? (_ -> false) : nothing
        definition = GeometricNeighborhood(
            multinode_cell_space, a -> a.pos, Q, B;
            radius=1, cell_size=1, neighbor_filter=filter, project=b -> b.pos,
        )
        register_geom_neighborhood!(
            types, name, definition;
            backend=NodeSharedCellList(cell_index=layout),
        )
    end
    create_model(types, "MultinodeCellAcceptance")
end

@testset "NodeSharedCellList multi-node acceptance" begin
    sim = create_simulation(multinode_cell_model)
    Q, B = MultinodeCellQuery, MultinodeCellNeighbor
    # The last rank of the second node has neither queries nor neighbors.
    query_ids = AgentID[]
    if mpi.rank != 2 * ranks_per_node - 1
        for pos in (SVector(1, 1), SVector(6, 6))
            push!(query_ids, add_agent!(sim, Q(pos)))
        end
    end

    # Only the first node contributes records, with unequal rank counts.
    sites = if mpi.rank == 0
        ((1, 1), (1, 1), (2, 1), (6, 6), (4, 4))
    elseif mpi.rank == 1
        ((1, 2), (6, 5), (0, 7))
    else
        ()
    end
    records = Tuple{AgentID,SVector{2,Int}}[]
    for site in sites
        pos = SVector{2,Int}(site)
        push!(records, (add_agent!(sim, B(pos)), pos))
    end
    finish_init!(sim; distribute=false)
    reference = Vahana.join(records)
    @test length(reference) == 8

    for name in (:dense, :sparse, :empty_dense, :empty_sparse, :dense, :sparse)
        empty_snapshot = name in (:empty_dense, :empty_sparse)
        runtime = getproperty(sim.geom_neighborhoods, name)
        seen = AgentID[]
        apply!(sim, Q, [Q, B], []; neighborhoods=name) do state, id, sim
            push!(seen, id)
            expected = filter(reference) do (_, pos)
                !empty_snapshot &&
                    geom_distance(multinode_cell_space, state.pos, pos) <= 1
            end
            @test length(expected) ==
                  (empty_snapshot ? 0 : (state.pos[1] == 1 ? 4 : 2))
            @test length(runtime.prepared.records.values) ==
                  (empty_snapshot ? 0 : length(reference))
            @test sort(geom_neighbors(sim, id, name); by=first) ==
                  sort(expected; by=first)
            nothing
        end
        @test sort(seen) == sort(query_ids)
        @test runtime.prepared === nothing
    end
    finish_simulation!(sim)
end
