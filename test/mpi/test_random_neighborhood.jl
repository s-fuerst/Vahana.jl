using MPI
using Random
using StatsBase: sample
using Test
using Vahana

enable_asserts(true)
suppress_warnings(true)

struct RandomMPIQuery end
struct RandomMPITestEdge end

struct RandomMPICandidate
    # Distinct value used to verify projections against drawn IDs.
    value::Int16
end

const random_mpi_model = ModelTypes() |>
    register_agenttype!(RandomMPIQuery) |>
    register_agenttype!(RandomMPICandidate) |>
    register_edgetype!(RandomMPITestEdge, :Stateless) |>
    register_random_neighborhood!(
        :sample, RandomMPICandidate; count=12, replace=true,
        project=a -> a.value, rng=MersenneTwister(42),
    ) |>
    register_random_neighborhood!(
        :ids, RandomMPICandidate; count=12, project=_ -> nothing,
        rng=MersenneTwister(43),
    ) |>
    create_model("RandomMPITestModel")

@testset "RandomNeighborhood distributed apply!" begin
    @test mpi.size >= 2
    sim = create_simulation(random_mpi_model)
    # With at least three ranks, rank 1 calls without owning any candidates.
    # The last rank always owns candidates but has no callers.
    callers = AgentID[]
    if mpi.rank < min(2, mpi.size - 1)
        push!(callers, add_agent!(sim, RandomMPIQuery()))
    end
    values = if mpi.rank == 0
        (10,)
    elseif mpi.rank == mpi.size - 1
        (20, 30, 40, 50)
    else
        ()
    end
    local_ids = AgentID[
        add_agent!(sim, RandomMPICandidate(Int16(value))) for value in values
    ]
    finish_init!(sim; distribute=false)

    comm = MPI.COMM_WORLD
    counts = MPI.Allgather(length(local_ids), comm)
    candidate_ids = Vector{AgentID}(undef, sum(counts))
    MPI.Allgatherv!(local_ids, MPI.VBuffer(candidate_ids, counts), comm)
    @test length(candidate_ids) == 5
    candidate_values = Int16[10, 20, 30, 40, 50]
    # The fixture has one caller per calling rank and no possible self draw.
    slots = eachindex(candidate_ids)
    with_replacement = sample(MersenneTwister(42), slots, 12; replace=true)
    without_replacement = sample(
        MersenneTwister(43), slots, length(slots); replace=false,
    )

    seen = AgentID[]
    apply!(sim, RandomMPIQuery, [], [];
           neighborhoods=(:sample, :ids)) do input, id, sim
        push!(seen, id)
        @test input === Val(RandomMPIQuery)
        ids = random_neighborids(sim, id, :sample)
        states = random_neighborstates(sim, id, :sample)
        @test ids == candidate_ids[with_replacement]
        @test states == candidate_values[with_replacement]
        expected = collect(zip(ids, states))
        @test random_neighbors(sim, id, :sample) == expected
        @test collect(random_neighbors_iter(sim, id, :sample)) == expected
        @test random_neighborids(sim, id, :ids) ==
            candidate_ids[without_replacement]
        @test_throws ArgumentError random_neighborstates(sim, id, :ids)
        nothing
    end
    @test seen == callers
    for name in (:sample, :ids)
        runtime = getproperty(sim.random_neighborhoods, name)
        @test runtime.neighbor_ids === nothing
        @test isempty(runtime.projections)
    end
    finish_simulation!(sim)
end
