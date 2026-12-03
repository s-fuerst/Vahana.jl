using Test
using Random
using Vahana

struct RandomTestAgent
    value::Int
end

struct OtherRandomTestAgent
    value::Float64
end

@testset "RandomNeighborhood definition" begin
    definition = RandomNeighborhood(RandomTestAgent; count=3)

    @test definition.neighbor_type === RandomTestAgent
    @test definition.count == 3
    @test definition.projection_type === RandomTestAgent
    @test !definition.replace
    @test definition.rng === nothing

    projected = RandomNeighborhood(
        RandomTestAgent;
        count=2,
        project=state -> Float64(state.value),
        replace=true,
        rng=MersenneTwister(42),
    )

    @test projected.projection_type === Float64
    @test projected.replace
    @test projected.rng isa MersenneTwister

    @test_throws ArgumentError RandomNeighborhood(
        RandomTestAgent; count=-1,
    )
    @test_throws MethodError RandomNeighborhood(
        DataType[]; count=1,
    )
    @test_throws MethodError RandomNeighborhood(
        [RandomTestAgent, OtherRandomTestAgent]; count=1,
    )
    @test_throws ArgumentError RandomNeighborhood(
        RandomTestAgent; count=1, project_type=String,
    )
end

@testset "RandomNeighborhood registration" begin
    types = ModelTypes()
    register_agenttype!(types, RandomTestAgent)

    definition = RandomNeighborhood(RandomTestAgent; count=3)
    @test register_random_neighborhood!(types, :first, definition) === types
    @test only(types.random_neighborhoods).definition === definition

    @test register_random_neighborhood!(
        types, :second, RandomTestAgent; count=2,
    ) === types

    register_random_neighborhood!(
        :third, RandomTestAgent; count=1,
    )(types)

    register_random_neighborhood!(:fourth, definition)(types)

    @test [r.name for r in types.random_neighborhoods] ==
        [:first, :second, :third, :fourth]

    @test_throws AssertionError register_random_neighborhood!(
        types, :first, definition,
    )
    @test_throws AssertionError register_random_neighborhood!(
        types, :unknown, OtherRandomTestAgent; count=1,
    )
end

@testset "Neighborhood names are shared" begin
    function make_types()
        types = ModelTypes()
        register_agenttype!(types, RandomTestAgent)
        types
    end

    random_definition = RandomNeighborhood(RandomTestAgent; count=1)
    geometric_definition = GeometricNeighborhood(
        GridSpace([(0, 10)]),
        RandomTestAgent,
        RandomTestAgent;
        position_func=state -> (state.value,),
    )

    random_first = make_types()
    register_random_neighborhood!(
        random_first, :shared, random_definition,
    )

    @test_throws AssertionError register_geom_neighborhood!(
        random_first, :shared, geometric_definition,
    )
    @test isempty(random_first.geom_neighborhoods)
    @test length(random_first.random_neighborhoods) == 1

    geometric_first = make_types()
    register_geom_neighborhood!(
        geometric_first, :shared, geometric_definition,
    )

    @test_throws AssertionError register_random_neighborhood!(
        geometric_first, :shared, random_definition,
    )
    @test isempty(geometric_first.random_neighborhoods)
    @test length(geometric_first.geom_neighborhoods) == 1
end

struct RandomTestEdge end
struct RandomTestEmpty end

const random_apply_model = ModelTypes() |>
    register_agenttype!(RandomTestAgent) |>
    register_agenttype!(RandomTestEmpty) |>
    register_edgetype!(RandomTestEdge, :Stateless) |>
    register_random_neighborhood!(
        :sample, RandomTestAgent; count=10,
        neighbor_filter=a -> iseven(a.value), project=a -> Int16(a.value),
        rng=MersenneTwister(42),
    ) |>
    register_random_neighborhood!(:zero, RandomTestAgent; count=0) |>
    register_random_neighborhood!(
        :empty, RandomTestEmpty; count=3, replace=true, project=_ -> Int16(0),
    ) |>
    register_geom_neighborhood!(
        :nearby, GridSpace([(0, 10)]), RandomTestAgent, RandomTestAgent;
        position_func=a -> (a.value,), radius=2, project=a -> Int16(a.value),
    ) |>
    create_model("RandomApplyTestModel")

@testset "RandomNeighborhood serial apply!" begin
    sim = create_simulation(random_apply_model)
    agents = Dict(
        add_agent!(sim, RandomTestAgent(value)) => value
        for value in (2, 4, 6, 9)
    )
    selected = only(id for (id, value) in agents if value == 2)
    add_edge!(sim, selected, selected, RandomTestEdge())
    finish_init!(sim; distribute=false)

    runtime = sim.random_neighborhoods.sample
    seen = Set{AgentID}()
    apply!(sim, RandomTestAgent, [RandomTestEdge], [];
           neighborhoods=:sample, with_edge=RandomTestEdge) do input, id, sim
        push!(seen, id)
        @test input === Val(RandomTestAgent)
        @test agentstate(sim, id, RandomTestAgent).value == agents[id]
        @test Set(keys(runtime.neighbor_ids)) == Set([selected])
        @test Set(random_neighborids(sim, id, :sample)) ==
            Set(other for (other, value) in agents if value in (4, 6))
        nothing
    end
    @test seen == Set([selected])
    @test runtime.neighbor_ids === nothing
    @test isempty(runtime.projections)
    @test_throws AssertionError random_neighborids(sim, selected, :sample)
    @test_throws AssertionError agentstate(sim, selected, RandomTestAgent)

    empty!(seen)
    apply!(sim, RandomTestAgent, RandomTestAgent, [];
           neighborhoods=(:nearby, :sample, :zero, :empty)) do state, id, sim
        push!(seen, id)
        @test state.value == agents[id]
        expected = Set(
            other for (other, value) in agents if other != id && iseven(value)
        )
        ids = random_neighborids(sim, id, :sample)
        states = random_neighborstates(sim, id, :sample)
        @test length(ids) == length(expected)
        @test Set(ids) == expected
        @test states == Int16[agents[other] for other in ids]
        pairs = collect(zip(ids, states))
        @test collect(random_neighbors_iter(sim, id, :sample)) == pairs
        @test random_neighbors(sim, id, :sample) == pairs
        for name in (:zero, :empty)
            @test isempty(random_neighborids(sim, id, name))
            @test isempty(random_neighborstates(sim, id, name))
        end
        @test Set(geom_neighbors(sim, id, :nearby)) == Set(
            (other, Int16(value)) for (other, value) in agents
            if other != id && abs(value - state.value) <= 2
        )
        nothing
    end
    @test seen == Set(keys(agents))
    for name in (:sample, :zero, :empty)
        prepared = getproperty(sim.random_neighborhoods, name)
        @test prepared.neighbor_ids === nothing
        @test isempty(prepared.projections)
    end
    @test sim.geom_neighborhoods.nearby.prepared === nothing
    finish_simulation!(sim)
end
