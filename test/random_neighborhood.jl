using Test
using Random
using StatsBase: sample
using Vahana

struct RandomTestAgent
    value::Int
end

struct OtherRandomTestAgent
    value::Float64
end

@testset "RandomNeighborhood definition" begin
    @test RandomNeighborhood(RandomTestAgent).count == 1
    definition = RandomNeighborhood(RandomTestAgent; count=3)

    @test definition.neighbor_types == [RandomTestAgent]
    @test definition.count == 3
    @test definition.projection_type === RandomTestAgent
    @test !definition.replace
    @test definition.exclude_self
    @test !definition.cache
    @test definition.reuse_memory
    @test definition.rng === nothing

    projected = RandomNeighborhood(
        RandomTestAgent;
        count=2,
        project=state -> Float64(state.value),
        replace=true,
        exclude_self=false,
        cache=true,
        reuse_memory=false,
        rng=MersenneTwister(42),
    )

    @test projected.projection_type === Float64
    @test projected.replace
    @test !projected.exclude_self
    @test projected.cache
    @test !projected.reuse_memory
    @test projected.rng isa MersenneTwister

    @test_throws ArgumentError RandomNeighborhood(
        RandomTestAgent; count=-1,
    )
    @test_throws ArgumentError RandomNeighborhood(DataType[])
    @test_throws ArgumentError RandomNeighborhood((RandomTestAgent, 1))
    @test_throws ArgumentError RandomNeighborhood(
        [RandomTestAgent, OtherRandomTestAgent],
    )
    types = (RandomTestAgent, OtherRandomTestAgent, RandomTestAgent)
    common = RandomNeighborhood(types; project=a -> Float64(a.value))
    @test common.neighbor_types == [RandomTestAgent, OtherRandomTestAgent]
    @test common.projection_type === Float64
    explicit = RandomNeighborhood(types; project_type=Float64)
    @test explicit.projection_type === Float64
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
        types, :second, RandomTestAgent,
    ) === types
    @test last(types.random_neighborhoods).definition.count == 1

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
    @test_throws AssertionError register_random_neighborhood!(
        types, :one_unknown, (RandomTestAgent, OtherRandomTestAgent);
        project=a -> Float64(a.value),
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
        :sample, RandomTestAgent; count=10, cache=true,
        neighbor_filter=a -> iseven(a.value), project=a -> Int16(a.value),
        rng=MersenneTwister(42),
    ) |>
    register_random_neighborhood!(
        :self, RandomTestAgent; count=3, replace=true,
        exclude_self=false, neighbor_filter=a -> a.value == 2,
        project=a -> Int16(a.value),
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
    names = (:sample, :self)
    apply!(sim, RandomTestAgent, [RandomTestEdge], [];
           neighborhoods=names, with_edge=RandomTestEdge) do input, id, sim
        push!(seen, id)
        @test input === Val(RandomTestAgent)
        @test agentstate(sim, id, RandomTestAgent).value == agents[id]
        @test isempty(runtime.samples)
        @test Set(random_neighborids(sim, id, :sample)) ==
            Set(other for (other, value) in agents if value in (4, 6))
        @test Set(keys(runtime.samples)) == Set([selected])
        @test collect(random_neighbors(sim, id, :self)) ==
              fill((id, Int16(2)), 3)
        nothing
    end
    @test seen == Set([selected])
    @test runtime.prepared === nothing
    @test runtime.samples === nothing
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
        ids = collect(random_neighborids(sim, id, :sample))
        states = collect(random_neighborstates(sim, id, :sample))
        @test length(ids) == length(expected)
        @test Set(ids) == expected
        @test states == Int16[agents[other] for other in ids]
        pairs = collect(zip(ids, states))
        @test collect(random_neighbors(sim, id, :sample)) == pairs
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
        @test prepared.prepared === nothing
        @test prepared.samples === nothing
    end
    @test sim.geom_neighborhoods.nearby.prepared === nothing
    finish_simulation!(sim)
end

const random_query_seed = 321
const random_query_model = ModelTypes() |>
    register_agenttype!(RandomTestAgent) |>
    register_agenttype!(RandomTestEmpty) |>
    register_edgetype!(RandomTestEdge, :Stateless) |>
    register_random_neighborhood!(
        :fresh, RandomTestAgent; count=5, replace=true,
        rng=MersenneTwister(random_query_seed),
        neighbor_filter=a -> iseven(a.value), project=a -> Int16(a.value),
    ) |>
    register_random_neighborhood!(
        :cached, RandomTestAgent; count=5, replace=true, cache=true,
        rng=MersenneTwister(random_query_seed),
        neighbor_filter=a -> iseven(a.value), project=a -> Int16(a.value),
    ) |>
    register_random_neighborhood!(
        :ids_only, RandomTestAgent; count=99, cache=true,
        neighbor_filter=a -> iseven(a.value), project_type=Nothing,
        project=_ -> error("Zero-byte projections must not be evaluated"),
    ) |>
    create_model("RandomQueryTestModel")

@testset "RandomNeighborhood draws on demand and optionally caches" begin
    sim = create_simulation(random_query_model)
    agents = [add_agent!(sim, RandomTestAgent(value)) for value in 1:8]
    callers = [add_agent!(sim, RandomTestEmpty()) for _ in 1:2]
    add_edge!(sim, agents[2], agents[2], RandomTestEdge())
    finish_init!(sim; distribute=false)

    T = RandomTestAgent
    apply!(sim, T, T, T) do state, _, _
        state.value == 4 ? nothing : state
    end
    eligible_ids = agents[[2, 6, 8]]
    values = Int16[2, 6, 8]
    fresh = sim.random_neighborhoods.fresh
    cached = sim.random_neighborhoods.cached
    rng = MersenneTwister(random_query_seed)
    cached_rng = MersenneTwister(random_query_seed)
    slots = 1:length(eligible_ids)
    next_slots(rng) = [rand(rng, slots) for _ in 1:5]
    rng_preview(rng) = rand(copy(rng), UInt64, 4)

    for _ in 1:2
        seen = AgentID[]
        apply!(sim, RandomTestEmpty, [], [];
               neighborhoods=(:fresh, :cached)) do _, id, sim
            push!(seen, id)
            @test fresh.prepared.pool == (eligible_ids, values)
            @test rng_preview(fresh.rng) == rng_preview(rng)
            @test rng_preview(cached.rng) == rng_preview(cached_rng)
            if id == first(callers)
                @test isempty(cached.samples)
                ids_iter = random_neighborids(sim, id, :fresh)
                @test length(ids_iter) == 5
                @test !isempty(ids_iter)
                @test rng_preview(fresh.rng) == rng_preview(rng)
                @test first(ids_iter) == eligible_ids[rand(rng, slots)]
                @test rng_preview(fresh.rng) == rng_preview(rng)
                @test collect(random_neighborids(sim, id, :fresh)) ==
                    eligible_ids[next_slots(rng)]
                @test collect(random_neighborstates(sim, id, :fresh)) ==
                    values[next_slots(rng)]
                @test collect(random_neighbors(sim, id, :fresh)) ==
                    [(eligible_ids[i], values[i]) for i in next_slots(rng)]

                selected = sample(cached_rng, slots, 5; replace=true)
                ids = collect(random_neighborids(sim, id, :cached))
                states = collect(random_neighborstates(sim, id, :cached))
                @test ids == eligible_ids[selected]
                @test states == values[selected]
                @test collect(random_neighbors(sim, id, :cached)) ==
                    collect(zip(ids, states))
                @test collect(random_neighborids(sim, id, :cached)) == ids
            end
            @test rng_preview(fresh.rng) == rng_preview(rng)
            @test rng_preview(cached.rng) == rng_preview(cached_rng)
            @test fresh.samples === nothing
            nothing
        end
        @test seen == callers
        for runtime in (fresh, cached)
            @test runtime.prepared === nothing
            @test runtime.samples === nothing
        end
        @test_throws AssertionError random_neighborids(
            sim, first(callers), :fresh,
        )
    end

    seen = AgentID[]
    apply!(sim, RandomTestAgent, RandomTestEdge, [];
           neighborhoods=:ids_only, with_edge=RandomTestEdge) do _, id, sim
        push!(seen, id)
        runtime = sim.random_neighborhoods.ids_only
        @test runtime.prepared.pool == (eligible_ids, nothing)
        @test Set(random_neighborids(sim, id, :ids_only)) == Set(agents[[6, 8]])
        @test runtime.samples[id][2] === nothing
        @test_throws ArgumentError random_neighborstates(sim, id, :ids_only)
        @test_throws ArgumentError random_neighbors(sim, id, :ids_only)
        nothing
    end
    @test seen == [agents[2]]
    finish_simulation!(sim)
end

@testset "RandomNeighborhood REPL cache inspection" begin
    sim = create_simulation(random_query_model)
    T = RandomTestAgent
    agents = [add_agent!(sim, T(value)) for value in (2, 4, 6)]
    finish_init!(sim; distribute=false)
    caller = first(agents)
    runtime = sim.random_neighborhoods.fresh

    function agent_display(id; max=5)
        mktemp() do _, io
            redirect_stdout(io) do
                show_agent(sim, T, id; max)
            end
            seekstart(io)
            read(io, String)
        end
    end

    @test !runtime.registration.definition.cache
    @test occursin("Random Neighborhood(s)",
                   sprint(show, MIME"text/plain"(), random_query_model))
    @test !occursin("Random Neighborhood(s)",
                    sprint(show, MIME"text/plain"(), sim))
    keep_random_cache(false)
    @test occursin("Call keep_random_cache(true)", agent_display(caller))
    keep_random_cache()
    try
        output = agent_display(caller)
        @test occursin("Cache retention is enabled", output)
        @test !occursin("Call keep_random_cache(true)", output)

        apply!(sim, T, [], []; neighborhoods=:fresh) do _, id, sim
            if id == caller
                ids = collect(random_neighborids(sim, id, :fresh))
                @test length(ids) == 5
                @test collect(random_neighborids(sim, id, :fresh)) == ids
            end
            nothing
        end
        previous = runtime.samples
        @test collect(keys(previous)) == [caller]
        @test runtime.prepared === nothing
        @test_throws AssertionError random_neighborids(sim, caller, :fresh)

        rng = copy(runtime.rng)
        output = agent_display(caller; max=1)
        @test occursin("Last drawn samples: [$(previous[caller][1][1])]",
                       output)
        @test occursin("(4 not shown)", output)
        @test rand(copy(runtime.rng), UInt64, 4) == rand(rng, UInt64, 4)
        @test runtime.samples === previous
        @test occursin("This agent did not query", agent_display(agents[2]))

        apply!(sim, T, [], []) do _, _, _
            nothing
        end
        @test runtime.samples === previous
        apply!(sim, T, [], []; neighborhoods=:fresh) do _, _, _
            @test isempty(runtime.samples)
            nothing
        end
        @test isempty(runtime.samples)
        @test runtime.samples !== previous

        keep_random_cache(false)
        apply!(sim, T, [], []; neighborhoods=:fresh) do _, id, sim
            random_neighborids(sim, id, :fresh)
            @test runtime.samples === nothing
            nothing
        end
        @test runtime.samples === nothing

        keep_random_cache(true)
        apply!(sim, T, [], []; neighborhoods=:fresh) do _, id, sim
            random_neighborids(sim, id, :fresh)
            nothing
        end
        @test !isempty(runtime.samples)
        finish_simulation!(sim)
        @test runtime.samples === nothing
    finally
        keep_random_cache(false)
    end
end
