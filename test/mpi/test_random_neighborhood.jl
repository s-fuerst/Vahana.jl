using MPI
using Random
using Test
using Vahana

enable_asserts(true)
suppress_warnings(true)

struct SharedRandomTestAgent
    # Distinct candidate value, also encoding the original owner.
    value::Int16
end
struct SharedRandomOtherAgent
    # Candidate value with a different state representation.
    value::Int32
end
struct SharedRandomTestCaller end
struct SharedRandomTestEmpty end
struct SharedRandomTestEdge end

const shared_random_test_limit = Ref(0)

function shared_random_test_filter(a)
    @test mpi.rank == (a.value < 20 ? 0 : mpi.size - 1)
    @test a.value != 12 # Killed before preparing the pool.
    iseven(a.value)
end

function shared_random_test_project(a)
    @test mpi.rank == (a.value < 20 ? 0 : mpi.size - 1)
    @test a.value in (10, 20, 22)
    (a.value, -a.value)
end

const shared_random_test_model = let
    types = ModelTypes() |>
        register_agenttype!(SharedRandomTestAgent) |>
        register_agenttype!(SharedRandomOtherAgent, :Immortal) |>
        register_agenttype!(SharedRandomTestCaller) |>
        register_edgetype!(SharedRandomTestEdge, :Stateless)
    register_random_neighborhood!(
        types, :fresh, SharedRandomTestAgent; count=5, replace=true,
        reuse_memory=false, neighbor_filter=shared_random_test_filter,
        project=shared_random_test_project,
        rng=MersenneTwister(100 + mpi.rank),
    )
    register_random_neighborhood!(
        types, :cached, SharedRandomTestAgent; count=5, cache=true,
        reuse_memory=false, neighbor_filter=shared_random_test_filter,
        project=shared_random_test_project,
    )
    register_random_neighborhood!(
        types, :with_self, SharedRandomTestAgent; count=5, exclude_self=false,
        neighbor_filter=shared_random_test_filter,
        project=shared_random_test_project,
    )
    register_random_neighborhood!(
        types, :ids, SharedRandomTestAgent; count=5, cache=true,
        reuse_memory=false, neighbor_filter=shared_random_test_filter,
        project_type=SharedRandomTestEmpty,
        project=_ -> error("Zero-byte projections must not be evaluated"),
    )
    register_random_neighborhood!(
        types, :empty, SharedRandomTestAgent; count=5, replace=true,
        reuse_memory=false, neighbor_filter=_ -> false, project_type=Int16,
        project=_ -> error("Filtered projections must not be evaluated"),
    )
    register_random_neighborhood!(
        types, :grow, SharedRandomTestAgent; count=typemax(Int),
        neighbor_filter=a -> a.value <= shared_random_test_limit[],
        project=a -> a.value,
    )
    T = SharedRandomTestAgent
    U = SharedRandomOtherAgent
    register_random_neighborhood!(
        types, :multiple, [U, T, U]; count=20,
        neighbor_filter=a -> iseven(a.value), project=a -> Int64(a.value),
    )
    register_random_neighborhood!(
        :multiple_ids, (U, T); count=20, cache=true, exclude_self=false,
        neighbor_filter=a -> iseven(a.value), project_type=Nothing,
        project=_ -> error("Zero-byte projections must not be evaluated"),
    )(types)
    create_model(types, "SharedRandomTestModel")
end

@testset "RandomNeighborhood shared pool lifecycle" begin
    sim = create_simulation(shared_random_test_model)
    local_callers = AgentID[]
    if mpi.size == 1 || mpi.rank != mpi.size - 1
        push!(local_callers, add_agent!(sim, SharedRandomTestCaller()))
    end
    local_ids = AgentID[]
    if mpi.rank == 0
        for value in (10, 11, 12)
            id = add_agent!(sim, SharedRandomTestAgent(value))
            if value == 10
                push!(local_ids, id)
            end
        end
    end
    if mpi.rank == mpi.size - 1
        for value in (20, 21, 22, 23)
            id = add_agent!(sim, SharedRandomTestAgent(value))
            if iseven(value)
                push!(local_ids, id)
            end
        end
    end
    finish_init!(sim; distribute=false)
    T = SharedRandomTestAgent
    apply!(sim, T, T, T) do state, _, _
        state.value == 12 ? nothing : state
    end

    ids = if mpi.active
        counts = MPI.Allgather(Cint(length(local_ids)), mpi.comm)
        all_ids = Vector{AgentID}(undef, sum(counts))
        MPI.Allgatherv!(local_ids, MPI.VBuffer(all_ids, counts), mpi.comm)
        all_ids
    else
        local_ids
    end
    values = [(v, -v) for v in Int16[10, 20, 22]]
    @test length(ids) == length(values)
    names = (:fresh, :cached, :ids, :empty)
    projections = Dict(zip(ids, values))
    for _ in 1:2
        seen = AgentID[]
        windows = MPI.Win[]
        retained = Tuple{Vector{AgentID},Vector{AgentID}}[]
        apply!(sim, SharedRandomTestCaller, [], [];
               neighborhoods=names) do _, id, sim
            push!(seen, id)
            runtimes = sim.random_neighborhoods
            for name in names
                prepared = getproperty(runtimes, name).prepared
                if mpi.active
                    @test length(prepared.windows) == (name == :ids ? 1 : 2)
                    append!(windows, prepared.windows)
                else
                    @test isempty(prepared.windows)
                end
            end
            @test runtimes.fresh.prepared.pool == (ids, values)
            @test runtimes.cached.prepared.pool == (ids, values)
            @test runtimes.ids.prepared.pool == (ids, nothing)
            @test isempty(collect(random_neighbors(sim, id, :empty)))
            @test isempty(runtimes.cached.samples)

            rng = runtimes.fresh.rng
            for _ in 1:2
                initial_rng = copy(rng)
                neighbors = random_neighborids(sim, id, :fresh)
                @test rng == initial_rng
                drawn = collect(neighbors)
                @test length(drawn) == 5
                @test all(other -> haskey(projections, other), drawn)
                @test rng != initial_rng

                copy!(rng, initial_rng)
                states = collect(random_neighborstates(sim, id, :fresh))
                @test states == [projections[other] for other in drawn]
                copy!(rng, initial_rng)
                pairs = collect(random_neighbors(sim, id, :fresh))
                @test pairs == collect(zip(drawn, states))
                push!(retained, (drawn, first.(pairs)))
            end
            cached = collect(random_neighborids(sim, id, :cached))
            cached_ids, cached_states = runtimes.cached.samples[id]
            @test cached == cached_ids
            @test collect(random_neighborids(sim, id, :cached)) == cached
            @test collect(random_neighborstates(sim, id, :cached)) ==
                cached_states
            pairs = collect(random_neighbors(sim, id, :cached))
            @test pairs == collect(zip(cached, cached_states))
            @test Set(pairs) == Set(zip(ids, values))

            ids_only = collect(random_neighborids(sim, id, :ids))
            @test sort(ids_only) == ids
            @test collect(random_neighborids(sim, id, :ids)) == ids_only
            @test first(runtimes.ids.samples[id]) == ids_only
            @test_throws ArgumentError random_neighborstates(sim, id, :ids)
            nothing
        end
        @test seen == local_callers
        @test all(win -> win == MPI.WIN_NULL, windows)
        @test all(pair -> pair[1] == pair[2], retained)
        for name in names
            runtime = getproperty(sim.random_neighborhoods, name)
            @test runtime.prepared === nothing
            @test runtime.samples === nothing
        end
    end

    all_pairs = Set(zip(ids, values))
    apply!(sim, T, [], []; neighborhoods=(:cached, :with_self)) do _, id, sim
        pairs = collect(random_neighbors(sim, id, :cached))
        @test length(pairs) == length(ids) - Int(id in ids)
        @test Set(pairs) == Set(pair for pair in all_pairs if pair[1] != id)
        @test Set(collect(random_neighbors(sim, id, :with_self))) == all_pairs
        nothing
    end
    enable_instrumentation(true, false)
    for name in (:fresh, :ids)
        nr = sim.num_transitions
        apply!(sim, SharedRandomTestCaller, [], [];
               neighborhoods=name) do _, _, _
            nothing
        end
        events = filter(e -> e.transition_nr == nr &&
                             e.context == Vahana.EC_apply,
                        sim.instrumentation.events)
        matching(label) = filter(e -> e.label == label, events)
        parent = only(matching(Vahana.EL_prepare_random))
        children = [Vahana.EL_random_collect_local]
        if mpi.active
            append!(children, (
                Vahana.EL_join_sizes, Vahana.EL_random_shared_alloc,
                Vahana.EL_random_exchange_ids, Vahana.EL_random_shared_publish,
            ))
            if name == :fresh
                push!(children, Vahana.EL_random_exchange_projections)
            end
        end
        for label in children
            child = only(matching(label))
            @test parent.start_ns <= child.start_ns
            @test child.start_ns + child.dur_ns <=
                  parent.start_ns + parent.dur_ns
        end
        for (label, bytes) in (
            (Vahana.EL_random_exchange_ids, sizeof(AgentID)),
            (Vahana.EL_random_exchange_projections, sizeof(eltype(values))),
        )
            exchange = matching(label)
            if label in children
                event = only(exchange)
                @test event.kind == Vahana.EK_alltoallv
                @test event.send_bytes ==
                    length(local_ids) * (mpi.size ÷ mpi.shmsize) * bytes
                received = mpi.shmrank == 0 ? length(ids) : 0
                @test event.recv_bytes == received * bytes
            else
                @test isempty(exchange)
            end
        end
        release = only(matching(Vahana.EL_finish_random))
        @test release.start_ns >= parent.start_ns + parent.dur_ns
        @test isempty(sim.instrumentation.stack)
    end
    enable_instrumentation(false)
    finish_simulation!(sim)
end

@testset "RandomNeighborhood reuses shared memory by default" begin
    sim = create_simulation(shared_random_test_model)
    add_agent!(sim, SharedRandomTestCaller())
    for value in 1:3
        add_agent!(sim, SharedRandomTestAgent(value))
    end
    finish_init!(sim; distribute=false)
    runtime = sim.random_neighborhoods.grow
    @test runtime.registration.definition.reuse_memory
    storage = runtime.storage
    @test storage.ids === nothing
    @test storage.projections === nothing

    previous = MPI.Win[]
    for (limit, grows) in ((1, true), (3, true), (2, false), (0, false))
        shared_random_test_limit[] = limit
        apply!(sim, SharedRandomTestCaller, [], [];
               neighborhoods=:grow) do _, id, sim
            expected = repeat(Int16.(1:limit); inner=mpi.size)
            ids, values = runtime.prepared.pool
            @test length(ids) == length(expected)
            @test sort(values) == expected
            states = collect(random_neighborstates(sim, id, :grow))
            @test sort(states) == expected
            nothing
        end
        @test runtime.prepared === nothing
        if mpi.active
            current = [storage.ids.window, storage.projections.window]
            @test length(storage.ids.values) == (limit == 1 ? 1 : 3) * mpi.size
            @test length(storage.ids.values) ==
                  length(storage.projections.values)
            if grows
                @test all(win -> win == MPI.WIN_NULL, previous)
                @test all(win -> win != MPI.WIN_NULL, current)
            else
                @test all(a === b for (a, b) in zip(previous, current))
            end
            previous = current
        else
            @test storage.ids === nothing
            @test storage.projections === nothing
        end
    end

    copied = Vahana.copy_simulation(sim)
    copied_storage = copied.random_neighborhoods.grow.storage
    @test copied_storage !== storage
    @test copied_storage.ids === nothing
    @test copied_storage.projections === nothing
    shared_random_test_limit[] = 1
    apply!(copied, SharedRandomTestCaller, [], [];
           neighborhoods=:grow) do _, id, sim
        @test collect(random_neighborstates(sim, id, :grow)) ==
            fill(Int16(1), mpi.size)
        nothing
    end
    if mpi.active
        @test copied_storage.ids.window !== storage.ids.window
    end
    finish_simulation!(copied)
    @test copied_storage.ids === nothing
    @test copied_storage.projections === nothing
    @test all(win -> win != MPI.WIN_NULL, previous)
    finish_simulation!(sim)
    @test all(win -> win == MPI.WIN_NULL, previous)
    @test storage.ids === nothing
    @test storage.projections === nothing
end

@testset "RandomNeighborhood samples a common pool across types" begin
    sim = create_simulation(shared_random_test_model)
    T = SharedRandomTestAgent
    U = SharedRandomOtherAgent
    C = SharedRandomTestCaller
    add_agent!(sim, C())
    if mpi.rank == 0 || mpi.rank == mpi.size - 1
        add_agent!(sim, T(10))
        add_agent!(sim, T(11))
        add_agent!(sim, T(12))
        add_agent!(sim, U(20))
        add_agent!(sim, U(21))
    end
    finish_init!(sim; distribute=false)
    apply!(sim, T, T, T) do state, _, _
        state.value == 12 ? nothing : state
    end

    candidates = Dict{AgentID,Int64}()
    expected_callers = AgentID[]
    for A in (T, U)
        for (id, state) in zip(all_agentids(sim, A), all_agents(sim, A))
            if iseven(state.value)
                candidates[id] = state.value
            end
        end
        append!(expected_callers, all_agentids(sim, A, false))
    end
    append!(expected_callers, all_agentids(sim, C, false))
    ordered_ids = sort!(
        collect(keys(candidates)); by=id -> (Vahana.process_nr(id), id),
    )
    @test length(ordered_ids) == (mpi.active ? 4 : 2)
    seen = AgentID[]
    names = (:multiple, :multiple_ids)
    apply!(sim, [T, U, C], [], []; neighborhoods=names) do _, id, sim
        push!(seen, id)
        prepared = sim.random_neighborhoods.multiple.prepared
        pool_ids, values = prepared.pool
        @test pool_ids == ordered_ids
        @test values == [candidates[other] for other in pool_ids]
        if mpi.active
            @test prepared.rank_offsets !== nothing
            @test !issorted(pool_ids)
        else
            @test prepared.rank_offsets === nothing
        end
        pairs = collect(random_neighbors(sim, id, :multiple))
        @test length(pairs) == length(candidates) - Int(haskey(candidates, id))
        @test Dict(pairs) == Dict(k => v for (k, v) in candidates if k != id)

        ids = collect(random_neighborids(sim, id, :multiple_ids))
        @test length(ids) == length(candidates)
        @test Set(ids) == Set(ordered_ids)
        @test collect(random_neighborids(sim, id, :multiple_ids)) == ids
        ids_only = sim.random_neighborhoods.multiple_ids
        @test first(ids_only.samples[id]) == ids
        @test ids_only.prepared.pool[2] === nothing
        @test ids_only.prepared.rank_offsets === nothing
        nothing
    end
    @test Set(seen) == Set(expected_callers)
    finish_simulation!(sim)
end
