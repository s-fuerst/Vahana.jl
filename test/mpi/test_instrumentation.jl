using Test
using Vahana
using MPI

enable_asserts(true)
suppress_warnings(true)

struct A1 x::Int64 end
struct A2 x::Int64 end
struct E1 end

# the `type` field of an InstEvent is a VString holding nameof(type)
@inline etype(e) = Symbol(String(e.type))
# comm volume is 0 for local events (no more `comm::Union{CommStats, Nothing}`)
@inline has_comm(e) = e.send_items > 0 || e.recv_items > 0

# named transition: the caller label must be the exact function name
function named_trans(state, id, sim)
    A1(state.x + 1)
end

# dispatching transition for the multi-type section
function multi_trans(state, id, sim)
    if state isa A1
        A1(state.x + 1)
    else
        A2(state.x + 1)
    end
end

@testset "instrumentation (multi-rank)" begin
    model = ModelTypes() |>
        register_agenttype!(A1) |>
        register_edgetype!(E1) |>
        create_model("Instr MPI")

    sim = create_simulation(model)
    add_agents!(sim, [A1(i) for i in 1:100])
    finish_init!(sim)

    # 1) off state: collective apply! records nothing on any rank
    apply!(sim, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    @test isempty(sim.instrumentation.events)
    @test isempty(sim.instrumentation.memory_samples)

    # 2) collective toggle on: every rank records its own events
    enable_instrumentation(true)
    apply!(sim, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    apply!(sim, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])

    ev = sim.instrumentation.events
    @test !isempty(ev)
    # the model has no `step` global -> step is -1 in every event
    @test all(e -> e.step == -1, ev)
    @test length(filter(e -> e.label == Vahana.EL_apply_total, ev)) == 2
    @test length(filter(e -> e.label == Vahana.EL_transition, ev)) == 2
    @test isempty(sim.instrumentation.stack)

    # per-rank invariants: one :apply_total per record, caller/context set,
    # consistent transition_nr, nesting inside the record interval
    tnrs = sort(collect(unique(e.transition_nr for e in ev)))
    @test length(tnrs) == 2
    for rec_tnr in tnrs
        rec = filter(e -> e.transition_nr == rec_tnr, ev)
        barriers = sort(
            filter(e -> e.label == Vahana.EL_barrier, rec);
            by = e -> e.start_ns,
        )
        before, after = barriers
        @test length(barriers) == 2
        @test all(e -> e.kind == Vahana.EK_barrier, barriers)
        transition = only(filter(e -> e.label == Vahana.EL_transition, rec))
        @test before.start_ns + before.dur_ns <= transition.start_ns
        @test transition.start_ns + transition.dur_ns <= after.start_ns
        top = only(filter(e -> e.label == Vahana.EL_apply_total, rec))
        @test !isempty(String(top.caller))
        @test top.context == Vahana.EC_apply
        for e in rec
            @test e.start_ns >= top.start_ns
            @test e.start_ns + e.dur_ns <= top.start_ns + top.dur_ns + 1
        end
    end

    # closure caller: unstable compiler name -> labeled by source file
    top1 = only(filter(e -> e.label == Vahana.EL_apply_total &&
                           e.transition_nr == tnrs[1], ev))
    @test startswith(String(top1.caller), "anon@")

    # all ranks must agree on the event counts (same topology, same model)
    local_n = length(ev)
    all_n = MPI.Allreduce(local_n, +, MPI.COMM_WORLD)
    @test all_n == Vahana.mpi.size * local_n

    # 3) named transition: exact caller label
    # NOTE: events carry the 0-based transition number of the apply! call;
    # sim.num_transitions is incremented AFTER the record is closed, so the
    # last record is addressed via maximum(transition_nr), not via
    # sim.num_transitions.
    apply!(sim, named_trans, A1, [A1, E1], [A1, E1])
    rec = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                 for e2 in
                                                 sim.instrumentation.events),
                 sim.instrumentation.events)
    top = only(filter(e -> e.label == Vahana.EL_apply_total, rec))
    @test String(top.caller) == "named_trans"

    # 4) multiple agent types: per-type events, exact rank-local live-agent
    # counts captured at apply! entry
    model2 = ModelTypes() |>
        register_agenttype!(A1) |>
        register_agenttype!(A2) |>
        register_edgetype!(E1) |>
        create_model("Instr MPI 2")
    sim2 = create_simulation(model2)
    a1ids = [ add_agent!(sim2, A1(i)) for i in 1:100 ]
    [ add_agent!(sim2, A2(i)) for i in 1:40 ]
    for i in 1:77
        add_edge!(sim2, a1ids[i], a1ids[i + 1], E1())
    end
    finish_init!(sim2)
    expected_items = Dict(nameof(A1) => Vahana.num_agents(sim2, A1, false),
                          nameof(A2) => Vahana.num_agents(sim2, A2, false))
    # E1 in write: only writable edgetypes get :edges_remove/:edges_add
    # events
    apply!(sim2, multi_trans, [A1, A2], [A1, A2], [A1, A2, E1])
    rec2 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                  for e2 in
                                                  sim2.instrumentation.events),
                  sim2.instrumentation.events)

    trans2 = filter(e -> e.label == Vahana.EL_transition, rec2)
    @test length(trans2) == 2
    @test Set(etype(e) for e in trans2) == Set(nameof.((A1, A2)))
    local_items = Dict{Symbol, Int64}(nameof(A1) => 0, nameof(A2) => 0)
    for e in trans2
        @test e.items == expected_items[etype(e)]
        local_items[etype(e)] += e.items
    end
    @test MPI.Allreduce(local_items[nameof(A1)], +, MPI.COMM_WORLD) == 100
    @test MPI.Allreduce(local_items[nameof(A2)], +, MPI.COMM_WORLD) == 40

    # edge transmission phases are recorded for every writable edgetype
    @test !isempty(filter(e -> e.label == Vahana.EL_edges_remove && etype(e) == nameof(E1), rec2))
    @test !isempty(filter(e -> e.label == Vahana.EL_edges_add && etype(e) == nameof(E1), rec2))

    # finish_write! sub-phases (Hook 12): A1/A2 are mortal (default), so
    # the died-join runs on every rank even without deaths
    @test length(filter(e -> e.label == Vahana.EL_allreduce_mustcopy, rec2)) == 2
    @test length(filter(e -> e.label == Vahana.EL_join_died, rec2)) == 2
    @test length(filter(e -> e.label == Vahana.EL_win_shmdied, rec2)) == 2
    # join_died children: sizes + values, same type
    @test length(filter(e -> e.label == Vahana.EL_join_sizes, rec2)) == 2
    @test length(filter(e -> e.label == Vahana.EL_join_values, rec2)) == 2
    for e in filter(e -> e.label == Vahana.EL_join_died, rec2)
        @test etype(e) in (nameof(A1), nameof(A2))
        @test e.kind == Vahana.EK_phase
    end

    # all ranks must record the same (global) transition number
    tmin = minimum(e.transition_nr for e in rec2)
    tmax = maximum(e.transition_nr for e in rec2)
    @test tmin == tmax
    @test MPI.Allreduce(tmin, min, MPI.COMM_WORLD) ==
          MPI.Allreduce(tmax, max, MPI.COMM_WORLD)

    # 5) MPI collective events: kinds, count volumes, edge
    # payload bytes, alltoallv conservation, inverted state direction
    model_c = ModelTypes() |>
        register_agenttype!(A1) |>
        register_edgetype!(E1) |>
        create_model("Instr MPI comm")
    simc = create_simulation(model_c)
    [ add_agent!(simc, A1(i)) for i in 1:100 ]
    finish_init!(simc)
    # the transition adds one edge per agent to agent 1 of the next
    # rank: only edges with a remote target end up in the alltoall
    # buffer (local targets go directly into the edge container)
    tnr = Vahana.type_nr(simc, A1)
    # process_nr is 0-based (0 .. size-1); wrap around
    remotetarget = Vahana.agent_id(tnr, mod(Vahana.mpi.rank + 1,
                                            Vahana.mpi.size),
                                   Vahana.AgentNr(1))
    apply!(simc, A1, [A1, E1], [A1, E1]) do state, id, sim
        add_edge!(sim, id, remotetarget, E1())
        A1(state.x + 1)
    end
    recc = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                  for e2 in
                                                  simc.instrumentation.events),
                  simc.instrumentation.events)

    # count exchange: exactly one Int64 per PE, volume must be present
    for l in (Vahana.EL_agent_alltoall_ids, Vahana.EL_edge_add_alltoall,
              Vahana.EL_edge_remove_alltoall)
        for e in filter(x -> x.label == l, recc)
            @test e.kind == Vahana.EK_alltoall
            @test has_comm(e)
            @test e.send_items == Vahana.mpi.size
            @test e.recv_items == Vahana.mpi.size
            @test e.send_bytes == Vahana.mpi.size * sizeof(Int64)
            @test e.recv_bytes == Vahana.mpi.size * sizeof(Int64)
        end
    end
    @test length(filter(e -> e.label == Vahana.EL_edge_add_alltoall, recc)) == 1
    @test length(filter(e -> e.label == Vahana.EL_edge_remove_alltoall, recc)) == 1

    # the agent state transfer runs only between nodes (multinode =
    # size > shmsize); on a single node it goes through the SHM window
    multinode = Vahana.mpi.size > Vahana.mpi.shmsize
    if multinode
        # E1 in read -> one ID exchange + one state exchange for A1
        @test length(filter(e -> e.label == Vahana.EL_agent_alltoall_ids &&
                                 etype(e) == nameof(A1), recc)) == 1
        # ID transfer: bytes = items × sizeof(AgentID)
        for e in filter(x -> x.label == Vahana.EL_agent_alltoallv_ids, recc)
            @test e.kind == Vahana.EK_alltoallv
            @test has_comm(e)
            @test e.send_bytes == e.send_items * sizeof(Vahana.AgentID)
            @test e.recv_bytes == e.recv_items * sizeof(Vahana.AgentID)
        end
        # state transfer: the direction is inverted w.r.t. the ID transfer
        ids = only(filter(e -> e.label == Vahana.EL_agent_alltoallv_ids, recc))
        st  = only(filter(e -> e.label == Vahana.EL_agent_alltoallv_state, recc))
        @test st.send_items == ids.recv_items
        @test st.recv_items == ids.send_items
    else
        @test isempty(filter(e -> occursin("agent_alltoall",
                                           string(e.label)), recc))
    end

    # edge payload: storage type Tuple{AgentID, CE}, CE = Edge{E1} for
    # plain (non-stateless) edgetypes: bytes = items × sizeof
    for e in filter(x -> x.label == Vahana.EL_edge_add_alltoallv, recc)
        @test e.kind == Vahana.EK_alltoallv
        if has_comm(e)
            elemsize = sizeof(Vahana.AgentID) + sizeof(Vahana.Edge{E1})
            @test e.send_bytes == e.send_items * elemsize
            @test e.recv_bytes == e.recv_items * elemsize
        end
    end

    # alltoallv conservation: total send == total recv over all ranks
    for l in (Vahana.EL_agent_alltoallv_ids, Vahana.EL_agent_alltoallv_state,
              Vahana.EL_edge_add_alltoallv, Vahana.EL_edge_remove_alltoallv)
        lsi = mapreduce(e -> e.send_items, +,
                        init = 0, filter(x -> x.label == l, recc))
        lri = mapreduce(e -> e.recv_items, +,
                        init = 0, filter(x -> x.label == l, recc))
        @test MPI.Allreduce(lsi, +, MPI.COMM_WORLD) ==
              MPI.Allreduce(lri, +, MPI.COMM_WORLD)
    end
    # the transition added edges -> the edge-add transfer has volume
    # somewhere
    vol = mapreduce(e -> e.send_items, +, init = 0,
                    filter(x -> x.label == Vahana.EL_edge_add_alltoallv, recc))
    @test MPI.Allreduce(vol, +, MPI.COMM_WORLD) > 0

    # 6) diagnostic mode: per-agent timing statistics per agent type.
    # The switch is global with world-age semantics: the re-@eval'd
    # enabled-functions are only picked up by code compiled after this
    # top-level statement, which is the case for the apply! call below.
    enable_instrumentation(true, true)
    apply!(sim2, multi_trans, [A1, A2], [A1, A2], [A1, A2, E1])
    enable_instrumentation(true, false)
    rec3 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                  for e2 in
                                                  sim2.instrumentation.events),
                  sim2.instrumentation.events)
    # exactly one :transition_stats event per agent type in `call`, on
    # every rank — even for types with 0 local agents (the transition
    # loop runs empty, the event is still recorded)
    stats3 = filter(e -> e.label == Vahana.EL_transition_stats, rec3)
    @test length(stats3) == 2
    stats3_bytype = Dict(etype(e) => e for e in stats3)
    @test Set(keys(stats3_bytype)) == Set(nameof.((A1, A2)))
    # flat agent stats are 0 exactly for types with 0 local agents
    for (t, e) in stats3_bytype
        if e.agent_sum_ns > 0
            @test e.agent_min_ns <= e.agent_max_ns
            @test e.agent_sum_ns >= e.agent_min_ns
            sum_sq = Vahana._inst_int128_reassemble(e.agent_sum_sq_hi,
                                                    e.agent_sum_sq_lo)
            @test sum_sq >= Int128(e.agent_sum_ns)
        end
    end
    # at least one rank must have measured agent times (100 A1 agents are
    # distributed over all ranks)
    n_measured = sum(e.agent_sum_ns > 0 for e in values(stats3_bytype))
    @test MPI.Allreduce(n_measured, +, MPI.COMM_WORLD) > 0

    # Agent counts are captured before apply!, so deaths during that apply!
    # do not change the count attached to its :transition event.
    live_a1 = Vahana.num_agents(sim2, A1, false)
    kill_tnr = sim2.num_transitions
    apply!(sim2, (state, id, sim) -> nothing, A1, [A1, E1], [A1, E1])
    kill_event = only(filter(e -> e.label == Vahana.EL_transition &&
                                  etype(e) == nameof(A1) &&
                                  e.transition_nr == kill_tnr,
                             sim2.instrumentation.events))
    @test kill_event.items == live_a1
    @test Vahana.num_agents(sim2, A1, false) == 0

    # State slots remain after deletion; the next event should report no live agents.
    empty_tnr = sim2.num_transitions
    apply!(sim2, (state, id, sim) -> state, A1, [A1, E1], [A1, E1])
    empty_event = only(filter(e -> e.label == Vahana.EL_transition &&
                                   etype(e) == nameof(A1) &&
                                   e.transition_nr == empty_tnr,
                              sim2.instrumentation.events))
    @test empty_event.items == 0

    # diagnostic mode inserts a barrier before the payload collectives
    diagnostic = filter(e -> e.kind == Vahana.EK_diagnostic_barrier, rec3)
    @test !isempty(diagnostic)
    @test all(e -> e.label == Vahana.EL_barrier, diagnostic)

    # 7) with_edge in a fresh simulation (edge read buffers must not be
    # consumed by a preceding non-with_edge apply! on the same simulation)
    model3 = ModelTypes() |>
        register_agenttype!(A1) |>
        register_edgetype!(E1) |>
        create_model("Instr MPI 3")
    sim3 = create_simulation(model3)
    aids = [ add_agent!(sim3, A1(i)) for i in 1:100 ]
    for i in 1:99
        add_edge!(sim3, aids[i], aids[i + 1], E1())
    end
    finish_init!(sim3)
    # with_edge transition: first argument is Val(A1), not the state
    apply!(sim3, A1, A1, A1; with_edge = E1) do state, id, sim
        A1(42)
    end
    rec4 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                  for e2 in
                                                  sim3.instrumentation.events),
                  sim3.instrumentation.events)
    trans4 = filter(e -> e.label == Vahana.EL_transition && etype(e) == nameof(A1), rec4)
    @test length(trans4) == 1
    @test MPI.Allreduce(trans4[1].items, +, MPI.COMM_WORLD) == 100
    top4 = only(filter(e -> e.label == Vahana.EL_apply_total, rec4))
    @test !isempty(String(top4.caller))
    @test top4.context == Vahana.EC_apply

    # 8) A selected spatial neighborhood is rebuilt on every apply! call.
    spatial = GeometricNeighborhood(
        GridSpace([(0, 101)]), A2, A1; position_func=a -> (a.x,),
    )
    model4 = ModelTypes() |>
        register_agenttype!(A1) |>
        register_agenttype!(A2) |>
        register_edgetype!(E1) |>
        register_geom_neighborhood!(:spatial, spatial) |>
        create_model("Instr MPI 4")
    sim4 = create_simulation(model4)
    [add_agent!(sim4, A1(i)) for i in 1:100]
    [add_agent!(sim4, A2(i)) for i in 1:10]
    finish_init!(sim4)

    for _ in 1:2
        transition_nr = sim4.num_transitions
        apply!(sim4, A2, [A1, A2], A2; neighborhoods=:spatial) do s, id, sim
            @test !isempty(geom_neighborids(sim, id, :spatial))
            A2(s.x + 1)
        end

        records = filter(e -> e.transition_nr == transition_nr,
                         sim4.instrumentation.events)
        for label in (Vahana.EL_prepare_spatial, Vahana.EL_cell_collect_pack,
                      Vahana.EL_cell_index_fill, Vahana.EL_cell_publish)
            @test count(e -> e.label == label, records) == 1
        end
    end

    # 9) mapreduce: own top-level record with the
    # allreduce child (mpi.active here), correct global result
    n_tr = sim4.num_transitions
    global_sum = mapreduce(sim4, s -> s.x, +, A1)
    @test sim4.num_transitions == n_tr
    @test global_sum == sum(1:100)
    rec7 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                 for e2 in
                                                 sim4.instrumentation.events),
                  sim4.instrumentation.events)
    mrs = filter(e -> e.label == Vahana.EL_mapreduce, rec7)
    @test length(mrs) == 1
    mtop = only(mrs)
    @test etype(mtop) == nameof(A1)
    @test mtop.context == Vahana.EC_mapreduce
    @test isempty(String(mtop.caller))
    @test mtop.transition_nr == n_tr
    # the allreduce child carries the single reduction value
    mars = filter(e -> e.label == Vahana.EL_mapreduce_allreduce, rec7)
    @test length(mars) == 1
    mar = only(mars)
    @test mar.kind == Vahana.EK_allreduce
    @test has_comm(mar)
    @test mar.send_items == 1 && mar.recv_items == 1
    @test mar.send_bytes == sizeof(Int64)
    @test sim4.instrumentation.current_context == :none

    # 10) collective toggle off: no new events on any rank
    enable_instrumentation(false)
    n_before = length(sim.instrumentation.events)
    apply!(sim, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    @test length(sim.instrumentation.events) == n_before
    @test isempty(sim.instrumentation.stack)

    # MPI.Win_free is collective on the window communicator. Release every
    # simulation explicitly and in the same order on all ranks; otherwise an
    # asynchronous GC finalizer can enter MPI while peers are in another call.
    for simulation in (sim, sim2, simc, sim3, sim4)
        finish_simulation!(simulation)
    end
    # Exercise finalizers before the next test starts issuing MPI collectives.
    GC.gc()
    MPI.Barrier(mpi.comm)

    sleep(mpi.rank * 0.05)
end

# ---------------------------------------------------------------------------
# Init-phase hooks (distribute!/sendagents!/sendedges!)
# ---------------------------------------------------------------------------

@testset "NodeSharedCellList aggregate build events" begin
    spatial = GeometricNeighborhood(
        GridSpace([(0, 1_000_000)]), A2, A1; position_func=a -> (a.x,),
    )
    types = register_agenttype!(ModelTypes(), A1)
    register_agenttype!(types, A2)
    register_edgetype!(types, E1)
    for layout in (:dense, :sparse, :auto)
        register_geom_neighborhood!(types, layout, spatial;
            backend=NodeSharedCellList(cell_index=layout))
    end
    model = create_model(types, "Instr CellList")
    sim = create_simulation(model)
    add_agent!(sim, A1(2))
    add_agent!(sim, A2(2))
    finish_init!(sim; distribute=false)
    enable_instrumentation(true, false)
    for layout in (:dense, :sparse, :auto)
        nr = sim.num_transitions
        apply!(sim, A2, [A1, A2], []; neighborhoods=layout) do _, id, sim
            @test !isempty(geom_neighborids(sim, id, layout))
            nothing
        end
        events = filter(e -> e.transition_nr == nr &&
                             e.context == Vahana.EC_apply,
                        sim.instrumentation.events)
        labels = (Vahana.EL_cell_collect_pack, Vahana.EL_cell_exchange,
                  Vahana.EL_cell_index_plan, Vahana.EL_cell_shared_alloc,
                  Vahana.EL_cell_index_fill, Vahana.EL_cell_publish)
        parent = only(filter(e -> e.label == Vahana.EL_prepare_spatial, events))
        for label in labels
            child = only(filter(e -> e.label == label, events))
            @test child.kind == Vahana.EK_phase
            @test parent.start_ns <= child.start_ns
            @test child.start_ns + child.dur_ns <=
                  parent.start_ns + parent.dur_ns
        end
        choice = filter(e -> e.label == Vahana.EL_cell_layout_select, events)
        if layout === :auto
            choice_event = only(choice)
            @test choice_event.send_bytes == (mpi.active ? sizeof(Int) : 0)
            @test choice_event.recv_bytes == mpi.size * choice_event.send_bytes
        else
            @test isempty(choice)
        end
        exchange = only(filter(e -> e.label == Vahana.EL_cell_exchange, events))
        count_bytes = 2 * mpi.size * sizeof(MPI.API.MPI_Count)
        registration = getproperty(sim.geom_neighborhoods, layout).registration
        record_bytes = sizeof(Vahana._node_cell_record_type(registration))
        header_bytes = sizeof(NTuple{2,UInt64})
        tiles = mpi.size ÷ mpi.shmsize
        @test exchange.send_bytes ==
              count_bytes + tiles * (header_bytes + record_bytes)
        @test MPI.Allreduce(exchange.send_bytes, +, mpi.comm) ==
              MPI.Allreduce(exchange.recv_bytes, +, mpi.comm)
        plan = only(filter(e -> e.label == Vahana.EL_cell_index_plan, events))
        @test plan.send_bytes in (sizeof(Int), 2 * sizeof(Int))
        @test plan.recv_bytes == mpi.shmsize * plan.send_bytes
        @test isempty(sim.instrumentation.stack)
    end
    enable_instrumentation(false)
    n_events = length(sim.instrumentation.events)
    apply!(sim, A2, [A1, A2], []; neighborhoods=:dense) do _, id, sim
        @test !isempty(geom_neighborids(sim, id, :dense))
        nothing
    end
    @test length(sim.instrumentation.events) == n_events
    finish_simulation!(sim)
end

@testset "instrumentation init phase" begin
    model2 = ModelTypes() |>
        register_agenttype!(A1) |>
        register_agenttype!(A2) |>
        register_edgetype!(E1; hints=[:Stateless]) |>
        create_model("Instr Init")

    enable_instrumentation(true)

    # finish_init! with distribute calls distribute! internally
    sim_init = create_simulation(model2; filename="InstrumentationRecordMPI")
    a1_ids = [ add_agent!(sim_init, A1(i)) for i in 1:60 ]
    [ add_agent!(sim_init, A2(i)) for i in 1:40 ]
    for i in 1:length(a1_ids)
        add_edge!(sim_init, a1_ids[i], a1_ids[mod1(i+1, length(a1_ids))], E1())
    end
    finish_init!(sim_init)

    # Initialization without distribution is also wholly in the init context.
    sim_local_init = create_simulation(model2)
    add_agent!(sim_local_init, A1(1))
    finish_init!(sim_local_init; distribute=false)
    local_init_events = sim_local_init.instrumentation.events
    @test !isempty(local_init_events)
    @test all(e -> e.context in (Vahana.EC_setup, Vahana.EC_init),
              local_init_events)
    @test all(e -> e.label != Vahana.EL_distribute, local_init_events)
    @test sim_local_init.instrumentation.current_context == :none
    @test sim_local_init.instrumentation.current_caller === nothing
    @test isempty(sim_local_init.instrumentation.stack)
    finish_simulation!(sim_local_init)

    # The invalid partition has the same type on all ranks, so every rank
    # fails at the same non-collective dispatch after the initial collectives.
    if mpi.size > 1
        sim_bad_init = create_simulation(model2)
        add_agent!(sim_bad_init, A1(1))
        @test_throws MethodError finish_init!(sim_bad_init; partition=1)
        @test sim_bad_init.instrumentation.current_context == :none
        @test sim_bad_init.instrumentation.current_caller === nothing
        @test isempty(sim_bad_init.instrumentation.stack)
        finish_simulation!(sim_bad_init)
    end
    enable_instrumentation(false)

    ev = sim_init.instrumentation.events
    @test !isempty(ev)

    # All instrumented finish_init! work, including finish_write! before and
    # after distribute!, belongs to the init context.
    setup_ev = filter(e -> e.context == Vahana.EC_setup, ev)
    init_ev = filter(e -> e.context == Vahana.EC_init, ev)

    @test length(setup_ev) == 1
    @test only(setup_ev).label == Vahana.EL_model_setup
    @test length(init_ev) + length(setup_ev) == length(ev)

    for label in (Vahana.EL_init_total,
                  Vahana.EL_init_prepare,
                  Vahana.EL_init_finalize)
        @test count(e -> e.label == label, init_ev) == 1
    end

    for label in (Vahana.EL_partition_graph,
                  Vahana.EL_partition_compute,
                  Vahana.EL_partition_remap)
        @test count(e -> e.label == label, init_ev) ==
              (mpi.isroot ? 1 : 0)
    end

    total = only(filter(e -> e.label == Vahana.EL_init_total,
                        init_ev))

    @test all(e -> total.start_ns <= e.start_ns &&
                   e.start_ns + e.dur_ns <=
                   total.start_ns + total.dur_ns, init_ev)

    # Distribution is nested inside init_total.
    dist = filter(e -> e.label == Vahana.EL_distribute, ev)
    @test length(dist) == 1
    @test dist[1].context == Vahana.EC_init
    @test isempty(String(dist[1].caller))
    @test etype(dist[1]) == nameof(Nothing)
    top = only(dist)
    inside_distribute(e) = e.start_ns >= top.start_ns &&
        e.start_ns + e.dur_ns <= top.start_ns + top.dur_ns + 1
    dist_ev = filter(inside_distribute, init_ev)
    @test any(e -> e.label == Vahana.EL_allreduce_mustcopy &&
                   e.start_ns + e.dur_ns <= top.start_ns, init_ev)
    @test any(e -> e.label == Vahana.EL_allreduce_mustcopy &&
                   e.start_ns >= top.start_ns + top.dur_ns, init_ev)

    # per-type :sendagents events (one per node type)
    sa = filter(e -> e.label == Vahana.EL_sendagents, init_ev)
    @test length(sa) == 2
    @test length(unique(etype(e) for e in sa)) == 2

    # :agent_init_alltoall / :agent_init_alltoallv per type
    aia = filter(e -> e.label == Vahana.EL_agent_init_alltoall, init_ev)
    aiaa = filter(e -> e.label == Vahana.EL_agent_init_alltoallv, init_ev)
    @test length(aia) == 2
    @test length(aiaa) == 2
    @test all(e -> e.kind == Vahana.EK_alltoall, aia)
    @test all(e -> e.kind == Vahana.EK_alltoallv, aiaa)
    @test all(has_comm, aiaa)

    # per-type :sendedges events
    se = filter(e -> e.label == Vahana.EL_sendedges, init_ev)
    @test length(se) == 1
    @test etype(se[1]) == nameof(E1)

    # :edge_add_alltoall / :edge_add_alltoallv from edges_alltoall! (init context)
    eaa = filter(e -> e.label == Vahana.EL_edge_add_alltoall, init_ev)
    eaav = filter(e -> e.label == Vahana.EL_edge_add_alltoallv, init_ev)
    @test length(eaa) == 1
    @test length(eaav) == 1

    # join purpose events for idmapping
    jk = filter(e -> e.label == Vahana.EL_join_idmapping_keys, init_ev)
    jv = filter(e -> e.label == Vahana.EL_join_idmapping_values, init_ev)
    @test length(jk) == 1
    @test length(jv) == 1
    # mechanism events from the idmapping joins (context :init)
    @test length(filter(e -> e.label == Vahana.EL_join_sizes, dist_ev)) == 2
    @test length(filter(e -> e.label == Vahana.EL_join_values, dist_ev)) == 2

    # barrier events
    init_barriers = filter(e -> e.label == Vahana.EL_barrier, init_ev)
    @test length(init_barriers) == 2
    @test all(e -> e.kind == Vahana.EK_barrier, init_barriers)

    # raster_bcast
    @test length(filter(e -> e.label == Vahana.EL_raster_bcast, init_ev)) == 1

    # Distribution-specific events remain nested inside :distribute; init also
    # includes work before and after that interval.
    for e in [sa; aia; aiaa; se; eaa; eaav; jk; jv]
        @test inside_distribute(e)
    end

    # context reset after finish_init!
    @test sim_init.instrumentation.current_context == :none
    @test sim_init.instrumentation.current_caller === nothing
    @test isempty(sim_init.instrumentation.stack)

    # Parallel HDF5 compound-event save/load roundtrip.
    @test all(e -> e.allocated_bytes >= 0, ev)
    @test any(e -> e.allocated_bytes > 0, ev)
    expected_allocations = sort([e.allocated_bytes for e in ev])
    @test all(e -> e.gc_pauses >= 0, ev)
    @test all(e -> e.gc_full_sweeps >= 0, ev)

    expected_gc = sort([
        (e.gc_pauses, e.gc_full_sweeps) for e in ev
    ])
    expected_events = MPI.Allreduce(length(ev), +, mpi.comm)
    write_instrumentation(sim_init)
    close_h5file!(sim_init)
    loaded = load_instrumentation("InstrumentationRecordMPI")
    @test eltype(loaded) == InstEvent
    @test length(loaded) == expected_events
    loaded_allocations = sort([
        e.allocated_bytes for e in loaded if e.rank == mpi.rank
    ])
    @test loaded_allocations == expected_allocations
    loaded_gc = sort([
        (e.gc_pauses, e.gc_full_sweeps)
        for e in loaded if e.rank == mpi.rank
    ])

    @test loaded_gc == expected_gc
    # every rank's events must carry that rank
    @test Set(Int(e.rank) for e in loaded) == Set(0:(mpi.size - 1))
    @test any(e -> e.label == Vahana.EL_distribute, loaded)
    @test all(e -> e.context in (Vahana.EC_setup, Vahana.EC_init),
              loaded)
    @test any(e -> isempty(String(e.caller)), loaded)
    @test any(e -> etype(e) == nameof(Nothing), loaded)
    # no `step` global -> the -1 sentinel survives the roundtrip
    @test all(e -> e.step == -1, loaded)
    # sorted by start time, same order as the save
    @test isempty(loaded) || all(i ->
              (loaded[i].start_ns, -loaded[i].dur_ns) <=
              (loaded[i + 1].start_ns, -loaded[i + 1].dur_ns),
              1:length(loaded) - 1)
    finish_simulation!(sim_init)
    GC.gc()
    MPI.Barrier(mpi.comm)
    if mpi.rank == 0
        for rank in 0:(mpi.size - 1)
            rm("h5/InstrumentationRecordMPI_$(rank).h5"; force=true)
        end
        rm("h5/InstrumentationRecordMPI.h5"; force=true)
    end
    MPI.Barrier(mpi.comm)

    sleep(mpi.rank * 0.05)
end

# ---------------------------------------------------------------------------
# step global: events carry the value of the simulation global `step` if
# the globals struct has such a field, and the -1 sentinel otherwise
# ---------------------------------------------------------------------------

@testset "instrumentation step global" begin
    mutable struct StepGlobals
        step::Int64
        other::String
    end

    mutable struct NoStepGlobals
        other::String
    end

    model_s = ModelTypes() |>
        register_agenttype!(A1) |>
        register_edgetype!(E1) |>
        create_model("Instr Step")

    enable_instrumentation(true)

    # globals WITH a `step` field: every event carries the value at the
    # time the event is recorded
    sim_s = create_simulation(model_s, nothing, StepGlobals(0, "x"),
                              filename = "InstrumentationStepMPI")
    [ add_agent!(sim_s, A1(i)) for i in 1:100 ]
    finish_init!(sim_s)
    apply!(sim_s, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    rec1 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                 for e2 in
                                                 sim_s.instrumentation.events),
                  sim_s.instrumentation.events)
    @test !isempty(rec1)
    @test any(e -> e.label == Vahana.EL_apply_total, rec1)
    @test all(e -> e.step == 0, rec1)

    # set_global! before the next apply! -> all events of the new record
    # carry 42, the earlier record keeps its value
    set_global!(sim_s, :step, 42)
    apply!(sim_s, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    rec2 = filter(e -> e.transition_nr == maximum(e2.transition_nr
                                                 for e2 in
                                                 sim_s.instrumentation.events),
                  sim_s.instrumentation.events)
    @test !isempty(rec2)
    @test any(e -> e.label == Vahana.EL_apply_total, rec2)
    @test all(e -> e.step == 42, rec2)
    @test all(e -> e.step == 0, rec1)

    # globals WITHOUT a `step` field: step stays -1 in every event
    sim_ns = create_simulation(model_s, nothing, NoStepGlobals("y"))
    [ add_agent!(sim_ns, A1(i)) for i in 1:50 ]
    finish_init!(sim_ns)
    apply!(sim_ns, (s, id, sim) -> A1(s.x + 1), A1, [A1, E1], [A1, E1])
    ev_ns = sim_ns.instrumentation.events
    @test !isempty(ev_ns)
    @test all(e -> e.step == -1, ev_ns)

    # save/load roundtrip preserves the per-record step values
    write_instrumentation(sim_s)
    close_h5file!(sim_s)
    # the loader returns all ranks' events combined
    n_loaded = MPI.Allreduce(length(sim_s.instrumentation.events), +, mpi.comm)
    loaded = load_instrumentation("InstrumentationStepMPI")
    @test length(loaded) == n_loaded
    @test Set(Int(e.step) for e in loaded) == Set((0, 42))
    @test any(e -> e.step == 42 && e.label == Vahana.EL_apply_total, loaded)

    files = unique(Vahana.open_h5file(nothing, "InstrumentationStepMPI"))
    samples = try
        mapreduce(vcat, files) do file
            read(file["instrumentation/apply_memory"])
        end
    finally
        foreach(close, files)
    end

    @test length(samples) == 2 * mpi.size
    @test all(s -> s.heap_bytes > 0, samples)
    @test Set((s.rank, s.transition_nr, s.step) for s in samples) ==
          Set((e.rank, e.transition_nr, e.step) for e in loaded
              if e.label == Vahana.EL_apply_total)
    node_samples = [(s.node, s.transition_nr) for s in samples
                    if s.node_available_bytes >= 0]
    @test sort(node_samples) ==
          sort(unique((s.node, s.transition_nr) for s in samples))

    enable_instrumentation(false)
    finish_simulation!(sim_s)
    finish_simulation!(sim_ns)
    GC.gc()
    MPI.Barrier(mpi.comm)

    if mpi.rank == 0
        for rank in 0:(mpi.size - 1)
            rm("h5/InstrumentationStepMPI_$(rank).h5"; force=true)
        end
        rm("h5/InstrumentationStepMPI.h5"; force=true)
    end
    MPI.Barrier(mpi.comm)

    sleep(mpi.rank * 0.05)
end
