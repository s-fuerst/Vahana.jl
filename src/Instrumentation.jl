export Instrumentation, InstEvent
export enable_instrumentation
export write_instrumentation, load_instrumentation
export @instrument

@enum EventContext begin
    EC_none
    EC_apply
    EC_mapreduce
    EC_init
    EC_setup
end

@enum EventKind begin
    EK_phase      # Default in _inst_begin!/_inst_end!
    EK_barrier
    EK_alltoall
    EK_alltoallv
    EK_allreduce
    EK_win_fence
    EK_allgather
    EK_allgatherv
    EK_diagnostic_barrier
    EK_shared_memory
end

@enum EventLabel begin
    # --- MPI.jl: Init & Distribution ---
    EL_distribute
    EL_barrier_pre_distribute
    EL_barrier_post_distribute
    EL_raster_bcast

    EL_agent_init_alltoall
    EL_agent_init_alltoallv
    EL_ready_wait_agent_init_alltoallv
    EL_agent_alltoall_ids
    EL_agent_alltoallv_ids
    EL_ready_wait_agent_alltoallv_ids
    EL_agent_alltoall_state
    EL_agent_alltoallv_state
    EL_ready_wait_agent_alltoallv_state
    EL_edge_add_alltoall
    EL_edge_add_alltoallv
    EL_ready_wait_edge_add_alltoallv
    EL_edge_remove_alltoall
    EL_edge_remove_alltoallv
    EL_ready_wait_edge_remove_alltoallv

    # --- Simulation.jl: apply! & Spatial ---
    EL_apply_total
    EL_prepare_read
    EL_prepare_write
    EL_prepare_spatial
    EL_barrier_pre_apply
    EL_transition
    EL_barrier_post_apply
    EL_edges_add
    EL_edges_remove
    EL_finish_read
    EL_finish_write
    EL_finish_spatial
    EL_memcpy_state
    EL_win_shmstate
    EL_win_shmdied
    EL_spatial_collect
    EL_spatial_kdtree
    EL_spatial_cached
    EL_allreduce_mustcopy
    EL_allreduce_networkchanged
    EL_sendagents
    EL_sendedges

    # --- AgentMethods.jl: mapreduce / join / Diagnostics ---
    EL_mapreduce
    EL_mapreduce_local
    EL_mapreduce_allreduce
    EL_join_died
    EL_join_sizes
    EL_ready_wait_join_sizes
    EL_join_values
    EL_ready_wait_join_values
    EL_join_idmapping_keys
    EL_join_idmapping_values
    EL_join_spatial_poss
    EL_join_spatial_edges
    EL_join_spatial_ids
    EL_transition_stats   # nur diagnostic

    # --- NodeSharedCellList (append to preserve existing IDs) ---
    EL_cell_layout_select
    EL_cell_collect_pack
    EL_cell_exchange
    EL_cell_index_plan
    EL_cell_shared_alloc
    EL_cell_index_fill
    EL_cell_publish

    # --- RandomNeighborhood ---
    EL_prepare_random
    EL_random_collect_local
    EL_random_shared_alloc
    EL_random_exchange_ids
    EL_random_exchange_projections
    EL_random_shared_publish
    EL_finish_random
    EL_barrier

    # --- Test-only (test/instrumentation_smoke.jl) ---
    # EL_bench
    # EL_probe

    EL_cell_halo_claims
    EL_cell_halo_routes
    EL_cell_halo_records
    EL_cell_halo_count_exchange
    EL_cell_halo_payload_exchange
    EL_cell_halo_intranode
    EL_cell_halo_internode
    EL_model_setup
    EL_user_phase
    EL_init_total
    EL_init_prepare
    EL_partition_graph
    EL_partition_compute
    EL_partition_remap
    EL_init_finalize
    EL_shared_alloc
    EL_shared_free

    # --- Synchronized garbage collection ---
    EL_gc_full
    EL_gc_minor
    EL_gc_allreduce_none
    EL_gc_allreduce_minor
    EL_gc_allreduce_full
    EL_gc_allreduce_fallback
    EL_gc_julia
end

# ---------------------------------------------------------------------------
# Symbol -> enum conversion
#
# The call sites (MPI.jl, Simulation.jl, AgentMethods.jl) still pass plain
# Symbols. These dicts translate them at the _inst_begin!/_inst_end! boundary
# into the enum values stored in the InstEvent.
# ---------------------------------------------------------------------------

const _EVENT_CONTEXT_BY_SYMBOL = Dict{Symbol, EventContext}(
    :none       => EC_none,
    :apply      => EC_apply,
    :mapreduce  => EC_mapreduce,
    :init       => EC_init,
    :setup      => EC_setup,
)

const _EVENT_KIND_BY_SYMBOL = Dict{Symbol, EventKind}(
    :phase      => EK_phase,
    :barrier    => EK_barrier,
    :alltoall   => EK_alltoall,
    :alltoallv  => EK_alltoallv,
    :allreduce  => EK_allreduce,
    :win_fence  => EK_win_fence,
    :allgather  => EK_allgather,
    :allgatherv => EK_allgatherv,
    :diagnostic_barrier => EK_diagnostic_barrier,
    :shared_memory => EK_shared_memory,
)

const _EVENT_LABEL_BY_SYMBOL = Dict{Symbol, EventLabel}(
    :distribute                         => EL_distribute,
    :barrier_pre_distribute             => EL_barrier_pre_distribute,
    :barrier_post_distribute            => EL_barrier_post_distribute,
    :raster_bcast                       => EL_raster_bcast,
    :agent_init_alltoall                => EL_agent_init_alltoall,
    :agent_init_alltoallv               => EL_agent_init_alltoallv,
    :ready_wait_agent_init_alltoallv    => EL_ready_wait_agent_init_alltoallv,
    :agent_alltoall_ids                 => EL_agent_alltoall_ids,
    :agent_alltoallv_ids                => EL_agent_alltoallv_ids,
    :ready_wait_agent_alltoallv_ids     => EL_ready_wait_agent_alltoallv_ids,
    :agent_alltoall_state               => EL_agent_alltoall_state,
    :agent_alltoallv_state              => EL_agent_alltoallv_state,
    :ready_wait_agent_alltoallv_state   => EL_ready_wait_agent_alltoallv_state,
    :edge_add_alltoall                  => EL_edge_add_alltoall,
    :edge_add_alltoallv                 => EL_edge_add_alltoallv,
    :ready_wait_edge_add_alltoallv      => EL_ready_wait_edge_add_alltoallv,
    :edge_remove_alltoall               => EL_edge_remove_alltoall,
    :edge_remove_alltoallv              => EL_edge_remove_alltoallv,
    :ready_wait_edge_remove_alltoallv   => EL_ready_wait_edge_remove_alltoallv,
    :apply_total                        => EL_apply_total,
    :prepare_read                       => EL_prepare_read,
    :prepare_write                      => EL_prepare_write,
    :prepare_spatial                    => EL_prepare_spatial,
    :barrier_pre_apply                  => EL_barrier_pre_apply,
    :transition                         => EL_transition,
    :barrier_post_apply                 => EL_barrier_post_apply,
    :edges_add                          => EL_edges_add,
    :edges_remove                       => EL_edges_remove,
    :finish_read                        => EL_finish_read,
    :finish_write                       => EL_finish_write,
    :finish_spatial                     => EL_finish_spatial,
    :memcpy_state                       => EL_memcpy_state,
    :win_shmstate                       => EL_win_shmstate,
    :win_shmdied                        => EL_win_shmdied,
    :spatial_collect                    => EL_spatial_collect,
    :spatial_kdtree                     => EL_spatial_kdtree,
    :spatial_cached                     => EL_spatial_cached,
    :allreduce_mustcopy                 => EL_allreduce_mustcopy,
    :allreduce_networkchanged           => EL_allreduce_networkchanged,
    :sendagents                         => EL_sendagents,
    :sendedges                          => EL_sendedges,
    :mapreduce                          => EL_mapreduce,
    :mapreduce_local                    => EL_mapreduce_local,
    :mapreduce_allreduce                => EL_mapreduce_allreduce,
    :join_died                          => EL_join_died,
    :join_sizes                         => EL_join_sizes,
    :ready_wait_join_sizes              => EL_ready_wait_join_sizes,
    :join_values                        => EL_join_values,
    :ready_wait_join_values             => EL_ready_wait_join_values,
    :join_idmapping_keys                => EL_join_idmapping_keys,
    :join_idmapping_values              => EL_join_idmapping_values,
    :join_spatial_poss                  => EL_join_spatial_poss,
    :join_spatial_edges                 => EL_join_spatial_edges,
    :join_spatial_ids                   => EL_join_spatial_ids,
    :transition_stats                   => EL_transition_stats,
    :cell_layout_select                 => EL_cell_layout_select,
    :cell_collect_pack                  => EL_cell_collect_pack,
    :cell_exchange                      => EL_cell_exchange,
    :cell_index_plan                    => EL_cell_index_plan,
    :cell_shared_alloc                  => EL_cell_shared_alloc,
    :cell_index_fill                    => EL_cell_index_fill,
    :cell_publish                       => EL_cell_publish,
    :prepare_random              => EL_prepare_random,
    :random_collect_local        => EL_random_collect_local,
    :random_shared_alloc         => EL_random_shared_alloc,
    :random_exchange_ids         => EL_random_exchange_ids,
    :random_exchange_projections => EL_random_exchange_projections,
    :random_shared_publish       => EL_random_shared_publish,
    :finish_random               => EL_finish_random,
    :barrier                     => EL_barrier,
    :cell_halo_claims => EL_cell_halo_claims,
    :cell_halo_routes => EL_cell_halo_routes,
    :cell_halo_records => EL_cell_halo_records,
    :cell_halo_count_exchange => EL_cell_halo_count_exchange,
    :cell_halo_payload_exchange => EL_cell_halo_payload_exchange,
    :cell_halo_intranode => EL_cell_halo_intranode,
    :cell_halo_internode => EL_cell_halo_internode,
    :model_setup => EL_model_setup,
    :user_phase  => EL_user_phase,
    :init_total        => EL_init_total,
    :init_prepare      => EL_init_prepare,
    :partition_graph   => EL_partition_graph,
    :partition_compute => EL_partition_compute,
    :partition_remap   => EL_partition_remap,
    :init_finalize     => EL_init_finalize,
    :shared_alloc      => EL_shared_alloc,
    :shared_free       => EL_shared_free,
    :gc_full            => EL_gc_full,
    :gc_minor           => EL_gc_minor,
    :gc_allreduce_none  => EL_gc_allreduce_none,
    :gc_allreduce_minor => EL_gc_allreduce_minor,
    :gc_allreduce_full  => EL_gc_allreduce_full,
    :gc_allreduce_fallback => EL_gc_allreduce_fallback,
    :gc_julia           => EL_gc_julia,
)

# Per-agent timing accumulator used only when diagnostic instrumentation is
# enabled. It is deliberately not part of the persisted event representation.
mutable struct AgentTimeStats
    n::Int64
    min_ns::Int64
    max_ns::Int64
    sum_ns::Int64
    sum_sq_ns::Int128

    AgentTimeStats() = new(0, typemax(Int64), typemin(Int64), 0, 0)
end

@inline function _inst_add_agent_time!(stats::AgentTimeStats, dt::Integer)
    dt_ns = Int64(dt)
    stats.n += 1
    stats.min_ns = min(stats.min_ns, dt_ns)
    stats.max_ns = max(stats.max_ns, dt_ns)
    stats.sum_ns += dt_ns
    stats.sum_sq_ns += Int128(dt_ns) * Int128(dt_ns)
    stats
end

@inline _inst_agentstats_or_nothing(stats::AgentTimeStats) =
    stats.n == 0 ? nothing : stats

# The fixed-width string fields (caller, type) use the `VString{N}`
# conversion from HDF5.jl: `create_string_converter` (called by
# `enable_instrumentation`) generates the `SVector{N, UInt8}(str)`
# constructor that pads with zeros (and truncates strings that are too
# long). The conversion is only used at event construction time in
# `_inst_end!`, which runs only when instrumentation is enabled.

# Fixed-width, HDF5-compound representation of one event. Symbol and
# DataType values are represented by dictionary IDs; Int128 is stored Hi/Lo.
struct InstEvent
    label::EventLabel
    # transition name, nothing outside of apply!
    caller::VString{32}
    type::VString{32}
    # event origin: :apply, :mapreduce, :init, (later :load_balancing),
    # :none (orthogonal to kind)
    context::EventContext
    # :phase / :barrier / :alltoall / :alltoallv / :allreduce / :win_fence
    kind::EventKind
    # MPI rank that recorded the event
    rank::Int32
    # step is only set in the case that the simulation has a global
    # variable named step
    step::Int64
    transition_nr::Int64
    # Event-local item count. For :transition this is live agents at apply! entry;
    # for :transition_stats it is the number of timed agent callbacks.
    items::Int64
    start_ns::Int64
    dur_ns::Int64
    # send/recv volume; 0 for local event
    send_items::Int64
    recv_items::Int64
    send_bytes::Int64
    recv_bytes::Int64
    # diagnostic-only 0 otherwive
    agent_min_ns::Int64
    agent_max_ns::Int64
    agent_sum_ns::Int64
    agent_sum_sq_hi::Int64
    agent_sum_sq_lo::Int64
    # GC stop-the-world pause time (ns) that occurred on this rank while the
    # event was open; 0 when no collection ran during the event.
    gc_pause_ns::Int64
    # Inclusive compilation time in ns, or -1 if unavailable.
    compile_ns::Int64
    # Recompilation time in ns, included in compile_ns, or -1.
    recompile_ns::Int64
    # Bytes allocated during the event, or -1 if unavailable.
    allocated_bytes::Int64
    # Number of garbage collection pauses during the event.
    gc_pauses::Int64
    # Number of full garbage collection sweeps during the event.
    gc_full_sweeps::Int64
end




# A measured interval. parent durations include child durations.
# struct InstEvent
#     label::Symbol
#     # transition name, nothing outside of apply!
#     caller::Union{Nothing, Symbol}
#     # event origin: :apply, :mapreduce, :init, :load_balancing,
#     # :none (orthogonal to kind)
#     context::Symbol
#     # agent or edge type, Nothing = not type-specific
#     type::DataType
#     transition_nr::Int64
#     start_ns::Int64
#     duration_ns::Int64
#     # local item count (agents, edges, ...)
#     items::Int64
#     # send/recv volume; nothing for local events
#     comm::Union{CommStats, Nothing}
#     # per-agent timing statistics; nothing except for :transition_stats
#     # (diagnostic-only)
#     agentstats::Union{AgentTimeStats, Nothing}
#     # :phase / :barrier / :alltoall / :alltoallv / :allreduce / :win_fence
#     kind::Symbol

#     function InstEvent(label, caller, context, type, transition_nr,
#                 start_ns, duration_ns, kind;
#                 items = 0, comm = nothing, agentstats = nothing)
#         new(label, caller, context, type, transition_nr, start_ns, duration_ns,
#             items, comm, agentstats, kind)
#     end
# end

const InstStackEntry = Tuple{
    Symbol,
    DataType,
    Int64,
    Base.GC_Num,
    NTuple{2, UInt64}
}

const InstGCDecision = @NamedTuple{
    rank::Int32, step::Int64, transition_nr::Int64, phase::Int32,
    local_request::Int32, global_decision::Int32,
    heap_bytes::Int64, baseline_bytes::UInt64, budget_bytes::UInt64,
    predicted_bytes::Float64, prediction_samples::Int64,
    allocated_since_gc_bytes::Int64,
    current_pressure::Float64, projected_pressure::Float64,
    last_efficiency::Float64, inefficient_windows::Int64,
    inefficient_full::Bool, fallback_active::Bool
}

struct InstMemorySample
    # World rank that recorded the sample.
    rank::Int32
    # Node number within this run.
    node::Int32
    # Simulation step, or -1 if unavailable.
    step::Int64
    # Zero-based number of the completed apply! call.
    transition_nr::Int64
    # Estimated Julia heap size on this rank in bytes.
    heap_bytes::Int64
    # Available physical RAM in bytes, or -1 on non-leader ranks.
    node_available_bytes::Int64
end

mutable struct Instrumentation
    events::Vector{InstEvent}
    # Rank-local observations, one per synchronized GC decision.
    gc_decisions::Vector{InstGCDecision}
    # Memory samples taken after completed apply! calls.
    memory_samples::Vector{InstMemorySample}
    # copied into the events at _inst_end!; after apply! -> nothing
    current_caller::Union{Nothing, Symbol}   
    # event context (default :none)
    current_context::Symbol
    # func -> name cache
     func_labels::Dict{Any, Symbol}
    # LIFO stack of event identity and initial timing counters.
    stack::Vector{InstStackEntry}

    function Instrumentation()
        new(InstEvent[], InstGCDecision[], InstMemorySample[], nothing,
            :none, Dict{Any, Symbol}(), InstStackEntry[])
    end
end

# making this a function results in code being invalidated and recompiled when
# this gets changed
instrumentation_enabled() = false
diagnostics_enabled() = false
gc_decisions_enabled() = false

const _inst_compile_timing_active = Ref(false)

"""
    enable_instrumentation(enable::Bool, diagnostic::Bool = false;
                           gc_decisions::Bool = false)

Module-level switch (analogous to [`enable_asserts`](@ref)) that turns all
instrumentation hooks into no-ops, without touching individual simulations.
Like `enable_asserts`, changes take effect only after a world-age barrier
(top level or in subsequently called functions).

When `enable` is set to true, this function also calls [`create_enum_converter`](@ref)
and [`create_string_converter`](@ref), as this functionality is utilized to
store the instrumentation to the HDF5 file.

Instrumentation also enables process-wide compiler timing.
Each event records inclusive compilation and recompilation times
in nanoseconds. Recompilation time is included in compilation time.

The `diagnostic` argument additionally enables diagnostic instrumentation:
per-agent transition timings recorded as `:transition_stats` events and
extra barriers before selected MPI collectives to expose rank imbalance and
waiting time. These measurements add overhead and perturb timings; use them
for diagnosis, not performance benchmarks. Diagnostics are only recorded
when instrumentation is enabled as well. In MPI runs, call this function on
every rank with the same arguments before the measured operation.

Set `gc_decisions = true` to record per-rank GC decision inputs in
`/instrumentation/gc_decisions`. Keep it enabled through
`write_instrumentation`. Regular events are unaffected.
"""
function enable_instrumentation(
    enable::Bool, diagnostic::Bool = false; gc_decisions::Bool = false
)
    @assert enable || !diagnostic "diagnostics require instrumentation to be enabled"
    if enable
        create_enum_converter()
        create_string_converter(false)
        @eval instrumentation_enabled() = true
    else
        @eval instrumentation_enabled() = false
    end
    if _inst_compile_timing_active[] != enable
        Base.cumulative_compile_timing(enable)
        _inst_compile_timing_active[] = enable
    end
    @eval diagnostics_enabled() = $(enable && diagnostic)
    @eval gc_decisions_enabled() = $(enable && gc_decisions)
    nothing
end

# Capture wall-clock, GC and compiler counters for nested events.
@inline function _inst_begin!(sim, label, type::DataType = Nothing)
    if instrumentation_enabled()
        push!(sim.instrumentation.stack,
              (label, type, time_ns(), Base.gc_num(),
               Base.cumulative_compile_time_ns()))
    end
    nothing
end

@inline function _inst_end!(sim, label, type::DataType = Nothing;
                  kind::Symbol = :phase,
                  si::Integer = 0, ri::Integer = 0,
                  sb::Integer = 0, rb::Integer = 0,
                  items::Integer = 0,
                  agentstats::Union{Nothing, AgentTimeStats} = nothing)
    if instrumentation_enabled()
        inst = sim.instrumentation
        (l, t, t0, gc0, compile0) = pop!(inst.stack)
        if l !== label
            error("event stack unbalanced: expected label $l, got $label")
        end
        if t !== type
            error("event stack unbalanced: expected type $t, got $type")
        end
        now = time_ns()
        compile_ns, recompile_ns =
            Base.cumulative_compile_time_ns() .- compile0
        gc_diff = Base.GC_Diff(Base.gc_num(), gc0)
        gc_pause_ns = gc_diff.total_time
        allocated_bytes = gc_diff.allocd
        gc_pauses = gc_diff.pause
        gc_full_sweeps = gc_diff.full_sweep
        # convert the Symbol API to the fixed-width event representation
        label_id = get(_EVENT_LABEL_BY_SYMBOL, label, nothing)
        label_id === nothing &&
            error("unknown instrumentation event label: $label")
        caller = inst.current_caller === nothing ?
            VString{32}("") : VString{32}(string(inst.current_caller))
        context_id = get(_EVENT_CONTEXT_BY_SYMBOL, inst.current_context, nothing)
        context_id === nothing &&
            error("unknown instrumentation event context: $(inst.current_context)")
        kind_id = get(_EVENT_KIND_BY_SYMBOL, kind, nothing)
        kind_id === nothing &&
            error("unknown instrumentation event kind: $kind")

        step = if hasfield(typeof(sim.globals), :step)
            get_global(sim, :step)
        else
            -1
        end
        
        typ = VString{32}(string(nameof(t)))
        agent_min_ns, agent_max_ns, agent_sum_ns = if agentstats === nothing || agentstats.n == 0
            (Int64(0), Int64(0), Int64(0))
        else
            (agentstats.min_ns, agentstats.max_ns, agentstats.sum_ns)
        end
        agent_sum_sq_hi, agent_sum_sq_lo = agentstats === nothing || agentstats.n == 0 ?
            (Int64(0), Int64(0)) : _inst_int128_split(agentstats.sum_sq_ns)
        push!(inst.events, InstEvent(label_id,
                                     caller,
                                     typ,
                                     context_id,
                                     kind_id,
                                     Int32(mpi.rank),
                                     step,
                                     sim.num_transitions,
                                     items,
                                     t0,
                                     now - t0,
                                     si, ri, sb, rb,
                                     agent_min_ns, agent_max_ns, agent_sum_ns,
                                     agent_sum_sq_hi, agent_sum_sq_lo,
                                     gc_pause_ns,
                                     compile_ns,
                                     recompile_ns,
                                     allocated_bytes,
                                     gc_pauses,
                                     gc_full_sweeps))
    end
    nothing
end

@inline function _inst_apply_memory!(sim)
    if instrumentation_enabled()
        inst = sim.instrumentation
        event = last(inst.events)
        heap = Base.gc_live_bytes()
        available = if mpi.shmrank == 0
            Int64(ccall(:uv_get_free_memory, UInt64, ()))
        else
            Int64(-1)
        end
        push!(inst.memory_samples, InstMemorySample(
            event.rank, Int32(mpi.node), event.step, event.transition_nr,
            heap, available,
        ))
    end
    nothing
end

# Diagnostic-only per-agent timing. The event is still emitted for a type
# with no local agents (items == 0, timing fields == 0).
@inline function _inst_begin_agent_stats(sim, type::DataType)
    if instrumentation_enabled() && diagnostics_enabled()
        _inst_begin!(sim, :transition_stats, type)
        AgentTimeStats()
    else
        nothing
    end
end

@inline function _inst_end_agent_stats(sim, type::DataType,
                                      stats::Union{Nothing, AgentTimeStats})
    if stats !== nothing
        _inst_end!(sim, :transition_stats, type;
                   items = stats.n,
                   agentstats = _inst_agentstats_or_nothing(stats))
    end
    nothing
end

@inline function _inst_timed_transition_call(stats::AgentTimeStats, tfunc,
                                             a, b, c)
    t0 = time_ns()
    result = tfunc(a, b, c)
    _inst_add_agent_time!(stats, time_ns() - t0)
    result
end

# Wraps a phase in one `label` event (replaces the manual
# `_inst_begin!`/…/`_inst_end!` pairs). `label`/`type` are given exactly once,
# so begin and end cannot drift apart. Body as do-block:
#
#     _inst_phase(sim, :barrier; kind = :barrier) do
#         MPI.Barrier(MPI.COMM_WORLD)
#     end
#
# NOTE: `continue`, `break`, `return` or a throw inside `f()` skips the
# `_inst_end!` (unbalanced stack) — the wrapped call sites in `apply!` are
# plain statements. `items` is evaluated at the call site (before `f()`); for
# the slot counts used in `apply!` the length does not change inside `f()`.
@inline function _inst_phase(f::F, sim, label::Symbol,
                             type::DataType = Nothing;
                             kind::Symbol = :phase,
                             items::Integer = 0,
                             si::Integer = 0, ri::Integer = 0,
                             sb::Integer = 0, rb::Integer = 0) where F
    _inst_begin!(sim, label, type)
    result = f()
    _inst_end!(sim, label, type; kind = kind, items = items,
              si = si, ri = ri, sb = sb, rb = rb)
    result
end

# Uninstrumented pass-through for call sites that may run without a
# simulation (e.g. the user-level `join` without the `sim` kwarg).
# Dispatches only when sim is literally `nothing`.
@inline function _inst_phase(f::F, ::Nothing, label::Symbol,
                             type::DataType = Nothing;
                             kind::Symbol = :phase,
                             items::Integer = 0,
                             si::Integer = 0, ri::Integer = 0,
                             sb::Integer = 0, rb::Integer = 0) where F
    f()
end

# Caller labeling: named functions -> Symbol(string(func)).
# Closures (compiler names, starting with "#": "#674#675{...}" <= 1.11,
# "#2" >= 1.12) are unstable per compile session -> use the definition
# location instead:
#   Julia <= 1.11: Base.source_location(func) -> :anon_<file>:<line>
#   Julia >= 1.12: source_location is gone; only the file is available via
#                  Core.Compiler.code_lowered(...).debuginfo (line = 0)
#                  -> :anon_<file>
# Fallback :anonymous when no source can be determined (e.g.
# "unknown file name", GeneratedFunctionStubs).
function _inst_caller_label(sim, func)
    get!(sim.instrumentation.func_labels, func) do
        name = string(func)
        if !startswith(name, '#')
            return Symbol(name)
        end
        try
            if isdefined(Base, :source_location)
                line, file = Base.source_location(func)
                file == "unknown file name" ? :anonymous :
                    Symbol("anon@$(splitdir(file)[end]):$line")
            else
                di = Core.Compiler.code_lowered(func)[1].debuginfo
                file, line = Base.IRShow.debuginfo_firstline(di)
                filestr = string(file)
                isempty(filestr) || filestr == "unknown file name" ? :anonymous :
                    (line > 0 ? Symbol("anon@$(splitdir(filestr)[end]):$line") :
                    Symbol("anon@$(splitdir(filestr)[end])"))
            end
        catch
            :anonymous
        end
    end
end

# set current_caller/current_context in one place. The
# `func = :none` sentinel doubles as the reset (e.g. `_inst_set_context!(sim,
# :none)` after a top-level block)
@inline function _inst_set_context!(sim, context, func = :none)
    if instrumentation_enabled()
        inst = sim.instrumentation
        inst.current_caller = func === :none ? nothing :
            _inst_caller_label(sim, func)
        inst.current_context = context
    end
    sim
end

@inline function _inst_finish_setup!(sim)
    if instrumentation_enabled()
        inst = sim.instrumentation

        if !isempty(inst.stack)
            if length(inst.stack) != 1 ||
               first(inst.stack)[1] !== :model_setup
                error("Cannot call finish_init! inside @instrument")
            end

            _inst_set_context!(sim, :setup)
            _inst_end!(sim, :model_setup)
        end

        _inst_set_context!(sim, :none)
    end
    nothing
end

function _inst_begin_user_phase!(sim, name::AbstractString)
    inst = sim.instrumentation

    if sim.initialized || inst.current_context !== :setup
        error("@instrument can only be used during model setup")
    end

    if isempty(name) || ncodeunits(name) > 32
        error("@instrument requires a name of 1 to 32 bytes")
    end

    previous = inst.current_caller
    inst.current_caller = Symbol(name)

    _inst_begin!(sim, :user_phase)

    previous
end

function _inst_end_user_phase!(sim, previous)
    inst = sim.instrumentation

    try
        _inst_end!(sim, :user_phase)
    finally
        inst.current_caller = previous
    end

    nothing
end

"""
    @instrument sim name expression

Measure a user-defined operation during model setup, between
[`create_simulation`](@ref) and [`finish_init!`](@ref).

The name must be a non-empty string of at most 32 UTF-8 bytes.
Measurement blocks may be nested and need not be executed on
all MPI ranks.

The expression retains its return value and variable scope.
When instrumentation is disabled, only the expression is evaluated.

# Example
```julia
@instrument sim "Create population" begin
    population = load_population()
    create_agents!(sim, population)
end
```
"""
macro instrument(sim, name, expression)
    simulation = gensym(:simulation)
    previous = gensym(:previous)

    cleanup = :(_inst_end_user_phase!($simulation, $previous))
    measured = Expr(:tryfinally, esc(expression), cleanup)

    quote
        if instrumentation_enabled()
            local $simulation = $(esc(sim))
            local $previous = _inst_begin_user_phase!(
                $simulation, $(esc(name))
            )
            $measured
        else
            $(esc(expression))
        end
    end
end

@inline function _inst_barrier(sim, comm; kind::Symbol = :barrier)
    _inst_phase(sim, :barrier; kind = kind) do
        MPI.Barrier(comm)
    end
end

# Diagnostic barriers change collective arrival times. Do not benchmark with
# diagnostics enabled.
@inline function _inst_diag_barrier(sim)
    if instrumentation_enabled() && diagnostics_enabled()
        _inst_barrier(sim, MPI.COMM_WORLD; kind = :diagnostic_barrier)
    end
    nothing
end

@inline _inst_diag_barrier(::Nothing) = nothing

# ---------------------------------------------------------------------------
# HDF5 save/load for the instrumentation event stream
# ---------------------------------------------------------------------------

# Int128 split/reassembly (HDF5.jl does not support Int128 natively)

const _INST_MASK64 = Int128(0xFFFFFFFFFFFFFFFF)
const _INST_TWO64  = Int128(0x10000000000000000)  # 2^64
const _INST_SIGN64 = Int128(0x8000000000000000)  # 2^63

"""Split an `Int128` into (hi, lo) Int64 parts using two's complement.
`hi` is the sign-extended upper 64 bits, `lo` is the lower 64 bits
(reinterpreted as signed)."""
function _inst_int128_split(value::Int128)
    lo_masked = value & _INST_MASK64
    lo = if lo_masked < _INST_SIGN64
        Int64(lo_masked)
    else
        Int64(lo_masked - _INST_TWO64)
    end
    hi = Int64(value >> 64)
    (hi, lo)
end

"""Reassemble an `Int128` from its (hi, lo) Int64 parts."""
function _inst_int128_reassemble(hi::Int64, lo::Int64)
    unsigned_lo = if lo >= 0
        Int128(lo)
    else
        Int128(lo) + _INST_TWO64
    end
    Int128(hi) * _INST_TWO64 + unsigned_lo
end

# Version of the /instrumentation metadata schema (enum-name attributes and
# format_version). Bump when the /instrumentation layout or the
# enum-to-integer mapping changes.
const INST_FORMAT_VERSION = 16

"""Enum member names without their declaration prefix (`EL_`, `EC_`, `EK_`),
in declaration order"""
function _inst_enum_names(E::Type{<:Enum}, prefix::String)
    [replace(string(member), prefix => "") for member in instances(E)]
end

# ---------------------------------------------------------------------------
# write_instrumentation
# ---------------------------------------------------------------------------

"""
    write_instrumentation(sim)

Saves the current instrumentation event stream to the attached HDF5 file
(`sim.h5file`), under the group `/instrumentation/`.

This function is **collective**: all ranks must call it together. It uses
the same parallel/non-parallel HDF5 strategy as `write_agents`/`write_edges`:
with parallel HDF5 all ranks write partitioned datasets into one shared file;
without parallel HDF5 each rank writes into its own per-rank file.

Events are stored as one HDF5 compound dataset at `/instrumentation/events`
using the `InstEvent` struct directly: the enum fields (`label`, `context`,
`kind`) are stored as their integer representation, `caller` and `type` as
fixed-width byte strings (`VString{32}`). `rank` holds the MPI rank that
recorded the event. `agent_sum_sq` (Int128) is split into
`agent_sum_sq_hi`/`agent_sum_sq_lo` (each Int64).

The `/instrumentation/` group additionally stores metadata attributes:
`n_events_per_rank`, `displace`, `mpi_size`, `format_version`, and the
enum-name tables `event_labels`, `contexts`, and `kinds` (0-indexed string
arrays). External readers should use these tables instead of a hardcoded
enum list; `format_version` identifies the metadata schema.

When synchronized GC decisions are recorded, `/instrumentation/gc_decisions`
stores one row per rank and check. Join it to an allreduce event by `rank`,
`transition_nr` and phase. The dataset attributes store phase names (indexed
from 1) and the configured GC thresholds. Requests use the bit values
0 (none), 1 (minor), 2 (full) and 4 (fallback); `global_decision` is their
bitwise OR across ranks. Pressure is NaN without positive heap capacity.
Efficiency is NaN until a nonempty window has completed since the last full
collection. `allocated_since_gc_bytes` is -1 when not used by the strategy.

The event stream is **not** cleared after saving. A second call to
`write_instrumentation` on the same file will error because the
`/instrumentation/` group already exists.

See also [`load_instrumentation`](@ref).
"""
function write_instrumentation(sim::Simulation)
    if sim.h5file === nothing
        create_h5file!(sim)
    end

    fid = sim.h5file

    # Check that /instrumentation/ does not already exist
    if haskey(fid, "instrumentation")
        error("The group /instrumentation/ already exists in this file.")
    end

    events = sim.instrumentation.events
    n_local = length(events)

    # --- prepare local data: sort ---
    sort!(events, by = e -> (e.start_ns, -e.dur_ns))

    # --- calculate global sizes and displacements (collective) ---
    (vec_num, vec_displace) = calc_displace(Int64(n_local))
    sum_n = sum(vec_num)

    # Determine this rank's partition
    if parallel_write()
        start_idx = vec_displace[mpi.rank + 1] + 1
        last_idx  = start_idx + vec_num[mpi.rank + 1] - 1
    else
        start_idx = 1
        last_idx  = n_local
    end

    # --- create group and write metadata ---
    gid = create_group(fid, "instrumentation")
    attrs(gid)["n_events_per_rank"] = vec_num
    attrs(gid)["displace"] = vec_displace
    attrs(gid)["mpi_size"] = mpi.size
    # Enum-name metadata so external readers (e.g. the Python marimo
    # notebook) do not need a hardcoded enum table kept in sync with these
    # enums. The string arrays are 0-indexed to match the integer
    # representation of the enum fields in the events dataset.
    attrs(gid)["format_version"] = INST_FORMAT_VERSION
    attrs(gid)["event_labels"] = _inst_enum_names(EventLabel, "EL_")
    attrs(gid)["contexts"] = _inst_enum_names(EventContext, "EC_")
    attrs(gid)["kinds"] = _inst_enum_names(EventKind, "EK_")

    # --- write one partitioned HDF5 compound dataset ---
    _inst_write_rows(gid, "events", sum_n, events, start_idx, last_idx)
    if gc_decisions_enabled()
        _inst_write_gc_decisions(gid, sim)
    end

    _inst_write_apply_memory(gid, sim)
    flush(fid)
    nothing
end


"""Write a rank's partition of an isbits compound dataset."""
function _inst_write_rows(gid, name, sum_n, rows, start_idx, last_idx)
    T = eltype(rows)
    if sum_n == 0
        dt = HDF5.Datatype(HDF5.hdf5_type_id(T))
        create_dataset(gid, name, dt, dataspace((0,)); mpio_mode()...)
    else
        dset = new_dset(gid, name, T, sum_n, rows)
        if !isempty(rows)
            dset[start_idx:last_idx] = rows
        end
    end
    nothing
end

function _inst_write_apply_memory(gid, sim)
    rows = sim.instrumentation.memory_samples
    n_local = Int64(length(rows))
    total, start = if parallel_write()
        counts, displace = calc_displace(n_local)
        (sum(counts), displace[mpi.rank + 1] + 1)
    else
        (n_local, 1)
    end
    if total > 0
        _inst_write_rows(gid, "apply_memory", total, rows,
                         start, start + n_local - 1)
    end
    nothing
end

function _inst_write_gc_decisions(gid, sim)
    rows = sim.instrumentation.gc_decisions
    counts, displace = calc_displace(Int64(length(rows)))
    total = sum(counts)
    if total > 0
        start = displace[mpi.rank + 1] + 1
        stop = start + length(rows) - 1
        _inst_write_rows(gid, "gc_decisions", total, rows, start, stop)

        metadata = attrs(gid["gc_decisions"])
        metadata["phases"] = ["GCPrepare", "GCTransition", "GCFinish"]
        settings = sim.gc_runtime.settings
        for field in fieldnames(typeof(settings))
            value = getfield(settings, field)
            metadata[String(field)] = value isa Enum ? Int(value) : value
        end
    end
    nothing
end

# ---------------------------------------------------------------------------
# load_instrumentation (for post-analysis)
# ---------------------------------------------------------------------------

"""Rebuild a `VString{32}` from the nested named tuple that HDF5.jl
returns for the `SVector` field of a compound dataset."""
function _inst_vstring_from_nt(nt)
    VString{32}(UInt8[values(nt.data)...])
end

"""Convert one raw row of the `/instrumentation/events` dataset (HDF5.jl
returns generic named tuples for compound datasets) back to an
`InstEvent`. The enum fields are reconstructed from their `Int32`
representation."""
function _inst_event_from_nt(r)
    InstEvent(EventLabel(r.label),
              _inst_vstring_from_nt(r.caller),
              _inst_vstring_from_nt(r.type),
              EventContext(r.context),
              EventKind(r.kind),
              Int32(r.rank),
              Int64(r.step),
              r.transition_nr,
              r.items,
              r.start_ns,
              r.dur_ns,
              r.send_items,
              r.recv_items,
              r.send_bytes,
              r.recv_bytes,
              r.agent_min_ns,
              r.agent_max_ns,
              r.agent_sum_ns,
              r.agent_sum_sq_hi,
              r.agent_sum_sq_lo,
              r.gc_pause_ns,
              get(r, :compile_ns, Int64(-1)),
              get(r, :recompile_ns, Int64(-1)),
              get(r, :allocated_bytes, Int64(-1)),
              get(r, :gc_pauses, Int64(-1)),
              get(r, :gc_full_sweeps, Int64(-1)))
end

"""
    load_instrumentation(filename)

Loads the instrumentation event stream from an HDF5 file (as written by
[`write_instrumentation`](@ref)) and returns a `Vector{InstEvent}`
sorted by start time, using the same order as the save
(`(start_ns, -dur_ns)`). Each event carries the `rank` of the process
that recorded it.

The loader returns all ranks' data combined. Outside an MPI run it reads the
file serially. When called during an MPI run on a shared parallel-HDF5 file,
it must be called collectively by all ranks.

`filename` is the base name (without `.h5`); the function handles both the
parallel (single file) and non-parallel (per-rank files `_0.h5`, `_1.h5`, …)
layouts.
"""
function load_instrumentation(filename)
    # Reuse open_h5file to handle the path logic
    fids = open_h5file(nothing, filename)
    if length(fids) == 0
        error("No HDF5 file found for $(filename)")
    end

    # Determine if we need to merge per-rank files
    is_parallel = attrs(fids[1])["HDF5parallel"]

    # Read from /instrumentation/
    # In parallel mode: all data is in one file, read the full datasets
    # In non-parallel mode: data is split across per-rank files
    raw = NamedTuple[]
    if is_parallel || length(fids) == 1
        append!(raw, fids[1]["instrumentation"]["events"][:])
    else
        # Non-parallel: concatenate per-rank data
        for fid in fids
            if haskey(fid, "instrumentation")
                append!(raw, fid["instrumentation"]["events"][:])
            end
        end
        if isempty(raw)
            error("No /instrumentation/ group found in any file for $(filename)")
        end
    end

    foreach(close, fids)
    events = InstEvent[_inst_event_from_nt(r) for r in raw]
    sort!(events, by = e -> (e.start_ns, -e.dur_ns))
    events
end
