export GCSettings

@enum GCInitialCollection::UInt8 GCInitOff GCInitMinor GCInitFull

"""
    GCSettings(;
        projected_pressure = 0.8,
        current_pressure = 0.5,
        min_efficiency = 0.3,
        inefficient_windows = 2, memory_safety_factor = 0.75,
        smoothing = 0.2,
        deviation_factor = 2.0,
        minor_budget_factor = 0.1, minor_min_fraction = 0.5
    )

Configure the heuristics used by synchronized garbage collection.
The strategy itself is selected through `gc_strategy` in `create_simulation`.

Each MPI rank estimates its memory pressure and the expected allocations
of the upcoming transition. If any rank requests a garbage collection,
all ranks participate. Memory pressure is measured relative to the heap
occupancy after the last full collection and the available heap budget.

# Keyword arguments

- `projected_pressure`: Request a full collection if the predicted heap
  growth exceeds this fraction of the available growth capacity. Lower
  values trigger earlier collections. Valid range: `[0, 1]`.

- `current_pressure`: Minimum current memory pressure above which the
  effectiveness of incremental collections is evaluated to determine
  whether a full collection is necessary. Valid range: `[0, 1]`.

- `min_efficiency`: Minimum fraction of allocated memory that incremental
  collections should reclaim. If efficiency remains below this threshold
  and `current_pressure` is exceeded, a full collection may be requested.
  Valid range: `[0, 1]`.

- `inefficient_windows`: Number of consecutive observation windows with
  insufficient memory reclamation before requesting a full collection.
  Each window ends with a transition containing a garbage collection.

- `memory_safety_factor`: Fraction of initially available node memory
  distributed among local MPI ranks as additional heap capacity. The
  remainder provides headroom for non-heap allocations and other processes.
  Valid range: `(0, 1)`.

- `smoothing`: Weight of new observations in the exponentially weighted
  mean and absolute deviation of allocations per transition function type.
  Larger values adapt faster to changing allocation patterns.
  Valid range: `(0, 1]`.

- `deviation_factor`: Controls how much additional memory is anticipated
  for transitions with fluctuating allocation requirements. Larger values
  result in more conservative predictions. The prediction is never lower
  than the most recent allocation.

- `minor_budget_factor`: Fraction of heap growth capacity available for
  allocations between incremental collections. Only used with `:both`.
- `minor_min_fraction`: Minimum fraction of the minor GC budget that
  must already be allocated before requesting an incremental collection.

The defaults are experimental and subject to change.
"""
struct GCSettings
    # Projected pressure threshold.
    projected_pressure::Float64
    # Current pressure threshold.
    current_pressure::Float64
    # Minimum incremental collection efficiency.
    min_efficiency::Float64
    # Number of consecutive inefficient collection windows.
    inefficient_windows::Int64
    # Available memory fraction.
    memory_safety_factor::Float64
    # Allocation smoothing weight.
    smoothing::Float64
    # Allocation deviation multiplier.
    deviation_factor::Float64
    # Fraction of heap growth capacity used as incremental GC budget.
    minor_budget_factor::Float64
    # Minimum fraction of the incremental GC budget already allocated.
    minor_min_fraction::Float64
    initial_collection::GCInitialCollection

    function GCSettings(;
        projected_pressure::Real = 0.8,
        current_pressure::Real = 0.5,
        min_efficiency::Real = 0.3,
        inefficient_windows::Integer = 2,
        memory_safety_factor::Real = 0.75,
        smoothing::Real = 0.2,
        deviation_factor::Real = 2.0,
        minor_budget_factor::Real = 0.1,
        minor_min_fraction::Real = 0.5,
        initial_collection::Symbol = :full
    )
        projected = Float64(projected_pressure)
        current = Float64(current_pressure)
        efficiency = Float64(min_efficiency)
        safety = Float64(memory_safety_factor)
        weight = Float64(smoothing)
        factor = Float64(deviation_factor)
        minor = Float64(minor_budget_factor)
        minimum = Float64(minor_min_fraction)

        if !(0 <= projected <= 1)
            throw(ArgumentError("projected_pressure must be in [0, 1]"))
        end
        if !(0 <= current <= 1)
            throw(ArgumentError("current_pressure must be in [0, 1]"))
        end
        if !(0 <= efficiency <= 1)
            throw(ArgumentError("min_efficiency must be in [0, 1]"))
        end
        if inefficient_windows < 1
            throw(ArgumentError("inefficient_windows must be positive"))
        end
        if !(0 < safety < 1)
            throw(ArgumentError("memory_safety_factor must be in (0, 1)"))
        end
        if !(0 < weight <= 1)
            throw(ArgumentError("smoothing must be in (0, 1]"))
        end
        if !isfinite(factor) || factor < 0
            throw(ArgumentError(
                "deviation_factor must be finite and non-negative"
            ))
        end

        if !(0 < minor <= 1)
            throw(ArgumentError("minor_budget_factor must be in (0, 1]"))
        end
        if !(0 <= minimum <= 1)
            throw(ArgumentError("minor_min_fraction must be in [0, 1]"))
        end

        if initial_collection ∉ (:full, :minor, :off)
            throw(ArgumentError(
                "initial_collection must be :full, :minor or :off"
            ))
        end

        mode = initial_collection === :full ? GCInitFull :
               initial_collection === :minor ? GCInitMinor : GCInitOff
        new(projected, current, efficiency, inefficient_windows,
            safety, weight, factor, minor, minimum, mode)
    end
end

import Libdl

"""
    GCJuliaAPI()

Resolve optional Julia GC runtime functions dynamically. 
"""
struct GCJuliaAPI
    # Return the current Julia heap memory ceiling.
    get_max_memory::Ptr{Cvoid}
    # Set the Julia heap memory ceiling.
    set_max_memory::Ptr{Cvoid}
    # Enable or disable automatic full collections.
    enable_auto_full_collection::Ptr{Cvoid}
end

function GCJuliaAPI()
    handle = Libdl.dlopen_e("")

    if handle == C_NULL
        GCJuliaAPI(C_NULL, C_NULL, C_NULL)
    else
        try
            GCJuliaAPI(
                Libdl.dlsym_e(handle, :jl_gc_get_max_memory),
                Libdl.dlsym_e(handle, :jl_gc_set_max_memory),
                Libdl.dlsym_e(handle, :jl_gc_enable_auto_full_collection)
            )
        finally
            Libdl.dlclose(handle)
        end
    end
end

"""
    gc_get_max_memory(api)

Return Julia's current internal heap memory ceiling in bytes, or `nothing`
if the runtime function is unavailable. This ceiling is neither a hard
memory limit nor the threshold for the next garbage collection.
"""
function gc_get_max_memory(api::GCJuliaAPI)
    if api.get_max_memory == C_NULL
        nothing
    else
        ccall(api.get_max_memory, UInt64, ())
    end
end

"""
    gc_set_max_memory!(api, bytes)

Set Julia's process-wide heap memory ceiling in bytes. The setting persists
after the simulation ends. 
"""
function gc_set_max_memory!(api::GCJuliaAPI, bytes::UInt64)
    if api.set_max_memory != C_NULL
        ccall(api.set_max_memory, Cvoid, (UInt64,), bytes)
    end
    nothing
end

"""
    gc_enable_auto_full_collection!(api, enabled)

Enable or disable Julia's automatic full garbage collections for the
entire process. Explicit full collections and automatic incremental
collections remain possible.
"""
function gc_enable_auto_full_collection!(
    api::GCJuliaAPI, enabled::Bool
)
    if api.enable_auto_full_collection != C_NULL
        return ccall(
            api.enable_auto_full_collection,
            Cint,
            (Cint,),
            enabled
        ) != 0
    end
    nothing
end

"""
    GCAllocationStats()

Maintain allocation statistics for one phase of a transition function type
on one MPI rank. The first observation initializes the weighted mean.
"""
mutable struct GCAllocationStats
    # Number of completed executions of this phase.
    count::Int64
    # Bytes allocated during the most recent execution.
    last::Int64
    # Exponentially weighted mean allocation.
    mean::Float64
    # Exponentially weighted absolute deviation.
    deviation::Float64
end

GCAllocationStats() = GCAllocationStats(0, 0, 0.0, 0.0)

"""
    GCTransitionStats()

Maintain separate allocation statistics for preparation, agent processing
and finalization of a single transition function type.
"""
struct GCTransitionStats
    # Allocations during preparation and neighborhood searches.
    prepare::GCAllocationStats
    # Allocations during agent processing.
    transition::GCAllocationStats
    # Allocations during finalization.
    finish::GCAllocationStats
end

function GCTransitionStats()
    GCTransitionStats(
        GCAllocationStats(),
        GCAllocationStats(),
        GCAllocationStats()
    )
end

"""
    GCRuntime(strategy, settings)

Maintain the simulation's rank-local garbage collection state, including
the effective strategy, memory budget, heap baseline and allocation
statistics.

Single-rank simulations always use `:off`. The runtime is initialized
lazily before the first transition and operates independently of Vahana's
instrumentation.
"""
mutable struct GCRuntime
    # Effective garbage collection strategy.
    strategy::Symbol
    # User-configurable scheduling parameters.
    settings::GCSettings
    # Heap memory budget in bytes.
    budget::UInt64
    # Live heap size after the most recent full collection.
    heap_after_full::UInt64
    # Whether the initial collection has been performed.
    initialized::Bool
    # Phase-specific allocation statistics by transition function type.
    stats::Dict{DataType, GCTransitionStats}
    # Bytes allocated during the current observation window.
    window_allocated::Int64
    # Bytes reclaimed during the current observation window.
    window_reclaimed::Int64
    # Reclamation ratio of the most recently completed nonempty window.
    last_efficiency::Float64
    # Consecutive windows with insufficient reclamation.
    inefficient_windows::Int64
    # Whether the last scheduled full collection reclaimed little memory.
    inefficient_full::Bool
    # Whether automatic full collections have been re-enabled.
    fallback::Bool
end

function GCRuntime(strategy::Symbol, settings::GCSettings)
    if strategy ∉ (:off, :both)
        throw(ArgumentError(
            "gc_strategy must be :off or :both"
        ))
    end

    effective = mpi.size > 1 ? strategy : :off

    GCRuntime(
        effective,
        settings,
        0,
        0,
        false,
        Dict{DataType, GCTransitionStats}(),
        0,
        0,
        NaN,
        0,
        false,
        false
    )
end

"""
    GCSnapshot()

Capture Julia's process-wide garbage collection counters and estimated
live heap size in bytes.

The heap estimate includes allocations since the last collection and
may therefore include unreachable objects that have not yet been
collected. It does not represent the process's resident memory (RSS).

The counters and heap size are sampled separately and are not atomic
with respect to allocations by other Julia threads.
"""
struct GCSnapshot
    # Julia's cumulative garbage collection counters.
    counters::Base.GC_Num
    # Estimated live heap size in bytes.
    heap::Int64
end

function GCSnapshot()
    GCSnapshot(Base.gc_num(), Base.gc_live_bytes())
end


"""
    gc_init!(sim)

Initialize synchronized garbage collection before the first transition.

Perform a full garbage collection, establish the initial live heap
baseline and determine the rank-local memory budget. Apply the budget
to Julia's garbage collector if the corresponding runtime function is
available.

This is a collective operation and must only be called for active
GC strategies.
"""
function gc_init!(sim)
    runtime = sim.gc_runtime
    active = runtime.strategy !== :off
    mode = runtime.settings.initial_collection
    api = GCJuliaAPI()

    if mode !== GCInitOff
        full = mode === GCInitFull
        label = full ? :gc_full : :gc_minor

        _inst_phase(sim, label) do
            previous_full = full ? nothing :
                gc_enable_auto_full_collection!(api, false)
            if !full && isnothing(previous_full)
                error("Initial minor GC requires Julia's full-sweep control")
            end

            previous = GC.enable(true)
            try
                GC.gc(full)
            finally
                GC.enable(previous)
                if !isnothing(previous_full)
                    gc_enable_auto_full_collection!(api, previous_full)
                end
            end
        end

        if active
            GC.enable(false)
        end
    end

    if !active
        runtime.initialized = true
        return nothing
    end

    gc_reset_baseline!(runtime, Base.gc_live_bytes())

    # Determine available memory once per node.
    available = Ref(UInt64(0))

    _inst_barrier(sim, mpi.shmcomm)

    if mpi.shmrank == 0
        available[] = Sys.free_memory()
    end

    MPI.Bcast!(available, mpi.shmcomm)

    # Distribute available memory among local ranks.
    factor = runtime.settings.memory_safety_factor
    extra = floor(UInt64, factor * available[] / mpi.shmsize)

    runtime.budget = runtime.heap_after_full + extra

    # Respect an existing lower Julia memory ceiling.
    limit = gc_get_max_memory(api)

    if !isnothing(limit)
        runtime.budget = min(runtime.budget, limit)
    end

    if api.set_max_memory != C_NULL
        gc_set_max_memory!(api, runtime.budget)
    elseif mpi.rank == 0 && !config.quiet
        @warn "Julia GC memory limit control unavailable." maxlog=1
    end

    if mode !== GCInitOff
        if api.enable_auto_full_collection != C_NULL
            gc_enable_auto_full_collection!(api, false)
        elseif mpi.rank == 0 && !config.quiet
            @warn "Automatic full GC control unavailable." maxlog=1
        end
    end

    runtime.initialized = true

    nothing
end


"""
    gc_reset_baseline!(runtime, heap)

Establish a new heap baseline after a full collection and discard
previous observations of incremental collection efficiency.
"""
function gc_reset_baseline!(runtime::GCRuntime, heap::Integer)
    runtime.heap_after_full = UInt64(heap)
    runtime.window_allocated = 0
    runtime.window_reclaimed = 0
    runtime.last_efficiency = NaN
    runtime.inefficient_windows = 0

    nothing
end

"""
    gc_update!(runtime, stats, measurement)

Update the allocation statistics of the completed transition phase and
then update the simulation-wide collection efficiency.
"""
function gc_update!(
    runtime::GCRuntime,
    stats::GCAllocationStats,
    measurement
)
    allocated = measurement.allocated

    if stats.count == 0
        stats.mean = allocated
    else
        α = runtime.settings.smoothing
        delta = allocated - stats.mean

        stats.mean += α * delta
        stats.deviation += α * (abs(delta) - stats.deviation)
    end

    stats.count += 1
    stats.last = allocated

    gc_update_efficiency!(runtime, measurement)

    nothing
end

"""
    gc_update_efficiency!(runtime, measurement)

Evaluate reclamation efficiency across transition phases and scheduled
collections. A full sweep establishes a new heap baseline.
"""
function gc_update_efficiency!(runtime::GCRuntime, measurement)
    if measurement.full_sweeps > 0
        gc_reset_baseline!(runtime, measurement.heap)
    else
        runtime.window_allocated += measurement.allocated
        runtime.window_reclaimed += measurement.reclaimed

        if measurement.pauses > 0
            if runtime.window_allocated > 0
                efficiency = runtime.window_reclaimed /
                             runtime.window_allocated
                runtime.last_efficiency = efficiency

                if efficiency < runtime.settings.min_efficiency
                    runtime.inefficient_windows += 1
                else
                    runtime.inefficient_windows = 0
                end
            end

            runtime.window_allocated = 0
            runtime.window_reclaimed = 0
        end
    end

    nothing
end

const GC_NONE = Int32(0)
const GC_MINOR = Int32(1)
const GC_FULL = Int32(2)
const GC_FALLBACK = Int32(4)

"""
    gc_request(runtime, stats, heap, allocated)

Determine the local collection request for the upcoming transition phase.

Full collections depend on current and projected memory pressure and
incremental collection efficiency. Minor collections depend on allocations
since the last collection and predicted allocation demand.

Return the request code and the forecast and pressures used to decide it.
"""
function gc_request(
    runtime::GCRuntime,
    stats::GCAllocationStats,
    heap::Int64,
    allocated::Int64
)
    settings = runtime.settings
    growth = heap - Int64(runtime.heap_after_full)

    request = GC_NONE
    predicted = 0.0
    current = projected = NaN

    if runtime.budget <= runtime.heap_after_full
        if runtime.inefficient_full
            request = GC_FALLBACK
        elseif growth > 0
            request = GC_FULL
        end
    else
        capacity = runtime.budget - runtime.heap_after_full
        predicted = something(gc_predict(runtime, stats), 0.0)

        current = growth / capacity
        projected = (growth + predicted) / capacity

        inefficient = runtime.inefficient_windows >=
                      settings.inefficient_windows

        allow_full = !runtime.inefficient_full ||
                     current >= settings.current_pressure

        if growth > 0 && allow_full &&
           (projected > settings.projected_pressure ||
            (current > settings.current_pressure && inefficient))
            request = GC_FULL

        elseif runtime.strategy == :both
            budget = capacity * settings.minor_budget_factor
            minimum = budget * settings.minor_min_fraction

            if allocated > minimum && allocated + predicted > budget
                request = GC_MINOR
            end
        end
    end

    (; request, predicted, current, projected)
end

# Instrumentation markers for GC decision points.
struct GCPrepare end
struct GCTransition end
struct GCFinish end

"""
    gc_collect!(sim, stats, phase)

Synchronize collection requests before a transition phase.

The allreduce event records the local request. The strongest request
across all ranks determines the collection performed by all ranks.

This is a collective operation.
"""
function gc_collect!(
    sim,
    stats::GCAllocationStats,
    phase::DataType
)
    runtime = sim.gc_runtime
    heap = Base.gc_live_bytes()

    if runtime.strategy == :both
        counters = Base.gc_num()
        allocated = counters.allocd + counters.deferred_alloc
    else
        allocated = Int64(0)
    end

    inputs = gc_request(runtime, stats, heap, allocated)
    request = inputs.request

    if request == GC_FALLBACK
        label = :gc_allreduce_fallback
    elseif request == GC_FULL
        label = :gc_allreduce_full
    elseif request == GC_MINOR
        label = :gc_allreduce_minor
    else
        label = :gc_allreduce_none
    end

    decision = _inst_phase(sim, label, phase;
                           kind = :allreduce,
                           si = 1, ri = 1,
                           sb = sizeof(Int32), rb = sizeof(Int32)) do
        MPI.Allreduce(request, MPI.BOR, MPI.COMM_WORLD)
    end

    if gc_decisions_enabled()
        inst = sim.instrumentation
        event = last(inst.events)
        phase_id = phase === GCPrepare ? 1 : phase === GCTransition ? 2 : 3
        push!(inst.gc_decisions, InstGCDecision((
            rank = event.rank,
            step = event.step,
            transition_nr = event.transition_nr,
            phase = phase_id,
            local_request = request,
            global_decision = decision,
            heap_bytes = heap,
            baseline_bytes = runtime.heap_after_full,
            budget_bytes = runtime.budget,
            predicted_bytes = inputs.predicted,
            prediction_samples = stats.count,
            allocated_since_gc_bytes = runtime.strategy === :both ?
                allocated : -1,
            current_pressure = inputs.current,
            projected_pressure = inputs.projected,
            last_efficiency = runtime.last_efficiency,
            inefficient_windows = runtime.inefficient_windows,
            inefficient_full = runtime.inefficient_full,
            fallback_active = runtime.fallback
        )))
    end

    if !runtime.fallback && decision & GC_FALLBACK != 0
        GC.enable(true)
        gc_enable_auto_full_collection!(GCJuliaAPI(), true)
        runtime.fallback = true

        if mpi.rank == 0 && !config.quiet
            @warn """
            GC memory budget exhausted after an ineffective full
            collection. Re-enabling automatic full collections.
            """ maxlog=1
        end
    end

    if decision & GC_FULL != 0
        baseline = Int64(runtime.heap_after_full)
        before = Base.gc_live_bytes()

        _inst_phase(sim, :gc_full, phase) do
            GC.enable(true)
            try
                GC.gc(true)
            finally
                GC.enable(runtime.fallback)
            end
        end

        after = Base.gc_live_bytes()
        growth = before - baseline
        reclaimed = before - after

        if growth > 0
            runtime.inefficient_full =
                reclaimed / growth < runtime.settings.min_efficiency
        else
            runtime.inefficient_full = false
        end

        gc_reset_baseline!(runtime, after)

    elseif decision & GC_MINOR != 0
        before = GCSnapshot()

        _inst_phase(sim, :gc_minor, phase) do
            if !runtime.fallback
                gc_enable_auto_full_collection!(GCJuliaAPI(), false)
            end
            GC.enable(true)
            try
                GC.gc(false)
            finally
                GC.enable(runtime.fallback)
            end
        end

        measurement = gc_measurement(before, GCSnapshot())
        gc_update_efficiency!(runtime, measurement)
    end

    nothing
end

"""
    gc_predict(runtime, stats)

Estimate allocations for the next execution of a transition phase.
Return `nothing` if the phase has not been observed yet.

The prediction is the larger of the most recent allocation and the
weighted mean plus `deviation_factor` times the weighted absolute
deviation. It is an estimate, not an upper bound.
"""
function gc_predict(runtime::GCRuntime, stats::GCAllocationStats)
    if stats.count == 0
        nothing
    else
        factor = runtime.settings.deviation_factor

        max(stats.last, stats.mean + factor * stats.deviation)
    end
end


"""
    gc_measurement(before, after)

Calculate garbage collection activity between two `GCSnapshot` instances.

Return a named tuple containing:

- `allocated`: Total bytes allocated during the observation period.
- `reclaimed`: Estimated bytes reclaimed by garbage collections.
- `pauses`: Number of GC pauses, not their duration.
- `full_sweeps`: Number of full sweeps performed by the collector.
- `heap`: Estimated live heap size in bytes at the end of the period.

Reclaimed memory is estimated from the heap balance:

    reclaimed = before.heap + allocated - after.heap

This accounts for multiple collections within the observation period,
unlike Julia's internal `freed` counter, which is reset after each
collection. Reclaimed memory can exceed allocated memory when objects
from earlier transitions are collected. It does not necessarily mean
that memory has been returned to the operating system.

The number of pauses and full sweeps must be considered separately,
as a single GC pause may involve multiple sweeps.
"""
function gc_measurement(before::GCSnapshot, after::GCSnapshot)
    diff = Base.GC_Diff(after.counters, before.counters)

    allocated = diff.allocd
    reclaimed = allocated - (after.heap - before.heap)

    (
        allocated = allocated,
        reclaimed = reclaimed,
        pauses = diff.pause,
        full_sweeps = diff.full_sweep,
        heap = after.heap
    )
end
