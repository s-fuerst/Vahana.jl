import Libdl

struct GCJuliaAPI
    # Return the current Julia heap memory ceiling.
    get_max_memory::Ptr{Cvoid}
    # Enable or disable automatic full collections.
    enable_auto_full_collection::Ptr{Cvoid}
end

function GCJuliaAPI()
    handle = Libdl.dlopen_e("")

    if handle == C_NULL
        GCJuliaAPI(C_NULL, C_NULL)
    else
        try
            GCJuliaAPI(
                Libdl.dlsym_e(handle, :jl_gc_get_max_memory),
                Libdl.dlsym_e(handle, :jl_gc_enable_auto_full_collection)
            )
        finally
            Libdl.dlclose(handle)
        end
    end
end

function gc_get_max_memory(api::GCJuliaAPI)
    if api.get_max_memory == C_NULL
        nothing
    else
        ccall(api.get_max_memory, UInt64, ())
    end
end

mutable struct GCRuntime
    # Whether synchronized GC is enabled for this simulation.
    synchronized_gc::Bool
    # Full-sweep threshold in bytes, or nothing before activation.
    gc_budget::Union{Nothing, UInt64}
    # Estimated heap size after the latest full sweep, in bytes.
    gc_heap_after_full::UInt64
end

function GCRuntime(synchronized_gc::Bool)
    GCRuntime(synchronized_gc && mpi.size > 1, nothing, 0)
end

struct GCPrepare end
struct GCTransition end
struct GCFinish end

function gc_julia_init!(runtime::GCRuntime)
    single_thread = Threads.nthreads(:default) == 1 &&
                    Threads.nthreads(:interactive) == 0
    if !MPI.Allreduce(single_thread, MPI.LAND, MPI.COMM_WORLD)
        error("synchronized_gc requires one Julia thread per rank")
    end

    api = GCJuliaAPI()
    limit = gc_get_max_memory(api)
    toggle_full = api.enable_auto_full_collection
    supported = !isnothing(limit) && toggle_full != C_NULL
    if !MPI.Allreduce(supported, MPI.LAND, MPI.COMM_WORLD)
        error("synchronized_gc requires GC heap and full-sweep controls")
    end

    ccall(toggle_full, Cint, (Cint,), false)
    GC.enable(false)
    runtime.gc_budget = limit - cld(limit, 5)
    nothing
end

function gc_julia_finish!(runtime::GCRuntime)
    if runtime.gc_budget !== nothing
        api = GCJuliaAPI()
        ccall(api.enable_auto_full_collection, Cint, (Cint,), true)
        GC.enable(true)
        runtime.gc_budget = nothing
        runtime.gc_heap_after_full = 0
    end
    nothing
end

function gc_julia_vote!(sim, pending::Bool, phase::DataType,
                        request_label::Symbol)
    label = pending ? request_label : :gc_allreduce_none
    _inst_phase(sim, label, phase;
                kind = :allreduce, si = 1, ri = 1,
                sb = sizeof(Bool), rb = sizeof(Bool)) do
        MPI.Allreduce(pending, MPI.LOR, MPI.COMM_WORLD)
    end
end

function gc_julia_checkpoint!(sim, phase::DataType)
    runtime = sim.gc_runtime
    pending = Base.gc_num().deferred_alloc > 0

    if gc_julia_vote!(sim, pending, phase, :gc_allreduce_minor)
        _inst_phase(sim, :gc_julia, phase) do
            GC.enable(true)
            try
                ccall(:jl_gc_collect, Cvoid, (Cint,), Base.GC.GC_AUTO)
            finally
                GC.enable(false)
            end
        end

        heap = Base.gc_live_bytes()
        budget = runtime.gc_budget::UInt64
        if heap <= budget
            runtime.gc_heap_after_full = 0
        end

        # Do not retry above the threshold unless the heap has grown.
        full = heap > budget && heap > runtime.gc_heap_after_full
        if gc_julia_vote!(sim, full, phase, :gc_allreduce_full)
            _inst_phase(sim, :gc_full, phase) do
                GC.enable(true)
                try
                    GC.gc(true)
                finally
                    GC.enable(false)
                end
            end
            runtime.gc_heap_after_full = Base.gc_live_bytes()
        end
    end
    nothing
end
