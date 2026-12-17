function make_gc_runtime(strategy::Symbol, settings::GCSettings)
    runtime = GCRuntime(strategy === :julia ? :both : strategy, settings)
    if strategy === :julia && runtime.strategy !== :off
        runtime.strategy = :julia
    end
    runtime
end

function gc_julia_init!(sim)
    single_thread = Threads.nthreads(:default) == 1 &&
                    Threads.nthreads(:interactive) == 0
    if !MPI.Allreduce(single_thread, MPI.LAND, MPI.COMM_WORLD)
        error("gc_strategy=:julia requires one Julia thread per rank")
    end

    runtime = sim.gc_runtime
    api = GCJuliaAPI()
    limit = gc_get_max_memory(api)
    supported = !isnothing(limit) &&
                api.enable_auto_full_collection != C_NULL
    if !MPI.Allreduce(supported, MPI.LAND, MPI.COMM_WORLD)
        error("gc_strategy=:julia requires GC heap and full-sweep controls")
    end

    runtime.budget = limit - cld(limit, 5)
    mode = runtime.settings.initial_collection

    if mode === GCInitFull
        _inst_phase(sim, :gc_full) do
            GC.gc(true)
        end
    elseif mode === GCInitMinor
        _inst_phase(sim, :gc_minor) do
            api = GCJuliaAPI()
            previous_full = gc_enable_auto_full_collection!(api, false)
            if isnothing(previous_full)
                error("Initial minor GC requires Julia's full-sweep control")
            end
            try
                GC.gc(false)
            finally
                gc_enable_auto_full_collection!(api, previous_full)
            end
        end
    end

    gc_enable_auto_full_collection!(api, false)
    GC.enable(false)
    runtime.initialized = true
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
        if heap <= runtime.budget
            runtime.heap_after_full = 0
        end

        # Do not retry above the threshold unless the heap has grown.
        full = heap > runtime.budget && heap > runtime.heap_after_full
        if gc_julia_vote!(sim, full, phase, :gc_allreduce_full)
            _inst_phase(sim, :gc_full, phase) do
                GC.enable(true)
                try
                    GC.gc(true)
                finally
                    GC.enable(false)
                end
            end
            runtime.heap_after_full = Base.gc_live_bytes()
        end
    end
    nothing
end
