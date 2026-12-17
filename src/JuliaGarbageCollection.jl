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

    GC.enable(false)
    runtime.initialized = true
    nothing
end

function gc_julia_checkpoint!(sim, phase::DataType)
    pending = Base.gc_num().deferred_alloc > 0
    if MPI.Allreduce(pending, MPI.LOR, MPI.COMM_WORLD)
        _inst_phase(sim, :gc_julia, phase) do
            GC.enable(true)
            try
                ccall(:jl_gc_collect, Cvoid, (Cint,), Base.GC.GC_AUTO)
            finally
                GC.enable(false)
            end
        end
    end
    nothing
end
