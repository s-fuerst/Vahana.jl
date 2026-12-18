using Test
using Vahana

struct GCLifecycleAgent
    # State incremented by the transition.
    value::Int
end

gc_lifecycle_step(state, id, sim) = GCLifecycleAgent(state.value + 1)

struct GCLifecycleEdge end

const GC_LIFECYCLE_MODEL = ModelTypes() |>
    register_agenttype!(GCLifecycleAgent) |>
    register_edgetype!(GCLifecycleEdge, :Stateless) |>
    create_model("GCLifecycle")

@testset "Synchronized Julia GC" begin

    @test !isdefined(Vahana, :GCSettings)
    for enabled in (false, true)
        sim = if enabled
            create_simulation(GC_LIFECYCLE_MODEL; synchronized_gc = true)
        else
            create_simulation(GC_LIFECYCLE_MODEL)
        end

        active = enabled && Vahana.mpi.size > 1
        runtime = sim.gc_runtime
        @test runtime.synchronized_gc == active

        try
            add_agents!(sim, [GCLifecycleAgent(1)])
            finish_init!(sim)
            @test runtime.gc_budget === nothing

            for _ in 1:2
                apply!(sim, gc_lifecycle_step, GCLifecycleAgent,
                       [GCLifecycleAgent], [GCLifecycleAgent])
            end

            if active
                @test runtime.gc_budget > 0
            else
                @test runtime.gc_budget === nothing
            end
        finally
            finish_simulation!(sim)
        end

        @test runtime.gc_budget === nothing
        @test runtime.gc_heap_after_full == 0
    end
end
