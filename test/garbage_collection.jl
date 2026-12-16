using Vahana
using Test

@testset "GCSettings" begin
    settings = GCSettings()

    @test settings.projected_pressure == 0.8
    @test settings.current_pressure == 0.5
    @test settings.min_efficiency == 0.3
    @test settings.memory_safety_factor == 0.75
    @test settings.smoothing == 0.2
    @test settings.deviation_factor == 2.0

    custom = GCSettings(current_pressure = 0.6)

    @test custom.current_pressure == 0.6
    @test custom.projected_pressure == settings.projected_pressure

    @test isbitstype(GCSettings)

    @test_throws ArgumentError GCSettings(projected_pressure = 1.1)
    @test_throws ArgumentError GCSettings(current_pressure = -0.1)
    @test_throws ArgumentError GCSettings(min_efficiency = NaN)
    @test_throws ArgumentError GCSettings(memory_safety_factor = 1)
    @test_throws ArgumentError GCSettings(memory_safety_factor = 0)
    @test_throws ArgumentError GCSettings(smoothing = 0)
    @test_throws ArgumentError GCSettings(deviation_factor = -1)
    @test_throws ArgumentError GCSettings(deviation_factor = Inf)
end

@testset "Julia GC runtime API" begin
    api = Vahana.GCJuliaAPI()

    @test isbitstype(Vahana.GCJuliaAPI)

    limit = Vahana.gc_get_max_memory(api)

    if api.get_max_memory == C_NULL
        @test isnothing(limit)
    else
        @test limit isa UInt64
    end
end

@testset "Missing Julia GC runtime functions" begin
    api = Vahana.GCJuliaAPI(C_NULL, C_NULL, C_NULL)

    @test isnothing(Vahana.gc_get_max_memory(api))
    @test isnothing(
        Vahana.gc_set_max_memory!(api, UInt64(1024))
    )
    @test isnothing(
        Vahana.gc_enable_auto_full_collection!(api, false)
    )
    @test isnothing(
        Vahana.gc_enable_auto_full_collection!(api, true)
    )
end

@testset "GC strategy selection" begin
    settings = GCSettings()
    @test Vahana.GCRuntime(:off, settings).strategy === :off
    expected = Vahana.mpi.size > 1 ? :both : :off
    @test Vahana.GCRuntime(:both, settings).strategy === expected
    @test_throws ArgumentError Vahana.GCRuntime(:full, settings)
end

@testset "GC allocation prediction" begin
    settings = GCSettings()
    runtime = Vahana.GCRuntime(:both, settings)

    f = x -> x + 1
    g = x -> x + 2

    F = typeof(f)
    G = typeof(g)

    stats = get!(Vahana.GCTransitionStats, runtime.stats, F)
    @test isnothing(Vahana.gc_predict(runtime, stats.prepare))

    measurement(bytes) = (
        allocated = bytes,
        reclaimed = 0,
        pauses = 0,
        full_sweeps = 0,
        heap = bytes
    )

    Vahana.gc_update!(runtime, stats.prepare, measurement(100))

    @test stats.prepare.count == 1
    @test stats.prepare.last == 100
    @test stats.prepare.mean == 100
    @test stats.prepare.deviation == 0
    @test Vahana.gc_predict(runtime, stats.prepare) == 100
    @test isnothing(Vahana.gc_predict(runtime, stats.transition))
    @test isnothing(Vahana.gc_predict(runtime, stats.finish))

    Vahana.gc_update!(runtime, stats.prepare, measurement(120))

    @test stats.prepare.count == 2
    @test stats.prepare.mean ≈ 104
    @test stats.prepare.deviation ≈ 4
    @test Vahana.gc_predict(runtime, stats.prepare) == 120

    Vahana.gc_update!(runtime, stats.prepare, measurement(80))

    @test stats.prepare.mean ≈ 99.2
    @test stats.prepare.deviation ≈ 8
    @test Vahana.gc_predict(runtime, stats.prepare) ≈ 115.2

    other = get!(Vahana.GCTransitionStats, runtime.stats, G)
    @test isnothing(Vahana.gc_predict(runtime, other.prepare))

    Vahana.gc_update!(runtime, other.prepare, measurement(500))

    @test Vahana.gc_predict(runtime, other.prepare) == 500
    @test Vahana.gc_predict(runtime, stats.prepare) ≈ 115.2
    @test length(runtime.stats) == 2
end

@testset "GC decision inputs" begin
    runtime = Vahana.GCRuntime(:both, GCSettings())
    runtime.strategy = :both
    runtime.heap_after_full = 100
    runtime.budget = 1100
    stats = Vahana.GCAllocationStats(1, 100, 100.0, 0.0)

    inputs = Vahana.gc_request(runtime, stats, 200, 0)
    @test inputs.request == Vahana.GC_NONE
    @test inputs.predicted == 100
    @test inputs.current ≈ 0.1
    @test inputs.projected ≈ 0.2
    @test Vahana.gc_request(runtime, stats, 200, 200).request ==
          Vahana.GC_MINOR
    @test Vahana.gc_request(runtime, stats, 900, 0).request ==
          Vahana.GC_FULL

    runtime.budget = 100
    runtime.inefficient_full = true
    inputs = Vahana.gc_request(runtime, stats, 200, 0)
    @test inputs.request == Vahana.GC_FALLBACK
    @test isnan(inputs.current) && isnan(inputs.projected)
end
