module Vahana

using MPI, Metis, Requires
import Random

export enable_asserts, suppress_warnings, detect_stateless, keep_random_cache
export set_hdf5_path, set_log_path
export instrumentation_dashboard, instrumentation_dashboard_app

function instrumentation_dashboard(args...; kwargs...)
    throw(ArgumentError("Load Bonito and WGLMakie to use instrumentation_dashboard."))
end
function instrumentation_dashboard_app(args...; kwargs...)
    throw(ArgumentError("Load Bonito and WGLMakie to use instrumentation_dashboard_app."))
end

function __init__()
    @require Makie="ee78f7c6-11fb-53f2-987a-cfe4a2b5a57a" begin
        include("optional/MakieSupport.jl")
    end
    @require GraphMakie="1ecd5474-83a3-4783-bb4f-06765db800d2" begin
        include("optional/GraphMakieSupport.jl")
    end
    @require DataFrames="a93c6f00-e57d-5684-b7b6-d8193f3e46c0" begin
        include("optional/DataFrames.jl")
    end

    mpiinit()
end

"""
    enable_asserts(enable::Bool)

Vahana uses internal consistency checks that come at the cost of
runtime performance. For example, [`agentstate`](@ref) verifies that 
the specified agent type matches the agent's ID, which creates overhead.
These performance-impacting assertions can be disabled by calling 
`enable_asserts(false)`.

The recommended workflow is to keep assertions enabled during model
development, but disable them for production runs, such as before
starting parameter space explorations.

Due to Julia's world age system, changes made by `enable_asserts()` 
will not take effect within the same function call where it is invoked.
The new assertion behavior becomes active only after returning to the
top level or in subsequently called functions. Call `enable_asserts()`
at the top level or ensure there's a "world age barrier" before the
assertions are expected to work.
"""
function enable_asserts(enable::Bool)
    config.asserts_enabled = enable
    if enable 
        @eval asserting() = true
    else
        @eval asserting() = false
    end
end

# making this a function results in code being invalidated and recompiled when
# this gets changed
asserting() = true 

macro mayassert(test)
  esc(:(if $(@__MODULE__).asserting()
    @assert($test)
   end))
end

macro mayassert(test, msgs)
  esc(:(if $(@__MODULE__).asserting()
    @assert($test, $msgs)
   end))
end

####################

Base.@kwdef mutable struct VahanaConfig
    quiet = false
    detect_stateless = false
    check_readable = true
    asserts_enabled = true
    # Keep drawn random-neighborhood samples for inspection after apply!.
    keep_random_cache::Bool = false
    compression_level = 3
    # compression is implemented (see HDF5.jl/new_dset), but causes a lot of
    # strange problem in combination with HDF5 Parallel. So this is disabled
    # by default. Activate this only after careful testing (e.g.
    # run the run_mpitests script in Vahana's test folder.
    no_parallel_compression = true
    hdf5_path = nothing
    log_path = nothing
end

const config = VahanaConfig()

"""
    keep_random_cache([enable=true])

Keep samples after `apply!` for REPL inspection with [`show_agent`](@ref).
While enabled, all random neighborhoods cache queried samples, even if
`cache=false` was passed to [`RandomNeighborhood`](@ref) or to
[`register_random_neighborhood!`](@ref) when defining the neighborhood.
The next preparation of the same neighborhood replaces the retained cache.
Set the option before entering `apply!`.
"""
function keep_random_cache(enable::Bool=true)
    config.keep_random_cache = enable
end

"""
    suppress_warnings(suppress::Bool)

In some cases Vahana print some hints or warnings to the stdout. This
can be suppressed by calling the `suppress_warnings(true)` function after
importing Vahana.
"""
suppress_warnings = (suppress::Bool) -> config.quiet = suppress

####################

"""
    detect_stateless(detect::Bool = true)

Per default, Vahana expects that the :Stateless hint is set manually.

This design decision was made so as not to confuse users, since then,
for example, the [`edges`](@ref) is not available.

This behaviour can be customized by calling `detect_stateless` before
calling [`register_edgetype!`](@ref).
"""
detect_stateless = (detect::Bool = true) -> config.detect_stateless = detect

"""
    set_compression(level::Int, parallel_hdf5_compression = false)

Set the compression level of HDF5 files. 

However, by default, HDF5 datasets are not compressed when the used
HDF5 library supports Parallel HDF5 due to encountered issues. While
the necessary code to compress datasets in the Parallel HDF5 case is
implemented, its activation via the parallel_hdf5_compression argument
is considered experimental and should be used with awareness of
potential risks and the specificities of the HDF5 implementation in
use.
"""
function set_compression(level::Int, parallel_hdf5_compression = false)
    config.compression_level = level
    config.no_parallel_compression = ! parallel_hdf5_compression
end

"""
    set_hdf5_path(path::String)

Specify the path that is used to save and read the hdf5 files. If the
directory does not exist, it is created the first time a file is
written or tried to read.

See also [`create_h5file!`](@ref)
"""
set_hdf5_path = (path::String) -> config.hdf5_path = path

"""
    set_log_path(path::String)

Specify the path that is used to save the log files. If the directory
does not exist, it is created the first time a log file is written.

Must be called before [`create_simulation`](@ref). If this is not
done, the log files are written to a subfolder `log` of the current
working directory.
"""
set_log_path = (path::String) -> config.log_path = path


######################################## include all other files

abstract type Simulation end


include("Helpers.jl")

# MPIInit must be included before Agent/Edge, and Agent/Edge before MPI
include("MPIinit.jl")

include("Agent.jl")
include("Edge.jl")

include("MPI.jl")

include("GeometricSpace.jl")
include("geom_backends/CellGeometry.jl")
include("geom_backends/CellStencils.jl")
include("GeometricNeighborhood.jl")
include("GeometricMethods.jl")
include("geom_backends/CellList.jl")
include("geom_backends/NodeSharedCellList.jl")
include("geom_backends/SingleRankCellList.jl")
include("geom_backends/CellHalo.jl")
include("geom_backends/CellHaloBitVector.jl")

include("RandomNeighborhood.jl")
include("ModelTypes.jl")

include("HDF5.jl")
# must be included before Simulation.jl (the generated Simulation struct
# carries an `instrumentation::Union{Nothing, Instrumentation}` field)
include("Instrumentation.jl")

include("EdgeMethods.jl")
include("AgentMethods.jl")

include("GarbageCollection.jl")

include("Simulation.jl")
include("Global.jl")

include("EdgeIterator.jl")

include("REPL.jl")

include("Raster.jl")

include("GraphsSupport.jl")

include("Logging.jl")


end

