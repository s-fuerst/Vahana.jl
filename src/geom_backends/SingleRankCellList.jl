export SingleRankCellList

"""
    SingleRankCellList(; cell_index=:auto, cell_size_factor=1.0,
                       adjust_cell_size=true)

Build a local cell list using ordinary arrays. This backend requires one
MPI rank in the simulation. It does not allocate MPI windows or exchange
records when preparing a neighborhood. Options and search semantics are
identical to [`NodeSharedCellList`](@ref).
"""
Base.@kwdef struct SingleRankCellList <: CellListBackend
    # Requested layout for the local cell index.
    cell_index::Symbol = :auto
    # Multiplier for the radius when choosing the target cell width.
    cell_size_factor::Float64 = 1.0
    # Whether continuous cells may grow to reduce the stencil reach.
    adjust_cell_size::Bool = true
end

const SingleRankCellRegistration =
    GeometricRegistration{<:GeometricNeighborhood,SingleRankCellList}
const SingleRankCellRuntime = NeighborhoodRuntime{<:SingleRankCellRegistration}

function geom_validate_backend(registration::SingleRankCellRegistration)
    if mpi.size != 1
        throw(ArgumentError(
            "SingleRankCellList requires exactly one MPI rank.",
        ))
    end
    _validate_cell_list(registration)
    if registration.backend.cell_index === :dense
        geometry = _cell_geometry(registration)
        _node_cell_layout(registration.backend, geometry.max_cell_id)
        _check_dense_index_memory(registration.name, geometry.max_cell_id)
    end
    nothing
end

function geom_prepared_type(registration::SingleRankCellRegistration)
    R = _node_cell_record_type(registration)
    _cell_list_prepared_type(
        registration.backend.cell_index,
        LocalCellDensePrepared{R}, LocalCellSparsePrepared{R},
    )
end

function geom_prepare!(sim, runtime::SingleRankCellRuntime)
    (; registration, static_data) = runtime
    _cell_list_check_read_access(sim, registration)
    layout = static_data.layout
    if layout === :auto
        layout = _inst_phase(sim, :cell_layout_select) do
            live = _cell_list_local_live_count(
                sim, registration.definition.neighbor_types,
            )
            _node_cell_layout_adaptive(static_data, live)
        end
    end

    input = _inst_phase(sim, :cell_collect_pack) do
        R = _node_cell_record_type(registration)
        _cell_list_collect(sim, registration, static_data.geometry, R)
    end
    _inst_phase(sim, :cell_index_fill) do
        _local_cell_build!(input, static_data.geometry.max_cell_id, layout)
    end
end

# The caller clears the prepared field; there are no external resources.
geom_release!(sim, runtime::SingleRankCellRuntime) = nothing
