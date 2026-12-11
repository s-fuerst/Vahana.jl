"""
    CellHalo(; cell_index=:auto, cell_size_factor=1.0,
              adjust_cell_size=true)

Use a rank-local cell index for geometric neighborhoods. Supported layouts
are `:auto`, `:dense`, and `:sparse`. The cell-size options work as in
[`NodeSharedCellList`](@ref).
"""
Base.@kwdef struct CellHalo <: CellListBackend
    # Requested layout for the published cell index.
    cell_index::Symbol = :auto
    # Multiplier for the radius when choosing the target cell width.
    cell_size_factor::Float64 = 1.0
    # Whether continuous cells may grow to reduce the stencil reach.
    adjust_cell_size::Bool = true
end

const CellHaloRegistration =
    GeometricRegistration{<:GeometricNeighborhood,CellHalo}
const CellHaloRuntime = NeighborhoodRuntime{<:CellHaloRegistration}

function _node_cell_layout(backend::CellHalo, max_cell_id::UInt64)
    layout = _node_cell_layout(
        backend.cell_index, max_cell_id; dense_always_cells=0,
    )
    if layout === :auto &&
       !_dense_index_fits_budget(max_cell_id, mpi.shmsize)
        layout = :sparse
    end
    layout
end

function geom_validate_backend(registration::CellHaloRegistration)
    _validate_cell_list(registration)
    backend = registration.backend
    if backend.cell_index === :dense
        geometry = _cell_geometry(registration)
        _node_cell_layout(backend, geometry.max_cell_id)

        # Check the combined allocation once per shared-memory node.
        if mpi.shmrank == 0
            try
                _check_dense_index_memory(
                    registration.name, geometry.max_cell_id;
                    copies=mpi.shmsize, warn_node_budget=true,
                )
            catch exception
                if mpi.active
                    @error sprint(showerror, exception) rank=mpi.rank
                    MPI.Abort(mpi.comm, 1)
                end
                rethrow()
            end
        end
    end
    nothing
end

function geom_prepared_type(registration::CellHaloRegistration)
    R = _node_cell_record_type(registration)
    _cell_list_prepared_type(
        registration.backend.cell_index,
        LocalCellDensePrepared{R}, LocalCellSparsePrepared{R},
    )
end

function _cell_halo_build!(
    input::NodeCellLocal, static_data::CellListStaticData,
)
    layout = _node_cell_layout_adaptive(static_data, length(input.records))
    _local_cell_build!(input, static_data.geometry.max_cell_id, layout)
end

function _cell_halo_scan_origins!(
    origins, read, position_func, geometry, ::Type{V}, ::Val{immortal},
) where {V,immortal}
    for i in eachindex(read.state)
        if immortal || !read.died[i]
            position = V(position_func(read.state[i]))
            push!(origins, _cell_list_origin(geometry, position))
        end
    end
    nothing
end

function _cell_halo_demand(
    sim, registration::CellHaloRegistration,
    static_data::CellListStaticData{N}, call, with_edge,
) where {N}
    definition = registration.definition
    (; geometry, stencil) = static_data
    position_func = definition.position_func
    V = SVector{N,registration.coordinate_type}
    query_types = filter(T -> T in call, definition.query_types)
    origins = Set{NTuple{N,Int64}}()

    if with_edge === nothing
        for T in query_types
            read = simfield(sim, T).read
            immortal = Val(has_hint(sim, T, :Immortal, :Agent))
            _cell_halo_scan_origins!(
                origins, read, position_func, geometry, V, immortal,
            )
        end
    elseif !isempty(query_types)
        query_type_ids = Set(type_nr(sim, T) for T in query_types)
        for (id, _) in edgeread(sim, with_edge)
            if type_nr(id) in query_type_ids
                state = agentstate_flexible(sim, id)
                position = V(position_func(state))
                push!(origins, _cell_list_origin(geometry, position))
            end
        end
    end

    demand = Set{UInt64}()
    for origin in origins, offset in stencil
        key = _stencil_key(
            geometry.cell_counts, definition.space.periodic, origin, offset,
        )
        if key !== nothing
            push!(demand, key)
        end
    end
    demand
end

function _cell_halo_collect_inputs(
    sim, runtime::CellHaloRuntime, call, with_edge,
)
    (; registration, static_data) = runtime
    _cell_list_check_read_access(sim, registration)

    demand = _cell_halo_demand(sim, registration, static_data, call, with_edge)
    R = _node_cell_record_type(registration)
    supply = _cell_list_collect(sim, registration, static_data.geometry, R)
    (; demand, supply)
end
