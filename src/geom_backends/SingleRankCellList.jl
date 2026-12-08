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

struct LocalCellDensePrepared{R} <: DenseCellSnapshot{R}
    # Neighbor records in cell order.
    records::Vector{R}
    # One offset per cell, followed by a final sentinel.
    offsets::Vector{Int}
end

struct LocalCellSparsePrepared{R} <: SparseCellSnapshot{R}
    # Neighbor records in cell order.
    records::Vector{R}
    # Sorted keys of occupied cells.
    keys::Vector{UInt64}
    # Record offsets and sentinel, then optional prefix starts and sentinel.
    offsets::Vector{Int}
    # Bits to discard from a cell key, or -1 without a prefix directory.
    prefix_shift::Int
end

function geom_prepared_type(registration::SingleRankCellRegistration)
    R = _node_cell_record_type(registration)
    _cell_list_prepared_type(
        registration.backend.cell_index,
        LocalCellDensePrepared{R}, LocalCellSparsePrepared{R},
    )
end

# Convert per-cell counts to write cursors in the final record array.
function _local_cell_dense_offsets!(input, max_cell_id)
    (; keys, counts) = input
    offsets = zeros(Int, Int(max_cell_id) + 2)
    for i in eachindex(keys)
        offsets[Int(keys[i]) + 1] = counts[i]
    end
    pos = 1
    for i in eachindex(offsets)
        count = offsets[i]
        offsets[i] = pos
        pos += count
    end
    for i in eachindex(keys)
        counts[i] = offsets[Int(keys[i]) + 1]
    end
    offsets
end

function _local_cell_sparse_offsets!(input, max_cell_id)
    (; keys, counts) = input
    nkeys = length(keys)
    sorted_keys = similar(keys)
    shift, prefix_length = _node_cell_prefix_plan(max_cell_id, nkeys)
    sentinel = nkeys + 1
    offsets = Vector{Int}(undef, sentinel + prefix_length)
    pos = 1
    for (i, slot) in enumerate(sortperm(keys))
        sorted_keys[i] = keys[slot]
        offsets[i] = pos
        count = counts[slot]
        counts[slot] = pos
        pos += count
    end
    offsets[sentinel] = pos
    if prefix_length > 0
        _node_cell_fill_prefix!(
            view(offsets, (sentinel + 1):length(offsets)), sorted_keys,
            UInt64(0), max_cell_id + UInt64(1), 1, sentinel, shift,
        )
        offsets[end] = sentinel
    end
    (sorted_keys, offsets, shift)
end

# Keep the original order of records with the same cell key.
function _local_cell_scatter!(input::NodeCellLocal)
    (; slots, counts, records) = input
    ordered = similar(records)
    for i in eachindex(records)
        slot = slots[i]
        ordered[counts[slot]] = records[i]
        counts[slot] += 1
    end
    ordered
end

function _local_cell_build!(input::NodeCellLocal, max_cell_id, layout)
    if layout === :dense
        offsets = _local_cell_dense_offsets!(input, max_cell_id)
        LocalCellDensePrepared(_local_cell_scatter!(input), offsets)
    else
        keys, offsets, shift = _local_cell_sparse_offsets!(input, max_cell_id)
        LocalCellSparsePrepared(
            _local_cell_scatter!(input), keys, offsets, shift,
        )
    end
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
