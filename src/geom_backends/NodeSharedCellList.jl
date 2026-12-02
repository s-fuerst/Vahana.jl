export NodeSharedCellList

# Small addressable grids always use dense storage in :auto mode.
const _DENSE_ALWAYS_CELLS = 65_536

"""
    NodeSharedCellList(; cell_index=:auto)

Use a cell list shared by all MPI ranks on the same node. The neighborhood
definition supplies the target cell width and search radius.

- `:dense` stores one offset per cell, including empty cells.
- `:sparse` stores sorted keys and offsets for occupied cells only.
- `:auto` chooses a layout based on the total cell count and, if needed,
  the global live count of the registered neighbor types before filtering.

Both layouts store neighbor records in cell order and append a final
sentinel to the offset vector.
"""
Base.@kwdef struct NodeSharedCellList <: GeometricBackend
    # Requested layout for the published cell index.
    cell_index::Symbol = :auto
end

const NodeCellRegistration =
    GeometricRegistration{<:GeometricNeighborhood,NodeSharedCellList}

### Backend validation

"""
    _check_dense_index_memory(name, max_cell_id, [total_bytes], [free_bytes])

Check the memory required by the dense offset array. Reject it if it
exceeds reported total RAM, and warn if it needs at least five percent of
reported free RAM. Call only after checking that the dense cell index is
addressable.
"""
function _check_dense_index_memory(
    name::Symbol,
    max_cell_id::UInt64,
    total_bytes::Integer=Sys.total_memory(),
    free_bytes::Integer=Sys.free_memory(),
)
    # One Int per cell plus the final sentinel.
    required_bytes = (Int(max_cell_id) + 2) * sizeof(Int)

    # A zero reading means the amount is unknown.
    if 0 < total_bytes < required_bytes
        throw(ArgumentError("""
        Geometric neighborhood '$name' cannot fit in RAM on this node with the
        current settings. It requires at least $required_bytes bytes, but this
        node reports only $total_bytes bytes of total RAM.
        Increase cell_size or set cell_index=:sparse.
        """))
    elseif free_bytes > 0 && required_bytes >= cld(free_bytes, 20)
        @warn """
        Geometric neighborhood '$name' may use a significant amount of memory
        on this node: at least $required_bytes bytes with the current
        settings, with $free_bytes bytes currently free.
        To reduce memory use, increase cell_size or set cell_index=:sparse.
        """
    end
    nothing
end


"""
    geom_validate_backend(registration)

Validate the space, radius, cell size, index layout, and projection type.
For explicit dense storage, also check available RAM for the cell vector.
"""
function geom_validate_backend(registration::NodeCellRegistration)
    (; definition, backend, project_type) = registration
    (; space, radius, cell_size) = definition

    if !(space isa Union{GridSpace,ContinuousSpace})
        throw(ArgumentError(
            "NodeSharedCellList requires GridSpace or ContinuousSpace.",
        ))
    end
    if !(isfinite(radius) && radius >= 0)
        throw(ArgumentError(
            "NodeSharedCellList requires a finite, nonnegative radius.",
        ))
    end
    if space isa ContinuousSpace && radius == 0
        throw(ArgumentError(
            "NodeSharedCellList requires a positive radius in ContinuousSpace.",
        ))
    end
    if !(isfinite(cell_size) && cell_size > 0)
        throw(ArgumentError(
            "NodeSharedCellList cell_size must be finite and positive.",
        ))
    end
    if !(backend.cell_index in (:dense, :sparse, :auto))
        throw(ArgumentError(
            "NodeSharedCellList cell_index must be :dense, :sparse, or :auto.",
        ))
    end
    if !(isconcretetype(project_type) && isbitstype(project_type))
        throw(ArgumentError(
            "NodeSharedCellList requires a concrete isbits projection type.",
        ))
    end

    if backend.cell_index === :dense
        geometry = _cell_geometry(definition)
        _node_cell_layout(backend, geometry.max_cell_id)

        # Check RAM once per shared-memory node, without a collective.
        if mpi.shmrank == 0
            try
                _check_dense_index_memory(
                    registration.name, geometry.max_cell_id,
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

### NodeCellStaticData related

"""
    NodeCellStaticData{N,G}

Store the fixed cell geometry, layout choice, ownership boundaries,
and relative cell offsets for an N-dimensional neighborhood.
"""
struct NodeCellStaticData{N,G}
    # Fixed cell geometry derived from the registered space and cell size.
    geometry::G
    # :dense or :sparse if fixed; :auto if the live agent count is needed.
    layout::Symbol
    # Half-open cell ownership boundaries in shared-memory rank order.
    cuts::Vector{UInt64}
    # Precomputed candidate cell offsets relative to the query cell.
    stencil::Vector{NTuple{N,Int64}}
end

"""
    geom_static_type(registration)

Return the static data type for the registered space and its dimension.
"""
function geom_static_type(registration::NodeCellRegistration)
    space = registration.definition.space
    N = length(space.bounds)
    G = space isa GridSpace ? GridCellGeometry{N} : ContinuousCellGeometry{N}
    NodeCellStaticData{N,G}
end

"""
    _cell_geometry(definition)

Build the cell geometry from the registered space and target cell size.
"""
function _cell_geometry(definition::GeometricNeighborhood)
    (; space, cell_size) = definition
    if space isa GridSpace
        GridCellGeometry(space, cell_size)
    else
        ContinuousCellGeometry(space, cell_size)
    end
end

"""
    _node_cell_layout(backend, max_cell_id)

Resolve the layout when the fixed geometry is enough to decide. A remaining
`:auto` means that preparation must count live agents of the registered
neighbor types without applying the neighbor filter. This function does not
inspect the population or available RAM.
"""
function _node_cell_layout(backend::NodeSharedCellList, max_cell_id::UInt64)
    requested = backend.cell_index

    # The largest ID is zero-based: the offset vector needs max_cell_id + 2
    # entries, including the sentinel. Check the byte-size limit before
    # converting the ID to Int or adding to it.
    max_dense_id = UInt64(typemax(Int) ÷ sizeof(Int) - 2)

    if requested === :sparse
        :sparse
    elseif max_cell_id > max_dense_id
        if requested === :dense
            throw(ArgumentError(
                "Dense offsets are not addressable; use :sparse or increase " *
                "cell_size.",
            ))
        end
        :sparse
    else
        cell_count = Int(max_cell_id) + 1
        if requested === :dense || cell_count <= _DENSE_ALWAYS_CELLS
            :dense
        else
            :auto
        end
    end
end

"""
    _node_cell_cuts(max_cell_id, nowners)

Partition the zero-based cell IDs into contiguous half-open owner ranges.
Sizes differ by at most one cell. The last cut is the total cell count.
"""
function _node_cell_cuts(max_cell_id::UInt64, nowners::Int)
    if nowners < 1
        throw(ArgumentError("The number of cell owners must be positive."))
    end

    ncells = max_cell_id + UInt64(1)
    width, extra = divrem(ncells, UInt64(nowners))
    cuts = Vector{UInt64}(undef, nowners + 1)
    cuts[1] = 0
    for i in 1:nowners
        cuts[i + 1] = cuts[i] + width + UInt64(i <= extra)
    end
    cuts
end


"""
    geom_static_data(registration)

Build the fixed cell geometry and precompute the stencil. Resolve the
layout where possible and partition the cells among the shared-memory ranks.
"""
function geom_static_data(registration::NodeCellRegistration)
    definition = registration.definition
    geometry = _cell_geometry(definition)
    layout = _node_cell_layout(registration.backend, geometry.max_cell_id)
    cuts = _node_cell_cuts(geometry.max_cell_id, mpi.shmsize)
    stencil = if geometry isa GridCellGeometry
        _grid_stencil_offsets(geometry, definition.space, definition.radius)
    else
        _continuous_stencil_offsets(
            geometry, definition.space, definition.radius,
        )
    end
    NodeCellStaticData(geometry, layout, cuts, stencil)
end

### NodeCellRecord

"""
    NodeCellRecord{V,P}

Store one surviving neighbor's position, agent ID, and projection. The
position uses the promoted coordinate type of the registration.
"""
struct NodeCellRecord{V,P}
    # Position in the registered coordinate type.
    position::V
    # ID of the neighbor agent.
    id::AgentID
    # Stored projection value.
    projection::P
end

"""
    NodeCellRecord0{V}

Store one surviving neighbor's position and agent ID. The position uses
the promoted coordinate type of the registration. A projection to nothing
is not stored, the 0 in the struct name stand for a zero bytes projection.
"""
struct NodeCellRecord0{V}
    # Position in the registered coordinate type.
    position::V
    # ID of the neighbor agent.
    id::AgentID
end

"""
    _node_cell_record_type(registration)

Return the concrete record type for the registered coordinates and
projection. Omit the projection field if its type has zero size.
"""
function _node_cell_record_type(registration::NodeCellRegistration)
    N = length(registration.definition.space.bounds)
    V = SVector{N,registration.coordinate_type}
    P = registration.project_type
    sizeof(P) == 0 ? NodeCellRecord0{V} : NodeCellRecord{V,P}
end

"""
    _node_cell_record(NodeCellRecord{V,P}, position, id, value)

Build a record for the registered projection type, storing the position,
agent ID, and projection value.
"""
@inline _node_cell_record(
    ::Type{NodeCellRecord{V,P}}, position, id, value) where {V,P} =
    NodeCellRecord{V,P}(position, id, value)

"""
    _node_cell_record(NodeCellRecord0{V}, position, id, value)

Build a record for a zero-byte projection. This variant omits the
projection field and value.
"""
@inline _node_cell_record(
    ::Type{NodeCellRecord0{V}}, position, id, ::Any) where {V} =
    NodeCellRecord0{V}(position, id)

### Collect local

"""
    _node_cell_collect_local(sim, registration, geometry, agent_type)

Collect rank-local cell vectors for one local neighbor type. Returns a
dictionary of cell ID to the records of the filtered neighbors in
original state order. Vectors are allocated only for occupied cells. The
collector does not perform collectives.
"""
function _node_cell_collect_local(
    sim, registration, geometry, ::Type{T},
) where {T}
    definition = registration.definition
    R = _node_cell_record_type(registration)
    read = simfield(sim, T).read
    base_id = agent_id(typeid(sim, T), AgentNr(0))
    filter = definition.neighbor_filter
    project = definition.project
    position_func = definition.position_func

    cells = Dict{UInt64,Vector{R}}()
    if has_hint(sim, T, :Immortal, :Agent)
        for i in eachindex(read.state)
            state = read.state[i]
            if filter === nothing || filter(state)
                position = position_func(state)
                push!(
                    get!(Vector{R}, cells, _cell_key(geometry, position)),
                    _node_cell_record(R, position, base_id + i, project(state)),
                )
            end
        end
    else
        for i in eachindex(read.state)
            if !read.died[i]
                state = read.state[i]
                if filter === nothing || filter(state)
                    position = position_func(state)
                    push!(
                        get!(Vector{R}, cells, _cell_key(geometry, position)),
                        _node_cell_record(
                            R, position, base_id + i, project(state),
                        ),
                    )
                end
            end
        end
    end
    cells
end

### NodeCellPacked (local collected data is stored in a contiguous block)

"""
    NodeCellPacked{R}

Hold rank-local headers and records in contiguous blocks grouped by owner.
Separate start vectors locate each owner's block in each buffer.
"""
struct NodeCellPacked{R}
    # Cell key and record count for each contribution, grouped by owner.
    headers::Vector{NTuple{2,UInt64}}
    # Packed agent records in the order described by the headers.
    records::Vector{R}
    # One-based header buffer start per local owner, plus the final sentinel.
    header_starts::Vector{Int}
    # One-based record buffer start per local owner, plus the final sentinel.
    record_starts::Vector{Int}
end

"""
    _node_cell_owner(cuts, key)

Return the zero-based owner rank for `key`. 
"""
@inline function _node_cell_owner(cuts::Vector{UInt64}, key::UInt64)
    searchsortedlast(cuts, key) - 1
end

"""
    _node_cell_pack_local(cuts, cells_by_type)

Pack rank-local headers and records into contiguous blocks by owner.
Contributions from different agent types remain separate even if they
share a cell. No MPI communication is performed.
"""
function _node_cell_pack_local(
    cuts::Vector{UInt64},
    cells_by_type::AbstractVector{Dict{UInt64,Vector{R}}},
) where {R<:Union{NodeCellRecord,NodeCellRecord0}}
    nowners = length(cuts) - 1

    # The collector emits only occupied cells. Keep contributions from
    # different agent types separate, even when they share a cell.
    groups = [Pair{UInt64,Vector{R}}[] for _ in 1:nowners]
    for cells in cells_by_type
        for (key, records) in cells
            owner = _node_cell_owner(cuts, key) + 1
            push!(groups[owner], key => records)
        end
    end

    # Each contribution uses one header but may contain multiple records.
    # Compute separate ranges for both buffers; equal starts mark an empty range
    header_starts = Vector{Int}(undef, length(cuts))
    record_starts = Vector{Int}(undef, length(cuts))
    header_starts[1] = 1
    record_starts[1] = 1
    for owner in 1:nowners
        group = groups[owner]
        header_starts[owner + 1] = header_starts[owner] + length(group)

        stop = record_starts[owner]
        for (_, records) in group
            stop += length(records)
        end
        record_starts[owner + 1] = stop
    end

    headers = Vector{NTuple{2,UInt64}}(undef, last(header_starts) - 1)
    packed_records = Vector{R}(undef, last(record_starts) - 1)

    # Keep headers and record blocks in the same order so the receiver can
    # locate each block by advancing through the records using the header
    # counts.
    for owner in 1:nowners
        h = header_starts[owner]
        i = record_starts[owner]
        for (key, records) in groups[owner]
            n = length(records)
            headers[h] = (key, UInt64(n))
            copyto!(packed_records, i, records, 1, n)
            h += 1
            i += n
        end
    end

    NodeCellPacked(headers, packed_records, header_starts, record_starts)
end

### MPI Transfer between nodes

"""
    _node_cell_recv_layout(counts, element_bytes)

Return zero-based receive displacements in element units and the total
element count. Reject negative counts and unrepresentable buffer sizes.
"""
function _node_cell_recv_layout(counts, element_bytes::Int)
    Aint = MPI.API.MPI_Aint
    limit = min(typemax(Int), typemax(Aint)) ÷ element_bytes
    displs = Vector{Aint}(undef, length(counts))
    total = 0
    for (sender, count) in enumerate(counts)
        if count < 0 || count > limit - total
            throw(OverflowError(
                "Cell exchange receive buffer size is not representable.",
            ))
        end
        # Displacements count elements, not bytes.
        displs[sender] = Aint(total)
        total += Int(count)
    end
    (displs, total)
end

"""
    _node_cell_exchange_buffer(send, send_counts, send_displs,
                               recv_counts, comm)

Collectively exchange one typed buffer with `MPI_Alltoallv_c`. Return the
received elements in sender order.
"""
function _node_cell_exchange_buffer(
    send::Vector{T}, send_counts, send_displs, recv_counts, comm,
) where {T}
    datatype = MPI.Datatype(T)
    recv_displs, total = _node_cell_recv_layout(recv_counts, sizeof(T))
    recv = Vector{T}(undef, total)
    MPI.API.MPI_Alltoallv_c(
        send, send_counts, send_displs, datatype,
        recv, recv_counts, recv_displs, datatype, comm,
    )
    recv
end

"""
    _node_cell_exchange(packed, comm, shmsize)

Exchange counts, headers, and records across `comm`. Reuse each packed
owner block for the corresponding rank on every node. Return this rank's
received headers and records.
"""
function _node_cell_exchange(
    packed::NodeCellPacked, comm, shmsize::Int; sim=nothing,
)
    record = sim !== nothing && instrumentation_enabled()
    if record
        _inst_begin!(sim, :cell_exchange)
    end

    Count = MPI.API.MPI_Count
    Aint = MPI.API.MPI_Aint
    nranks = MPI.Comm_size(comm)

    # Each peer gets two counts: one for headers and one for records.
    send_counts = Matrix{Count}(undef, 2, nranks)
    header_displs = Vector{Aint}(undef, nranks)
    record_displs = Vector{Aint}(undef, nranks)
    for peer in 1:nranks
        # The same local owner on each node reads the same send range.
        owner = mod(peer - 1, shmsize) + 1
        h = packed.header_starts[owner]
        r = packed.record_starts[owner]
        send_counts[1, peer] = Count(packed.header_starts[owner + 1] - h)
        send_counts[2, peer] = Count(packed.record_starts[owner + 1] - r)
        header_displs[peer] = Aint(h - 1)
        record_displs[peer] = Aint(r - 1)
    end

    recv_counts = reshape(
        MPI.Alltoall(MPI.UBuffer(vec(send_counts), 2), comm), 2, nranks,
    )

    # The raw MPI API needs contiguous count arrays, not strided row views.
    headers = _node_cell_exchange_buffer(
        packed.headers, send_counts[1, :], header_displs, recv_counts[1, :],
        comm,
    )
    records = _node_cell_exchange_buffer(
        packed.records, send_counts[2, :], record_displs, recv_counts[2, :],
        comm,
    )
    if record
        header_bytes = sizeof(eltype(packed.headers))
        record_bytes = sizeof(eltype(packed.records))
        count_bytes = length(send_counts) * sizeof(Count)

        sent = count_bytes +
            sum(@view send_counts[1, :]) * header_bytes +
            sum(@view send_counts[2, :]) * record_bytes
        received = count_bytes +
            length(headers) * header_bytes +
            length(records) * record_bytes

        _inst_end!(sim, :cell_exchange; sb=sent, rb=received)
    end

    (; headers, records)
end

### Shared-memory (incl. movement to)

"""
    NodeCellSharedBuffer{T}

Pair an MPI shared-memory window with this rank's typed view of its storage.
"""
struct NodeCellSharedBuffer{T}
    # MPI window owning the shared storage.
    window::MPI.Win
    # Typed view of the same storage on this rank.
    values::Vector{T}
end

"""
    _node_cell_check_window_size(T, n)

Check that the element size and the byte size of a shared window for `n`
elements of type `T` fit Julia's and MPI's limits.
"""
function _node_cell_check_window_size(::Type{T}, n::Int) where {T}
    element_bytes = sizeof(T)
    byte_limit = min(typemax(Int), typemax(MPI.API.MPI_Aint))

    # MPI.jl passes the element size as a Cint displacement unit.
    if element_bytes > typemax(Cint) || n < 0 || n > byte_limit ÷ element_bytes
        throw(OverflowError(
            "Shared cell-list window size is not representable.",
        ))
    end
    nothing
end

"""
    _node_cell_shared_buffer(T, n, comm)

Collectively allocate a shared buffer for `n` elements of type `T`. The
node leader supplies the storage; all ranks obtain a typed view and open
a window access epoch.
"""
function _node_cell_shared_buffer(::Type{T}, n::Int, comm) where {T}
    local_n = mpi.shmrank == 0 ? n : 0
    window, _ = MPI.Win_allocate_shared(Ptr{T}, local_n, comm)
    values = shared_array(T, window, 0)
    MPI.API.MPI_Win_lock_all(0, window)
    NodeCellSharedBuffer(window, values)
end

"""
    _node_cell_free_buffer(buffer)

Close the access epoch and collectively free the shared MPI window.
"""
function _node_cell_free_buffer(buffer::NodeCellSharedBuffer)
    MPI.API.MPI_Win_unlock_all(buffer.window)
    MPI.free(buffer.window)
    nothing
end


"""
    _node_cell_place!(records, offsets, cell_keys, recv_headers,
                      recv_records, cell_counts, lo, hi, record_start,
                      index_start)

Fill one owner's slices of the shared arrays. A `nothing` value for
`cell_keys` selects dense placement. The caller writes the final sentinel.
"""
function _node_cell_place!(
    records, offsets, cell_keys, recv_headers, recv_records, cell_counts,
    lo::UInt64, hi::UInt64, record_start::Int, index_start::Int,
)
    # Each cursor tracks the next free record slot for one occupied cell.
    cursors = Dict{UInt64,Int}()
    next_record = record_start

    # Assign each cell a record range before copying any payload.
    if cell_keys === nothing  # Dense layout
        # Convert the owner's half-open cell range to one-based offset slots.
        for slot in (Int(lo) + 1):Int(hi)
            key = UInt64(slot - 1)
            offsets[slot] = next_record
            count = get(cell_counts, key, UInt64(0))

            # Empty cells get an offset but consume no record slots.
            if count != 0
                cursors[key] = next_record
                next_record += Int(count)
            end
        end
    else  # Sparse layout
        # Only occupied cells get slots.
        # Owner ranges follow cell order. Sorting keys within each range
        # makes the shared key array globally sorted.
        for (i, key) in enumerate(sort!(collect(keys(cell_counts))))
            slot = index_start + i - 1
            cell_keys[slot] = key
            offsets[slot] = next_record
            cursors[key] = next_record
            next_record += Int(cell_counts[key])
        end
    end

    # Each header describes the next contiguous block in recv_records.
    # Append repeated contributions to the same cell without sorting records.
    source = 1
    for (key, count) in recv_headers
        n = Int(count)
        dest = cursors[key]
        copyto!(records, dest, recv_records, source, n)
        cursors[key] = dest + n
        source += n
    end
    nothing
end


### Prepare & Release

"""
    NodeCellDensePrepared{R}

Hold the prepared shared snapshot with one offset per cell, including empty
cells, followed by a final sentinel.
"""
struct NodeCellDensePrepared{R}
    # Neighbor records in cell order.
    records::NodeCellSharedBuffer{R}
    # One offset per cell, followed by a final sentinel.
    offsets::NodeCellSharedBuffer{Int}
end

"""
    NodeCellSparsePrepared{R}

Hold the prepared shared snapshot with sorted keys for occupied cells only,
one offset per key, and a final sentinel.
"""
struct NodeCellSparsePrepared{R}
    # Neighbor records in cell order.
    records::NodeCellSharedBuffer{R}
    # Sorted keys of occupied cells.
    keys::NodeCellSharedBuffer{UInt64}
    # One offset per key, followed by a final sentinel.
    offsets::NodeCellSharedBuffer{Int}
end

"""
    geom_prepared_type(registration)

Return the prepared snapshot type for the configured layout, or the union
of the dense and sparse types for `:auto`.
"""
function geom_prepared_type(registration::NodeCellRegistration)
    R = _node_cell_record_type(registration)

    if registration.backend.cell_index === :dense
        NodeCellDensePrepared{R}
    elseif registration.backend.cell_index === :sparse
        NodeCellSparsePrepared{R}
    else
        Union{NodeCellDensePrepared{R},NodeCellSparsePrepared{R}}
    end
end

"""
    _node_cell_owner_counts(headers)

Sum the received record counts per cell key for one owner.
"""
function _node_cell_owner_counts(headers)
    counts = Dict{UInt64,UInt64}()
    for (key, count) in headers
        counts[key] = get(counts, key, UInt64(0)) + count
    end
    counts
end

"""
    _node_cell_owner_starts(owner_sizes)

Compute one-based starts from the owner sizes. The final sentinel is one
past the end of the combined range.
"""
function _node_cell_owner_starts(owner_sizes)
    starts = Vector{Int}(undef, length(owner_sizes) + 1)
    starts[1] = 1
    for (i, count) in enumerate(owner_sizes)
        starts[i + 1] = starts[i] + count
    end
    starts
end

"""
    _node_cell_build_prepared(packed, static_data, layout)

Collectively exchange owner contributions, allocate and fill the shared
index, and synchronize the windows before returning the prepared snapshot.
"""
function _node_cell_build_prepared(
    packed::NodeCellPacked{R}, static_data, layout::Symbol; sim=nothing,
) where {R}
    comm = mpi.shmcomm
    owner = mpi.shmrank + 1
    cuts = static_data.cuts
    sparse = layout === :sparse

    # 1. Receive this owner's private headers and records.
    received = _node_cell_exchange(packed, mpi.comm, mpi.shmsize; sim)
    size_items = sparse ? 2 : 1
    size_bytes = size_items * sizeof(Int)
    plan = _inst_phase(sim, :cell_index_plan;
                       sb=size_bytes, rb=size_bytes * mpi.shmsize) do
        cell_counts = _node_cell_owner_counts(received.headers)
        local_nrecords = length(received.records)

        # 2. Exchange sizes and compute shared write ranges.
        if sparse
            # One column per owner: record count in row 1, cell count in row 2.
            sizes = reshape(
                MPI.Allgather([local_nrecords, length(cell_counts)], comm),
                2, :,
            )
            record_starts = _node_cell_owner_starts(view(sizes, 1, :))
            key_starts = _node_cell_owner_starts(view(sizes, 2, :))
            if any(start -> start <= 0, key_starts)
                throw(OverflowError(
                    "Shared cell-list key ranges are not representable.",
                ))
            end
            index_start = key_starts[owner]
            noffsets = last(key_starts)
            nkeys = noffsets - 1
        else
            record_starts = _node_cell_owner_starts(
                MPI.Allgather(local_nrecords, comm),
            )
            index_start = Int(cuts[owner]) + 1
            noffsets = Int(last(cuts)) + 1
            nkeys = 0
        end
        if any(start -> start <= 0, record_starts)
            throw(OverflowError(
                "Shared cell-list record ranges are not representable.",
            ))
        end
        nrecords = last(record_starts) - 1

        (cell_counts, record_starts, index_start, nrecords, noffsets, nkeys)
    end
    cell_counts, record_starts, index_start, nrecords, noffsets, nkeys = plan

    # 3. Allocate the shared arrays collectively, in the same order.
    records, offsets, cell_keys = _inst_phase(sim, :cell_shared_alloc) do
        _node_cell_check_window_size(R, nrecords)
        _node_cell_check_window_size(Int, noffsets)
        if sparse
            _node_cell_check_window_size(UInt64, nkeys)
        end
        records = _node_cell_shared_buffer(R, nrecords, comm)
        offsets = _node_cell_shared_buffer(Int, noffsets, comm)
        cell_keys = if sparse
            _node_cell_shared_buffer(UInt64, nkeys, comm)
        end

        (records, offsets, cell_keys)
    end
    # 4. Write this owner's ranges from its private receive buffer.
    _inst_phase(sim, :cell_index_fill) do
        _node_cell_place!(
            records.values, offsets.values,
            cell_keys === nothing ? nothing : cell_keys.values,
            received.headers, received.records, cell_counts,
            cuts[owner], cuts[owner + 1], record_starts[owner], index_start,
        )
        if mpi.shmrank == 0
            offsets.values[end] = last(record_starts)
        end
    end

    # 5. Publish the snapshot before exposing it to callbacks.
    windows = if cell_keys === nothing
        (records.window, offsets.window)
    else
        (records.window, offsets.window, cell_keys.window)
    end
    _inst_phase(sim, :cell_publish) do
        foreach(MPI.Win_sync, windows)
        MPI.Barrier(comm)
        foreach(MPI.Win_sync, windows)
    end

    if cell_keys === nothing
        NodeCellDensePrepared(records, offsets)
    else
        NodeCellSparsePrepared(records, cell_keys, offsets)
    end
end

"""
    _node_cell_live_count(sim, types)

Count live agents of the given types across ranks, without applying the
neighbor filter. Saturate the count at `typemax(Int)`.
"""
function _node_cell_live_count(sim, types)
    limit = typemax(Int)
    local_count = 0
    for T in types
        n = _local_live_agent_count(sim, T)
        local_count += min(n, limit - local_count)
    end

    live = local_count
    if mpi.active
        live = 0
        for n in MPI.Allgather(local_count, mpi.comm)
            live += min(n, limit - live)
        end
    end
    live
end

const NodeCellRuntime = NeighborhoodRuntime{<:NodeCellRegistration}

"""
    _node_cell_layout_adaptive(static_data, live_neighbor_count)

Resolve an adaptive layout using the global live count of the registered
neighbor types, before applying the neighbor filter. Fixed layouts are
returned unchanged.
"""
function _node_cell_layout_adaptive(
    static_data::NodeCellStaticData, live_neighbor_count::Int,
)
    if static_data.layout === :auto
        # Static initialization has already checked that Dense is addressable.
        cell_count = Int(static_data.geometry.max_cell_id) + 1

        # At most four cells per agent, without multiplying the agent count.
        cld(cell_count, 4) <= live_neighbor_count ? :dense : :sparse
    else
        static_data.layout
    end
end


"""
    geom_prepare!(sim, runtime)

Check read access, resolve the layout, and rebuild the shared snapshot from
the current neighbor states. All ranks must prepare the same neighborhoods
in the same order.
"""
function geom_prepare!(sim, runtime::NodeCellRuntime)
    registration = runtime.registration
    definition = registration.definition
    static_data = runtime.static_data
    name = registration.name

    try
        for types in (definition.query_types, definition.neighbor_types)
            for T in types
                if !windows(sim, T).prepared
                    throw(ArgumentError(
                        "Neighborhood $name requires read access to $T.",
                    ))
                end
            end
        end

        layout = static_data.layout
        if layout === :auto
            count_bytes = mpi.active ? sizeof(Int) : 0
            layout = _inst_phase(sim, :cell_layout_select;
                                 sb=count_bytes, rb=count_bytes * mpi.size) do
                live = _node_cell_live_count(sim, definition.neighbor_types)
                _node_cell_layout_adaptive(static_data, live)
            end
        end

        packed = _inst_phase(sim, :cell_collect_pack) do
            R = _node_cell_record_type(registration)
            geometry = static_data.geometry
            cells = Dict{UInt64,Vector{R}}[
                _node_cell_collect_local(sim, registration, geometry, T)
                for T in definition.neighbor_types
            ]
            _node_cell_pack_local(static_data.cuts, cells)
        end
        _node_cell_build_prepared(packed, static_data, layout; sim)
    catch err
        if mpi.active
            details = (err, catch_backtrace())
            @error(
                "Cell-list preparation failed",
                name=name, rank=mpi.rank, exception=details,
            )
            MPI.Abort(mpi.comm, 1)
        end
        rethrow()
    end
end


"""
    geom_release!(sim, runtime)

Collectively release the prepared snapshot's windows in the same order
on all ranks of the node.
"""
function geom_release!(sim, runtime::NodeCellRuntime)
    prepared = runtime.prepared
    _node_cell_free_buffer(prepared.records)
    _node_cell_free_buffer(prepared.offsets)
    if prepared isa NodeCellSparsePrepared
        _node_cell_free_buffer(prepared.keys)
    end
    nothing
end

### Queries

"""
    _node_cell_record_range(prepared, key)

Return the one-based indices in `prepared.records.values` for the
zero-based cell key. An unoccupied cell yields an empty range. Dense
storage addresses the offset slot directly; sparse storage searches
the sorted occupied keys.
"""
@inline function _node_cell_record_range(
    prepared::NodeCellDensePrepared, key::UInt64,
)
    offsets = prepared.offsets.values
    slot = Int(key) + 1
    offsets[slot]:(offsets[slot + 1] - 1)
end

@inline function _node_cell_record_range(
    prepared::NodeCellSparsePrepared, key::UInt64,
)
    keys = prepared.keys.values
    slot = searchsortedfirst(keys, key)
    if slot <= length(keys) && keys[slot] == key
        offsets = prepared.offsets.values
        offsets[slot]:(offsets[slot + 1] - 1)
    else
        1:0
    end
end

# Resolve the result type once, before traversing the snapshot.
_node_cell_result_type(::Type, ::Val{:id}) = AgentID
_node_cell_result_type(
    ::Type{NodeCellRecord{V,P}}, ::Val{:projection},
) where {V,P} = P
_node_cell_result_type(
    ::Type{NodeCellRecord{V,P}}, ::Val{:pair},
) where {V,P} = Tuple{AgentID,P}

function _node_cell_result_type(
    ::Type{<:NodeCellRecord0}, ::Union{Val{:projection},Val{:pair}},
)
    throw(ArgumentError(
        "Cell-list queries with a zero-byte projection support only " *
        "geom_neighborids and geom_neighborids_iter.",
    ))
end

# Extract the requested result from a matching record.
@inline _node_cell_result(record, ::Val{:id}) = record.id
@inline _node_cell_result(record::NodeCellRecord, ::Val{:projection}) =
    record.projection
@inline _node_cell_result(record::NodeCellRecord, ::Val{:pair}) =
    (record.id, record.projection)

"""
    NodeCellQuery

Iterate over exact matches in a published cell-list snapshot without
buffering results. The index layout and result mode are fixed when the
iterator is constructed.
"""
struct NodeCellQuery{T,D,S,V,N,M}
    # Published snapshot with a concrete index layout.
    prepared::D
    # Space used for periodicity and exact distances.
    space::S
    # Maximum distance of a match.
    radius::Float64
    # Querying agent to exclude from the results.
    id::AgentID
    # Position used for exact distance checks.
    position::V
    # Zero-based cell indices of the query position.
    origin::NTuple{N,Int64}
    # Number of cells along each axis.
    counts::NTuple{N,Int64}
    # Precomputed offsets relative to the query cell.
    stencil::Vector{NTuple{N,Int64}}
    # Result mode selected by the public query.
    mode::M
end

Base.IteratorSize(::Type{<:NodeCellQuery}) = Base.SizeUnknown()
Base.eltype(::Type{<:NodeCellQuery{T}}) where {T} = T

@inline function Base.iterate(iter::NodeCellQuery)
    if isempty(iter.prepared.records.values)
        nothing
    else
        iterate(iter, (0, 1, 0))
    end
end

@inline function Base.iterate(iter::NodeCellQuery, state)
    stencil_slot, record_slot, last_record = state
    records = iter.prepared.records.values
    result = nothing

    while true
        if record_slot <= last_record
            record = records[record_slot]
            record_slot += 1
            if record.id != iter.id
                distance = geom_distance(
                    iter.space, iter.position, record.position,
                )
                if distance <= iter.radius
                    result = (
                        _node_cell_result(record, iter.mode),
                        (stencil_slot, record_slot, last_record),
                    )
                    break
                end
            end
        elseif stencil_slot < length(iter.stencil)
            stencil_slot += 1
            key = _stencil_key(
                iter.counts, iter.space.periodic, iter.origin,
                iter.stencil[stencil_slot],
            )
            if key !== nothing
                range = _node_cell_record_range(iter.prepared, key)
                record_slot = first(range)
                last_record = last(range)
            end
        else
            break
        end
    end
    result
end

const NodeCellPrepared{R} =
    Union{NodeCellDensePrepared{R},NodeCellSparsePrepared{R}}

"""
    geom_results(runtime, id, position, mode)

Construct a typed iterator over exact matches in the published snapshot.
"""
@inline function geom_results(runtime::NodeCellRuntime, id, position, mode)
    prepared = runtime.prepared::NodeCellPrepared
    definition = runtime.registration.definition

    _node_cell_query(
        prepared, runtime.static_data, definition.space, definition.radius,
        id, position, mode,
    )
end

_node_cell_check_distance(space, position) = nothing

"""
Check that every Manhattan distance from the query position fits the
integer result type used by `geom_distance`.
"""
function _node_cell_check_distance(
    space::GridSpace{N,B,Manhattan}, position,
) where {N,B}
    if asserting()
        R = widen(promote_type(eltype(position), B))
        max_distance = Int128(0)

        for axis in 1:N
            lo, hi = space.bounds[axis]
            x = Int128(position[axis])
            reach = if space.periodic[axis]
                (Int128(hi) - Int128(lo) + 1) ÷ 2
            else
                max(x - Int128(lo), Int128(hi) - x)
            end
            max_distance += reach
        end

        @mayassert max_distance <= typemax(R) (
            "Manhattan distance can exceed the integer result type $R."
        )
    end
    nothing
end

@inline function _node_cell_query(
    prepared::NodeCellPrepared{R}, static_data::NodeCellStaticData{N},
    space, radius, id, position, mode,
) where {R,N}
    T = _node_cell_result_type(R, mode)
    V = fieldtype(R, :position)

    @mayassert length(position) == N (
        "Query position has the wrong dimension."
    )

    query_position = V(position)
    geometry = static_data.geometry
    origin = ntuple(Val(N)) do axis
        _cell_axis_index(geometry, query_position, axis)
    end
    _node_cell_check_distance(space, query_position)

    NodeCellQuery{T,typeof(prepared),typeof(space),V,N,typeof(mode)}(
        prepared, space, radius, id, query_position, origin,
        geometry.cell_counts, static_data.stencil, mode,
    )
end
