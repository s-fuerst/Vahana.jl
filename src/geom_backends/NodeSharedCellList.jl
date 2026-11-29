export NodeSharedCellList

"""
    NodeSharedCellList(; cell_index=:auto)

Configure the published cell index: `:dense`, `:sparse`, or `:auto`.
The neighborhood definition supplies the target cell width and search radius.
"""
Base.@kwdef struct NodeSharedCellList <: GeometricBackend
    cell_index::Symbol = :auto
end

const NodeCellRegistration =
    GeometricRegistration{<:GeometricNeighborhood,NodeSharedCellList}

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

# Small addressable grids always use dense storage in :auto mode.
const _DENSE_ALWAYS_CELLS = 65_536

struct NodeCellStaticData{G}
    # Fixed cell geometry derived from the registered space and cell size.
    geometry::G
    # :dense or :sparse if fixed; :auto if the live agent count is needed.
    layout::Symbol
    # Half-open cell ownership boundaries in shared-memory rank order.
    cuts::Vector{UInt64}
end

function geom_static_type(registration::NodeCellRegistration)
    space = registration.definition.space
    N = length(space.bounds)
    G = space isa GridSpace ? GridCellGeometry{N} : ContinuousCellGeometry{N}
    NodeCellStaticData{G}
end

function _cell_geometry(definition::GeometricNeighborhood)
    (; space, cell_size) = definition
    if space isa GridSpace
        GridCellGeometry(space, cell_size)
    else
        ContinuousCellGeometry(space, cell_size)
    end
end

function geom_static_data(registration::NodeCellRegistration)
    geometry = _cell_geometry(registration.definition)
    layout = _node_cell_layout(registration.backend, geometry.max_cell_id)
    cuts = _node_cell_cuts(geometry.max_cell_id, mpi.shmsize)
    NodeCellStaticData(geometry, layout, cuts)
end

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

function _node_cell_owner(cuts::Vector{UInt64}, key::UInt64)
    if key >= last(cuts)
        throw(ArgumentError("Cell key is outside the ownership ranges."))
    end
    searchsortedlast(cuts, key) - 1
end

# Resolve the layout when the fixed geometry is enough to decide. A remaining
# `:auto` means that preparation must count live agents of the registered
# neighbor types without applying the neighbor filter. This function does not
# inspect the population or available RAM.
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

# Call only after checking that the dense cell index is addressable.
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

# Resolve an adaptive layout using the global live count of the registered
# neighbor types, before applying the neighbor filter. Fixed layouts are
# returned unchanged.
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

# Rank-local record for one surviving neighbor. The position is stored in
# the promoted registration coordinate type. The zero-byte variant omits
# the projection field; the query API still returns the registered type.
struct NodeCellRecord{V,P}
    position::V
    id::AgentID
    projection::P
end

struct NodeCellRecord0{V}
    position::V
    id::AgentID
end

function _node_cell_record_type(registration::NodeCellRegistration)
    N = length(registration.definition.space.bounds)
    V = SVector{N,registration.coordinate_type}
    P = registration.project_type
    sizeof(P) == 0 ? NodeCellRecord0{V} : NodeCellRecord{V,P}
end

# Build a record for the registered projection type. The zero-byte variant
# omits the projection field and value.
@inline _node_cell_record(
    ::Type{NodeCellRecord{V,P}}, position, id, value) where {V,P} =
    NodeCellRecord{V,P}(position, id, value)

@inline _node_cell_record(
    ::Type{NodeCellRecord0{V}}, position, id, ::Any) where {V} =
    NodeCellRecord0{V}(position, id)

"""
    _node_cell_collect_local(sim, registration, geometry, agent_type)

Collect rank-local cell vectors for one local neighbor type. Returns a
dictionary of cell ID to the records of the surviving neighbors in
original state order. Vectors are allocated only for occupied cells. The
collector does not perform collectives and knows nothing about the
published index.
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
    posfunc = definition.posfunc

    cells = Dict{UInt64,Vector{R}}()
    if has_hint(sim, T, :Immortal, :Agent)
        for i in eachindex(read.state)
            state = read.state[i]
            if filter === nothing || filter(state)
                position = posfunc(state)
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
                    position = posfunc(state)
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
    # locate each block by advancing through the records using the header counts.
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

function _node_cell_recv_layout(counts, element_bytes::Int)
    Aint = MPI.API.MPI_Aint
    limit = min(typemax(Int), typemax(Aint)) ÷ element_bytes
    displs = Vector{Aint}(undef, length(counts))
    total = 0
    for (sender, count) in enumerate(counts)
        if count < 0 || count > limit - total
            throw(OverflowError("Cell exchange receive buffer size is not representable."))
        end
        # Displacements count elements, not bytes.
        displs[sender] = Aint(total)
        total += Int(count)
    end
    (displs, total)
end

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

function _node_cell_exchange(packed::NodeCellPacked, comm, shmsize::Int)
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

    recv_counts = reshape(MPI.Alltoall(MPI.UBuffer(vec(send_counts), 2), comm), 2, nranks)

    # The raw MPI API needs contiguous count arrays, not strided row views.
    headers = _node_cell_exchange_buffer(
        packed.headers, send_counts[1, :], header_displs, recv_counts[1, :], comm,
    )
    records = _node_cell_exchange_buffer(
        packed.records, send_counts[2, :], record_displs, recv_counts[2, :], comm,
    )
    (; headers, records)
end

struct NodeCellSharedBuffer{T}
    # MPI window owning the shared storage.
    window::MPI.Win
    # Typed view of the same storage on this rank.
    values::Vector{T}
end

struct NodeCellDensePrepared{R}
    # Neighbor records in cell order.
    records::NodeCellSharedBuffer{R}
    # One offset per cell, followed by a final sentinel.
    offsets::NodeCellSharedBuffer{Int}
end

struct NodeCellSparsePrepared{R}
    # Neighbor records in cell order.
    records::NodeCellSharedBuffer{R}
    # Sorted keys of occupied cells.
    keys::NodeCellSharedBuffer{UInt64}
    # One offset per key, followed by a final sentinel.
    offsets::NodeCellSharedBuffer{Int}
end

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

# Fill one owner's slices of the shared arrays.
# The caller writes the final sentinel.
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

function _node_cell_owner_counts(headers)
    counts = Dict{UInt64,UInt64}()
    for (key, count) in headers
        counts[key] = get(counts, key, UInt64(0)) + count
    end
    counts
end

function _node_cell_owner_starts(owner_sizes)
    starts = Vector{Int}(undef, length(owner_sizes) + 1)
    starts[1] = 1
    for (i, count) in enumerate(owner_sizes)
        starts[i + 1] = starts[i] + count
    end
    starts
end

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

function _node_cell_shared_buffer(::Type{T}, n::Int, comm) where {T}
    local_n = mpi.shmrank == 0 ? n : 0
    window, _ = MPI.Win_allocate_shared(Ptr{T}, local_n, comm)
    values = shared_array(T, window, 0)
    MPI.API.MPI_Win_lock_all(0, window)
    NodeCellSharedBuffer(window, values)
end

function _node_cell_build_prepared(
    packed::NodeCellPacked{R}, static_data, layout::Symbol,
) where {R}
    comm = mpi.shmcomm
    owner = mpi.shmrank + 1
    cuts = static_data.cuts
    sparse = layout === :sparse

    # 1. Receive this owner's private headers and records.
    received = _node_cell_exchange(packed, mpi.comm, mpi.shmsize)
    cell_counts = _node_cell_owner_counts(received.headers)
    local_nrecords = length(received.records)

    # 2. Exchange sizes and compute shared write ranges.
    if sparse
        # One column per owner: record count in row 1, cell count in row 2.
        sizes = reshape(
            MPI.Allgather([local_nrecords, length(cell_counts)], comm), 2, :,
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

    # 3. Allocate the shared arrays collectively, in the same order.
    _node_cell_check_window_size(R, nrecords)
    _node_cell_check_window_size(Int, noffsets)
    if sparse
        _node_cell_check_window_size(UInt64, nkeys)
    end
    records = _node_cell_shared_buffer(R, nrecords, comm)
    offsets = _node_cell_shared_buffer(Int, noffsets, comm)
    cell_keys = sparse ? _node_cell_shared_buffer(UInt64, nkeys, comm) : nothing

    # 4. Write this owner's ranges from its private receive buffer.
    _node_cell_place!(
        records.values, offsets.values,
        cell_keys === nothing ? nothing : cell_keys.values,
        received.headers, received.records, cell_counts,
        cuts[owner], cuts[owner + 1], record_starts[owner], index_start,
    )
    if mpi.shmrank == 0
        offsets.values[end] = last(record_starts)
    end

    # 5. Publish the snapshot before exposing it to callbacks.
    windows = if cell_keys === nothing
        (records.window, offsets.window)
    else
        (records.window, offsets.window, cell_keys.window)
    end
    foreach(MPI.Win_sync, windows)
    MPI.Barrier(comm)
    foreach(MPI.Win_sync, windows)

    if cell_keys === nothing
        NodeCellDensePrepared(records, offsets)
    else
        NodeCellSparsePrepared(records, cell_keys, offsets)
    end
end

const NodeCellRuntime = NeighborhoodRuntime{<:NodeCellRegistration}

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
            live = _node_cell_live_count(sim, definition.neighbor_types)
            layout = _node_cell_layout_adaptive(static_data, live)
        end

        R = _node_cell_record_type(registration)
        geometry = static_data.geometry
        cells = Dict{UInt64,Vector{R}}[
            _node_cell_collect_local(sim, registration, geometry, T)
            for T in definition.neighbor_types
        ]
        packed = _node_cell_pack_local(static_data.cuts, cells)
        _node_cell_build_prepared(packed, static_data, layout)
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

function _node_cell_free_buffer(buffer::NodeCellSharedBuffer)
    MPI.API.MPI_Win_unlock_all(buffer.window)
    MPI.free(buffer.window)
    nothing
end

function geom_release!(sim, runtime::NodeCellRuntime)
    prepared = runtime.prepared
    _node_cell_free_buffer(prepared.records)
    _node_cell_free_buffer(prepared.offsets)
    if prepared isa NodeCellSparsePrepared
        _node_cell_free_buffer(prepared.keys)
    end
    nothing
end
