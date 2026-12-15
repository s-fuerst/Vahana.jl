export NodeSharedCellList

"""
    NodeSharedCellList(; cell_index=:auto, cell_size_factor=1.0,
                       adjust_cell_size=true)

Use a cell list shared by all MPI ranks on the same node. The target cell
width is `radius * cell_size_factor`. For a zero-radius grid neighborhood,
use `1` in place of `radius`. The factor must be finite and positive.

- `:dense` stores one offset per cell, including empty cells.
- `:sparse` stores sorted keys and offsets for occupied cells only.
- `:auto` uses dense storage for up to 1,000,000 cells. Above that limit,
  it uses dense storage if there are at most two cells per live agent
  of the registered neighbor types, counted globally before filtering.

Both layouts store neighbor records in cell order and append a final
sentinel to the offset vector.

For continuous spaces, `adjust_cell_size` allows wider cells to avoid
extra stencil offsets. Set it to `false` to keep the original cell counts.
"""
Base.@kwdef struct NodeSharedCellList <: CellListBackend
    # Requested layout for the published cell index.
    cell_index::Symbol = :auto
    # Multiplier for the radius when choosing the target cell width.
    cell_size_factor::Float64 = 1.0
    # Whether continuous cells may grow to reduce the stencil reach.
    adjust_cell_size::Bool = true
end

NodeSharedCellList(cell_index::Symbol) = NodeSharedCellList(; cell_index)

const NodeCellRegistration =
    GeometricRegistration{<:GeometricNeighborhood,NodeSharedCellList}

function geom_validate_backend(registration::NodeCellRegistration)
    _validate_cell_list(registration)
    backend = registration.backend
    if backend.cell_index === :dense
        geometry = _cell_geometry(registration)
        _node_cell_layout(backend, geometry.max_cell_id)

        # Check RAM once per shared-memory node, without a collective.
        if mpi.shmrank == 0
            try
                _check_dense_index_memory(
                    registration.name, geometry.max_cell_id;
                    warn_node_budget=true,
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

const NodeCellStaticData{N,G} =
    CellListStaticData{N,G,Vector{UInt64}}

NodeCellStaticData(geometry, layout, cuts::Vector{UInt64}, stencil) =
    CellListStaticData(geometry, layout, cuts, stencil)

geom_static_type(registration::NodeCellRegistration) =
    _cell_list_static_type(registration, Vector{UInt64})

function geom_static_data(registration::NodeCellRegistration)
    geometry = _cell_geometry(registration)
    cuts = _node_cell_cuts(geometry.max_cell_id, mpi.shmsize)
    _cell_list_static_data(registration, geometry, cuts)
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
Pack one block per occupied cell, grouped by owner. Consume the counts
in `input` as write cursors while preserving record order within each cell.
"""
function _node_cell_pack_local!(
    cuts::Vector{UInt64}, input::NodeCellLocal{R},
) where {R}
    (; keys, counts, slots, records) = input
    owners = Vector{Int}(undef, length(keys))
    header_starts = zeros(Int, length(cuts))
    record_starts = zeros(Int, length(cuts))

    for (slot, key) in enumerate(keys)
        owner = _node_cell_owner(cuts, key) + 1
        owners[slot] = owner
        header_starts[owner + 1] += 1
        record_starts[owner + 1] += counts[slot]
    end
    header_starts[1] = 1
    record_starts[1] = 1
    cumsum!(header_starts, header_starts)
    cumsum!(record_starts, record_starts)

    next_header = copy(header_starts)
    next_record = copy(record_starts)
    headers = Vector{NTuple{2,UInt64}}(undef, length(keys))
    packed = similar(records)
    for (slot, key) in enumerate(keys)
        owner = owners[slot]
        count = counts[slot]
        headers[next_header[owner]] = (key, UInt64(count))
        next_header[owner] += 1
        counts[slot] = next_record[owner]
        next_record[owner] += count
    end
    for i in eachindex(records)
        slot = slots[i]
        packed[counts[slot]] = records[i]
        counts[slot] += 1
    end

    NodeCellPacked(headers, packed, header_starts, record_starts)
end

function _node_cell_collect_pack(
    sim, registration, static_data, ::Type{R},
) where {R}
    input = _cell_list_collect(sim, registration, static_data.geometry, R)
    _node_cell_pack_local!(static_data.cuts, input)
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

Collectively exchange one typed buffer with a variable-count all-to-all.
Return the received elements in sender order.
"""
function _node_cell_exchange_buffer(
    send::Vector{T}, send_counts, send_displs, recv_counts, comm,
) where {T}
    datatype = MPI.Datatype(T)
    recv_displs, total = _node_cell_recv_layout(recv_counts, sizeof(T))
    recv = Vector{T}(undef, total)
    _mpi_alltoallv!(
        send, send_counts, send_displs,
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
struct NodeCellDensePrepared{R} <: DenseCellSnapshot{R}
    # Neighbor records in cell order.
    records::SharedBuffer{R}
    # One offset per cell, followed by a final sentinel.
    offsets::SharedBuffer{Int}
end

"""
    NodeCellSparsePrepared{R}

Hold the prepared shared snapshot with sorted keys for occupied cells only,
one offset per key, and a sentinel. An optional prefix directory follows
that sentinel in the same window.
"""
struct NodeCellSparsePrepared{R} <: SparseCellSnapshot{R}
    # Neighbor records in cell order.
    records::SharedBuffer{R}
    # Sorted keys of occupied cells.
    keys::SharedBuffer{UInt64}
    # Record offsets and sentinel, then optional prefix starts and sentinel.
    offsets::SharedBuffer{Int}
    # Bits to discard from a cell key, or -1 without a prefix directory.
    prefix_shift::Int
end

"""
    geom_prepared_type(registration)

Return the prepared snapshot type for the configured layout, or the union
of the dense and sparse types for `:auto`.
"""
function geom_prepared_type(registration::NodeCellRegistration)
    R = _node_cell_record_type(registration)

    _cell_list_prepared_type(
        registration.backend.cell_index,
        NodeCellDensePrepared{R}, NodeCellSparsePrepared{R},
    )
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
    prefix_shift, prefix_length = _node_cell_prefix_plan(
        last(cuts) - UInt64(1), nkeys,
    )

    # 3. Allocate the shared arrays collectively, in the same order.
    records, offsets, cell_keys = _inst_phase(sim, :cell_shared_alloc) do
        total_offsets = Base.Checked.checked_add(noffsets, prefix_length)
        _check_shared_window_size(R, nrecords)
        _check_shared_window_size(Int, total_offsets)
        if sparse
            _check_shared_window_size(UInt64, nkeys)
        end
        records = _allocate_shared_buffer(R, nrecords, comm; sim)
        offsets = _allocate_shared_buffer(Int, total_offsets, comm; sim)
        cell_keys = if sparse
            _allocate_shared_buffer(UInt64, nkeys, comm; sim)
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
        if prefix_length > 0
            starts = @view offsets.values[(noffsets + 1):end]
            keys = (cell_keys::SharedBuffer{UInt64}).values
            _node_cell_fill_prefix!(
                starts, keys, cuts[owner], cuts[owner + 1], index_start,
                index_start + length(cell_counts), prefix_shift,
            )
        end
        if mpi.shmrank == 0
            offsets.values[noffsets] = last(record_starts)
            if prefix_length > 0
                offsets.values[end] = nkeys + 1
            end
        end
    end

    # 5. Publish the snapshot before exposing it to callbacks.
    windows = if cell_keys === nothing
        (records.window, offsets.window)
    else
        (records.window, offsets.window, cell_keys.window)
    end
    _inst_phase(sim, :cell_publish) do
        _publish_shared_windows(sim, windows, comm)
    end

    if cell_keys === nothing
        NodeCellDensePrepared(records, offsets)
    else
        NodeCellSparsePrepared(records, cell_keys, offsets, prefix_shift)
    end
end

function _node_cell_live_count(sim, types)
    limit = typemax(Int)
    local_count = _cell_list_local_live_count(sim, types)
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

function _node_cell_dense_fits_budget(max_cell_id::UInt64)
    fits = false
    if mpi.shmrank == 0
        fits = _dense_index_fits_budget(max_cell_id, 1)
    end
    if mpi.shmsize > 1
        fits = MPI.Bcast(fits, 0, mpi.shmcomm)
    end
    fits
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
        _cell_list_check_read_access(sim, registration)

        layout = static_data.layout
        if layout === :auto
            count_bytes = mpi.active ? sizeof(Int) : 0
            layout = _inst_phase(sim, :cell_layout_select;
                                 sb=count_bytes, rb=count_bytes * mpi.size) do
                live = _node_cell_live_count(sim, definition.neighbor_types)
                _node_cell_layout_adaptive(static_data, live)
            end
        end
        if registration.backend.cell_index === :auto && layout === :dense
            if !_node_cell_dense_fits_budget(static_data.geometry.max_cell_id)
                layout = :sparse
            end
        end

        packed = _inst_phase(sim, :cell_collect_pack) do
            R = _node_cell_record_type(registration)
            _node_cell_collect_pack(sim, registration, static_data, R)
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
    _free_shared_window(prepared.records.window; sim)
    _free_shared_window(prepared.offsets.window; sim)
    if prepared isa NodeCellSparsePrepared
        _free_shared_window(prepared.keys.window; sim)
    end
    nothing
end

@inline _cell_list_values(buffer::SharedBuffer) = buffer.values
