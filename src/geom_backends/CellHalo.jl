export CellHalo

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

### MPI exchange

"""
    CellHaloClaim

One directory message: a cell key and the sender's role for that cell.
A provider offers records, a subscriber requests them.
"""
struct CellHaloClaim
    # Zero-based linear cell key.
    key::UInt64
    # True when the sender owns supply records for this cell.
    is_provider::Bool
end

struct CellHaloMaskRoute{B<:Union{Nothing,UInt32}}
    # Zero-based linear cell key.
    key::UInt64
    # Destination bits within this block.
    bits::UInt64
    # Zero-based block number (omitted for up to 64 ranks).
    block::B
end

struct CellHaloSubscriberBlock
    # Zero-based block number.
    number::Int
    # Subscriber bits within this block.
    bits::UInt64
    # Previous block for this cell, or zero at the end of the chain.
    previous::Int
end

_cell_halo_wire_block(::Type{Nothing}, block) = nothing
_cell_halo_wire_block(::Type{UInt32}, block) = UInt32(block)
_cell_halo_rank_base(::CellHaloMaskRoute{Nothing}) = 0
_cell_halo_rank_base(route::CellHaloMaskRoute{UInt32}) = 64 * Int(route.block)

Base.IteratorSize(::Type{<:CellHaloMaskRoute}) = Base.SizeUnknown()
Base.eltype(::Type{<:CellHaloMaskRoute}) = Int

@inline function Base.iterate(route::CellHaloMaskRoute, bits=route.bits)
    if iszero(bits)
        nothing
    else
        rank = _cell_halo_rank_base(route) + trailing_zeros(bits) + 1
        (rank, bits & (bits - UInt64(1)))
    end
end

"""
    _cell_halo_directory(key, nranks)

Deterministically assign the directory rank for a cell key with a
fixed SplitMix64 finalizer, independent of Julia's hash seed. This
assignment is independent of matching and record exchange.
"""
function _cell_halo_directory(key::UInt64, nranks::Int)
    mixed = (key ⊻ (key >> 30)) * 0xbf58476d1ce4e5b9
    mixed = (mixed ⊻ (mixed >> 27)) * 0x94d049bb133111eb
    Int(mod(mixed ⊻ (mixed >> 31), UInt64(nranks))) + 1
end

function _cell_halo_traffic_by_node(sent, received, rank, shmsize)
    local_sent = local_received = remote_sent = remote_received = 0
    node = div(rank, shmsize)
    for peer in eachindex(sent)
        if peer != rank + 1
            if div(peer - 1, shmsize) == node
                local_sent += sent[peer]
                local_received += received[peer]
            else
                remote_sent += sent[peer]
                remote_received += received[peer]
            end
        end
    end
    ((local_sent, local_received), (remote_sent, remote_received))
end

function _cell_halo_log_traffic!(sim, label, T, kind, amounts, bytes)
    sent, received = amounts
    _inst_begin!(sim, label, T)
    _inst_end!(
        sim, label, T; kind, si=sent, ri=received,
        sb=sent * bytes, rb=received * bytes,
    )
end

"""
    _cell_halo_exchange(fill_send!, ::Type{T}, counts, comm)

Collectively exchange one typed buffer with variable per-rank counts.
`fill_send!` packs the outgoing elements into the flat send buffer at
the given zero-based element displacements. Buffer sizes are checked
and displacements count elements. Return the received elements in
sender order with the received counts and displacements.
"""
function _cell_halo_exchange(
    fill_send!, ::Type{T}, counts::Vector{MPI.API.MPI_Count}, comm;
    sim=nothing,
) where {T}
    send_displs, send_total = _node_cell_recv_layout(counts, sizeof(T))
    send = Vector{T}(undef, send_total)
    fill_send!(send, send_displs)

    recv_counts = _inst_phase(sim, :cell_halo_count_exchange, T) do
        MPI.Alltoall(MPI.UBuffer(counts, 1), comm)
    end
    recv_displs, recv_total = _node_cell_recv_layout(recv_counts, sizeof(T))
    received = Vector{T}(undef, recv_total)
    datatype = MPI.Datatype(T)
    _inst_phase(sim, :cell_halo_payload_exchange, T) do
        _mpi_alltoallv!(
            send, counts, send_displs, received, recv_counts,
            recv_displs, datatype, comm,
        )
    end

    if sim !== nothing && instrumentation_enabled()
        # Instrumented halo exchanges use mpi.comm with contiguous nodes.
        local_peers = mpi.shmsize - 1
        remote_peers = length(counts) - mpi.shmsize
        pair_counts = _cell_halo_traffic_by_node(
            counts, recv_counts, mpi.rank, mpi.shmsize,
        )
        count_bytes = sizeof(eltype(counts))
        payload_bytes = MPI.Types.size(datatype)
        _cell_halo_log_traffic!(
            sim, :cell_halo_intranode, T, :alltoall,
            (local_peers, local_peers), count_bytes,
        )
        _cell_halo_log_traffic!(
            sim, :cell_halo_internode, T, :alltoall,
            (remote_peers, remote_peers), count_bytes,
        )
        for (label, amounts) in zip(
            (:cell_halo_intranode, :cell_halo_internode), pair_counts,
        )
            _cell_halo_log_traffic!(
                sim, label, T, :alltoallv, amounts, payload_bytes,
            )
        end
    end
    (; items=received, counts=recv_counts, displs=recv_displs)
end

"""
    _cell_halo_exchange(outgoing::Vector{Vector{T}}, comm)

Collectively exchange per-peer batches of one type. Empty ranks
participate with empty batches.
"""
function _cell_halo_exchange(
    outgoing::Vector{Vector{T}}, comm; sim=nothing,
) where {T}
    counts = MPI.API.MPI_Count[length(batch) for batch in outgoing]
    _cell_halo_exchange(T, counts, comm; sim) do send, displs
        for (peer, batch) in enumerate(outgoing)
            if !isempty(batch)
                start = Int(displs[peer]) + 1
                copyto!(send, start, batch, 1, length(batch))
            end
        end
    end
end

"""
    _cell_halo_peer_range(incoming, peer)

Return the one-based index range of the elements received from `peer`.
"""
@inline function _cell_halo_peer_range(incoming, peer)
    start = Int(incoming.displs[peer])
    (start + 1):(start + Int(incoming.counts[peer]))
end

"""
    _cell_halo_claims(demand, supply, comm)

Send one subscriber claim per demanded cell and one provider claim per
supplied cell to the directory rank of that cell. Return the received
claims with sender boundaries.
"""
function _cell_halo_claims(demand, supply, comm; sim=nothing)
    nranks = MPI.Comm_size(comm)
    outgoing = [CellHaloClaim[] for _ in 1:nranks]
    for key in demand
        push!(
            outgoing[_cell_halo_directory(key, nranks)],
            CellHaloClaim(key, false),
        )
    end
    for key in supply.keys
        push!(
            outgoing[_cell_halo_directory(key, nranks)],
            CellHaloClaim(key, true),
        )
    end
    _cell_halo_exchange(outgoing, comm; sim)
end

function _cell_halo_subscriber_masks(claims)
    heads = Dict{UInt64,Int}()
    blocks = CellHaloSubscriberBlock[]
    # Sender blocks arrive in rank order, so only the head can match.
    for peer in eachindex(claims.counts)
        block, shift = divrem(peer - 1, 64)
        bit = UInt64(1) << shift
        for i in _cell_halo_peer_range(claims, peer)
            item = claims.items[i]
            if !item.is_provider
                head = get(heads, item.key, 0)
                if head == 0 || blocks[head].number != block
                    push!(blocks, CellHaloSubscriberBlock(block, bit, head))
                    heads[item.key] = length(blocks)
                else
                    entry = blocks[head]
                    blocks[head] = CellHaloSubscriberBlock(
                        block, entry.bits | bit, entry.previous,
                    )
                end
            end
        end
    end
    (heads, blocks)
end

function _cell_halo_route_replies(claims, ::Type{B}) where {B}
    heads, blocks = _cell_halo_subscriber_masks(claims)
    peers = eachindex(claims.counts)
    outgoing = [CellHaloMaskRoute{B}[] for _ in peers]
    for owner in peers
        own_block, own_shift = divrem(owner - 1, 64)
        own_bit = UInt64(1) << own_shift
        for i in _cell_halo_peer_range(claims, owner)
            item = claims.items[i]
            if item.is_provider
                head = get(heads, item.key, 0)
                while head != 0
                    entry = blocks[head]
                    bits = entry.number == own_block ?
                        entry.bits & ~own_bit : entry.bits
                    if !iszero(bits)
                        block = _cell_halo_wire_block(B, entry.number)
                        push!(outgoing[owner], CellHaloMaskRoute(
                            item.key, bits, block,
                        ))
                    end
                    head = entry.previous
                end
            end
        end
    end
    outgoing
end

"""
    _cell_halo_routes(claims, comm)

Attribute received claims to sender ranks. For every supplied cell,
every provider learns all subscriber ranks except itself. Return the
route instructions received by this rank.
"""
function _cell_halo_routes(claims, comm; sim=nothing)
    B = length(claims.counts) <= 64 ? Nothing : UInt32
    replies = _cell_halo_route_replies(claims, B)
    _cell_halo_exchange(replies, comm; sim).items
end

"""
    _cell_halo_records(supply, routes, comm)

Pack the supplied records of every routed cell once per destination
rank directly into the flat MPI buffer and send them. Return the
records received by this rank.
"""
function _cell_halo_records(
    supply::NodeCellLocal{R}, routes::Vector{CellHaloMaskRoute{B}}, comm;
    sim=nothing,
) where {R,B}
    Count = MPI.API.MPI_Count
    counts = zeros(Count, MPI.Comm_size(comm))
    spans = fill(1:0, length(supply.keys))
    # Each cell has one directory. Its block replies are contiguous.
    i = 1
    while i <= length(routes)
        key = routes[i].key
        slot = supply.buckets[key]
        n = Count(supply.counts[slot])
        j = i
        while j <= length(routes) && routes[j].key == key
            for peer in routes[j]
                counts[peer] = Base.Checked.checked_add(counts[peer], n)
            end
            j += 1
        end
        spans[slot] = i:(j - 1)
        i = j
    end

    incoming = _cell_halo_exchange(R, counts, comm; sim) do send, displs
        cursor = Int.(displs)
        for i in eachindex(supply.records)
            for j in spans[supply.slots[i]], peer in routes[j]
                cursor[peer] += 1
                send[cursor[peer]] = supply.records[i]
            end
        end
    end
    incoming.items
end

"""
    _cell_halo_merge!(merged, received, geometry)

Merge received remote records into the local input, deriving each cell
key from the stored position.
"""
function _cell_halo_merge!(
    merged::NodeCellLocal{R}, received::Vector{R}, geometry,
) where {R}
    if !isempty(received)
        total = Base.Checked.checked_add(
            length(merged.records), length(received),
        )
        sizehint!(merged.records, total)
        sizehint!(merged.slots, total)
    end
    for record in received
        key = _cell_key(geometry, record.position)
        _node_cell_push_local!(merged, key, record)
    end
    nothing
end

"""
    _halo_dense_direct_build!(supply, received, geometry)

Build a dense snapshot directly from local and received records.
Received cells are counted into the offset array without hashing, the
final array receives local records first and received records after
them, matching the order of the merge-based build.
"""
function _halo_dense_direct_build!(
    supply::NodeCellLocal{R}, received::Vector{R}, geometry,
) where {R}
    (; keys, counts, slots, records) = supply
    offsets = zeros(Int, Int(geometry.max_cell_id) + 2)
    for i in eachindex(keys)
        offsets[Int(keys[i]) + 1] = counts[i]
    end
    for record in received
        cell = Int(_cell_key(geometry, record.position))
        offsets[cell + 1] += 1
    end
    pos = 1
    for i in eachindex(offsets)
        n = offsets[i]
        offsets[i] = pos
        pos += n
    end
    for i in eachindex(keys)
        counts[i] = offsets[Int(keys[i]) + 1]
    end
    ordered = Vector{R}(undef, pos - 1)
    for j in eachindex(records)
        slot = slots[j]
        ordered[counts[slot]] = records[j]
        counts[slot] += 1
    end
    cursors = copy(offsets)
    for i in eachindex(keys)
        cursors[Int(keys[i]) + 1] = counts[i]
    end
    for record in received
        cell = Int(_cell_key(geometry, record.position)) + 1
        ordered[cursors[cell]] = record
        cursors[cell] += 1
    end
    LocalCellDensePrepared(ordered, offsets)
end

"""
    _cell_halo_build_direct!(supply, received, geometry, static_data)

Build this rank's snapshot from local and received records. Dense
layouts scatter both sources directly; sparse layouts fall back to
merging the received records into the local input first.
"""
function _cell_halo_build_direct!(
    supply::NodeCellLocal{R}, received::Vector{R}, geometry, static_data,
) where {R}
    layout = _node_cell_layout_adaptive(
        static_data, length(supply.records) + length(received),
    )
    prepared = if layout === :dense
        _halo_dense_direct_build!(supply, received, geometry)
    else
        _cell_halo_merge!(supply, received, geometry)
        _local_cell_build!(supply, geometry.max_cell_id, layout)
    end
    prepared
end

"""
    geom_prepare!(sim, runtime::CellHaloRuntime, call, with_edge)

Build this rank's halo snapshot: exchange claims and directory routes,
receive remote records for demanded cells, merge them with the local
supply, and build the configured local index layout. All ranks must
prepare in the same order; empty ranks participate in every exchange.
A single rank skips the exchanges and uses its local supply only.
"""
function geom_prepare!(sim, runtime::CellHaloRuntime, call, with_edge)
    registration = runtime.registration
    static_data = runtime.static_data

    try
        (; demand, supply) = _cell_halo_collect_inputs(
            sim, runtime, call, with_edge,
        )
        if mpi.active
            claims = _inst_phase(sim, :cell_halo_claims) do
                _cell_halo_claims(demand, supply, mpi.comm; sim)
            end
            routes = _inst_phase(sim, :cell_halo_routes) do
                _cell_halo_routes(claims, mpi.comm; sim)
            end
            received = _inst_phase(sim, :cell_halo_records) do
                _cell_halo_records(supply, routes, mpi.comm; sim)
            end
            prepared = _cell_halo_build_direct!(
                supply, received, static_data.geometry, static_data,
            )
        else
            prepared = _cell_halo_build!(supply, static_data)
        end
        prepared
    catch err
        if mpi.active
            details = (err, catch_backtrace())
            @error(
                "CellHalo preparation failed", name=registration.name,
                rank=mpi.rank, exception=details,
            )
            MPI.Abort(mpi.comm, 1)
        end
        rethrow()
    end
end

geom_release!(sim, runtime::CellHaloRuntime) = nothing
