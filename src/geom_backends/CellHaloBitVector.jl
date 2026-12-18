using StaticArrays: MVector

export CellHaloBitVector

"""
    CellHaloBitVector(; cell_index=:auto, cell_size_factor=1.0,
                       adjust_cell_size=true, packing=:direct)

Use a rank-local cell index for geometric neighborhood queries. Exchange
sparse demand bitvectors between ranks to identify the neighbor records
required by each rank.

# Options

- `cell_index`: Layout of the rank-local cell index. Supported values
  are `:dense`, `:sparse` and `:auto`. Automatic selection considers
  the cell population and available memory.
- `cell_size_factor`: Multiplier applied to the neighborhood radius
  when determining the target cell width.
- `adjust_cell_size`: Allow continuous cells to grow to reduce the
  number of cells covered by the geometric stencil.
- `packing`: Strategy for packing outgoing neighbor records.
  `:direct` writes each record directly to every requesting rank.
  `:primary_secondary` groups records by cell in the first destination's
  send range and copies complete cell blocks to additional destinations.

Both packing strategies produce equivalent neighborhood query results.
"""
Base.@kwdef struct CellHaloBitVector <: CellListBackend
    # Requested layout for the published cell index.
    cell_index::Symbol = :auto
    # Multiplier for the radius when choosing the target cell width.
    cell_size_factor::Float64 = 1.0
    # Whether continuous cells may grow to reduce the stencil reach.
    adjust_cell_size::Bool = true
    # Strategy for packing outgoing supply records.
    packing::Symbol = :direct
end

const CellHaloBitVectorRegistration =
    GeometricRegistration{<:GeometricNeighborhood,CellHaloBitVector}
const CellHaloBitVectorRuntime =
    NeighborhoodRuntime{<:CellHaloBitVectorRegistration}

"""
    _node_cell_layout(backend::CellHaloBitVector, max_cell_id)

Determine the cell-index layout according to the requested configuration
and the memory requirements of rank-local index copies.

For automatic layout selection, exclude dense indexing if the combined
memory requirements exceed the shared-memory node budget. Otherwise,
defer the final decision until the record population is known.

The layout of the published cell index is independent of the sparse
bitvectors used for demand and supply.
"""
function _node_cell_layout(
    backend::CellHaloBitVector, max_cell_id::UInt64,
)
    _node_cell_layout(
        CellHalo(cell_index=backend.cell_index), max_cell_id,
    )
end

"""
    geom_validate_backend(registration::CellHaloBitVectorRegistration)

Validate the cell-list configuration and the selected packing strategy.

For an explicitly requested dense index, check the combined memory
requirements of all rank-local copies on each shared-memory node.
"""
function geom_validate_backend(
    registration::CellHaloBitVectorRegistration,
)
    _validate_cell_list(registration)
    backend = registration.backend

    if !(backend.packing in (:direct, :primary_secondary))
        throw(ArgumentError(
            "CellHaloBitVector packing must be :direct or " *
            ":primary_secondary.",
        ))
    end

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

"""
    geom_prepared_type(registration::CellHaloBitVectorRegistration)

Determine the type of the rank-local cell index published for neighborhood
queries. Both packing strategies produce the same prepared representation.
"""
function geom_prepared_type(
    registration::CellHaloBitVectorRegistration,
)
    R = _node_cell_record_type(registration)
    _cell_list_prepared_type(
        registration.backend.cell_index,
        LocalCellDensePrepared{R}, LocalCellSparsePrepared{R},
    )
end

# Each entry represents one nonempty block of 64 consecutive cells.
const CellHaloMask = Dict{UInt64,UInt64}

"""
    _cell_halo_set_bit!(mask, key)

Set the bit corresponding to a zero-based linear cell key in a sparse
bitvector.

Each dictionary entry represents 64 consecutive cells. The upper 58 bits
of the key identify the block, and the lower six bits select the position
within that block. Repeated insertions of the same key are idempotent.
"""
@inline function _cell_halo_set_bit!(
    mask::CellHaloMask, key::UInt64,
)
    block = key >> 6
    bit = UInt64(1) << (key & UInt64(63))
    mask[block] = get(mask, block, UInt64(0)) | bit
    nothing
end

### Static data and bit stencils

"""
    CellHaloBitVectorStaticData{S}

Static geometry and precomputed bit stencils for demand expansion.

The original cell-list data provides the geometric stencil, cell-index
layout and geometry. The additional bit stencils encode the same geometric
offsets as relative block offsets and bit masks for interior cells.

The data is constructed once during simulation initialization and reused
across neighborhood preparations.
"""
struct CellHaloBitVectorStaticData{S}
    # Original geometry, layout and geometric stencil.
    cells::S
    # Block offsets and masks for each of the 64 bit positions.
    masks::SVector{64,Vector{Tuple{Int64,UInt64}}}
end

"""
    _cell_halo_add_run!(blocks, lo, hi)

Translate an inclusive range of consecutive linear cell offsets into
64-bit block masks and accumulate them in `blocks`.

Both endpoints are relative to the beginning of the origin block.
Negative offsets address preceding blocks. Floor division ensures that
the bit position within each block is always between 0 and 63.

A run may span multiple blocks, and multiple runs may contribute bits
to the same block. Combine their contributions using bitwise OR.
"""
function _cell_halo_add_run!(
    blocks::Dict{Int64,UInt64}, lo::Int128, hi::Int128,
)
    first_block, first_bit = fldmod(lo, 64)
    last_block, last_bit = fldmod(hi, 64)
    full = typemax(UInt64)

    for block in Int64(first_block):Int64(last_block)
        mask = full

        if block == first_block
            mask &= full << Int(first_bit)
        end
        if block == last_block
            mask &= full >> (63 - Int(last_bit))
        end

        blocks[block] = get(blocks, block, UInt64(0)) | mask
    end
    nothing
end

"""
    _cell_halo_bit_stencils(cells)

Precompute the block-mask representation of the geometric stencil for
each of the 64 possible bit positions of an origin cell.

Reuse the linear runs from `CellListStaticData` so that construction is
independent of the number of spatial dimensions. Shift each run by the
origin bit position and combine all contributions to the same block
into a single mask.

Each resulting entry contains a signed block offset relative to the
origin block and a mask of the cells requested from that block.

These stencils are valid only for interior cells, where no coordinate
requires periodic wrapping or boundary rejection. If the geometry has
no interior cells, leave all 64 bit stencils empty.
"""
function _cell_halo_bit_stencils(cells::CellListStaticData)
    counts = cells.geometry.cell_counts
    reach = cells.run_reach
    masks = SVector{64}(
        ntuple(_ -> Tuple{Int64,UInt64}[], 64),
    )

    has_interior = all(zip(counts, reach)) do x
        count, r = x
        r < count - r
    end

    if has_interior
        # Interior cells imply that signed run offsets fit in Int64.
        # Widen before adding the origin bit position.
        runs = map(cells.runs) do run
            lo, hi = run
            (
                Int128(reinterpret(Int64, lo)),
                Int128(reinterpret(Int64, hi)),
            )
        end

        blocks = Dict{Int64,UInt64}()

        for position in 0:63
            empty!(blocks)

            for (lo, hi) in runs
                _cell_halo_add_run!(
                    blocks, lo + position, hi + position,
                )
            end

            for (offset, mask) in blocks
                push!(masks[position + 1], (offset, mask))
            end
        end
    end

    CellHaloBitVectorStaticData(cells, masks)
end

"""
    geom_static_type(registration::CellHaloBitVectorRegistration)

Determine the concrete type of the static backend data without constructing
the cell geometry or the bit stencils.
"""
function geom_static_type(
    registration::CellHaloBitVectorRegistration,
)
    S = _cell_list_static_type(registration, Nothing)
    CellHaloBitVectorStaticData{S}
end

"""
    geom_static_data(registration::CellHaloBitVectorRegistration)

Construct the standard cell-list geometry and geometric stencil, then
derive the bit stencils used for interior demand expansion.

This initialization depends only on the registered neighborhood and its
backend configuration, not on the current agent population.
"""
function geom_static_data(
    registration::CellHaloBitVectorRegistration,
)
    geometry = _cell_geometry(registration)
    cells = _cell_list_static_data(registration, geometry, nothing)
    _cell_halo_bit_stencils(cells)
end

### Demand and supply

"""
    _cell_halo_scan_origin_bits!(
        origins, read, position_func, geometry, V, immortal,
    )

Mark the cells occupied by live agents of a single query type in the
sparse origin bitvector.

Convert each position to the common coordinate representation `V` before
computing its linear cell key. Specialize on the immortality hint to
avoid liveness checks for immortal agent types.

Multiple agents occupying the same cell contribute a single set bit.
"""
function _cell_halo_scan_origin_bits!(
    origins::CellHaloMask, read, position_func, geometry,
    ::Type{V}, ::Val{immortal},
) where {V,immortal}
    for i in eachindex(read.state)
        if immortal || !read.died[i]
            position = V(position_func(read.state[i]))
            key = _cell_key(geometry, position)
            _cell_halo_set_bit!(origins, key)
        end
    end
    nothing
end

"""
    _cell_halo_origins(sim, registration, cells, call, with_edge)

Collect the cells occupied by agents eligible to issue neighborhood
queries during the current transition.

Restrict collection to registered query types included in `call`.
Without edge selection, scan the live agents of each selected type.
With edge selection, consider only matching agents from the edge read
view.

Return a sparse bitvector of occupied origin cells without expanding
the geometric stencil.
"""
function _cell_halo_origins(
    sim, registration::CellHaloBitVectorRegistration,
    cells::CellListStaticData{N}, call, with_edge,
) where {N}
    definition = registration.definition
    geometry = cells.geometry
    position_func = definition.position_func
    V = SVector{N,registration.coordinate_type}
    query_types = filter(T -> T in call, definition.query_types)
    origins = CellHaloMask()

    if with_edge === nothing
        for T in query_types
            read = simfield(sim, T).read
            immortal = Val(has_hint(sim, T, :Immortal, :Agent))
            _cell_halo_scan_origin_bits!(
                origins, read, position_func, geometry, V, immortal,
            )
        end
    elseif !isempty(query_types)
        query_type_ids = Set(type_nr(sim, T) for T in query_types)
        for (id, _) in edgeread(sim, with_edge)
            if type_nr(id) in query_type_ids
                state = agentstate_flexible(sim, id)
                position = V(position_func(state))
                key = _cell_key(geometry, position)
                _cell_halo_set_bit!(origins, key)
            end
        end
    end
    origins
end

"""
    _cell_halo_coordinates(key, counts)

Recover the zero-based cell coordinates from a linear cell key, with the
first axis varying fastest.

Invert the linearization used by the cell geometry through successive
quotient and remainder operations. For an N-dimensional space, only
N - 1 divisions are required because the final quotient already gives
the coordinate on the last axis.
"""
@inline function _cell_halo_coordinates(
    key::UInt64, counts::NTuple{N,Int64},
) where {N}
    coordinates = MVector{N,Int64}(undef)

    for axis in 1:(N - 1)
        key, index = divrem(key, UInt64(counts[axis]))
        coordinates[axis] = Int64(index)
    end
    coordinates[N] = Int64(key)

    Tuple(coordinates)
end

"""
    _cell_halo_expand_interior!(demand, data, block, position)

Accumulate the precomputed bit stencil of an interior origin cell into
the sparse demand bitvector.

Select the stencil by the zero-based bit position within the origin
block. Apply each relative block offset and merge its mask into the
corresponding demand block using bitwise OR.

The caller must ensure that the entire geometric stencil lies within
the cell geometry. No coordinate calculations, periodic wrapping or
boundary checks are performed here.
"""
@inline function _cell_halo_expand_interior!(
    demand::CellHaloMask, data::CellHaloBitVectorStaticData,
    block::UInt64, position::Int,
)
    for (offset, mask) in data.masks[position + 1]
        target = UInt64(Int64(block) + offset)
        demand[target] = get(demand, target, UInt64(0)) | mask
    end
    nothing
end

"""
    _cell_halo_expand_demand(origins, data, periodic)

Compute the union of all cells required by the occupied origin cells.

Visit each set origin bit exactly once and recover its cell coordinates.
Use the maximum stencil reach along each axis to distinguish interior
cells from boundary cells.

For interior cells, apply the precomputed block masks. For boundary
cells, evaluate the original geometric stencil to preserve periodic
wrapping and rejection of out-of-bounds cells.

Keep origins and demand separate so that newly requested cells neither
trigger further expansion nor suppress the expansion of another origin.

Return the resulting sparse demand bitvector.
"""
function _cell_halo_expand_demand(
    origins::CellHaloMask, data::CellHaloBitVectorStaticData,
    periodic,
)
    cells = data.cells
    counts = cells.geometry.cell_counts
    reach = cells.run_reach
    demand = CellHaloMask()

    for (block, bits) in origins
        base = block << 6

        while !iszero(bits)
            position = trailing_zeros(bits)
            key = base | UInt64(position)
            origin = _cell_halo_coordinates(key, counts)

            interior = all(zip(origin, counts, reach)) do x
                index, count, r = x
                r <= index < count - r
            end

            if interior
                _cell_halo_expand_interior!(
                    demand, data, block, position,
                )
            else
                for offset in cells.stencil
                    neighbor = _stencil_key(
                        counts, periodic, origin, offset,
                    )
                    if neighbor !== nothing
                        _cell_halo_set_bit!(demand, neighbor)
                    end
                end
            end

            # Clear the least significant set bit.
            bits &= bits - UInt64(1)
        end
    end
    demand
end

"""
    _cell_halo_collect_inputs(sim, runtime, call, with_edge)

Collect the local inputs for the sparse demand exchange and subsequent
provider-side matching.

Return a named tuple containing:

- `demand`: sparse bitvector of all cells required by local queries.
- `supply`: local neighbor records grouped logically by occupied cell,
  retaining their original collection order.
- `supply_mask`: sparse bitvector of cells containing supply records.

Collect supply independently of local demand because a rank may provide
records to other ranks without issuing any queries itself.

Reuse the origin dictionary for the supply mask after demand expansion.
Build the supply mask from the occupied cell keys without rescanning
agents or reevaluating user-defined filters and projections.
"""
function _cell_halo_collect_inputs(
    sim, runtime::CellHaloBitVectorRuntime, call, with_edge,
)
    (; registration, static_data) = runtime
    cells = static_data.cells
    periodic = registration.definition.space.periodic
    _cell_list_check_read_access(sim, registration)

    origins = _cell_halo_origins(
        sim, registration, cells, call, with_edge,
    )
    demand = _inst_phase(sim, :cell_halo_expand) do
        _cell_halo_expand_demand(origins, static_data, periodic)
    end

    # Reuse the origin dictionary for the local supply mask.
    supply_mask = empty!(origins)

    R = _node_cell_record_type(registration)
    supply = _cell_list_collect(sim, registration, cells.geometry, R)

    for key in supply.keys
        _cell_halo_set_bit!(supply_mask, key)
    end

    (; demand, supply, supply_mask)
end

### Demand exchange

"""
    _cell_halo_gather_demand(demand, comm; sim=nothing)

Collect the sparse demand bitvectors of all ranks in communicator order.

Exchange the number of nonempty blocks first. Each block consists of a
`UInt64` block number and a `UInt64` cell mask. The receive displacements
and counts identify the requesting ranks without storing rank identifiers
in the individual blocks.

Copy the local dictionary entries directly into their final positions
in the receive buffer and perform an in-place variable-size allgather.

Check buffer sizes and MPI count limits before allocating the receive
buffer. All ranks participate, including ranks with empty demand.

Return a named tuple containing the gathered `items`, per-rank `counts`
and zero-based element displacements `displs`.
"""
function _cell_halo_gather_demand(
    demand::CellHaloMask, comm; sim=nothing,
)
    T = eltype(demand)
    n = length(demand)
    nranks = MPI.Comm_size(comm)

    counts = _inst_phase(
        sim, :join_sizes, T; kind=:allgather,
        si=1, ri=nranks,
        sb=sizeof(Int), rb=nranks * sizeof(Int),
    ) do
        MPI.Allgather(n, comm)
    end

    displs, total = _node_cell_recv_layout(counts, sizeof(T))

    if !(_fits_mpi_cint(counts) && _fits_mpi_cint(displs))
        throw(OverflowError(
            "Demand counts or displacements exceed MPI Cint limits.",
        ))
    end

    items = Vector{T}(undef, total)
    peer = MPI.Comm_rank(comm) + 1
    copyto!(items, Int(displs[peer]) + 1, demand)

    _inst_phase(
        sim, :join_values, T; kind=:allgatherv,
        si=n, ri=total,
        sb=n * sizeof(T), rb=total * sizeof(T),
    ) do
        MPI.Allgatherv!(MPI.VBuffer(items, counts, displs), comm)
    end

    (; items, counts, displs)
end

### Record routing

"""
    CellHaloDirectRoutes

Destination information for direct record packing.

Store the requesting peers of each occupied local cell in a contiguous
section of a single bitvector. Each section contains exactly one bit
per rank, without padding or sentinel bits.

The number of requesting peers per cell bounds the search for set bits
during packing and allows cells without destinations to be skipped.
"""
struct CellHaloDirectRoutes
    # Number of outgoing records per peer.
    counts::Vector{MPI.API.MPI_Count}
    # Destination bits in consecutive sections of one per local cell.
    dest::BitVector
    # Number of requesting remote peers per local cell.
    npeers::Vector{UInt32}
end

"""
    CellHaloPrimaryRoutes

Destination information for block-based record packing.

The first requesting remote peer receives the primary block of a cell.
Additional requesting peers receive copies of that block.

Store only the local cell slots of additional requests in peer order.
Cumulative end positions identify the section belonging to each peer
without storing a peer identifier for every additional request.
"""
struct CellHaloPrimaryRoutes
    # Number of outgoing records per peer.
    counts::Vector{MPI.API.MPI_Count}
    # First requesting peer per local cell, or zero if not requested.
    firstpeer::Vector{Int}
    # Local cell slots requested by additional peers, in peer order.
    secondary::Vector{Int}
    # Cumulative number of secondary requests through each peer.
    stops::Vector{Int}
end

"""
    _cell_halo_match_demand(incoming, supply, supply_mask, rank, packing)

Allocate the routing representation for the selected packing strategy
and match the gathered demand against the local supply.

Each occupied local cell has a slot in `supply.keys`. Both strategies
use these slots to associate collected records with their destinations.

Direct packing requires one destination bit per slot and rank and a
destination count per slot. Primary/secondary packing stores the first
requesting peer and a sparse list of additional requests.

Return the populated routing representation, including the number of
outgoing records per peer.
"""
function _cell_halo_match_demand(
    incoming, supply::NodeCellLocal, supply_mask::CellHaloMask,
    rank, packing::Symbol,
)
    nranks = length(incoming.counts)
    nslots = length(supply.keys)
    counts = zeros(MPI.API.MPI_Count, nranks)

    routes = if packing === :direct
        nbits = Base.Checked.checked_mul(nranks, nslots)

        CellHaloDirectRoutes(
            counts, falses(nbits), zeros(UInt32, nslots),
        )
    elseif packing === :primary_secondary
        CellHaloPrimaryRoutes(
            counts, zeros(Int, nslots), Int[], zeros(Int, nranks),
        )
    else
        throw(ArgumentError("Unsupported packing strategy: $packing"))
    end

    _cell_halo_match!(routes, incoming, supply, supply_mask, rank)
end

"""
    _cell_halo_match!(routes, incoming, supply, supply_mask, rank)

Match remote demand against locally occupied cells in a single pass.

Intersect each received demand block with the corresponding local supply
mask. Visit only cells present in both masks and resolve their local
slots through the supply dictionary.

Each requesting peer contributes at most once per slot because its
demand contains each block only once. Exclude the local rank.

For direct packing, set the destination bit and increment the number
of requesting peers. For primary/secondary packing, remember the first
requesting peer and append subsequent requests to the secondary list.

Record secondary section boundaries for every peer, including the local
rank and peers without matching cells.

MPI ranks are zero-based. Peer indices are one-based.
"""
function _cell_halo_match!(routes, incoming, supply, supply_mask, rank)
    Count = MPI.API.MPI_Count
    nranks = length(routes.counts)

    for peer in eachindex(routes.counts)
        if peer != rank + 1 && !isempty(supply.keys)
            for i in _cell_halo_peer_range(incoming, peer)
                block, requested = incoming.items[i]
                bits = requested & get(supply_mask, block, UInt64(0))

                while !iszero(bits)
                    key = (block << 6) | UInt64(trailing_zeros(bits))
                    slot = supply.buckets[key]

                    routes.counts[peer] = Base.Checked.checked_add(
                        routes.counts[peer], Count(supply.counts[slot]),
                    )

                    if routes isa CellHaloDirectRoutes
                        routes.dest[(slot - 1) * nranks + peer] = true
                        routes.npeers[slot] += UInt32(1)
                    elseif iszero(routes.firstpeer[slot])
                        routes.firstpeer[slot] = peer
                    else
                        push!(routes.secondary, slot)
                    end

                    # Clear the least significant set bit.
                    bits &= bits - UInt64(1)
                end
            end
        end

        if routes isa CellHaloPrimaryRoutes
            routes.stops[peer] = length(routes.secondary)
        end
    end

    routes
end

"""
    _cell_halo_bv_routes(sim, runtime, call, with_edge)

Collect local demand and supply, exchange the sparse demand blocks,
and determine the destinations of locally available records.

All ranks participate in the demand exchange, including ranks without
local queries or neighbor records.

Return only the local supply and its routing representation. Neither
the local masks nor the gathered demand buffer is needed during the
subsequent record exchange.
"""
function _cell_halo_bv_routes(
    sim, runtime::CellHaloBitVectorRuntime, call, with_edge,
)
    (; demand, supply, supply_mask) = _cell_halo_collect_inputs(
        sim, runtime, call, with_edge,
    )

    incoming = _cell_halo_gather_demand(demand, mpi.comm; sim)
    packing = runtime.registration.backend.packing

    routes = _inst_phase(sim, :cell_halo_match) do
        _cell_halo_match_demand(
            incoming, supply, supply_mask, mpi.rank, packing,
        )
    end

    (; supply, routes)
end

### Record packing

"""
    _cell_halo_pack!(send, cursor, supply, routes::CellHaloDirectRoutes)

Pack records directly into the send ranges of all requesting peers.

Visit records in collection order. For each record, search the bitvector
section of its cell for exactly the recorded number of destinations.

The destination count avoids searching beyond the cell's section and
allows records of unrequested cells to be skipped immediately.

Advance each peer's zero-based write cursor by the number of records
written to its send range.
"""
function _cell_halo_pack!(
    send, cursor, supply, routes::CellHaloDirectRoutes,
)
    nranks = length(cursor)

    @inbounds for i in eachindex(supply.records)
        slot = supply.slots[i]
        n = Int(routes.npeers[slot])

        if iszero(n)
            continue
        end

        offset = (slot - 1) * nranks
        pos = offset

        for _ in 1:n
            pos = findnext(routes.dest, pos + 1)::Int
            peer = pos - offset

            cursor[peer] += 1
            send[cursor[peer]] = supply.records[i]
        end
    end
    nothing
end

"""
    _cell_halo_pack!(send, cursor, supply, routes::CellHaloPrimaryRoutes)

Pack each exported cell once into its primary destination's send range,
then copy its complete record block to additional destinations.

Reserve contiguous primary blocks at the beginning of each peer's send
range. Fill these blocks in collection order, preserving record order
within each cell.

The completed slot cursors identify the ends of the primary blocks.
Subtracting the corresponding cell populations recovers their starts.

Use the cached secondary requests to copy complete blocks into the
remaining portions of the send ranges. Primary and secondary ranges
are disjoint, so no additional record buffer is required.

Advance each peer's zero-based write cursor to the end of its send range.
"""
function _cell_halo_pack!(
    send, cursor, supply, routes::CellHaloPrimaryRoutes,
)
    (; firstpeer, secondary, stops) = routes
    ends = similar(supply.counts)

    # Reserve one contiguous primary block per exported cell.
    @inbounds for slot in eachindex(ends)
        peer = firstpeer[slot]

        if !iszero(peer)
            ends[slot] = cursor[peer]
            cursor[peer] += supply.counts[slot]
        end
    end

    # Fill primary blocks in collection order.
    @inbounds for i in eachindex(supply.records)
        slot = supply.slots[i]

        if !iszero(firstpeer[slot])
            ends[slot] += 1
            send[ends[slot]] = supply.records[i]
        end
    end

    # Copy primary blocks to their secondary destinations.
    previous = 0

    @inbounds for peer in eachindex(stops)
        pos = cursor[peer]

        for k in (previous + 1):stops[peer]
            slot = secondary[k]
            n = supply.counts[slot]

            copyto!(send, pos + 1, send, ends[slot] - n + 1, n)
            pos += n
        end

        cursor[peer] = pos
        previous = stops[peer]
    end
    nothing
end

"""
    _cell_halo_exchange_records(supply, routes, comm; sim=nothing)

Exchange the requested neighbor records using a single flat send
buffer and a variable-size all-to-all communication.

Select the packing algorithm through the routing representation.
Verify that each peer's final write cursor agrees with its previously
computed record count.

Return the received records in sender rank order.
"""
function _cell_halo_exchange_records(
    supply::NodeCellLocal{R}, routes, comm; sim=nothing,
) where {R}
    incoming = _cell_halo_exchange(
        R, routes.counts, comm; sim,
    ) do send, displs
        _inst_phase(sim, :cell_halo_pack, R) do
            cursor = Int.(displs)

            _cell_halo_pack!(send, cursor, supply, routes)

            for peer in eachindex(cursor)
                @assert cursor[peer] ==
                    displs[peer] + routes.counts[peer]
            end
        end
    end

    incoming.items
end

### Preparation and queries

"""
    geom_prepare!(
        sim, runtime::CellHaloBitVectorRuntime, call, with_edge,
    )

Build the rank-local snapshot for geometric neighborhood queries.

On multiple ranks, exchange sparse demand bitvectors, match them
against locally available cells and exchange the requested records.
Build the configured index from local and received records, preserving
local records first and remote sender order within each cell.

All ranks must prepare neighborhoods in the same order. Ranks without
queries or records participate in every collective.

On a single rank, collect the local supply directly without constructing
demand masks or routing information.
"""
function geom_prepare!(
    sim, runtime::CellHaloBitVectorRuntime, call, with_edge,
)
    registration = runtime.registration
    cells = runtime.static_data.cells

    try
        if mpi.active
            (; supply, routes) = _cell_halo_bv_routes(
                sim, runtime, call, with_edge,
            )

            received = _inst_phase(sim, :cell_halo_records) do
                _cell_halo_exchange_records(
                    supply, routes, mpi.comm; sim,
                )
            end

            _cell_halo_build_direct!(
                supply, received, cells.geometry, cells,
            )
        else
            _cell_list_check_read_access(sim, registration)

            R = _node_cell_record_type(registration)
            input = _cell_list_collect(
                sim, registration, cells.geometry, R,
            )

            _cell_halo_build!(input, cells)
        end
    catch err
        if mpi.active
            details = (err, catch_backtrace())
            @error(
                "CellHaloBitVector preparation failed",
                name=registration.name,
                rank=mpi.rank,
                exception=details,
            )
            MPI.Abort(mpi.comm, 1)
        end
        rethrow()
    end
end

"""
    geom_release!(sim, runtime::CellHaloBitVectorRuntime)

Finish using the rank-local snapshot.

The snapshot owns only Julia-managed storage. The caller clears the
prepared field after releasing the neighborhood.
"""
function geom_release!(sim, runtime::CellHaloBitVectorRuntime)
    nothing
end

"""
    geom_results(runtime::CellHaloBitVectorRuntime, id, position, mode)

Construct a typed iterator over exact geometric neighborhood matches
in the prepared rank-local snapshot.

Use the stored cell geometry and geometric stencil for the query.
The demand bit stencils are needed only during preparation.

Neither constructing nor consuming the iterator requires communication.
"""
@inline function geom_results(
    runtime::CellHaloBitVectorRuntime, id, position, mode,
)
    prepared = runtime.prepared::CellListPrepared
    definition = runtime.registration.definition

    _node_cell_query(
        prepared, runtime.static_data.cells,
        definition.space, definition.radius,
        id, position, mode,
    )
end
