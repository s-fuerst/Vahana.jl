abstract type CellListBackend <: GeometricBackend end

# Small addressable grids always use dense storage in :auto mode.
const _DENSE_ALWAYS_CELLS = 1_000_000

const CellListRegistration =
    GeometricRegistration{<:GeometricNeighborhood,<:CellListBackend}

const CellListRuntime = NeighborhoodRuntime{<:CellListRegistration}

### Backend validation

const _AUTO_DENSE_RAM_DIVISOR = 100

function _dense_index_bytes(max_cell_id::UInt64, copies::Int)
    # One Int per cell plus the final sentinel, for each copy.
    (Int128(max_cell_id) + 2) * sizeof(Int) * copies
end

function _dense_index_fits_budget(
    max_cell_id::UInt64, copies::Int, total_bytes::Integer=Sys.total_memory(),
)
    total_bytes > 0 &&
        _dense_index_bytes(max_cell_id, copies) <=
            total_bytes ÷ _AUTO_DENSE_RAM_DIVISOR
end

"""
    _check_dense_index_memory(
        name, max_cell_id, [total_bytes], [free_bytes];
        copies=1, warn_node_budget=false,
    )

Check the combined memory required by the dense offset arrays. Reject an
allocation larger than reported total RAM. Warn at one percent of free
RAM and, if requested, above the automatic layout budget. Call only
after checking that one dense index is addressable.
"""
function _check_dense_index_memory(
    name::Symbol,
    max_cell_id::UInt64,
    total_bytes::Integer=Sys.total_memory(),
    free_bytes::Integer=Sys.free_memory();
    copies::Int=1,
    warn_node_budget::Bool=false,
)
    required_bytes = _dense_index_bytes(max_cell_id, copies)

    # A zero reading means the amount is unknown.
    if 0 < total_bytes < required_bytes
        throw(ArgumentError("""
        Geometric neighborhood '$name' cannot fit in RAM on this node with the
        current settings. It requires at least $required_bytes bytes, but this
        node reports only $total_bytes bytes of total RAM.
        Increase cell_size_factor or set cell_index=:sparse.
        """))
    elseif warn_node_budget && total_bytes > 0 &&
           !_dense_index_fits_budget(max_cell_id, copies, total_bytes)
        @warn """
        Geometric neighborhood '$name': $copies dense offset array(s)
        require $required_bytes bytes, more than 1% of this node's RAM.
        Increase cell_size_factor or use cell_index=:auto or :sparse.
        """
    elseif free_bytes > 0 && required_bytes >= cld(free_bytes, 100)
        @warn """
        Geometric neighborhood '$name' may use a significant amount of memory
        on this node: at least $required_bytes bytes with the current
        settings, with $free_bytes bytes currently free.
        Increase cell_size_factor or use cell_index=:sparse to save memory.
        """
    end
    nothing
end


"""
    _validate_cell_list(registration)

Validate the space, radius, cell size, index layout, and projection type.
"""
function _validate_cell_list(registration::CellListRegistration)
    (; definition, backend, project_type) = registration
    name = nameof(typeof(backend))
    (; space, radius) = definition
    (; cell_size_factor) = backend

    if !(space isa Union{GridSpace,ContinuousSpace})
        throw(ArgumentError(
            "$name requires GridSpace or ContinuousSpace.",
        ))
    end
    if !(isfinite(radius) && radius >= 0)
        throw(ArgumentError(
            "$name requires a finite, nonnegative radius.",
        ))
    end
    if space isa ContinuousSpace && radius == 0
        throw(ArgumentError(
            "$name requires a positive radius in ContinuousSpace.",
        ))
    end
    if !(isfinite(cell_size_factor) && cell_size_factor > 0)
        throw(ArgumentError(
            "$name cell_size_factor must be finite and positive.",
        ))
    end
    if !(backend.cell_index in (:dense, :sparse, :auto))
        throw(ArgumentError(
            "$name cell_index must be :dense, :sparse, or :auto.",
        ))
    end
    if !(isconcretetype(project_type) && isbitstype(project_type))
        throw(ArgumentError(
            "$name requires a concrete isbits projection type.",
        ))
    end

    nothing
end

"""
    _cell_geometry(registration)

Build the cell geometry from the registered space and target cell size.
"""
function _cell_geometry(registration::CellListRegistration)
    (; space, radius) = registration.definition
    base_width = space isa GridSpace && radius == 0 ? 1.0 : radius
    cell_size = base_width * registration.backend.cell_size_factor
    if space isa GridSpace
        GridCellGeometry(space, cell_size)
    else
        geometry = ContinuousCellGeometry(space, cell_size)
        if registration.backend.adjust_cell_size
            _adjust_continuous_cell_geometry(
                geometry, space, cell_size, radius,
            )
        else
            geometry
        end
    end
end

"""
    _node_cell_layout(backend, max_cell_id)

Resolve the layout when the fixed geometry is enough to decide. A remaining
`:auto` leaves the choice to preparation. This function does not inspect
the population or available RAM.
"""
_node_cell_layout(backend::CellListBackend, max_cell_id::UInt64) =
    _node_cell_layout(backend.cell_index, max_cell_id)

function _node_cell_layout(
    requested::Symbol, max_cell_id::UInt64;
    dense_always_cells::Int=_DENSE_ALWAYS_CELLS,
)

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
                "cell_size_factor.",
            ))
        end
        :sparse
    else
        cell_count = Int(max_cell_id) + 1
        if requested === :dense || cell_count <= dense_always_cells
            :dense
        else
            :auto
        end
    end
end

struct CellListStaticData{N,G,C}
    # Fixed cell geometry derived from the registered space and cell size.
    geometry::G
    # Fixed layout, or :auto if preparation must select it.
    layout::Symbol
    # Shared-memory owner boundaries, or nothing for a rank-local index.
    cuts::C
    # Precomputed candidate cell offsets relative to the query cell.
    stencil::Vector{NTuple{N,Int64}}
    # Maximum absolute stencil offset on each axis.
    run_reach::NTuple{N,Int64}
    # Inclusive linear offsets of contiguous first-axis runs.
    runs::Vector{NTuple{2,UInt64}}
end

function CellListStaticData(
    geometry, layout, cuts, stencil::Vector{NTuple{N,Int64}},
) where {N}
    reach = ntuple(Val(N)) do axis
        maximum(offset -> abs(offset[axis]), stencil; init=Int64(0))
    end
    runs = NTuple{2,UInt64}[]
    previous = nothing
    for offset in stencil
        # Encode relative offsets with unsigned modular arithmetic.
        shift = UInt64(0)
        for axis in N:-1:1
            shift = shift * UInt64(geometry.cell_counts[axis]) +
                    reinterpret(UInt64, offset[axis])
        end
        if previous !== nothing &&
           Base.tail(previous) == Base.tail(offset) &&
           offset[1] == previous[1] + 1
            runs[end] = (runs[end][1], shift)
        else
            push!(runs, (shift, shift))
        end
        previous = offset
    end
    CellListStaticData(geometry, layout, cuts, stencil, reach, runs)
end

function _cell_list_static_type(registration, ::Type{C}) where {C}
    space = registration.definition.space
    N = length(space.bounds)
    G = space isa GridSpace ? GridCellGeometry{N} : ContinuousCellGeometry{N}
    CellListStaticData{N,G,C}
end

geom_static_type(registration::CellListRegistration) =
    _cell_list_static_type(registration, Nothing)

function _cell_list_static_data(registration, geometry, cuts)
    (; space, radius) = registration.definition
    layout = _node_cell_layout(registration.backend, geometry.max_cell_id)
    stencil = if geometry isa GridCellGeometry
        _grid_stencil_offsets(geometry, space, radius)
    else
        _continuous_stencil_offsets(geometry, space, radius)
    end
    CellListStaticData(geometry, layout, cuts, stencil)
end

function geom_static_data(registration::CellListRegistration)
    geometry = _cell_geometry(registration)
    _cell_list_static_data(registration, geometry, nothing)
end

"""
Resolve an adaptive layout using the record count supplied by the backend.
Fixed layouts are returned unchanged.
"""
function _node_cell_layout_adaptive(
    static_data::CellListStaticData, record_count::Int,
)
    if static_data.layout === :auto
        cell_count = Int(static_data.geometry.max_cell_id) + 1
        cld(cell_count, 2) <= record_count ? :dense : :sparse
    else
        static_data.layout
    end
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
function _node_cell_record_type(registration::CellListRegistration)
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

struct NodeCellLocal{R}
    # Map from occupied cell keys to dense cell slots.
    buckets::Dict{UInt64,Int}
    # Cell key corresponding to each occupied slot.
    keys::Vector{UInt64}
    # Record counts, reused as write cursors during packing.
    counts::Vector{Int}
    # Cell slot corresponding to each collected record.
    slots::Vector{Int}
    # Records in collection order.
    records::Vector{R}
end

NodeCellLocal(::Type{R}) where {R} =
    NodeCellLocal(Dict{UInt64,Int}(), UInt64[], Int[], Int[], R[])

@inline function _node_cell_push_local!(input::NodeCellLocal, key, record)
    slot = get!(input.buckets, key) do
        push!(input.keys, key)
        push!(input.counts, 0)
        length(input.counts)
    end
    input.counts[slot] += 1
    push!(input.slots, slot)
    push!(input.records, record)
    nothing
end

function _node_cell_collect_local!(
    input::NodeCellLocal{R}, sim, registration, geometry, ::Type{T},
) where {R,T}
    definition = registration.definition
    read = simfield(sim, T).read
    base_id = agent_id(typeid(sim, T), AgentNr(0))
    immortal = has_hint(sim, T, :Immortal, :Agent)

    _node_cell_collect_records!(
        input, definition, geometry, read, base_id, Val(immortal),
    )
end

# Specialize the record loop on the concrete read buffer and mortality policy.
function _node_cell_collect_records!(
    input::NodeCellLocal{R}, definition, geometry,
    read::Read, base_id::AgentID, ::Val{immortal},
) where {R,Read,immortal}
    for i in eachindex(read.state)
        if immortal || !read.died[i]
            state = read.state[i]
            if definition.neighbor_filter === nothing ||
               definition.neighbor_filter(state)
                pos = definition.position_func(state)
                key = _cell_key(geometry, pos)
                record = _node_cell_record(
                    R, pos, base_id + i, definition.project(state),
                )
                _node_cell_push_local!(input, key, record)
            end
        end
    end
    nothing
end

function _cell_list_collect(
    sim, registration, geometry, ::Type{R},
) where {R}
    definition = registration.definition
    input = NodeCellLocal(R)

    if definition.neighbor_filter === nothing
        count = sum(
            T -> _local_live_agent_count(sim, T),
            definition.neighbor_types;
            init=0,
        )
        sizehint!(input.slots, count)
        sizehint!(input.records, count)
    end

    for T in definition.neighbor_types
        _node_cell_collect_local!(
            input, sim, registration, geometry, T,
        )
    end
    input
end

"""
    _cell_list_local_live_count(sim, types)

Count local live agents of the given types before filtering, saturating
at `typemax(Int)`.
"""
function _cell_list_local_live_count(sim, types)
    limit = typemax(Int)
    local_count = 0
    for T in types
        n = _local_live_agent_count(sim, T)
        local_count += min(n, limit - local_count)
    end

    local_count
end

function _cell_list_check_read_access(sim, registration)
    (; definition, name) = registration
    for types in (definition.query_types, definition.neighbor_types)
        for T in types
            if !windows(sim, T).prepared
                throw(ArgumentError(
                    "Neighborhood $name requires read access to $T.",
                ))
            end
        end
    end
    nothing
end

abstract type DenseCellSnapshot{R} end
abstract type SparseCellSnapshot{R} end

function _cell_list_prepared_type(layout, ::Type{D}, ::Type{S}) where {D,S}
    if layout === :dense
        D
    elseif layout === :sparse
        S
    else
        Union{D,S}
    end
end

"""
Choose the key shift and directory length, including the final sentinel.
Keep small snapshots on plain binary search and cap the number of prefixes.
"""
function _node_cell_prefix_plan(max_key::UInt64, nkeys::Int)
    if nkeys < 1024
        (-1, 0)
    else
        max_buckets = min(nkeys ÷ 8, 1 << 16)
        bits = 63 - leading_zeros(UInt64(max_buckets))
        shift = max(0, 64 - leading_zeros(max_key) - bits)
        (shift, Int(max_key >> shift) + 2)
    end
end

"""
Fill entries whose prefix boundaries belong to this owner's cell range.
The insertion slot can be the end of the owner's key range, which is
also the first possible slot in the next owner's range.
"""
function _node_cell_fill_prefix!(
    starts, keys, lo::UInt64, hi::UInt64, slot::Int, stop_slot::Int,
    shift::Int,
)
    first_bucket = lo == 0 ? 0 : Int((lo - UInt64(1)) >> shift) + 1
    stop_bucket = hi == 0 ? 0 : Int((hi - UInt64(1)) >> shift) + 1
    for bucket in first_bucket:(stop_bucket - 1)
        threshold = UInt64(bucket) << shift
        while slot < stop_slot && keys[slot] < threshold
            slot += 1
        end
        starts[bucket + 1] = slot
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

### Queries

@inline _cell_list_values(buffer::Vector) = buffer

"""
    _node_cell_record_range(prepared, key)

Return the one-based record indices for the
zero-based cell key. An unoccupied cell yields an empty range. Dense
storage addresses the offset slot directly; sparse storage searches
the sorted occupied keys.
"""
@inline function _node_cell_record_range(
    prepared::DenseCellSnapshot, key::UInt64,
)
    offsets = _cell_list_values(prepared.offsets)
    slot = Int(key) + 1
    offsets[slot]:(offsets[slot + 1] - 1)
end

@inline function _node_cell_record_range(
    prepared::SparseCellSnapshot, key::UInt64,
)
    keys = _cell_list_values(prepared.keys)
    offsets = _cell_list_values(prepared.offsets)
    sentinel = length(keys) + 1
    start, stop = if prepared.prefix_shift < 0
        (1, sentinel)
    else
        bucket = Int(key >> prepared.prefix_shift) + 1
        (offsets[sentinel + bucket], offsets[sentinel + bucket + 1])
    end
    slot = searchsortedfirst(keys, key, start, stop - 1, Base.Order.Forward)
    if slot < stop && keys[slot] == key
        offsets[slot]:(offsets[slot + 1] - 1)
    else
        1:0
    end
end

@inline function _node_cell_record_range(
    prepared::DenseCellSnapshot, lo::UInt64, hi::UInt64,
)
    offsets = _cell_list_values(prepared.offsets)
    offsets[Int(lo) + 1]:(offsets[Int(hi) + 2] - 1)
end

@inline function _node_cell_record_range(
    prepared::SparseCellSnapshot, lo::UInt64, hi::UInt64,
)
    keys = _cell_list_values(prepared.keys)
    offsets = _cell_list_values(prepared.offsets)
    sentinel = length(keys) + 1
    start, stop = if prepared.prefix_shift < 0
        (1, sentinel)
    else
        bucket = Int(lo >> prepared.prefix_shift) + 1
        (offsets[sentinel + bucket], offsets[sentinel + bucket + 1])
    end
    first = searchsortedfirst(keys, lo, start, stop - 1, Base.Order.Forward)
    next = first
    while next < sentinel && keys[next] <= hi
        next += 1
    end
    offsets[first]:(offsets[next] - 1)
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
        "geom_neighborids.",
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
    # Linear origin key, used only for interior runs.
    origin_key::UInt64
    # Interior runs, or nothing to use individual stencil offsets.
    runs::Union{Nothing,Vector{NTuple{2,UInt64}}}
    # Result mode selected by the public query.
    mode::M
end

Base.IteratorSize(::Type{<:NodeCellQuery}) = Base.SizeUnknown()
Base.eltype(::Type{<:NodeCellQuery{T}}) where {T} = T

@inline function Base.iterate(iter::NodeCellQuery)
    if isempty(_cell_list_values(iter.prepared.records))
        nothing
    else
        iterate(iter, (0, 1, 0))
    end
end

@inline function Base.iterate(iter::NodeCellQuery, state)
    runs = iter.runs
    if runs === nothing
        _node_cell_iterate(iter, state, iter.stencil)
    else
        _node_cell_iterate(iter, state, runs)
    end
end

@inline function _node_cell_iterate(
    iter::NodeCellQuery, state, slots::Vector{S},
) where {S}
    stencil_slot, record_slot, last_record = state
    records = _cell_list_values(iter.prepared.records)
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
        elseif stencil_slot < length(slots)
            stencil_slot += 1
            range = _node_cell_query_range(iter, slots[stencil_slot])
            record_slot = first(range)
            last_record = last(range)
        else
            break
        end
    end
    result
end

@inline function _node_cell_query_range(
    iter::NodeCellQuery, offset::NTuple{N,Int64},
) where {N}
    key = _stencil_key(iter.counts, iter.space.periodic, iter.origin, offset)
    key === nothing ? (1:0) : _node_cell_record_range(iter.prepared, key)
end

@inline function _node_cell_query_range(
    iter::NodeCellQuery, run::NTuple{2,UInt64},
)
    lo, hi = run
    _node_cell_record_range(
        iter.prepared, iter.origin_key + lo, iter.origin_key + hi,
    )
end

const CellListPrepared{R} =
    Union{DenseCellSnapshot{R},SparseCellSnapshot{R}}

"""
    geom_results(runtime, id, position, mode)

Construct a typed iterator over exact matches in the published snapshot.
"""
@inline function geom_results(runtime::CellListRuntime, id, position, mode)
    prepared = runtime.prepared::CellListPrepared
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

@inline function _cell_list_origin(geometry, position::SVector{N}) where {N}
    ntuple(Val(N)) do axis
        _cell_axis_index(geometry, position, axis)
    end
end

@inline function _node_cell_query(
    prepared::CellListPrepared{R}, static_data::CellListStaticData{N},
    space, radius, id, position, mode,
) where {R,N}
    T = _node_cell_result_type(R, mode)
    V = fieldtype(R, :position)

    @mayassert length(position) == N (
        "Query position has the wrong dimension."
    )

    query_position = V(position)
    geometry = static_data.geometry
    origin = _cell_list_origin(geometry, query_position)
    _node_cell_check_distance(space, query_position)

    use_runs = all(zip(origin, geometry.cell_counts, static_data.run_reach)) do x
        i, count, reach = x
        reach <= i < count - reach
    end
    origin_key = if use_runs
        zero_offset = ntuple(_ -> Int64(0), Val(N))
        _stencil_key(
            geometry.cell_counts, space.periodic, origin, zero_offset,
        )::UInt64
    else
        UInt64(0)
    end
    runs = use_runs ? static_data.runs : nothing

    NodeCellQuery{T,typeof(prepared),typeof(space),V,N,typeof(mode)}(
        prepared, space, radius, id, query_position, origin,
        geometry.cell_counts, static_data.stencil, origin_key, runs, mode,
    )
end
