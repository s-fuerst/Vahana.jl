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
    cuts::Vector{UInt128}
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

    ncells = UInt128(max_cell_id) + 1
    width, extra = divrem(ncells, UInt128(nowners))
    cuts = Vector{UInt128}(undef, nowners + 1)
    cuts[1] = 0
    for i in 1:nowners
        cuts[i + 1] = cuts[i] + width + UInt128(i <= extra)
    end
    cuts
end

function _node_cell_owner(cuts::Vector{UInt128}, key::UInt64)
    cell = UInt128(key)
    if cell >= last(cuts)
        throw(ArgumentError("Cell key is outside the ownership ranges."))
    end
    searchsortedlast(cuts, cell) - 1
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
function _node_cell_layout(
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
    N = length(definition.space.bounds)
    V = SVector{N,registration.coordinate_type}
    P = registration.project_type
    R = sizeof(P) == 0 ? NodeCellRecord0{V} : NodeCellRecord{V,P}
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
                    get!(cells, _cell_key(geometry, position), Vector{R}()),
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
                        get!(cells, _cell_key(geometry, position), Vector{R}()),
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
    cuts::Vector{UInt128},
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

function geom_prepared_type(::NodeCellRegistration)
    throw(ArgumentError(
        "NodeSharedCellList cannot be used in create_model until index " *
        "construction is implemented.",
    ))
end
