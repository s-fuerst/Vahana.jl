using Test
using Vahana
using MPI
using StaticArrays

include("../node_cell_fixtures.jl")

enable_asserts(true)
suppress_warnings(true)

# The prepared windows stay locked for the whole process: geom_release!
# does not exist yet, and MPI_Win_free (the GC finalizer) is collective,
# so letting the GC free windows at different times per rank would hang.
const keepalive = Any[]

@testset "NodeSharedCellList shared buffer" begin
    V2 = SVector{2,Float64}

    buf = Vahana._allocate_shared_buffer(Int, 16, mpi.shmcomm)
    push!(keepalive, buf)
    # Every rank views rank 0's full segment, even with zero local storage.
    @test buf.values isa Vector{Int}
    @test length(buf.values) == 16

    empty = Vahana._allocate_shared_buffer(UInt64, 0, mpi.shmcomm)
    push!(keepalive, empty)
    @test isempty(empty.values)

    # Cross-rank visibility through the accepted publish protocol.
    buf.values[mpi.shmrank + 1] = 100 * (mpi.shmrank + 1)
    MPI.Win_sync(buf.window)
    MPI.Barrier(mpi.shmcomm)
    MPI.Win_sync(buf.window)
    @test buf.values[mpi.shmrank + 1] == 100 * (mpi.shmrank + 1)
    @test buf.values[mpi.shmsize] == 100 * mpi.shmsize

    R = Vahana.NodeCellRecord{V2,Float64}
    rbuf = Vahana._allocate_shared_buffer(R, 4, mpi.shmcomm)
    push!(keepalive, rbuf)
    @test eltype(rbuf.values) == R
    rbuf.values[1] = R(SVector(1.5, 2.5), UInt64(7), 3.5)
    MPI.Win_sync(rbuf.window)
    MPI.Barrier(mpi.shmcomm)
    MPI.Win_sync(rbuf.window)
    @test rbuf.values[1] == R(SVector(1.5, 2.5), UInt64(7), 3.5)
end

@testset "NodeSharedCellList prepared index" begin
    V2 = SVector{2,Float64}

    # Per-rank fixtures, in the style of the exchange tests: every rank
    # can recompute every other rank's contribution.
    function base_cells(rank, nranks, rec, ::Type{R}) where {R}
        a = Dict{UInt64,Vector{R}}()
        b = Dict{UInt64,Vector{R}}()
        empty_rank = nranks >= 2 ? nranks ÷ 2 : 0
        if rank != empty_rank
            a[UInt64(rank)] = [rec(rank, 1), rec(rank, 2), rec(rank, 3)]
            a[UInt64(rank + 4)] = [rec(rank, 4)]
            b[UInt64(rank)] = [rec(rank, 5)]   # repeated key from a second type
        end
        (a, b)
    end

    # Only three cells exist, so the last owners are empty.
    function small_cells(rank, nranks, rec, ::Type{R}) where {R}
        a = if rank <= 3
            Dict{UInt64,Vector{R}}(UInt64(rank - 1) => [rec(rank, 1)])
        else
            Dict{UInt64,Vector{R}}()
        end
        (a, Dict{UInt64,Vector{R}}())
    end

    # Two senders contribute to the same cell, key 5.
    function shared_cells(rank, nranks, rec, ::Type{R}) where {R}
        a = Dict{UInt64,Vector{R}}()
        if rank == 1
            a[UInt64(5)] = [rec(rank, 1), rec(rank, 2)]
            a[UInt64(1)] = [rec(rank, 3)]
        elseif rank == 2
            a[UInt64(5)] = [rec(rank, 4)]
        end
        (a, Dict{UInt64,Vector{R}}())
    end

    function empty_cells(rank, nranks, rec, ::Type{R}) where {R}
        (Dict{UInt64,Vector{R}}(), Dict{UInt64,Vector{R}}())
    end

    function prefix_cells(rank, nranks, rec, ::Type{R}) where {R}
        a = Dict{UInt64,Vector{R}}()
        b = Dict{UInt64,Vector{R}}()
        if rank == 1
            for i in 1:2048
                a[UInt64(3 * (i - 1))] = [rec(rank, i)]
            end
        end
        if rank == nranks
            b[UInt64(0)] = [rec(rank, 10_000)]
            b[UInt64(65_540)] = [rec(rank, 10_001)]
        end
        (a, b)
    end

    # Ground truth straight from the fixtures, independent of the
    # functions under test: per owner, each key's records in receive
    # order (sender rank, then contributing type). Both layouts share
    # this record sequence, because the sparse key order (sorted per
    # owner, owners in order) is the global cell order the dense
    # layout walks.
    function expected_index(cellfn, cell_max, rec, ::Type{R}, layout) where {R}
        nowners = mpi.shmsize
        cuts = Vahana._node_cell_cuts(cell_max, nowners)

        owner_cells = [Dict{UInt64,Vector{R}}() for _ in 1:nowners]
        for s in 1:mpi.size
            for cells in cellfn(s, mpi.size, rec, R)
                for (key, rs) in cells
                    owner = Vahana._node_cell_owner(cuts, key) + 1
                    append!(get!(Vector{R}, owner_cells[owner], key), rs)
                end
            end
        end

        owner_keys = [sort(collect(keys(owner_cells[o]))) for o in 1:nowners]
        global_keys = vcat(owner_keys...)
        nkeys = length(global_keys)
        nrecords = sum(
            (length(rs) for cells in owner_cells for rs in values(cells));
            init=0,
        )

        records = Vector{R}(undef, nrecords)
        key_offsets = Vector{Int}(undef, nkeys)
        i = 1
        for (slot, key) in enumerate(global_keys)
            owner = Vahana._node_cell_owner(cuts, key) + 1
            rs = owner_cells[owner][key]
            key_offsets[slot] = i
            copyto!(records, i, rs, 1, length(rs))
            i += length(rs)
        end

        if layout === :dense
            ncells = Int(cell_max) + 1
            offsets = Vector{Int}(undef, ncells + 1)
            i = 1
            for cell in 0:ncells - 1
                offsets[cell + 1] = i
                owner = Vahana._node_cell_owner(cuts, UInt64(cell)) + 1
                rs = get(owner_cells[owner], UInt64(cell), nothing)
                i += rs === nothing ? 0 : length(rs)
            end
            offsets[end] = i
        else
            offsets = Vector{Int}(undef, nkeys + 1)
            if nkeys > 0
                offsets[1:nkeys] = key_offsets
            end
            offsets[end] = nrecords + 1
        end
        (records, offsets, layout === :dense ? nothing : global_keys)
    end

    # Build the prepared index and compare the complete published arrays
    # against the ground truth. Every rank compares everything, which
    # also covers reading other owners' shared ranges.
    function verify_build(cellfn, cell_max, rec, ::Type{R}, layout) where {R}
        cuts = Vahana._node_cell_cuts(cell_max, mpi.shmsize)
        # _node_cell_build_prepared consumes only the cuts field.
        static_data = Vahana.NodeCellStaticData(
            GridSpace(((0, Int(cell_max)), (0, Int(cell_max)))),
            layout, cuts, NTuple{2,Int64}[],
        )
        (a, b) = cellfn(mpi.rank + 1, mpi.size, rec, R)
        packed = node_cell_fixture_pack(cuts, [a, b])
        (records, offsets, cell_keys) =
            expected_index(cellfn, cell_max, rec, R, layout)

        prepared = Vahana._node_cell_build_prepared(packed, static_data, layout)
        push!(keepalive, prepared)

        if layout === :dense
            @test prepared isa Vahana.NodeCellDensePrepared
            @test prepared.records.values == records
            @test prepared.offsets.values == offsets
        else
            @test prepared isa Vahana.NodeCellSparsePrepared
            @test prepared.records.values == records
            @test prepared.keys.values == cell_keys
            @test prepared.offsets.values[1:length(offsets)] == offsets
            shift = prepared.prefix_shift
            @test (shift >= 0) == (length(cell_keys) >= 1024)
            if shift >= 0
                last_bucket = Int(cell_max >> shift)
                starts = [
                    searchsortedfirst(cell_keys, UInt64(bucket) << shift)
                    for bucket in 0:last_bucket
                ]
                push!(starts, length(cell_keys) + 1)
                tail = (length(offsets) + 1):length(prepared.offsets.values)
                @test prepared.offsets.values[tail] == starts
            else
                @test length(prepared.offsets.values) == length(offsets)
            end
            for key in (UInt64(0), UInt64(1), cell_max >> 1, cell_max)
                slot = searchsortedfirst(cell_keys, key)
                hit = slot <= length(cell_keys) && cell_keys[slot] == key
                expected = if hit
                    offsets[slot]:(offsets[slot + 1] - 1)
                else
                    1:0
                end
                @test Vahana._node_cell_record_range(prepared, key) == expected
            end
        end
        @test prepared.offsets.values[length(offsets)] == length(records) + 1
    end

    scenarios = (
        (base_cells, UInt64(9)),
        (shared_cells, UInt64(9)),
        (small_cells, UInt64(2)),
        (empty_cells, UInt64(9)),
        (prefix_cells, UInt64(65_540)),
    )

    @testset "with projection" begin
        R = Vahana.NodeCellRecord{V2,Float64}
        rec(rank, id) = R(
            SVector(Float64(rank), Float64(id)), UInt64(1000 * rank + id),
            Float64(id),
        )
        for (cellfn, cell_max) in scenarios
            for layout in (:dense, :sparse)
                verify_build(cellfn, cell_max, rec, R, layout)
            end
        end
    end

    @testset "zero-byte projection" begin
        R0 = Vahana.NodeCellRecord0{V2}
        rec(rank, id) = R0(SVector(Float64(rank), Float64(id)),
                           UInt64(1000 * rank + id))
        for (cellfn, cell_max) in scenarios
            for layout in (:dense, :sparse)
                verify_build(cellfn, cell_max, rec, R0, layout)
            end
        end
    end
end
