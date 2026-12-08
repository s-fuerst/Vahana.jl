using Test
using Vahana
using MPI
using StaticArrays

include("../node_cell_fixtures.jl")

enable_asserts(true)
suppress_warnings(true)

@testset "NodeSharedCellList cell exchange" begin
    V2 = SVector{2,Float64}

    # Deterministic per-rank fixture: each rank fills cells of its own.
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

    # Only three cells exist, so every owner range beyond them is empty.
    function small_cells(rank, nranks, rec, ::Type{R}) where {R}
        a = if rank <= 3
            Dict{UInt64,Vector{R}}(UInt64(rank - 1) => [rec(rank, 1)])
        else
            Dict{UInt64,Vector{R}}()
        end
        (a, Dict{UInt64,Vector{R}}())
    end

    function verify(cellfn, cell_max, rec, ::Type{R}) where {R}
        cuts = Vahana._node_cell_cuts(cell_max, mpi.shmsize)
        (a, b) = cellfn(mpi.rank + 1, mpi.size, rec, R)
        packed = node_cell_fixture_pack(cuts, [a, b])
        result = Vahana._node_cell_exchange(packed, mpi.comm, mpi.shmsize)

        # Every rank can recompute every sender's bundle for my owner.
        myowner = mpi.shmrank + 1
        hoff = 1
        roff = 1
        for s in 1:mpi.size
            (sa, sb) = cellfn(s, mpi.size, rec, R)
            sp = node_cell_fixture_pack(cuts, [sa, sb])
            nh = sp.header_starts[myowner + 1] - sp.header_starts[myowner]
            nr = sp.record_starts[myowner + 1] - sp.record_starts[myowner]
            @test result.headers[hoff:hoff + nh - 1] ==
                sp.headers[sp.header_starts[myowner]:sp.header_starts[myowner + 1] - 1]
            @test result.records[roff:roff + nr - 1] ==
                sp.records[sp.record_starts[myowner]:sp.record_starts[myowner + 1] - 1]
            hoff += nh
            roff += nr
        end
        @test length(result.headers) == hoff - 1
        @test length(result.records) == roff - 1
    end

    @testset "with projection" begin
        R = Vahana.NodeCellRecord{V2,Float64}
        rec(rank, id) = R(SVector(Float64(rank), Float64(id)),
                          UInt64(1000 * rank + id), Float64(id))
        verify(base_cells, UInt64(9), rec, R)
    end

    @testset "zero-byte projection" begin
        R0 = Vahana.NodeCellRecord0{V2}
        rec(rank, id) = R0(SVector(Float64(rank), Float64(id)),
                           UInt64(1000 * rank + id))
        verify(base_cells, UInt64(9), rec, R0)
    end

    if mpi.size >= 2
        @testset "same cell from different senders" begin
            R = Vahana.NodeCellRecord{V2,Float64}
            a = R(V2(0.1, 0.2), UInt64(11), 1.5)
            b = R(V2(0.3, 0.4), UInt64(12), 2.5)
            c = R(V2(0.5, 0.6), UInt64(21), 3.5)

            cells = Dict{UInt64,Vector{R}}()
            if mpi.rank == 0
                cells[UInt64(0)] = [a, b]
            elseif mpi.rank == 1
                cells[UInt64(0)] = [c]
            end

            cuts = Vahana._node_cell_cuts(UInt64(0), mpi.shmsize)
            packed = node_cell_fixture_pack(cuts, [cells])
            result = Vahana._node_cell_exchange(packed, mpi.comm, mpi.shmsize)

            if mpi.shmrank == 0
                @test result.headers == NTuple{2,UInt64}[(0, 2), (0, 1)]
                @test result.records == [a, b, c]
            else
                @test isempty(result.headers)
                @test isempty(result.records)
            end
        end
    end

    @testset "more ranks than cells, empty owner ranges" begin
        R = Vahana.NodeCellRecord{V2,Float64}
        rec(rank, id) = R(SVector(Float64(rank), Float64(id)),
                          UInt64(1000 * rank + id), Float64(id))
        verify(small_cells, UInt64(2), rec, R)
    end
end
