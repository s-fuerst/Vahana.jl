using MPI

export mpi

mutable struct VMPI
    comm
    rank::Int64
    size::Int64
    isroot::Bool
    active::Bool
    # shm stands for shared memory
    shmcomm
    shmrank::Int64
    shmsize::Int64
    # node
    node::Int64
end

const mpi = VMPI(nothing, 0, 0, false, false, nothing, 0, 0, 0)

function mpiinit()
    version = MPI.Get_version()
    if version < v"4.0"
        error("Vahana requires MPI 4.0 or newer; the loaded MPI library reports MPI $version.")
    end

    MPI.Init(; threadlevel = :single)

    mpi.comm = MPI.COMM_WORLD
    mpi.rank = MPI.Comm_rank(mpi.comm)
    mpi.size = MPI.Comm_size(mpi.comm)

    mpi.isroot = mpi.rank == 0
    mpi.active = mpi.size > 1

    mpi.shmcomm = MPI.Comm_split_type(mpi.comm, MPI.COMM_TYPE_SHARED, 0)
    mpi.shmrank = MPI.Comm_rank(mpi.shmcomm)
    mpi.shmsize = MPI.Comm_size(mpi.shmcomm)

    # Vahana requires every node to hold the same number of ranks. Check
    # once here; later code relies on mpi.shmsize for all nodes.
    shmsizes = MPI.Allgather(mpi.shmsize, mpi.comm)
    if any(shmsizes .!= mpi.shmsize)
        error("Vahana requires equal numbers of ranks per node; found $shmsizes.")
    end

    (mpi.node, rank) = fldmod(mpi.rank, mpi.shmsize)
    # check that the ranks are really distributed as expected 
    @assert mpi.shmrank == rank
end

