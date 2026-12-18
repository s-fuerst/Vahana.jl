#!/usr/bin/env bash

echo "Core"
echo "===="
mpiexecjl -n 4 julia --project mpi/test_core.jl 

echo 
echo "Agents"
echo "======"
mpiexecjl -n 4 julia --project mpi/test_remove_agents.jl 

echo 
echo "Edgetypes"
echo "========="
mpiexecjl -n 4 julia --project mpi/test_edgetypes.jl 

echo
echo "EdgesIterator"
echo "============="
mpiexecjl -n 4 julia --project mpi/test_edgesiterator.jl 

echo
echo "Independent"
echo "============="
mpiexecjl -n 4 julia --project mpi/test_independent.jl 

echo
echo "Raster"
echo "======"
mpiexecjl -n 4 julia --project mpi/test_raster.jl 

echo
echo "Geometric Neighborhood"
echo "======================"
mpiexecjl -n 4 julia --project mpi/test_geometric_neighborhood.jl

echo
echo "Cell Halo BitVector"
echo "==================="

for ranks in 1 2 5; do
    mpiexecjl --project=.. -n "$ranks" julia --project=.. \
        mpi/test_cell_halo_bitvector.jl || exit 1
done

echo
echo "Random Neighborhood"
echo "==================="
mpiexecjl -n 3 julia --project mpi/test_random_neighborhood.jl

echo
echo "Spatial Neighbors"
echo "================="
mpiexecjl -n 4 julia --project mpi/test_spatial_neighbors.jl 

echo
echo "Node Cell List"
echo "=============="
mpiexecjl -n 4 julia --project mpi/test_node_cell_list.jl 

echo
echo "Node Cell Prepared"
echo "==================="
mpiexecjl -n 4 julia --project mpi/test_node_cell_prepared.jl 

echo
echo "HDF5 Snapshot"
echo "============="
mpiexecjl -n 4 julia --project hdf5_snapshot.jl 

echo
echo "HDF5 read agents/edges"
echo "======================"
mpiexecjl -n 4 julia --project hdf5_read_into_vector.jl 

echo
echo "HDF5 Merge"
echo "============="
julia --project hdf5_merge.jl 

