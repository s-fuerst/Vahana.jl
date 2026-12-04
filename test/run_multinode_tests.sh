#!/usr/bin/env bash
set -euo pipefail

if (( $# == 0 )); then
    echo "Usage: bash $0 <MPI launcher> [launcher options ...]" >&2
    exit 2
fi

test_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
project=$(dirname -- "$test_dir")
cd -- "$test_dir"

tests=(
    mpi/test_agentstate.jl
    mpi/test_node_cell_multinode.jl
    mpi/test_random_neighborhood.jl
)

for test_file in "${tests[@]}"; do
    printf '\n=== %s ===\n' "$test_file"
    "$@" julia --startup-file=no --project="$project" -e '
        using Vahana
        mpi = Vahana.mpi
        nodes = mpi.size ÷ mpi.shmsize
        if nodes < 2
            error("Multi-node acceptance requires at least two shared-memory nodes.")
        end
        include(only(ARGS))
    ' -- "$test_file"
done
