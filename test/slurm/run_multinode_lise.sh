#!/bin/bash -l
#SBATCH --job-name=vahana-multinode
#SBATCH --account=bzz0023
#SBATCH --partition=cpu-clx
#SBATCH --nodes=2
#SBATCH --ntasks-per-node=2
#SBATCH --cpus-per-task=1
#SBATCH --hint=nomultithread
#SBATCH --time=00:10:00
#SBATCH --output=vahana-multinode-%j.out

set -euo pipefail

project=$(realpath -- "${1:-$SLURM_SUBMIT_DIR}")
lise_env=${LISE_VAHANA_ENV:-/scratch/projects/bzz0023/repository-steffen}
if [[ -z ${LISE_VAHANA_ENV:-} ]]; then
    lise_env="$lise_env/vahana.jl/slurm-lise/env.sh"
fi

if [[ ! -f "$project/test/run_multinode_tests.sh" ]]; then
    echo "Error: Pass the path to the Vahana checkout." >&2
    exit 2
fi

module purge
module load NHRZIBenv
module load sw.clx.el9
module load slurm
source "$lise_env"

# Use this checkout rather than the benchmark project set by env.sh.
export JULIA_PROJECT="$project"
export JULIA_NUM_THREADS=1

julia --startup-file=no --project="$project" -e '
    using MPIPreferences
    if MPIPreferences.binary != "system" || MPIPreferences.abi != "OpenMPI"
        error("Configure the Vahana project to use the Lise system Open MPI.")
    end
'

exec bash "$project/test/run_multinode_tests.sh" \
    srun --mpi=pmix --distribution=block:block --cpu-bind=cores \
    --kill-on-bad-exit=1
