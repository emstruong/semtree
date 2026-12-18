#!/bin/bash
#SBATCH --job-name=semtree-perm
#SBATCH --account=def-XXXX            # FILL IN: your allocation (e.g. def-yoursupervisor)
#SBATCH --time=03:00:00               # 3 h: run-array.R stops new work at 2 h 40 min
#SBATCH --cpus-per-task=16            # FILL IN: must equal cores_per_task in plan-array.R
#SBATCH --mem-per-cpu=3G              # peak ~1.7 GB per R worker at N = 1008, plus margin
#SBATCH --output=logs/%x-%A_%a.out    # create logs/ before submitting
#SBATCH --mail-type=FAIL
##SBATCH --mail-user=you@example.org  # FILL IN and uncomment if wanted
# Submit after plan-array.R prints the array size:
#   sbatch --array=1-<n_tasks> simulation/hpc/sim-array.slurm
# Optionally throttle, e.g. --array=1-<n_tasks>%12 keeps 12 x 16 = 192 cores busy.

module load StdEnv/2023 r/4.4.0       # FILL IN: an R module available on fir

# One thread per R worker: parallelism comes from SimDesign's workers.
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1
export R_LIBS_USER="$HOME/R/semtree-sim-lib"   # FILL IN: library with semtree branch installed

cd "$SLURM_SUBMIT_DIR"                 # submit from the repository root
Rscript simulation/hpc/run-array.R
