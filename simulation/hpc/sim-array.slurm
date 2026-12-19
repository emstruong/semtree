#!/bin/bash
#SBATCH --job-name=semtree-perm
#SBATCH --account=def-XXXX            # FILL IN: your allocation (e.g. def-yoursupervisor)
#SBATCH --time=03:00:00               # 3 h: run-array.R stops new work at 2 h 40 min
#SBATCH --cpus-per-task=16            # must equal cores_per_task in plan-array.R; NEVER change between submission and resubmission (results depend on it)
#SBATCH --mem-per-cpu=3G              # measured peak ~1.0 GB per R worker (N <= 1008, B = 9999); under fir's ~3.9 GB per core
#SBATCH --output=logs/%x-%A_%a.out    # create logs/ before submitting
#SBATCH --mail-type=FAIL
##SBATCH --mail-user=you@example.org  # FILL IN and uncomment if wanted
# Submit after plan-array.R prints the array size; %12 keeps 12 x 16 = 192
# cores busy:
#   sbatch --array=1-<n_tasks>%12 simulation/hpc/sim-array.slurm
# Reproducibility: parallel = TRUE seeds one RNG stream per worker, so the
# results depend on --cpus-per-task. Resubmit incomplete IDs with the same
# value (see run-array.R).

module load StdEnv/2023 r/4.4.0       # FILL IN: an R module available on fir

# One thread per R worker: parallelism comes from SimDesign's workers.
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1
# FILL IN: ABSOLUTE path of the library with this semtree branch installed
# (R CMD INSTALL -l <library> .); a relative path breaks the workers.
# R_LIBS, not R_LIBS_USER: R_LIBS is searched BEFORE the user library, which
# keeps SimDesign, lavaan, mclust and mvtnorm visible; setting R_LIBS_USER
# would replace the user library and every task would fail on library().
export R_LIBS="$HOME/R/semtree-sim-lib"

cd "$SLURM_SUBMIT_DIR"                 # submit from the repository root
Rscript simulation/hpc/run-array.R
