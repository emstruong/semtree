# Running the permutation-score simulation as a SLURM job array

Templates for fir (or any SLURM cluster with 192 cores available). The
simulation scripts themselves (`simulation/sim-design.R`,
`simulation/sim-functions.R`) are not written yet; these files assume them.

| File | Run where | What it does |
|---|---|---|
| `plan-array.R` | login node, once | splits slow conditions and packs cheap ones into ~2.25 h tasks; writes `array-plan.rds` and prints the `--array` range |
| `sim-array.slurm` | `sbatch` | one 3 h task: loads R, one BLAS thread per worker, runs `run-array.R` |
| `run-array.R` | inside each task | `SimDesign::runArraySimulation()` on the rows of this task, `max_time = "02:40:00"` |
| `collect.R` | login node, at the end | `SimCheck()` for missing replications, then `SimCollect()` |

Fill-ins are marked `FILL IN`. Steps:

1. Pick `iseed` once: `SimDesign::genSeeds()`; paste it into `run-array.R`.
2. Run the pilot, take seconds per replication per condition on one core
   (`SIM_TIME / REPLICATIONS * pilot cores`), paste into `plan-array.R`.
3. `Rscript simulation/hpc/plan-array.R`, then `mkdir -p logs` and the
   printed `sbatch --array=1-<n> simulation/hpc/sim-array.slurm`.
4. `Rscript simulation/hpc/collect.R`; resubmit only the array IDs it reports
   as incomplete.

Reproducibility: every chunk of the design gets its own L'Ecuyer-CMRG stream
from `iseed` and its row number (`genSeeds`), so results do not depend on how
rows were packed into tasks or how many cores each task had, as long as
`array-plan.rds` is kept unchanged.

## Estimated memory

Measured peak resident memory of one R process growing one tree (LGCM, 5
waves, B = 9999, libcoin engine for metric covariates):

| N | covariates | asymptotic | permutation (quadratic or maximum) |
|---|---|---|---|
| 504 | 5 continuous | 0.35 GB | 0.95 GB |
| 1008 | 5 continuous | 0.35 GB | 1.54 GB |
| 1008 | 1 informative + 1 noise, continuous | 0.35 GB | 1.64 GB |
| 1008 | 5 ordinal (6 levels) | 0.46 GB | 0.37 GB |
| 1008 | 5 dichotomous | 0.35 GB | 0.37 GB |

The extra permutation memory comes from libcoin and grows with the number of
distinct values of a continuous covariate (here about 0.6 GB per 500 cases;
see `reports/libcoin-memory/`). With
N <= 1008, **3 GB per core** is safe (`--mem-per-cpu=3G`; about 576 GB for
192 cores, within fir's ~4 GB per core). If you add conditions with larger N
and continuous covariates, re-measure: by extrapolation about 2.5-3 GB per worker at N = 2000, and a
reviewer measured 3.8 GB at N = 4000.

## Estimated run time

Measured seconds for one replication (all three methods: asymptotic,
permutation quadratic, permutation maximum), in this container while it was
heavily loaded (load ~14 on 4 cores, so each process had roughly a third of
a core). A free modern core should be 2-3 times faster.

| N | covariates | seconds / replication |
|---|---|---|
| 504 | 5 continuous noise | 26 |
| 1008 | 5 continuous noise | 57 |
| 1008 | 5 ordinal noise | 9 |
| 1008 | 5 dichotomous noise | 3 |
| 504 | 1 informative + 1 noise, continuous, 1 split | 18 |
| 1008 | 1 informative + 1 noise, continuous, 1 split | 47 |

Nearly all of it is the permutation tests on continuous covariates (about
5 s per continuous covariate per node at N = 504 and 11 s at N = 1008, for
both statistics together). Deeper trees cost roughly one root's worth per
extra level.

Rough totals at 1,000 replications per condition. The condition counts are
assumptions until the design is fixed:

| Study | assumed conditions | core-hours (container) |
|---|---|---|
| Sim I (3 covariate types x 1/3/5 noise x 2 N) | 18 | ~50 |
| Sim II (power, cut points, effects, noise, N) | ~72 | ~650 |
| Sims III + IV (CFA, focus parameters) | ~72 | ~650 |
| **Total** | ~160 | **~1,350** |

On free fir cores that is roughly **450-700 core-hours**, about **3-4 hours
of wall time on 192 cores** if the array runs all at once (double it for
2,000 replications). With `cores_per_task = 16` that is about 12 tasks
running at once (`--array=1-<n>%12`). Queue time is not included.
