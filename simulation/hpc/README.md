# Running the simulation as a SLURM job array (fir or similar)

| File | Run where | What it does |
|---|---|---|
| `plan-array.R` | login node, once | reads the per-row timing of stage T (`simulation/results/pilot-timing.csv`, all 168 rows), splits slow rows and packs cheap ones into ~2.25 h tasks of 16 cores; writes `array-plan.rds`, prints the `--array` range |
| `sim-array.slurm` | `sbatch` | one 3 h task: loads R, one BLAS thread per worker, runs `run-array.R` |
| `run-array.R` | inside each task | `SimDesign::runArraySimulation()` on this task's rows, B = 9999, `max_time = "02:40:00"` |
| `check-array.R` | this container or the login node, before sbatch | runs `runArraySimulation(parallel = TRUE)` as `run-array.R` does on one row per study x N (R = 2, B = 99, 2 cores) and stops unless every row has all its replications |
| `collect.R` | login node, at the end | `SimCheck()`, then `SimCollect(summarise = Summarise)` (re-summarises the stored replications) into `simulation/results/sim-results.rds` |

Steps (from the repository root):

1. `R CMD INSTALL -l /abs/path/semtree-sim-lib .`, the same ABSOLUTE path as
   `R_LIBS` in `sim-array.slurm` (relative paths break the workers). Use
   `R_LIBS`, not `R_LIBS_USER`: the latter replaces the user library where
   SimDesign, lavaan, mclust and mvtnorm are installed, and every task then
   fails. Then record the commit:
   `git rev-parse --short HEAD > /abs/path/semtree-sim-lib/semtree/GIT_HEAD`.
   R 4.4 or later is needed (base `%||%`).
2. Pick `iseed` once (`SimDesign::genSeeds()`) and paste it into
   `run-array.R`. Never change it afterwards.
3. Measure the time per row (stage T, B = 9999, 5 replications), which
   writes `simulation/results/pilot-timing.csv`:
   `Rscript simulation/run-pilot.R timing` (rows 1-99) and
   `Rscript simulation/run-pilot.R timing_added` (rows 100-168, merged into
   the same file). `plan-array.R` stops unless the file has every row
   1-168.
4. Check the PSOCK path locally:
   `Rscript simulation/hpc/check-array.R /abs/path/semtree-sim-lib`
   (about a minute). The pilot runs with `parallel = "future"`, which
   finds globals by itself; `runArraySimulation(parallel = TRUE)` exports
   only the functions of the global environment to its workers, so a
   plain object used in `Analyse()` (such as a constant `sim_alpha`) makes
   every replication fail there, and SimDesign may then write NA
   placeholders while the job exits 0. Constants used inside `Analyse()`
   are therefore functions (`sim_alpha()`) or `fixed_objects`.
5. Before the first submission, fix `--cpus-per-task` (16), `iseed`
   (`run-array.R`) and `array-plan.rds`; none of them may change
   afterwards.
6. `Rscript simulation/hpc/plan-array.R`, `mkdir -p logs`, then the printed
   `sbatch --array=1-<n>%12 simulation/hpc/sim-array.slurm`.
7. `Rscript simulation/hpc/collect.R`; resubmit only the array IDs that
   `SimCheck()` reports as incomplete. The output directory
   (`$SCRATCH/semtree_sim/`, including `$SCRATCH` itself) must not contain a `-`: `SimCheck()` takes
   the file name stem as everything before the first `-` of the path. A
   warning that package versions differ between files is benign when the
   same semtree build was installed throughout. `collect.R` keeps the
   stored replications of all chunks as `attr(results, "replications")`
   (used by the runtime figure).

## Reproducibility rule

`runArraySimulation()` refuses `parallel = "future"`. With `parallel = TRUE`
it uses `parLapply()` with `clusterSetRNGStream()` per worker: every chunk
gets its own L'Ecuyer-CMRG stream from `iseed` and its row of
`array-plan.rds`, but **within a chunk the results depend on the number of
workers**. They are deterministic for a given `--cpus-per-task` and change
with it. So never change `--cpus-per-task`, `array-plan.rds` or `iseed`
between the first submission and a resubmission. The alternative is
1-core tasks with `parallel = FALSE` in `run-array.R`, which removes the
dependence entirely (and needs a larger `--array` throttle). The pilot
(`run-pilot.R`, `parallel = "future"`) is worker-invariant.

## Design and replications

The Design has 168 rows: the paper's 99 (rows 1-99), the same conditions
of Sims I-IV at N = 96 (rows 100-153) and Simulation V, the Hothorn et al.
(2006) selection experiment, at 15 values of mu (rows 154-168).
`plan-array.R` takes the replications per row from
`replications_per_row(Design, default = 1000, sim5_null = 10000,
sim5_grid = 10000)`: 1000 per row for Sims I-IV (rows 1-153, including
the N = 96 rows) and 10,000 for all 15 rows of Simulation V (mu = 0 and
the 14 mu > 0 rows, as Hothorn), and splits each row into chunks of whole
replications that sum to that row's total.
`run-array.R` and `collect.R` are unchanged; `collect.R` re-summarises
with the current `Summarise()`, which adds Simulation V's selection
summaries.

## Time

Measured in a 4-core container, one process with 4 jobs concurrent, per
replication of a row (all three methods):

| Cell | B = 999 (asy / quad / max) | B = 9999 (asy / quad / max) | Peak RSS |
|---|---|---|---|
| Sim I continuous, 5 noise, N = 1008 (3 nodes) | 0.4 / 7.0 / 4.3 s | 0.3 / 19.4 / 7.1 s | 0.50 GB (B = 999), 0.88 GB (B = 9999) |
| Sim III | 0.3 / 2.1 / 1.3 s | 0.4 / 5.9 / 3.9 s | 0.80 GB (B = 9999) |

A whole replication costs 2.3-2.8x more at B = 9999 than at B = 999, not
10x: libcoin's cost is dominated by the covariance and the linear
statistic, not by the number of resamples.

**Stage T (2026-12-19, commit 76b02a7, R = 5, B = 9999, 4 workers on 4
cores)** wrote `results/pilot-timing.csv`: one replication of all 99 rows
costs **438 core-seconds** (per row: median 3.5 s, mean 4.4 s, max 19.7 s
in Sim I with 5 continuous noise covariates and N = 1008), and R's peak
heap (`gc()` max used) is 307-949 MB per worker. The same rows at B = 999
(stage P) cost 181 core-seconds, a ratio of 2.4. The earlier 545
core-second figure included the per-tree `gc()` calls and is superseded.
`plan-array.R` multiplies the per-row seconds by a 1.25x safety factor;
with 16 cores per task and a 2.25 h target it gives:

| Replications per condition | core-hours (incl. 1.25x) | array tasks of 16 cores | wall |
|---|---|---|---|
| **1,000 (current setting)** | **152** | **5 (80 cores)** | **one wave, <= 2.25 h per task plus queueing** |
| 2,000 | 304 | 9 (144 cores) | one wave, <= 2.25 h per task plus queueing |
| 10,000 (the paper) | ~1,520 | ~43 | 4 waves of 12 tasks x 16 cores (`%12`), ~9-10 h wall |

These are the original 99 rows alone. At R = 1,000 (the setting used for
Sims I-IV) the Monte Carlo SE of a 5 percent type I error rate is about
0.69 percentage points, and of a power estimate at most 1.6 points; at
R = 2,000 0.49 and 1.1.

**Rows 100-168 (stage `timing_added`, 2026-12-21, commit 3c0b09f, R = 5,
B = 9999).** One replication of the 54 N = 96 rows costs 58.7
core-seconds, Sim V's null row 4.4 s (with its 18 single-covariate
trees) and its 14 grid rows 27.1 s together; peak heap 304-402 MB per
worker. With the 1.25x safety factor, `plan-array.R` over all 168 rows:

| Replications per row | core-hours (incl. 1.25x) | array tasks of 16 cores | wall |
|---|---|---|---|
| **1,000 for Sims I-IV, 10,000 for all 15 Sim V rows (current setting)** | **282** | **8 (128 cores)** | **one wave on 192 cores (`--array=1-8%12`), <= 2.25 h per task plus queueing** |

Breakdown of the 282 core-hours (B = 9999, pilot-container cores, 1.25x
included): Sims I-IV original rows 1-99 152, the N = 96 rows 100-153 20,
the Sim V null row 15 and the 14 Sim V mu > 0 rows 94.
`Rscript simulation/hpc/plan-array.R` prints `array tasks: 8`,
`Total core-hours: 282`, `Hours per task (max): 2.25` and
`sbatch --array=1-8%12 simulation/hpc/sim-array.slurm` (checked
2026-12-22). Earlier settings, for reference: 2000 per row with 10,000 for
the Sim V null row only gave 379 core-hours in 11 tasks; 1000 per row with
10,000 for the null row only, 197 in 6.

## Memory

Peak resident memory is about 1.0 GB per R worker (N <= 1008, B = 9999).
libcoin stores the covariance of the linear statistic over all cut points,
(N q)^2 / 2 doubles, plus N q B permuted statistics, so memory grows
quadratically with N for continuous covariates: re-measure before adding
conditions with N > 1008. `--mem-per-cpu=3G` is under fir's per-core share
(~3.9 GB), so it costs nothing extra in billing and leaves a margin for the
deeper, uneven trees of Simulation II.
