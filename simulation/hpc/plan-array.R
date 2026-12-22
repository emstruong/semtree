# Plan the SLURM job array: run ONCE on the login node, before sbatch.
#   Rscript simulation/hpc/plan-array.R
#
# Splits slow design rows into chunks of replications and packs cheap rows
# together, so that every array task needs about `target_hours` on
# `cores_per_task` cores. Writes `array-plan.rds`, which run-array.R reads.
# Keep that file: changing it changes which seed stream each chunk gets.

library(SimDesign)
source("simulation/sim-design.R") # `Design` and replications_per_row()

# ---- fill in -----------------------------------------------------------------
# per Design row: 1000 (MCSE 0.69 pp at 5 percent) for Simulations I-IV, and
# 10,000 for all 15 rows of Simulation V, as in Hothorn et al. (2006)
replications_total <- replications_per_row(
  Design,
  default = 1000,
  sim5_null = 10000,
  sim5_grid = 10000
)
cores_per_task <- 16 # must match --cpus-per-task in sim-array.slurm
target_hours <- 2.25 # work per task; leaves margin under the 3 h walltime
speed_factor <- 1 # >1 if the cluster cores are faster than the pilot's
safety_factor <- 1.25 # margin on the measured time per replication
# Seconds per replication on one core, per Design row, written by stage T
# of simulation/run-pilot.R (B = 9999, so no scaling is needed). A timing
# file from a B = 999 run underestimates B = 9999 (the whole replication
# costs 2.3-2.8x more, measured; not 10x, as libcoin's cost is dominated by
# the covariance and linear statistic, not by B), hence the factor 2.5.
timing <- utils::read.csv("simulation/results/pilot-timing.csv")
resample_factor <- if (all(timing$nresample == 9999)) 1 else 2.5
# ------------------------------------------------------------------------------

# stages timing (rows 1-99) and timing_added (rows 100-168) both ran
stopifnot(
  identical(as.integer(timing$row), seq_len(nrow(Design))),
  !anyNA(timing$sec_per_rep)
)
sec_per_rep <- timing$sec_per_rep * resample_factor * safety_factor

core_seconds_per_task <- target_hours * 3600 * cores_per_task
# 1. Split rows that would not fit into one task into equal chunks.
chunks <- (sec_per_rep *
  replications_total /
  speed_factor /
  core_seconds_per_task) |>
  ceiling() |>
  pmax(1)
expanded <- expandDesign(Design, repeat_conditions = chunks)
replications <- Map(
  \(k, total) seq(0, total, length.out = k + 1) |> round() |> diff(),
  chunks,
  replications_total
) |>
  unlist() |>
  unname()
chunk_seconds <- (sec_per_rep / speed_factor) |>
  rep(times = chunks) |>
  (\(sec) unname(sec) * replications)()

# 2. Pack chunks into tasks, largest first (first-fit decreasing).
task_of_row <- integer(nrow(expanded))
task_load <- numeric(0)
for (row in order(chunk_seconds, decreasing = TRUE)) {
  fits <- which(task_load + chunk_seconds[row] <= core_seconds_per_task)
  task <- if (length(fits) > 0) fits[1] else length(task_load) + 1
  if (task > length(task_load)) {
    task_load[task] <- 0
  }
  task_load[task] <- task_load[task] + chunk_seconds[row]
  task_of_row[row] <- task
}
tasks <- split(seq_len(nrow(expanded)), task_of_row) |> unname()

saveRDS(
  list(design = expanded, replications = replications, tasks = tasks),
  "simulation/hpc/array-plan.rds"
)

cat(
  "Design rows:",
  nrow(Design),
  "| chunks:",
  nrow(expanded),
  "| array tasks:",
  length(tasks),
  "\n",
  "Total core-hours:",
  round(sum(chunk_seconds) / 3600),
  "\n",
  "Hours per task (max):",
  round(max(task_load) / 3600 / cores_per_task, 2),
  "\n",
  paste0(
    "Submit with: sbatch --array=1-",
    length(tasks),
    "%12 simulation/hpc/sim-array.slurm"
  ),
  "\n"
)
