# Plan the SLURM job array: run ONCE on the login node, before sbatch.
#
# Splits slow design rows into chunks of replications and packs cheap rows
# together, so that every array task needs about `target_hours` on
# `cores_per_task` cores. Writes `array-plan.rds`, which run-array.R reads.
# Keep that file: changing it changes which seed stream each chunk gets.

library(SimDesign)

# ---- fill in -----------------------------------------------------------------
source("simulation/sim-design.R") # must create `Design` (SimDesign::createDesign)
replications_total <- 1000 # per condition (the paper's value; 2000 for MC error)
cores_per_task <- 16 # must match --cpus-per-task in sim-array.slurm
target_hours <- 2.25 # work per task; leaves margin under the 3 h walltime
speed_factor <- 1 # >1 if the cluster cores are faster than the pilot's

# Seconds per replication for each Design row, all three methods together, on
# ONE core. Best source: the pilot, sec = SIM_TIME / REPLICATIONS * pilot_cores.
# Until the pilot exists, see README.md for rough per-replication costs.
sec_per_rep <- rep(NA_real_, nrow(Design)) # FILL IN, one value per Design row
# ------------------------------------------------------------------------------

stopifnot(length(sec_per_rep) == nrow(Design), !anyNA(sec_per_rep))

core_seconds_per_task <- target_hours * 3600 * cores_per_task
# 1. Split rows that would not fit into one task into equal chunks.
chunks <- (sec_per_rep *
  replications_total /
  speed_factor /
  core_seconds_per_task) |>
  ceiling() |>
  pmax(1)
expanded <- expandDesign(Design, repeat_conditions = chunks)
replications <- chunks |>
  lapply(\(k) {
    seq(0, replications_total, length.out = k + 1) |> round() |> diff()
  }) |>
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
    " simulation/hpc/sim-array.slurm"
  ),
  "\n"
)
