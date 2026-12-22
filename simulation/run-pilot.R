# Pilot run of the replication in a small container (run from the
# repository root):
#   Rscript simulation/run-pilot.R smoke         # S0: all rows, R = 2, B = 99
#   Rscript simulation/run-pilot.R timing        # T: rows 1-99, R = 5, B = 9999
#   Rscript simulation/run-pilot.R timing_added  # T: rows 100-168, R = 5, B = 9999
#   Rscript simulation/run-pilot.R pilot         # P: rows 1-99, the settings below
#   Rscript simulation/run-pilot.R pilot_added   # P: rows 100-168 (N = 96, Sim V)
# pilot_added merges its results with pilot-summary.rds into
# pilot-all-summary.rds; timing_added merges into pilot-timing.csv. The
# original rows are not rerun: their seeds do not change when rows are
# appended. Optional second argument: a subset of the stage's rows, e.g.
#   Rscript simulation/run-pilot.R smoke 100:168   # outputs smoke_rows100to168
# The full run uses simulation/hpc/; switching the pilot to it is a one-line
# edit of the settings below.

# ---- settings ----------------------------------------------------------------
nresample <- 999 # pilot; use 9999 for the full run
replications <- 100 # pilot; full run: 1000 (see simulation/hpc/)
sim5_null <- 5000 # pilot, Simulation V at mu = 0; full run: 10,000 (Hothorn)
sim5_grid <- 500 # pilot, Simulation V at each mu > 0; full run: 10,000
iseed <- 1219L # fixed once; genSeeds() derives one stream per Design row
workers <- 4 # cores of this container; the master process is idle
lib <- "/tmp/claude-0/s/380481928222/scratchpad/simlib" # ABSOLUTE path
# ------------------------------------------------------------------------------

library(SimDesign)
library(future)
source("simulation/sim-design.R") # Design, original_rows, added_rows

arguments <- commandArgs(trailingOnly = TRUE)
stage <- arguments[1]
if (is.na(stage)) {
  stage <- "pilot"
}
all_rows <- seq_len(nrow(Design))
stage_settings <- list(
  smoke = list(
    rows = all_rows,
    replications = 2,
    nresample = 99,
    iseed = iseed
  ),
  timing = list(
    rows = original_rows,
    replications = 5,
    nresample = 9999,
    iseed = 2412L
  ),
  timing_added = list(
    rows = added_rows,
    replications = 5,
    nresample = 9999,
    iseed = 2412L
  ),
  pilot = list(
    rows = original_rows,
    replications = replications,
    nresample = nresample,
    iseed = iseed
  ),
  pilot_added = list(
    rows = added_rows,
    replications = replications_per_row(
      Design[added_rows, ],
      default = replications,
      sim5_null = sim5_null,
      sim5_grid = sim5_grid
    ),
    nresample = nresample,
    iseed = iseed
  )
)
settings <- stage_settings[[stage]]
stopifnot(!is.null(settings))
# a subset of the stage's rows (Design row numbers: comma-separated
# integers and ranges, such as 100:168 or 19,120,150:152), for checks; its
# outputs are named "<stage>_rows<first>to<last>"
parse_rows <- function(text) {
  stringr::str_split_1(text, stringr::fixed(",")) |>
    lapply(\(piece) {
      ends <- stringr::str_split_1(
        stringr::str_trim(piece),
        stringr::fixed(":")
      )
      ends <- as.integer(ends)
      stopifnot(length(ends) %in% 1:2, !anyNA(ends))
      if (length(ends) == 1) ends else seq(ends[1], ends[2])
    }) |>
    unlist()
}
run_name <- stage
if (!is.na(arguments[2])) {
  subset <- parse_rows(arguments[2])
  run_name <- paste0(stage, "_rows", paste(range(subset), collapse = "to"))
  stopifnot(all(subset %in% settings$rows))
  if (length(settings$replications) > 1) {
    settings$replications <- settings$replications[match(subset, settings$rows)]
  }
  settings$rows <- subset
}
rows <- settings$rows

# The SimDesign workers load semtree from `lib`, where this branch is
# installed with `R CMD INSTALL -l <lib> .` (no load_all), followed by
#   git rev-parse --short HEAD > <lib>/semtree/GIT_HEAD
# R_LIBS must be set before the workers start, and must be absolute.
Sys.setenv(R_LIBS = lib, OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
.libPaths(c(lib, .libPaths()))
semtree_installed <- utils::packageDescription("semtree", lib.loc = lib)
# the commit the library was built from, not the worktree's HEAD, so a
# stale library shows up here
git_head_file <- file.path(lib, "semtree", "GIT_HEAD")
library_commit <- if (file.exists(git_head_file)) {
  readLines(git_head_file, n = 1)
} else {
  "unknown (no GIT_HEAD file in the library)"
}
cat(
  "semtree",
  semtree_installed$Version,
  "from",
  lib,
  "| built",
  semtree_installed$Built,
  "| library commit",
  library_commit,
  "| worktree HEAD",
  system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE),
  "\n"
)

source("simulation/sim-functions.R")
out_dir <- "simulation/results"
dir.create(out_dir, showWarnings = FALSE)

# parallel = "future" gives every replication its own RNG stream, so the
# results are identical for any number of workers (checked: 1, 2, 3)
plan(multisession, workers = workers)

# Each row keeps the seed stream it has in the full Design, so a stage on a
# subset of rows reproduces the full-Design run of those rows
results <- runSimulation(
  design = Design[rows, ],
  replications = settings$replications,
  generate = Generate,
  analyse = Analyse,
  summarise = Summarise,
  # peak memory only in stage T: the full gc() calls cost ~0.5 s each
  fixed_objects = list(
    nresample = settings$nresample,
    measure_memory = stage %in% c("timing", "timing_added")
  ),
  packages = c("semtree", "lavaan", "mclust", "mvtnorm"),
  parallel = "future",
  seed = genSeeds(Design, iseed = settings$iseed)[rows],
  filename = run_name, # resumable; rerun to continue
  save_details = list(out_rootdir = out_dir),
  store_results = TRUE, # per-replication outcomes, incl. ties and failures
  control = list(allow_na = TRUE, include_replication_index = TRUE)
)
plan(sequential)

# summaries and stored replications, read by tables.R and figures.R
saveRDS(
  results,
  file.path(out_dir, paste0(run_name, "-summary.rds")),
  compress = "xz"
)

# Seconds per replication on ONE core for every Design row, read by
# simulation/hpc/plan-array.R: the mean replication time measured inside
# the worker (common.t_total, under 4-way contention, without the gc() of
# the memory measurement), and R's peak memory per replication. Wall time x
# workers / replications would overstate it 2-4x (idle workers in the last
# round, per-row overhead). Stage T measures B = 9999 directly.
# Both timing stages replace their own rows in the file and keep the other
# stage's rows, so they can run in either order (and be rerun).
timing_file <- file.path(out_dir, "pilot-timing.csv")
if (stage %in% c("timing", "timing_added")) {
  timing <- data.frame(
    row = rows,
    sec_per_rep = results$common.t_total_mean,
    nresample = settings$nresample,
    mem_mb = results$common.mem_mb_max
  )
  if (file.exists(timing_file)) {
    previous <- utils::read.csv(timing_file)
    timing <- rbind(previous[!previous$row %in% rows, ], timing)
  }
  timing[order(timing$row), ] |>
    utils::write.csv(timing_file, row.names = FALSE)
}

# stage pilot_added: one result for all rows, read by tables.R and
# figures.R (they prefer pilot-all-summary.rds over pilot-summary.rds)
if (run_name == "pilot_added") {
  source("simulation/sim-results.R") # merge_results()
  readRDS(file.path(out_dir, "pilot-summary.rds")) |>
    merge_results(results) |>
    saveRDS(file.path(out_dir, "pilot-all-summary.rds"), compress = "xz")
}

# errors (redrawn replications) and warnings per condition
print(SimExtract(results, "errors"))
print(SimExtract(results, "warnings"))
