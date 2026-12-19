# Pilot run of the replication in a small container (run from the
# repository root):
#   Rscript simulation/run-pilot.R smoke    # S0: 2 replications, B = 99
#   Rscript simulation/run-pilot.R timing   # T: 5 replications, B = 9999
#   Rscript simulation/run-pilot.R pilot    # P: the settings below
# The full run uses simulation/hpc/; switching the pilot to it is a one-line
# edit of the two settings below.

# ---- settings ----------------------------------------------------------------
nresample <- 999 # pilot; use 9999 for the full run
replications <- 100 # pilot; full run: 2000 (see simulation/hpc/)
iseed <- 1219L # fixed once; genSeeds() derives one stream per Design row
workers <- 4 # cores of this container; the master process is idle
lib <- "/tmp/claude-0/s/380481928222/scratchpad/simlib" # ABSOLUTE path
# ------------------------------------------------------------------------------

stage <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(stage)) {
  stage <- "pilot"
}
stage_settings <- list(
  smoke = list(replications = 2, nresample = 99, iseed = iseed),
  timing = list(replications = 5, nresample = 9999, iseed = 2412L),
  pilot = list(
    replications = replications,
    nresample = nresample,
    iseed = iseed
  )
)
settings <- stage_settings[[stage]]
stopifnot(!is.null(settings))

# The SimDesign workers load semtree from `lib`, where this branch is
# installed with `R CMD INSTALL -l <lib> .` (no load_all). R_LIBS must be
# set before the workers start, and must be absolute.
Sys.setenv(R_LIBS = lib, OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
.libPaths(c(lib, .libPaths()))
semtree_installed <- utils::packageDescription("semtree", lib.loc = lib)
cat(
  "semtree",
  semtree_installed$Version,
  "from",
  lib,
  "| built",
  semtree_installed$Built,
  "| branch HEAD",
  system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE),
  "\n"
)

library(SimDesign)
library(future)
source("simulation/sim-design.R")
source("simulation/sim-functions.R")
out_dir <- "simulation/results"
dir.create(out_dir, showWarnings = FALSE)

# parallel = "future" gives every replication its own RNG stream, so the
# results are identical for any number of workers (checked: 1, 2, 3)
plan(multisession, workers = workers)

results <- runSimulation(
  design = Design,
  replications = settings$replications,
  generate = Generate,
  analyse = Analyse,
  summarise = Summarise,
  fixed_objects = list(nresample = settings$nresample),
  packages = c("semtree", "lavaan", "mclust", "mvtnorm"),
  parallel = "future",
  seed = genSeeds(Design, iseed = settings$iseed),
  filename = stage, # resumable; rerun to continue
  save_details = list(out_rootdir = out_dir),
  store_results = TRUE, # per-replication outcomes, incl. ties and failures
  control = list(allow_na = TRUE, include_replication_index = TRUE)
)
plan(sequential)

# summaries and stored replications, read by tables.R and figures.R
saveRDS(
  results,
  file.path(out_dir, paste0(stage, "-summary.rds")),
  compress = "xz"
)

# Seconds per replication on ONE core for every Design row, read by
# simulation/hpc/plan-array.R: wall time x workers / replications
# (conservative, as it includes the parallel overhead), and R's peak memory
# per tree. Stage T measures B = 9999 directly, so no extrapolation is needed.
if (stage == "timing") {
  peak <- as.data.frame(results)[endsWith(names(results), ".mem_mb_max")] |>
    apply(1, max)
  data.frame(
    row = seq_len(nrow(Design)),
    sec_per_rep = as.numeric(results$SIM_TIME) *
      workers /
      results$REPLICATIONS,
    nresample = settings$nresample,
    mem_mb = peak
  ) |>
    utils::write.csv(file.path(out_dir, "pilot-timing.csv"), row.names = FALSE)
}

# errors (redrawn replications) and warnings per condition
print(SimExtract(results, "errors"))
print(SimExtract(results, "warnings"))
