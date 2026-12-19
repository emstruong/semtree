# One SLURM array task: evaluate the design chunks assigned to this task.
# Called by sim-array.slurm; do not run interactively except for testing.
#
# REPRODUCIBILITY: parallel = TRUE uses parLapply() with one
# clusterSetRNGStream() per worker, so results are deterministic for a given
# number of cores but CHANGE with --cpus-per-task. Never change
# --cpus-per-task (or array-plan.rds, or iseed) between the first submission
# and a resubmission. The alternative is 1-core tasks with
# parallel = FALSE, which removes the dependence on the core count.

library(SimDesign)
source("simulation/sim-functions.R") # Generate, Analyse, Summarise

# ---- fill in -----------------------------------------------------------------
nresample <- 9999 # full run; the pilot used 999
iseed <- NA_integer_ # FILL IN ONCE from SimDesign::genSeeds(); never change it
out_dir <- file.path(Sys.getenv("SCRATCH"), "semtree_sim") # no "-" in the path (SimCheck)
# ------------------------------------------------------------------------------

stopifnot(!is.na(iseed))
# SimCheck() takes the file name stem as everything before the first "-"
stopifnot(!stringr::str_detect(out_dir, stringr::fixed("-")))
# which semtree the workers load: this branch's private library (R_LIBS in
# sim-array.slurm), not a CRAN semtree from a module's library
cat(
  "semtree",
  utils::packageDescription("semtree")$Version,
  "from",
  find.package("semtree"),
  "\n"
)
plan <- readRDS("simulation/hpc/array-plan.rds")
cores <- Sys.getenv("SLURM_CPUS_PER_TASK", "1") |> as.integer()
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# runArraySimulation() refuses parallel = "future"
runArraySimulation(
  design = plan$design,
  replications = plan$replications,
  generate = Generate,
  analyse = Analyse,
  summarise = Summarise,
  fixed_objects = list(nresample = nresample),
  iseed = iseed, # each design row gets its own L'Ecuyer-CMRG stream
  filename = "semtree_perm", # no "-": runArraySimulation uses it in suffixes
  dirname = out_dir,
  arrayID = getArrayID(type = "slurm"),
  array2row = function(arrayID) plan$tasks[[arrayID]],
  parallel = TRUE,
  ncores = cores,
  packages = c("semtree", "lavaan", "mclust", "mvtnorm"),
  store_results = TRUE, # per-replication outcomes, re-summarised by collect.R
  control = list(
    allow_na = TRUE, # cut_error, ari and mg_p are NA by design in some studies
    include_replication_index = TRUE,
    max_time = "02:40:00"
  )
)
