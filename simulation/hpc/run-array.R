# One SLURM array task: evaluate the design chunks assigned to this task.
# Called by sim-array.slurm; do not run interactively except for testing.

library(SimDesign)

# ---- fill in -----------------------------------------------------------------
source("simulation/sim-functions.R") # Generate, Analyse, Summarise
iseed <- NA_integer_ # FILL IN ONCE from SimDesign::genSeeds(); never change it
out_dir <- file.path(Sys.getenv("SCRATCH"), "semtree-sim")
# ------------------------------------------------------------------------------

stopifnot(!is.na(iseed))
plan <- readRDS("simulation/hpc/array-plan.rds")
cores <- Sys.getenv("SLURM_CPUS_PER_TASK", "1") |> as.integer()
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

runArraySimulation(
  design = plan$design,
  replications = plan$replications,
  generate = Generate,
  analyse = Analyse,
  summarise = Summarise,
  iseed = iseed, # each design row gets its own L'Ecuyer-CMRG stream
  filename = "semtree-perm",
  dirname = out_dir,
  arrayID = getArrayID(type = "slurm"),
  array2row = function(arrayID) plan$tasks[[arrayID]],
  parallel = TRUE,
  ncores = cores,
  packages = c("lavaan", "semtree"),
  control = list(max_time = "02:40:00", max_RAM = "4GB")
)
