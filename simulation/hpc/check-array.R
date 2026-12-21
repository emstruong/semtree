# Local check of the HPC code path, before the first sbatch (run from the
# repository root, a few minutes on 2 cores):
#   Rscript simulation/hpc/check-array.R /abs/path/semtree-sim-lib
#
# run-array.R uses runArraySimulation(parallel = TRUE): PSOCK workers that
# receive the functions of the global environment but not plain objects.
# The pilot (run-pilot.R, parallel = "future") detects globals itself, so
# it cannot catch a missing one. A missing object makes every replication
# fail; SimDesign then writes NA placeholders and the job still exits 0.
# This script runs runArraySimulation() exactly as run-array.R does, on one
# row of each study and N (R = 2, B = 99), and stops unless every row has
# all its replications and no NA summaries in the outcomes that are always
# defined.

library(SimDesign)
source("simulation/sim-design.R") # Design
source("simulation/sim-functions.R") # Generate, Analyse, Summarise

arguments <- commandArgs(trailingOnly = TRUE)
lib <- arguments[1]
stopifnot(!is.na(lib), dir.exists(file.path(lib, "semtree")))
Sys.setenv(R_LIBS = lib, OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
.libPaths(c(lib, .libPaths()))

# the first row of every study x N block, and Simulation V's null row
blocks <- paste(Design$study, Design$N)
rows <- c(which(!duplicated(blocks)), which(Design$study %in% "V")[1]) |>
  unique() |>
  sort()
replications <- 2
out_dir <- file.path(tempdir(), "semtreecheck") # no "-" (SimCheck)
dir.create(out_dir, showWarnings = FALSE)

for (task in seq_along(rows)) {
  runArraySimulation(
    design = Design[rows, ],
    replications = replications,
    generate = Generate,
    analyse = Analyse,
    summarise = Summarise,
    fixed_objects = list(nresample = 99),
    iseed = 1219L,
    filename = "semtree_check",
    dirname = out_dir,
    arrayID = task,
    array2row = function(arrayID) arrayID,
    parallel = TRUE,
    ncores = 2,
    packages = c("semtree", "lavaan", "mclust", "mvtnorm"),
    store_results = TRUE,
    control = list(allow_na = TRUE, include_replication_index = TRUE),
    verbose = FALSE
  )
}

checked <- seq_along(rows) |>
  lapply(\(task) {
    file <- file.path(out_dir, paste0("semtree_check-", task, ".rds"))
    result <- readRDS(file)
    stored <- SimResults(result)
    data.frame(
      row = rows[task],
      study = Design$study[rows[task]],
      N = Design$N[rows[task]],
      stored = nrow(stored),
      split_na = sum(is.na(stored$asymptotic.split))
    )
  }) |>
  do.call(what = rbind)
print(checked)
stopifnot(
  all(checked$stored == replications),
  all(checked$split_na == 0)
)
cat("runArraySimulation(parallel = TRUE) path OK for rows", rows, "\n")
