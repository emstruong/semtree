# After all array tasks finish: check for missing replications, then combine.
#   Rscript simulation/hpc/collect.R
library(SimDesign)
source("simulation/sim-functions.R") # Summarise, used to re-summarise chunks
# trailing "/": SimCheck() and SimCollect() paste file names onto `dir`.
# No "-" anywhere in the path: SimCheck() takes the file name stem as
# everything before the first "-" of the full path.
out_dir <- file.path(Sys.getenv("SCRATCH"), "semtree_sim", "")
stopifnot(!stringr::str_detect(out_dir, stringr::fixed("-")))

# Lists tasks/rows with fewer replications than planned (e.g. hit max_time);
# resubmit only those array IDs, with the SAME --cpus-per-task:
#   sbatch --array=<ids> simulation/hpc/sim-array.slurm
SimCheck(dir = out_dir) |> print()

# Combine the chunks of each condition into one result per Design row and
# re-summarise from the stored replications, so medians, SDs and MCSEs are
# exact rather than averages of chunk summaries. A warning that package
# versions differ between chunks is benign if the same semtree build was
# installed throughout.
dir.create("simulation/results", showWarnings = FALSE)
results <- SimCollect(dir = out_dir, summarise = Summarise)
# SimCollect() keeps only the summaries; the stored replications of every
# chunk travel along as an attribute (read by replications_long())
attr(results, "replications") <- list.files(out_dir) |>
  (\(files) {
    files[startsWith(files, "semtree_perm-") & endsWith(files, ".rds")]
  })() |>
  lapply(\(file) SimResults(readRDS(file.path(out_dir, file)))) |>
  do.call(what = rbind)
saveRDS(results, "simulation/results/sim-results.rds", compress = "xz")
# Tables and figures:
#   Rscript simulation/tables.R simulation/results/sim-results.rds
#   Rscript simulation/figures.R simulation/results/sim-results.rds
