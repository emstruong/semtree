# After all array tasks finish: check for missing replications, then combine.
library(SimDesign)
out_dir <- file.path(Sys.getenv("SCRATCH"), "semtree-sim")

# Lists tasks/rows with fewer replications than planned (e.g. hit max_time);
# resubmit only those array IDs: sbatch --array=<ids> simulation/hpc/sim-array.slurm
SimCheck(dir = out_dir)

# Combine the chunks of each condition into one result per Design row.
results <- SimCollect(dir = out_dir)
dir.create("simulation/results", showWarnings = FALSE)
saveRDS(results, "simulation/results/sim-results.rds")
