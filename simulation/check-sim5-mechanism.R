# Checks of the mechanisms behind Simulation V (Hothorn et al., 2006, with
# the LGCM); not part of the Design. Fixed seeds, cheap enough for a small
# container (about 6 minutes on 4 cores). Run from the repository root
# with semtree installed into `lib` (as in run-pilot.R):
#   Rscript simulation/check-sim5-mechanism.R
#
# 1. Calibration of strucchange's supLM(.15, .85) p-value (Hansen's
#    continuous approximation) for a discrete Brownian bridge with q = 6 at
#    n = 100, 1000 and 10,000: P(p <= .05) and P(p <= .5).
# 2. Asymptotic-only Simulation V null at n = 100 and n = 1000 (R = 2000
#    each): the over-selection of the binary X6 shrinks with n.
# 3. A forced tree (alpha = 1, max.depth = 1) selects the same covariate as
#    the alpha = .05 tree with the same RNG state, and the alpha = .05 tree
#    splits exactly when the forced root's Bonferroni p is at most .05.
# 4. The trimming windows and X5's realizable cut points at n = 100 and 96.

lib <- "/tmp/claude-0/s/380481928222/scratchpad/simlib" # ABSOLUTE path
.libPaths(c(lib, .libPaths()))
library(SimDesign)
source("simulation/sim-functions.R")
RNGkind("L'Ecuyer-CMRG")
cores <- 4

# ---- 1. supLM calibration for a discrete Brownian bridge ---------------------

# the maxLM statistic of semtree's sctest_continuous() for n iid standard
# normal score rows (q columns), without ties: the cumulative score process
# of centred scores, scaled by 1 / sqrt(n), evaluated at k = floor(.15 n),
# ..., floor(.85 n)
suplm_null_p <- function(n, q = 6, from = 0.15) {
  scores <- matrix(stats::rnorm(n * q), n, q)
  scores <- scale(scores, center = TRUE, scale = FALSE)
  process <- apply(scores, 2, cumsum) / sqrt(n)
  k <- floor(from * n):floor((1 - from) * n)
  t <- k / n
  statistic <- max(rowSums(process[k, , drop = FALSE]^2) / (t * (1 - t)))
  strucchange::supLM(from = from, to = 1 - from)$computePval(
    x = statistic,
    nproc = q
  )
}

set.seed(20061)
calibration <- c(100, 1000, 10000) |>
  lapply(\(n) {
    p <- parallel::mclapply(
      seq_len(2000),
      \(i) suplm_null_p(n),
      mc.cores = cores
    ) |>
      unlist()
    data.frame(
      n = n,
      p_le_05 = mean(p <= 0.05),
      p_le_50 = mean(p <= 0.5),
      mean_p = mean(p)
    )
  }) |>
  do.call(what = rbind)
cat("\n1. supLM(.15, .85), q = 6, discrete Brownian bridge, R = 2000\n")
print(calibration, digits = 3)

# ---- 2. asymptotic-only Simulation V null, n = 100 vs n = 1000 ---------------

# one forced asymptotic tree per replication; a failed template is redrawn
asymptotic_selection <- function(n) {
  condition <- list(study = "V", N = n, mu = 0)
  repeat {
    dat <- generate_sim5(condition)
    template <- tryCatch(fit_template(condition, dat), error = \(e) NULL)
    if (!is.null(template)) break
  }
  control <- tree_controls(99, forced = TRUE)$asymptotic
  tree <- grow_tree(template, dat, control, semtree::semtree.constraints())
  c(
    selected = match(tree$result$name.max, paste0("X", 1:6)),
    significant = tree$p <= sim_alpha()
  )
}

set.seed(20062)
selection <- c(100, 1000) |>
  lapply(\(n) {
    out <- parallel::mclapply(
      seq_len(2000),
      \(i) asymptotic_selection(n),
      mc.cores = cores
    ) |>
      do.call(what = rbind)
    summary <- selection_summary(out[, "selected"])
    data.frame(
      n = n,
      X1 = summary[["select_X1"]],
      X2 = summary[["select_X2"]],
      X3 = summary[["select_X3"]],
      X4 = summary[["select_X4"]],
      X5 = summary[["select_X5"]],
      X6 = summary[["select_X6"]],
      X6_lower = summary[["select_X6_lower"]],
      X6_upper = summary[["select_X6_upper"]],
      gof_p = summary[["gof_p"]],
      type1 = 100 * mean(out[, "significant"])
    )
  }) |>
  do.call(what = rbind)
cat(
  "\n2. Asymptotic forced selection under the null, percent ",
  "(1/6 = 16.7), R = 2000\n",
  sep = ""
)
print(selection, digits = 3)

# ---- 3. alpha = 1 vs alpha = .05 with a shared RNG state ---------------------

forced_equivalence <- function(i) {
  condition <- list(study = "V", N = 100, mu = 0.3)
  repeat {
    dat <- generate_sim5(condition)
    template <- tryCatch(fit_template(condition, dat), error = \(e) NULL)
    if (!is.null(template)) break
  }
  forced <- tree_controls(999, forced = TRUE)
  usual <- tree_controls(999, forced = FALSE)
  constraints <- semtree::semtree.constraints()
  sim_methods |>
    lapply(\(method) {
      state <- .Random.seed
      tree_forced <- suppressWarnings(
        grow_tree(template, dat, forced[[method]], constraints)
      )
      assign(".Random.seed", state, envir = globalenv())
      tree_usual <- suppressWarnings(
        grow_tree(template, dat, usual[[method]], constraints)
      )
      data.frame(
        method = method,
        forced_split = !isTRUE(tree_forced$caption == "TERMINAL"),
        same_covariate = identical(
          tree_forced$result$name.max,
          tree_usual$result$name.max
        ),
        same_p = isTRUE(all.equal(tree_forced$p, tree_usual$p)),
        same_decision = (tree_forced$p <= sim_alpha()) ==
          !isTRUE(tree_usual$caption == "TERMINAL")
      )
    }) |>
    do.call(what = rbind)
}

set.seed(20063)
equivalence <- parallel::mclapply(
  seq_len(200),
  forced_equivalence,
  mc.cores = cores
) |>
  do.call(what = rbind)
cat("\n3. Forced (alpha = 1) vs alpha = .05 trees, 200 replications, mu = .3\n")
stats::aggregate(
  cbind(forced_split, same_covariate, same_p, same_decision) ~ method,
  data = equivalence,
  FUN = mean
) |>
  print()

# ---- 4. trimming windows and X5's realizable cuts ----------------------------

cat("\n4. Trimming windows (from = .15, min.bucket = 10) and X5's cuts\n")
set.seed(20064)
for (n in c(100, 96)) {
  n1 <- max(floor(0.15 * n), 10)
  n2 <- min(floor(0.85 * n), n - 10)
  x5 <- sort(round(stats::runif(n), 1))
  # cut positions k in n1..n2 where the k-th and (k + 1)-th sorted X5
  # values differ: the only cuts an exact test can realize
  realizable <- (n1:n2)[x5[n1:n2] != x5[n1:n2 + 1]]
  cat(
    "n =",
    n,
    "| maxLM window: positions",
    n1,
    "to",
    n2,
    paste0("(", n2 - n1 + 1, " cuts)"),
    "| X5 (one draw): ",
    length(unique(x5)),
    "values,",
    length(realizable),
    "realizable cuts in the window; maxLM evaluates all",
    n2 - n1 + 1,
    "positions, inside tie runs too, in row order\n"
  )
}
