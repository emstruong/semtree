# Why the asymptotic score test under-selects X5 in Simulation V (section
# 10). Not part of the Design. Runs the Sim V null (mu = 0) path of the
# simulation: generate_sim5(), fit_template(), one forced asymptotic tree per
# replication. A recorder replaces semtree's internal sctest_continuous()
# and, for every numeric covariate at the root, evaluates on the identical
# score process (paired):
#   S  the shipped function (906d872 R/sctest_continuous.R; the tree uses it)
#   N  the same test without the data-dependent re-window of `to` (lines
#      43-68): maxLM over all positions n1..n2 and p from supLM(from, to)
# and sctest_dummy() records X6's LM p. Selection under S and N is the argmin
# of the six raw p-values (the forced tree's own rule; checked against the
# tree under S).
#
# Run from the repository root with semtree installed into `lib`
# (as in run-pilot.R):
#   Rscript simulation/check-x5-ties.R
# Runtime: about 19 minutes on 4 cores (n = 100: R = 8000, about
# 14 minutes; n = 1000: R = 2000, about 4 minutes; measured 2026-12-22).

lib <- "/tmp/claude-0/s/380481928222/scratchpad/simlib" # ABSOLUTE path
.libPaths(c(lib, .libPaths()))
source("simulation/sim-functions.R")
RNGkind("L'Ecuyer-CMRG")
cores <- 4

ns <- asNamespace("semtree")
shipped_continuous <- get("sctest_continuous", ns)
shipped_dummy <- get("sctest_dummy", ns)

# N: no re-window. The same window and min.bucket handling as the shipped
# function; also returns s, the first row of the tie run that contains row n2
# (from integer counts; s = n2 + 1 if no run straddles n2).
no_rewindow <- function(cov_sort, scus, from, to, min.bucket) {
  csp <- as.matrix(scus$process)[-1, , drop = FALSE]
  n <- NROW(csp)
  n1 <- floor(from * n)
  if (n1 < min.bucket) {
    from <- min.bucket / n
    n1 <- min.bucket
  }
  n2 <- floor(to * n)
  if (n - n2 < min.bucket) {
    to <- (n - min.bucket) / n
    n2 <- n - min.bucket
  }
  tt <- n1:n2 / n
  rows <- rowSums(csp[n1:n2, , drop = FALSE]^2) / (tt * (1 - tt))
  cov_sort2 <- round(cov_sort, digits = 14)
  s <- if (n2 < n && cov_sort2[n2 + 1] == cov_sort2[n2]) {
    match(cov_sort2[n2], cov_sort2)
  } else {
    n2 + 1
  }
  c(
    p = strucchange::supLM(from = from, to = to)$computePval(
      x = max(rows),
      nproc = NCOL(scus$process)
    ),
    excluded = (n2 - s + 1) / n
  )
}

recorder <- new.env()
record_continuous <- function(cov_sort, scus, from, to, min.bucket) {
  shipped <- shipped_continuous(cov_sort, scus, from, to, min.bucket)
  patched <- no_rewindow(cov_sort, scus, from, to, min.bucket)
  recorder$continuous[[length(recorder$continuous) + 1]] <- c(
    pS = shipped$p.value,
    pN = patched[["p"]],
    excluded = patched[["excluded"]]
  )
  shipped
}
record_dummy <- function(cov_sort, scus, min.bucket) {
  shipped <- shipped_dummy(cov_sort, scus, min.bucket)
  recorder$dummy <- shipped$p.value
  shipped
}
utils::assignInNamespace("sctest_continuous", record_continuous, ns = "semtree")
utils::assignInNamespace("sctest_dummy", record_dummy, ns = "semtree")

one_replication <- function(n) {
  condition <- list(study = "V", N = n, mu = 0)
  repeat {
    dat <- generate_sim5(condition)
    template <- tryCatch(fit_template(condition, dat), error = \(e) NULL)
    if (!is.null(template)) break
  }
  recorder$continuous <- list()
  recorder$dummy <- NA_real_
  control <- tree_controls(99, forced = TRUE)$asymptotic
  tree <- grow_tree(template, dat, control, semtree::semtree.constraints())
  calls <- do.call(rbind, recorder$continuous) # X1, ..., X5 in column order
  list(
    selected = match(tree$result$name.max, paste0("X", 1:6)),
    pS = c(calls[, "pS"], recorder$dummy),
    pN = c(calls[, "pN"], recorder$dummy),
    excluded = calls[5, "excluded"]
  )
}

mcse <- \(z) stats::sd(z) / sqrt(length(z))
pp <- \(z) sprintf("%+.2f (%.2f)", 100 * mean(z), 100 * mcse(z))
pct <- \(z) sprintf("%.2f (%.2f)", 100 * mean(z), 100 * mcse(z))

summarise_run <- function(out, n) {
  pS <- do.call(rbind, lapply(out, \(x) x$pS))
  pN <- do.call(rbind, lapply(out, \(x) x$pN))
  selected <- vapply(out, \(x) x$selected, integer(1))
  excluded <- vapply(out, \(x) x$excluded, numeric(1))
  stopifnot(ncol(pS) == 6, !anyNA(pS), !anyNA(pN))
  argmin_S <- apply(pS, 1, which.min)
  argmin_N <- apply(pN, 1, which.min)
  fired <- abs(pS[, 5] - pN[, 5]) > 1e-12
  cat("\n==== n =", n, "| R =", length(out), "====\n")
  cat("tree selection != argmin of shipped p:", sum(selected != argmin_S), "\n")
  cat(
    "numeric X1-X4: S != N in",
    sum(abs(pS[, 1:4] - pN[, 1:4]) > 1e-12),
    "of",
    length(pS[, 1:4]),
    "calls\n"
  )
  cat(
    "selection share X1..X6, S:",
    sprintf("%.4f", tabulate(argmin_S, 6) / length(out)),
    "\n"
  )
  cat(
    "selection share X1..X6, N:",
    sprintf("%.4f", tabulate(argmin_N, 6) / length(out)),
    "\n"
  )
  for (variant in c("S", "N")) {
    a <- if (variant == "S") argmin_S else argmin_N
    cat(
      variant,
      ": X5 - mean(X1-X4), pp:",
      pp((a == 5) - (a %in% 1:4) / 4),
      "\n"
    )
  }
  cat("paired X5 selection, N - S, pp:", pp((argmin_N == 5) - (argmin_S == 5)))
  cat(
    " | changes outside fired replications:",
    sum((argmin_N != argmin_S) & !fired),
    "\n"
  )
  cat(
    "re-window fired, percent:",
    pct(fired),
    "| mean excluded fraction:",
    sprintf("%.3f", mean(pmax(excluded, 0))),
    "\n"
  )
  for (level in c(0.5, 0.05, 0.05 / 6)) {
    cat(
      sprintf("P(p <= %.4f), percent: X5 S", level),
      pct(pS[, 5] <= level),
      "| X5 N",
      pct(pN[, 5] <= level),
      "| paired S - N",
      pp((pS[, 5] <= level) - (pN[, 5] <= level)),
      "| X1-X4",
      pct(pS[, 1:4] <= level),
      "| X6",
      pct(pS[, 6] <= level),
      "\n"
    )
  }
  sig_S <- apply(pS, 1, min) * 6 <= 0.05
  sig_N <- apply(pN, 1, min) * 6 <= 0.05
  cat(
    "Bonferroni .05: familywise S",
    pct(sig_S),
    "N",
    pct(sig_N),
    "| P(split on X5) S",
    pct(sig_S & argmin_S == 5),
    "N",
    pct(sig_N & argmin_N == 5),
    "paired",
    pp((sig_N & argmin_N == 5) - (sig_S & argmin_S == 5)),
    "\n"
  )
}

# n, R, seed
settings <- list(c(100, 8000, 20261224), c(1000, 2000, 20261225))
quick <- nzchar(Sys.getenv("CHECK_X5_QUICK")) # smoke test: R = 40
for (setting in settings) {
  if (quick) {
    setting[[2]] <- 40
  }
  set.seed(setting[[3]])
  start <- proc.time()[["elapsed"]]
  out <- parallel::mclapply(
    seq_len(setting[[2]]),
    \(i) one_replication(setting[[1]]),
    mc.cores = cores
  )
  summarise_run(out, setting[[1]])
  cat(
    "seconds:",
    round(proc.time()[["elapsed"]] - start),
    "on",
    cores,
    "cores\n"
  )
}
