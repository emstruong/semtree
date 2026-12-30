# Which cut points should the permutation score test search?
#
# Not part of the Design; no semtree, no lavaan. Self-contained: simulated
# decorrelated score matrices (q = 6) and libcoin Monte Carlo permutation
# tests. Two parts, written to one text file:
#
#   1. Why the asymptotic maxLM test needs a window (strucchange.from/to): the
#      simulated null 95% quantile of the max-over-cuts quadratic statistic and
#      strucchange's supLM critical value, for the trimmed window, min.bucket
#      only and all cuts, at n = 100 to 10,000.
#   2. What the window does to a permutation test (valid for any window fixed
#      in advance): rejection rates and the position of the selected cut for
#      the windows trimmed .15-.85, min.bucket only (10) and none, and for the
#      linear statistic with no cut search (the partykit::ctree-type
#      statistic), with the quadratic and the maximum statistic, under H0, a
#      break at 50%, 10% and 90% of the covariate, a linear trend and a
#      U-shape; distinct and 11 tied covariate values; n = 100 and 500.
#
# Run from the repository root (libcoin and strucchange installed):
#   Rscript simulation/check-permutation-window.R [R] [cores] [output]
# Defaults R = 1000 replications per cell, 4 cores, output
# simulation/results/permutation-window.txt (the per-replication results go
# next to it as permutation-window.rds, not committed). Runtime: about 15
# minutes on 4 cores (part 2 about 14 minutes; measured 2026-12-30). Part 1
# does not depend on R. A smaller R gives other replications (the seeds are
# drawn for the whole design), not a subset of the R = 1000 run.
suppressPackageStartupMessages(library(libcoin))

args <- commandArgs(trailingOnly = TRUE)
R <- if (length(args) >= 1) as.integer(args[1]) else 1000L
cores <- if (length(args) >= 2) as.integer(args[2]) else 4L
output <- if (length(args) >= 3) {
  args[3]
} else {
  "simulation/results/permutation-window.txt"
}
B <- 999L
q <- 6L
alpha <- 0.05
lambda <- 14 # noncentrality of the instability, same for every alternative
min_bucket <- 10L
options(width = 200)
sink(output)

# Part 1 ----------------------------------------------------------------------
# Why the asymptotic maxLM needs trimming: the null 95% quantile of the
# max-over-cuts quadratic statistic grows without bound as the window widens
# to all cuts (sup of a standardized Brownian bridge diverges, roughly like
# 2 log log n), while for a fixed window [.15, .85] it converges.
# Also: strucchange's supLM 95% critical value for each window.
RNGkind("Mersenne-Twister")
set.seed(1)
reps <- 2000L
cat("== Part 1: null 95% quantile, max-over-cuts quadratic statistic ==\n")
cat("q =", q, "; reps =", reps, "\n")

max_stats <- function(n) {
  Y <- matrix(rnorm(n * q), n, q)
  Yc <- sweep(Y, 2, colMeans(Y))
  W <- solve(chol(crossprod(Yc) / n))
  S <- apply(Yc %*% W, 2, cumsum)[-n, , drop = FALSE]
  k <- seq_len(n - 1)
  quad <- rowSums(S^2) / (k * (n - k) / n)
  c(
    "trim .15-.85" = max(quad[k >= floor(0.15 * n) & k <= floor(0.85 * n)]),
    "min.bucket 10" = max(quad[k >= min_bucket & k <= n - min_bucket]),
    "none" = max(quad)
  )
}

crit_supLM <- function(from) {
  # NA where strucchange's approximation is undefined (e.g. from = .01)
  f <- strucchange::supLM(from = from)
  tryCatch(
    uniroot(
      function(x) f$computePval(x = x, nproc = q) - 0.05,
      c(10, 60)
    )$root,
    error = function(e) NA
  )
}

out <- NULL
for (n in c(100L, 500L, 2000L, 10000L)) {
  sims <- replicate(reps, max_stats(n))
  qs <- apply(sims, 1, quantile, probs = 0.95)
  out <- rbind(
    out,
    data.frame(
      n = n,
      window = names(qs),
      sim_q95 = round(qs, 2),
      supLM_crit = round(
        c(crit_supLM(0.15), crit_supLM(min_bucket / n), crit_supLM(1 / n)),
        2
      ),
      row.names = NULL
    )
  )
}
cat("chi2(6) 95% quantile (single fixed cut):", round(qchisq(0.95, q), 2), "\n")
print(out, row.names = FALSE)

# Part 2 ----------------------------------------------------------------------
RNGkind("L'Ecuyer-CMRG")
set.seed(20261229)

windows <- c("trim .15-.85", "min.bucket 10", "none")
scenarios <- c("H0", "break 50%", "break 10%", "break 90%", "linear", "U-shape")
breaks <- c("break 50%" = 0.5, "break 10%" = 0.1, "break 90%" = 0.9)

# covariate on its own scale plus its population cdf at each value
draw_covariate <- function(n, type) {
  if (type == "distinct") {
    x <- runif(n)
    return(list(x = x, u = x))
  }
  x <- sample.int(11L, n, replace = TRUE) - 1L
  list(x = x, u = (x + 0.5) / 11)
}

# mean shift of the first score column as a function of the covariate;
# centred and scaled so that n * mean(mu^2) = lambda in the population
shift <- function(scenario, x, u, type, n) {
  if (scenario == "H0") {
    return(rep(0, n))
  }
  if (scenario %in% names(breaks)) {
    s <- breaks[[scenario]]
    if (type == "distinct") {
      g <- as.numeric(x <= s)
      p <- s
    } else {
      # 50%: x <= 5 (6/11), 10%: x == 0 (1/11), 90%: x <= 9 (10/11)
      k <- c("0.5" = 5, "0.1" = 0, "0.9" = 9)[[as.character(s)]]
      g <- as.numeric(x <= k)
      p <- (k + 1) / 11
    }
    return(sqrt(lambda / (n * p * (1 - p))) * (g - p))
  }
  if (scenario == "linear") {
    return(sqrt(12 * lambda / n) * (u - 0.5))
  }
  # U-shape: Var((U - .5)^2) = 1 / 180 for U uniform
  sqrt(180 * lambda / n) * ((u - 0.5)^2 - 1 / 12)
}

# admissible cuts: left-group size between lower and upper
window_bounds <- function(window, n) {
  switch(
    window,
    "trim .15-.85" = c(
      max(floor(0.15 * n), min_bucket),
      min(floor(0.85 * n), n - min_bucket)
    ),
    "min.bucket 10" = c(min_bucket, n - min_bucket),
    "none" = c(1, n - 1)
  )
}

one_rep <- function(n, type, scenario, seed) {
  set.seed(seed)
  cv <- draw_covariate(n, type)
  Y <- matrix(rnorm(n * q), n, q)
  Y[, 1] <- Y[, 1] + shift(scenario, cv$x, cv$u, type, n)
  values <- sort(unique(cv$x))
  codes <- match(cv$x, values)
  n_left <- cumsum(tabulate(codes, nbins = length(values)))
  out <- list()
  for (w in windows) {
    bounds <- window_bounds(w, n)
    cuts <- which(n_left >= bounds[1] & n_left <= bounds[2] & n_left < n)
    # merge the levels outside the admissible cuts (libcoin's minbucket is
    # symmetric and in cases, not in cut positions)
    merged <- pmin(pmax(codes, min(cuts)), max(cuts) + 1L) - min(cuts) + 1L
    set.seed(seed + 1L) # same permutations for every window
    lec <- LinStatExpCov(X = merged, Y = Y, nresample = B, varonly = TRUE)
    for (ts in c("quadratic", "maximum")) {
      test <- doTest(lec, teststat = ts, ordered = TRUE, minbucket = 0)
      index <- test$index + min(cuts) - 1L
      out[[length(out) + 1L]] <- data.frame(
        window = w,
        teststat = ts,
        ncuts = length(cuts),
        b = round(test$p.value * B),
        share = n_left[index] / n,
        stringsAsFactors = FALSE
      )
    }
  }
  # linear statistic: sum_i x_i y_i, no cut search (ctree-type selection)
  set.seed(seed + 1L)
  lec <- LinStatExpCov(X = matrix(as.numeric(cv$x)), Y = Y, nresample = B)
  for (ts in c("quadratic", "maximum")) {
    test <- doTest(lec, teststat = ts)
    out[[length(out) + 1L]] <- data.frame(
      window = "linear (no cut)",
      teststat = ts,
      ncuts = NA,
      b = round(test$p.value * B),
      share = NA,
      stringsAsFactors = FALSE
    )
  }
  res <- do.call(rbind, out)
  # valid Monte Carlo p-value (b + 1) / (B + 1); libcoin's b counts T* > t
  res$p <- (res$b + 1) / (B + 1)
  res$n <- n
  res$type <- type
  res$scenario <- scenario
  res
}

design <- expand.grid(
  scenario = scenarios,
  type = c("distinct", "11 tied values"),
  n = c(100L, 500L),
  rep = seq_len(R),
  stringsAsFactors = FALSE
)
design$seed <- sample.int(.Machine$integer.max - 2L, nrow(design))

t0 <- Sys.time()
res <- parallel::mclapply(
  seq_len(nrow(design)),
  function(i) {
    d <- design[i, ]
    one_rep(d$n, d$type, d$scenario, d$seed)
  },
  mc.cores = cores,
  mc.preschedule = TRUE
)
elapsed <- difftime(Sys.time(), t0, units = "mins")
res <- do.call(rbind, res)
saveRDS(res, paste0(tools::file_path_sans_ext(output), ".rds"))

# Tables ----------------------------------------------------------------------
cat("\n== Part 2: permutation tests, B =", B, "; alpha =", alpha, "==\n")
cat("Replications per cell R =", R, "; elapsed", format(elapsed), "\n")
cat(
  "MCSE (pp) at 5%:",
  round(100 * sqrt(0.05 * 0.95 / R), 2),
  "; maximum MCSE (at 50%):",
  round(100 * sqrt(0.25 / R), 2),
  "\n\n"
)

scen_order <- scenarios
win_order <- c("trim .15-.85", "min.bucket 10", "none", "linear (no cut)")
res$method <- paste(substr(res$teststat, 1, 4), res$window)
meth_order <- c(
  paste("quad", win_order),
  paste("maxi", win_order)
)

for (n in c(100, 500)) {
  for (type in c("distinct", "11 tied values")) {
    d <- res[res$n == n & res$type == type, ]
    tab <- tapply(d$p <= alpha, list(d$scenario, d$method), mean)
    tab <- round(100 * tab[scen_order, meth_order], 1)
    cat("== Rejection rate (%), n =", n, ",", type, "covariate ==\n")
    print(tab)
    cat("\n")
  }
}

cat("== Selected cut outside [.15, .85] (% of all replications) ==\n")
d <- res[res$window %in% c("min.bucket 10", "none"), ]
d$outside <- d$share < 0.15 | d$share > 0.85
for (n in c(100, 500)) {
  for (type in c("distinct", "11 tied values")) {
    e <- d[d$n == n & d$type == type, ]
    tab <- tapply(e$outside, list(e$scenario, e$method), mean)
    cat("-- n =", n, ",", type, "\n")
    print(round(100 * tab[scen_order, ], 1))
  }
}
cat("\n")

cat("== Same, among rejections only (% of rejected replications) ==\n")
d <- d[d$p <= alpha, ]
for (n in c(100, 500)) {
  for (type in c("distinct", "11 tied values")) {
    e <- d[d$n == n & d$type == type, ]
    tab <- tapply(e$outside, list(e$scenario, e$method), mean)
    cat("-- n =", n, ",", type, "\n")
    print(round(100 * tab[intersect(scen_order, rownames(tab)), ], 1))
  }
}
cat("\n")

cat("== Median share of the selected cut (break alternatives) ==\n")
d <- res[
  grepl("break", res$scenario, fixed = TRUE) & res$window != "linear (no cut)",
]
for (n in c(100, 500)) {
  for (type in c("distinct", "11 tied values")) {
    e <- d[d$n == n & d$type == type, ]
    tab <- tapply(e$share, list(e$scenario, e$method), median)
    cat("-- n =", n, ",", type, "\n")
    print(round(tab[c("break 50%", "break 10%", "break 90%"), ], 3))
  }
}
cat("\n")

cat("== Median number of admissible cuts ==\n")
d <- res[res$window != "linear (no cut)" & res$teststat == "quadratic", ]
print(tapply(d$ncuts, list(paste(d$n, d$type), d$window), median))

cat("\n== H0 rejection rate (%), pooled over n and covariate type ==\n")
d <- res[res$scenario == "H0", ]
print(round(100 * tapply(d$p <= alpha, list(d$window, d$teststat), mean), 2))
cat("MCSE (pp):", round(100 * sqrt(0.05 * 0.95 / (4 * R)), 2), "\n")
sink()
