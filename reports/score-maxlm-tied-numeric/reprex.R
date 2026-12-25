# semtree: sctest_continuous() re-windows the upper trimming bound `to`
# depending on where the maximum falls, which makes the asymptotic maxLM
# p-value of a numeric covariate with ties conservative and biases variable
# selection against it.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex.R
# Runtime: about 35 seconds (one core).

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
sctest_continuous <- getFromNamespace("sctest_continuous", "semtree")

n <- 100
q <- 6 # parameters, as in a linear growth curve model
from <- 0.15
to <- 0.85
min_bucket <- 10

# Null score process: n iid score rows (independent of every covariate),
# centred, cumulated in the order of the covariate and scaled by 1 / sqrt(n),
# in the format ScoreSplit() passes to sctest_continuous().
process_by <- function(scores, covariate) {
  ord <- order(covariate) # stable: ties keep the row order
  centred <- sweep(scores, 2, colMeans(scores))
  cusum <- apply(centred[ord, , drop = FALSE], 2, cumsum) / sqrt(n)
  list(
    covariate_sorted = covariate[ord],
    scus = list(process = rbind(0, cusum))
  )
}

# The same test without the data-dependent re-window (906d872,
# R/sctest_continuous.R lines 43-68): maxLM over all positions n1..n2,
# p-value from supLM(from, to).
lm_positions <- function(scus) {
  csp <- as.matrix(scus$process)[-1, , drop = FALSE]
  n1 <- floor(from * n)
  n2 <- floor(to * n)
  tt <- n1:n2 / n
  rowSums(csp[n1:n2, , drop = FALSE]^2) / (tt * (1 - tt))
}
p_no_rewindow <- function(scus) {
  strucchange::supLM(from = from, to = to)$computePval(
    x = max(lm_positions(scus)),
    nproc = q
  )
}

# ---- 1. One data set ---------------------------------------------------------
# x has 11 values (U[0, 1] rounded to one digit). The run of x = 0.8 straddles
# row floor(.85 n) = 85; here the maximum over rows 15..85 falls inside it.
set.seed(3)
repeat {
  x <- round(runif(n), 1)
  scores <- matrix(rnorm(n * q), n, q)
  pr <- process_by(scores, x)
  lm_k <- lm_positions(pr$scus)
  xs <- pr$covariate_sorted
  s <- match(xs[85], xs) # first row of the run that contains row 85
  if (xs[86] == xs[85] && which.max(lm_k) + 14 >= s) break
}
shipped <- sctest_continuous(xs, pr$scus, from, to, min_bucket)
data.frame(
  quantity = c(
    "first row s of the run containing row 85",
    "argmax over rows 15..85",
    "max LM over rows 15..85",
    "max LM over rows 15..(s - 1)",
    "shipped statistic",
    "shipped p-value: supLM(.15, (s - 1) / n)",
    "p of the shipped statistic under supLM(.15, .85)",
    "p without re-window: max over 15..85, supLM(.15, .85)"
  ),
  value = c(
    s,
    which.max(lm_k) + 14,
    max(lm_k),
    max(lm_k[seq_len(s - 15)]),
    unname(shipped$statistic),
    shipped$p.value,
    strucchange::supLM(from, to)$computePval(shipped$statistic, nproc = q),
    p_no_rewindow(pr$scus)
  ),
  stringsAsFactors = FALSE
) |>
  print(digits = 4, right = FALSE)

# ---- 2. Monte Carlo under H0 ---------------------------------------------------
# Every replication: one set of null scores, a tied covariate x (as above) and
# an independent continuous covariate u, both tested on the same scores.
set.seed(20061)
R <- 20000
one <- function(i) {
  scores <- matrix(rnorm(n * q), n, q)
  tied <- process_by(scores, round(runif(n), 1))
  cont <- process_by(scores, runif(n))
  c(
    tied_shipped = sctest_continuous(
      tied$covariate_sorted,
      tied$scus,
      from,
      to,
      min_bucket
    )$p.value,
    tied_no_rewindow = p_no_rewindow(tied$scus),
    cont_shipped = sctest_continuous(
      cont$covariate_sorted,
      cont$scus,
      from,
      to,
      min_bucket
    )$p.value
  )
}
p <- vapply(seq_len(R), one, numeric(3)) |> t()

est <- \(z) sprintf("%.4f (%.4f)", mean(z), sd(z) / sqrt(length(z)))
cat("\nR =", R, "null replications, n =", n, ", q =", q, "\n")
data.frame(
  p_value = c(
    "tied x, shipped",
    "tied x, no re-window",
    "continuous u, shipped"
  ),
  `P(p <= .05)` = apply(p <= 0.05, 2, est),
  `P(p <= .5)` = apply(p <= 0.5, 2, est),
  `mean p` = apply(p, 2, est),
  check.names = FALSE,
  row.names = NULL,
  stringsAsFactors = FALSE
) |>
  print(right = FALSE)

fired <- abs(p[, "tied_shipped"] - p[, "tied_no_rewindow"]) > 1e-12
cat("re-window fired:", est(fired), "\n")
cat(
  "P(p <= .5) for tied x where it fired: shipped",
  sprintf("%.3f", mean(p[fired, "tied_shipped"] <= 0.5)),
  "| no re-window",
  sprintf("%.3f", mean(p[fired, "tied_no_rewindow"] <= 0.5)),
  "\n"
)

# Selection between the two covariates (smallest p), as ScoreSplit() does.
# Under H0 both are equally likely to be selected (target .5).
wins_shipped <- p[, "tied_shipped"] < p[, "cont_shipped"]
wins_no_rewindow <- p[, "tied_no_rewindow"] < p[, "cont_shipped"]
cat(
  "P(tied x selected over u): shipped",
  est(wins_shipped),
  "| no re-window",
  est(wins_no_rewindow),
  "| paired difference",
  est(wins_no_rewindow - wins_shipped),
  "\n"
)
for (level in c(0.5, 0.05)) {
  cat(
    "paired P(p <=",
    level,
    "), tied x, shipped - no re-window:",
    est((p[, "tied_shipped"] <= level) - (p[, "tied_no_rewindow"] <= level)),
    "\n"
  )
}
