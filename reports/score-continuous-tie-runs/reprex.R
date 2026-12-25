# semtree: sctest_continuous() maximises the maxLM statistic over cut
# positions inside runs of tied covariate values, which cannot be realized
# as splits.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex.R
# Runtime: about 5 seconds.

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
vcov_semtree.lavaan <- getFromNamespace("vcov_semtree.lavaan", "semtree")
gefp_semtree <- getFromNamespace("gefp_semtree", "semtree")
sctest_continuous <- getFromNamespace("sctest_continuous", "semtree")
suppressMessages(library(lavaan))

# Pure noise: x is a binary numeric covariate (210 zeros, 190 ones) that is
# independent of y. The rows happen to be stored sorted by y (e.g. a data set
# exported in outcome order); order() keeps that order within ties of x.
set.seed(1)
n <- 400
d <- data.frame(y = rnorm(n), x = sample(rep(c(0, 1), c(210, 190))))
d <- d[order(d$y), ]
fit <- sem("y ~~ y; y ~ 1", data = d)

# Score process ordered by x, exactly as ScoreSplit() builds it.
scores <- lavScores(fit)
colnames(scores) <- unique(names(coef(fit)))
vcov_root <- (vcov_semtree.lavaan(fit) * n) |>
  solve() |>
  strucchange::root.matrix()
ord <- order(d$x)
x_sorted <- d$x[ord]
scus <- gefp_semtree(
  x = fit,
  order.by = x_sorted,
  vcov = vcov_root,
  scores = scores[ord, , drop = FALSE],
  decorrelate = TRUE,
  sandwich = FALSE,
  parm = NULL
)

# LM statistic at every cut position k (first k rows vs. the rest).
csp <- as.matrix(scus$process)[-1, , drop = FALSE]
tt <- seq_len(n) / n
lm_k <- rowSums(csp^2) / (tt * (1 - tt))

# The only split x can realize is after the last 0 (k = 210).
k_real <- sum(x_sorted == 0)
k_from <- floor(0.15 * n) # first position sctest_continuous() scans
k_max <- which.max(lm_k[k_from:k_real]) + k_from - 1
data.frame(
  position = c(
    "max inside the 0-block (unrealizable)",
    "end of 0-block (x <= 0.5)"
  ),
  k = c(k_max, k_real),
  x_at_k = x_sorted[c(k_max, k_real)],
  x_at_k_plus_1 = x_sorted[c(k_max, k_real) + 1],
  LM = lm_k[c(k_max, k_real)],
  row.names = NULL,
  stringsAsFactors = FALSE
) |>
  print()

# What semtree's continuous score test reports: the inflated maximum, p = 0.
test <- sctest_continuous(
  x_sorted,
  scus,
  from = 0.15,
  to = 0.85,
  min.bucket = 20
)
test[c("statistic", "p.value", "cutpoint")] |> str()

# Correct asymptotic p-value at the only realizable split (chi-square, 2 df).
pchisq(lm_k[k_real], df = 2, lower.tail = FALSE) |> print()

# ML: p = 0 triggers the likelihood-ratio tie-break at cutpoint 0.5, which
# masks the bug (no split). WLS has no log-likelihood, so p = 0 is kept and
# the tree splits on pure noise.
grow <- function(estimator) {
  fit <- sem("y ~~ y; y ~ 1", data = d, estimator = estimator)
  ctrl <- semtree_control(method = "score", max.depth = 1)
  suppressMessages(semtree(fit, data = d, control = ctrl))
}
grow("ML") |> print()
grow("WLS") |> print()

# Shuffling the rows (same data, different storage order) removes the effect.
set.seed(2)
d <- d[sample(n), ]
grow("WLS") |> print()
