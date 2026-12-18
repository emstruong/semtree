# semtree: the p == 0 likelihood-ratio tie-break in ScoreSplit() drops a
# strongly significant unordered binary factor.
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
suppressMessages(library(lavaan))

# One normal outcome. The unordered factor g shifts its mean by 8 SD;
# z is a weak numeric covariate.
simulate <- function(n) {
  g <- factor(rep(c("a", "b"), each = n / 2))
  z <- rnorm(n)
  y <- rnorm(n, mean = ifelse(g == "b", 8, 0)) + 0.3 * z
  data.frame(y, g, z)
}

grow <- function(d, verbose = FALSE) {
  fit <- sem("y ~~ y; y ~ 1", data = d)
  ctrl <- semtree_control(method = "score", max.depth = 1, verbose = verbose)
  semtree(fit, data = d, control = ctrl)
}

# n = 400: the score test p-value for g is tiny but > 0, so g is selected.
set.seed(1)
d_small <- simulate(400)
grow(d_small) |> print()

# n = 3000: the score test p-value for g underflows to 0. The tie-break then
# subsets the factor with <= / >, which yields NA rows, the refit fails,
# p becomes NA and g is never selected. The weak covariate z wins instead.
set.seed(1)
d_large <- simulate(3000)
grow(d_large, verbose = TRUE) |> print()

# What the tie-break should have computed: the LR test of splitting by level.
lr_by_level <- function(d) {
  m0 <- sem("y ~~ y; y ~ 1", data = d)
  m1 <- sem("y ~~ y; y ~ 1", data = d[d$g == "a", ])
  m2 <- sem("y ~~ y; y ~ 1", data = d[d$g != "a", ])
  ll <- c(logLik(m0), logLik(m1), logLik(m2)) |> as.numeric()
  lr <- -2 * (ll[1] - ll[2] - ll[3])
  c(LR = lr, p = pchisq(lr, df = 2, lower.tail = FALSE))
}
lr_by_level(d_large) |> print()
