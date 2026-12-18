# Part 4: libcoin's Monte Carlo p-value counts resampled statistics strictly
# greater than the observed one, so with discrete scores (ties in the
# permutation distribution) it is too small. Runs in a few seconds.
cat(
  "libcoin",
  format(packageVersion("libcoin")),
  "coin",
  format(packageVersion("coin")),
  "\n"
)

n <- 8
group <- rep(1:2, each = 4)
y <- c(1, 1, 0, 0, 1, 1, 0, 0) # binary score; observed statistic is 0

# Exact permutation distribution of the two-group quadratic statistic
two_group_stat <- function(yy) {
  centred <- yy - mean(yy)
  variance <- sum(centred^2) / (n - 1) * 4 * (n - 4) / n
  sum(centred[1:4])^2 / variance
}
observed <- two_group_stat(y)
permuted <- combn(n, 4) |>
  apply(2, \(left) two_group_stat(c(y[left], y[-left])))

set.seed(1)
libcoin_p <- libcoin::LinStatExpCov(
  X = group,
  Y = matrix(y),
  nresample = 1e5
) |>
  libcoin::doTest(teststat = "quadratic", ordered = TRUE, minbucket = 0) |>
  getElement("p.value")
set.seed(1)
coin_p <- coin::independence_test(
  y ~ factor(group),
  data = data.frame(y = y, group = group),
  teststat = "quadratic",
  distribution = coin::approximate(nresample = 1e5)
) |>
  coin::pvalue() |>
  as.numeric()

cat(
  "observed statistic:",
  observed,
  "\n",
  "exact P(T* >= t):",
  mean(permuted >= observed - 1e-9),
  "\n",
  "exact P(T* >  t):",
  mean(permuted > observed + 1e-9),
  "\n",
  "libcoin doTest p:",
  libcoin_p,
  "\n",
  "coin pvalue:     ",
  coin_p,
  "\n"
)
