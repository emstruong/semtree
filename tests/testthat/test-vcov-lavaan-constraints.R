# vcov_semtree() for lavaan models with equality constraints (labels shared
# by several parameters). lavaan 0.7 renamed the internal function that
# reduces the information matrix; before the fix, score tests failed on such
# models and semtree() silently returned a root-only tree without a p-value.

skip_on_cran()

library(semtree)
library(lavaan)

# linear growth curve model with one residual variance `e` for all occasions:
# 6 free parameters (2 means, 3 latent (co)variances, 1 residual)
constrained_lgcm <- "
  i =~ 1*T6 + 1*T7 + 1*T9 + 1*T11
  s =~ 0*T6 + 1*T7 + 3*T9 + 5*T11
  i ~ mI*1
  s ~ mS*1
  i ~~ varI*i
  s ~~ varS*s
  i ~~ covIS*s
  T6 ~~ e*T6
  T7 ~~ e*T7
  T9 ~~ e*T9
  T11 ~~ e*T11
  T6 ~ 0*1
  T7 ~ 0*1
  T9 ~ 0*1
  T11 ~ 0*1
"

constrained_data <- function(n = 300) {
  set.seed(42)
  loadings <- cbind(1, c(0, 1, 3, 5))
  sigma <- loadings %*%
    matrix(c(31.6, 3.5, 3.5, 0.94), 2) %*%
    t(loadings) +
    diag(10.1, 4)
  # multivariate normal draws with base R: z %*% chol(sigma) plus the means
  observed <- matrix(stats::rnorm(n * 4), n) %*% chol(sigma)
  observed <- sweep(observed, 2, drop(loadings %*% c(19.7, 5.5)), "+")
  colnames(observed) <- c("T6", "T7", "T9", "T11")
  cbind(as.data.frame(observed), z = stats::rnorm(n))
}

test_that("vcov_semtree handles lavaan equality constraints (both storages)", {
  dat <- constrained_data()
  fit_default <- lavaan(constrained_lgcm, data = dat)
  fit_simple <- lavaan(constrained_lgcm, data = dat, ceq.simple = TRUE)

  vcov_default <- vcov_semtree.lavaan(fit_default)
  vcov_simple <- vcov_semtree.lavaan(fit_simple)

  expect_equal(dim(vcov_default), c(6, 6))
  expect_equal(dim(vcov_simple), c(6, 6))
  expect_equal(vcov_default, vcov_simple, tolerance = 1e-6)
})

test_that("score trees on a constrained lavaan model test the root", {
  dat <- constrained_data()
  fit <- lavaan(constrained_lgcm, data = dat)
  control <- semtree_control(method = "score", verbose = FALSE)
  utils::capture.output({
    tree <- semtree(fit, data = dat, control = control)
  })
  expect_false(is.null(tree$result))
  expect_true(is.numeric(tree$p))
  expect_length(tree$p, 1)
})

test_that("permutation score trees on a constrained lavaan model test the root", {
  skip_if_not_installed("coin")
  skip_if_not_installed("libcoin")
  dat <- constrained_data()
  fit <- lavaan(constrained_lgcm, data = dat)
  control <- semtree_control(
    method = "score",
    score.test = "permutation",
    permutation.nresample = 99,
    verbose = FALSE
  )
  utils::capture.output({
    tree <- semtree(fit, data = dat, control = control)
  })
  expect_false(is.null(tree$result))
  expect_true(is.numeric(tree$p))
  expect_length(tree$p, 1)
})
