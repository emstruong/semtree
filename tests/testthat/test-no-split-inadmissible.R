skip_on_cran()
skip_if_not_installed("MASS")

library(lavaan)
library(OpenMx)

term_reason <- "Node model did not converge or is inadmissible"

grow_quietly <- function(...) {
  tree <- NULL
  capture.output({
    tree <- semtree(...)
  })
  tree
}

# One-factor CFA. In g1 = "b" the model needs a negative residual variance of
# y3 (a Heywood case); g2 shifts the mean of y2 within g1 = "b".
set.seed(1)
n <- 400
sigma_b <- matrix(c(1, 0.2, 0.6, 0.2, 1, 0.6, 0.6, 0.6, 1), 3)
y <- rbind(
  MASS::mvrnorm(n, mu = rep(0, 3), Sigma = matrix(0.64, 3, 3) + diag(0.36, 3)),
  MASS::mvrnorm(n, mu = rep(1, 3), Sigma = sigma_b)
)
colnames(y) <- c("y1", "y2", "y3")
d_lavaan <- data.frame(
  y,
  g1 = factor(rep(c("a", "b"), each = n)),
  g2 = factor(rep(c("x", "y"), times = n))
)
d_lavaan$y2 <- d_lavaan$y2 + (d_lavaan$g1 == "b" & d_lavaan$g2 == "y")
d_lavaan_b <- d_lavaan[d_lavaan$g1 == "b", ]
fit_lavaan_b <- suppressWarnings(cfa(
  "f =~ y1 + y2 + y3",
  data = d_lavaan_b,
  meanstructure = TRUE
))

test_that("an inadmissible lavaan node is a leaf unless exclude.heywood = FALSE", {
  tree <- grow_quietly(
    fit_lavaan_b,
    data = d_lavaan_b,
    control = semtree_control(method = "score", max.depth = 2)
  )
  expect_identical(tree$caption, "TERMINAL")
  expect_identical(tree$term.reason, term_reason)
  expect_false(is.null(tree$params_sd))
  expect_lt(tree$params[["y3~~y3"]], 0)

  tree <- grow_quietly(
    fit_lavaan_b,
    data = d_lavaan_b,
    control = semtree_control(
      method = "score",
      max.depth = 2,
      exclude.heywood = FALSE
    )
  )
  expect_identical(tree$rule$name, "g2")
})

# OpenMx: x1 correlates .8 with x2 and x3, which correlate .5, so the
# one-factor model has residual variance e1 = 1 - .8 * .8 / .5 < 0.
manifests <- c("x1", "x2", "x3")
omx_cell <- function(n, mu, sigma, z) {
  x <- MASS::mvrnorm(n, mu, sigma, empirical = TRUE)
  colnames(x) <- manifests
  data.frame(x, z = z)
}
heywood <- matrix(c(1, 0.8, 0.8, 0.8, 1, 0.5, 0.8, 0.5, 1), 3)
d_omx <- rbind(
  omx_cell(150, c(2, 0, 0), heywood, z = 0),
  omx_cell(150, c(2, 1.5, 0), heywood, z = 1)
)
d_omx$z <- factor(d_omx$z)
omx_model <- mxModel(
  "cfa",
  type = "RAM",
  manifestVars = manifests,
  latentVars = "f",
  mxPath(
    "f",
    manifests,
    free = c(FALSE, TRUE, TRUE),
    values = 1,
    labels = paste0("l", 1:3)
  ),
  mxPath(manifests, arrows = 2, values = 0.5, labels = paste0("e", 1:3)),
  mxPath("f", arrows = 2, values = 1, labels = "vf"),
  mxPath("one", manifests, labels = paste0("m", 1:3)),
  mxData(d_omx[, manifests], type = "raw")
)
fit_omx <- mxRun(omx_model, silent = TRUE)

test_that("an inadmissible OpenMx node is a leaf unless exclude.heywood = FALSE", {
  tree <- grow_quietly(
    fit_omx,
    data = d_omx,
    control = semtree_control(method = "score")
  )
  expect_identical(tree$caption, "TERMINAL")
  expect_identical(tree$term.reason, term_reason)
  expect_lt(omxGetParameters(tree$model)[["e1"]], 0)

  tree <- grow_quietly(
    fit_omx,
    data = d_omx,
    control = semtree_control(
      method = "score",
      max.depth = 1,
      exclude.heywood = FALSE
    )
  )
  expect_identical(tree$rule$name, "z")
})

test_that("exclude.code takes effect for OpenMx models", {
  d_ok <- omx_cell(200, c(0, 0, 0), diag(0.5, 3) + 1, z = 0)
  fit_ok <- mxRun(
    mxModel(omx_model, mxData(d_ok[, manifests], type = "raw")),
    silent = TRUE
  )
  control <- semtree_control(exclude.code = 0, check.convergence = FALSE)
  expect_identical(fit_ok$output$status$code, 0L)
  expect_true(checkModel(fit_ok, semtree_control()))
  expect_false(suppressMessages(checkModel(fit_ok, control)))

  fit_ok@output$status$code <- NA
  expect_true(checkModel(fit_ok, control))
})

# Only the root model (N = 800) fails the check, so the children are
# admissible and every split method would split the root.
test_that("a failing node is not split with any split method", {
  fit <- cfa("f =~ y1 + y2 + y3", data = d_lavaan, meanstructure = TRUE)
  check_model <- checkModel
  local_mocked_bindings(checkModel = function(model, control) {
    is_root <- lavInspect(model, "nobs") == nrow(d_lavaan)
    !is_root && check_model(model, control)
  })
  for (method in c("naive", "fair", "fair3", "score")) {
    tree <- grow_quietly(
      fit,
      data = d_lavaan,
      control = semtree_control(method = method, max.depth = 1)
    )
    expect_identical(tree$caption, "TERMINAL")
    expect_identical(tree$term.reason, term_reason)
  }
})
