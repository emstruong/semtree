skip_on_cran()

library(lavaan)
library(OpenMx)

term_reason <- "Node model did not converge or is inadmissible"

# One-factor CFA. In g1 = "b" the one-factor model needs a negative residual
# variance of y3 (a Heywood case); g2 shifts the mean of y2 within g1 = "b".
simulate_lavaan <- function(n) {
  sigma_a <- matrix(0.64, 3, 3) + diag(0.36, 3)
  sigma_b <- matrix(c(1, 0.2, 0.6, 0.2, 1, 0.6, 0.6, 0.6, 1), 3)
  y <- rbind(
    MASS::mvrnorm(n, mu = rep(0, 3), Sigma = sigma_a),
    MASS::mvrnorm(n, mu = rep(1, 3), Sigma = sigma_b)
  )
  colnames(y) <- c("y1", "y2", "y3")
  d <- data.frame(
    y,
    g1 = factor(rep(c("a", "b"), each = n)),
    g2 = factor(rep(c("x", "y"), times = n))
  )
  d$y2 <- d$y2 + ifelse(d$g1 == "b" & d$g2 == "y", 1, 0)
  d
}

set.seed(1)
d_lavaan <- simulate_lavaan(400)
d_lavaan_b <- d_lavaan[d_lavaan$g1 == "b", ]
fit_lavaan_b <- suppressWarnings(cfa(
  "f =~ y1 + y2 + y3",
  data = d_lavaan_b,
  meanstructure = TRUE
))

grow_quietly <- function(...) {
  tree <- NULL
  capture.output({
    tree <- semtree(...)
  })
  tree
}

test_that("an inadmissible lavaan node is kept as a leaf and not split", {
  for (method in c("score", "naive")) {
    tree <- grow_quietly(
      fit_lavaan_b,
      data = d_lavaan_b,
      control = semtree_control(method = method, max.depth = 2)
    )
    expect_identical(tree$caption, "TERMINAL")
    expect_identical(tree$term.reason, term_reason)
    expect_null(tree$rule)
    expect_false(is.null(tree$model))
    expect_false(is.null(tree$params_sd))
    expect_lt(tree$params[["y3~~y3"]], 0)
  }
})

test_that("the node is split again when the checks are switched off", {
  for (method in c("score", "naive")) {
    tree <- grow_quietly(
      fit_lavaan_b,
      data = d_lavaan_b,
      control = semtree_control(
        method = method,
        max.depth = 2,
        exclude.heywood = FALSE
      )
    )
    expect_identical(tree$rule$name, "g2")
    expect_null(tree$term.reason)
  }
})

test_that("a message names the node that is not split", {
  expect_output(
    semtree(
      fit_lavaan_b,
      data = d_lavaan_b,
      control = semtree_control(method = "score")
    ),
    "inadmissible; not split.",
    fixed = TRUE
  )
})

test_that("an inadmissible child of the root is a leaf (score)", {
  fit <- cfa("f =~ y1 + y2 + y3", data = d_lavaan, meanstructure = TRUE)
  tree <- grow_quietly(
    fit,
    data = d_lavaan,
    control = semtree_control(method = "score", max.depth = 2)
  )
  expect_identical(tree$rule$name, "g1")
  children <- list(tree$left_child, tree$right_child)
  is_b <- vapply(
    children,
    function(node) node$N == 400 && node$params[["y3~~y3"]] < 0,
    logical(1)
  )
  expect_identical(sum(is_b), 1L)
  node <- children[[which(is_b)]]
  expect_identical(node$caption, "TERMINAL")
  expect_identical(node$term.reason, term_reason)
})

test_that("a non-converged lavaan model fails checkModel()", {
  fit <- suppressWarnings(cfa(
    "f =~ y1 + y2 + y3",
    data = d_lavaan_b,
    control = list(iter.max = 1)
  ))
  expect_false(lavInspect(fit, "converged"))
  expect_false(checkModel(fit, semtree_control(exclude.heywood = FALSE)))
  expect_true(checkModel(
    fit,
    semtree_control(exclude.heywood = FALSE, check.convergence = FALSE)
  ))
})

# OpenMx: in g = 1, x1 correlates .8 with x2 and x3, which correlate .5, so
# the one-factor model has residual variance e1 = 1 - .8 * .8 / .5 < 0.
manifests <- c("x1", "x2", "x3")
heywood <- matrix(c(1, 0.8, 0.8, 0.8, 1, 0.5, 0.8, 0.5, 1), 3)
omx_cell <- function(n, mu, sigma, z) {
  x <- MASS::mvrnorm(n, mu, sigma, empirical = TRUE)
  colnames(x) <- manifests
  data.frame(x, z = z)
}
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

test_that("an inadmissible OpenMx node is kept as a leaf and not split", {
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
  expect_identical(fit_ok$output$status$code, 0L)
  expect_true(checkModel(fit_ok, semtree_control()))
  expect_false(suppressMessages(
    checkModel(
      fit_ok,
      semtree_control(exclude.code = 0, check.convergence = FALSE)
    )
  ))
})

test_that("hasConverged() warns and returns NA for an unrun OpenMx model", {
  expect_warning(
    expect_identical(hasConverged(omx_model), NA),
    "Could not check convergence"
  )
})

# The tests below make only the root model (N = 800) fail the check, so the
# children are admissible and every split method would split the root.
fit_lavaan <- cfa("f =~ y1 + y2 + y3", data = d_lavaan, meanstructure = TRUE)
is_root <- function(model) {
  inherits(model, "lavaan") && lavInspect(model, "nobs") == nrow(d_lavaan)
}

test_that("a failing node is not split with any split method", {
  check_model <- checkModel
  local_mocked_bindings(checkModel = function(model, control) {
    !is_root(model) && check_model(model, control)
  })
  for (method in c("naive", "fair", "fair3", "score")) {
    tree <- grow_quietly(
      fit_lavaan,
      data = d_lavaan,
      control = semtree_control(method = method, max.depth = 1)
    )
    expect_identical(tree$caption, "TERMINAL")
    expect_identical(tree$term.reason, term_reason)
  }
})

test_that("a non-converged node is a leaf unless check.convergence = FALSE", {
  has_converged <- hasConverged
  local_mocked_bindings(hasConverged = function(model) {
    !is_root(model) && has_converged(model)
  })
  for (method in c("naive", "score")) {
    tree <- grow_quietly(
      fit_lavaan,
      data = d_lavaan,
      control = semtree_control(
        method = method,
        max.depth = 1,
        exclude.heywood = FALSE
      )
    )
    expect_identical(tree$term.reason, term_reason)
    expect_null(tree$rule)

    tree <- grow_quietly(
      fit_lavaan,
      data = d_lavaan,
      control = semtree_control(
        method = method,
        max.depth = 1,
        exclude.heywood = FALSE,
        check.convergence = FALSE
      )
    )
    expect_identical(tree$rule$name, "g1")
  }
})

test_that("checkModel() handles OpenMx models without a status code", {
  expect_warning(
    expect_false(checkModel(omx_model, semtree_control())),
    "Could not check convergence"
  )
  expect_true(checkModel(
    omx_model,
    semtree_control(exclude.heywood = FALSE, check.convergence = FALSE)
  ))
  fit_na <- fit_omx
  fit_na@output$status$code <- NA
  expect_silent(checkModel(
    fit_na,
    semtree_control(exclude.heywood = FALSE, check.convergence = FALSE)
  ))
})
