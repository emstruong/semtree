skip_on_cran()
library(lavaan)
library(OpenMx)

set.seed(1)
n <- 400
z <- rnorm(n)
w <- z + rnorm(n, sd = 0.3)
y <- rnorm(n, 0.8 * (z > 0))
x2 <- rnorm(n)
complete <- data.frame(y = y, x2 = x2, z = z, w = w)
lav_model <- "y ~~ y; y ~ 1; x2 ~~ x2; x2 ~ 1"
ctrl <- semtree_control(method = "score", max.depth = 1)

partly_missing <- complete
partly_missing$y[sample(n, 40)] <- NA
partly_missing$x2[sample(n, 20)] <- NA
partly_missing$y[1:5] <- NA
partly_missing$x2[1:5] <- NA

test_that("lavaan listwise deletion: scores are matched to cases", {
  fit <- lavaan(lav_model, data = partly_missing)
  tree <- semtree(fit, data = partly_missing, control = ctrl)
  expect_equal(tree$rule$name, "z")
  expect_lt(tree$p, 0.001)
})

test_that("lavaan FIML with cases empty on all model variables", {
  fit <- suppressWarnings(lavaan(
    lav_model,
    data = partly_missing,
    missing = "ml"
  ))
  tree <- suppressWarnings(semtree(fit, data = partly_missing, control = ctrl))
  expect_equal(tree$rule$name, "z")
  expect_lt(tree$p, 0.001)
})

mx_model <- mxModel(
  "m",
  type = "RAM",
  manifestVars = c("y", "x2"),
  mxPath(
    c("y", "x2"),
    arrows = 2,
    free = TRUE,
    values = 1,
    labels = c("v_y", "v_x2")
  ),
  mxPath("one", c("y", "x2"), free = TRUE, labels = c("m_y", "m_x2")),
  mxData(partly_missing, type = "raw")
)
mx_fit <- mxRun(mx_model, silent = TRUE)

test_that("OpenMx FIML scores equal numerical casewise gradients", {
  info <- OpenMx_scores_input(mx_fit, semtree_control(method = "score"))
  scores <- mxScores(
    mx_fit,
    control = c(semtree_control(method = "score"), list(scores_info = info))
  )
  gradients <- suppressMessages(imxRowGradients(mx_fit)) / -2
  used <- stats::complete.cases(scores)
  expect_equal(sum(used), n - 5)
  expect_equal(unname(scores[used, ]), gradients[used, ], tolerance = 1e-6)
})

test_that("OpenMx FIML and lavaan FIML trees agree", {
  lav_fit <- suppressWarnings(lavaan(
    "y ~~ v_y*y; y ~ m_y*1; x2 ~~ v_x2*x2; x2 ~ m_x2*1",
    data = partly_missing,
    missing = "ml"
  ))
  lav_tree <- suppressWarnings(semtree(
    lav_fit,
    data = partly_missing,
    control = ctrl
  ))
  mx_tree <- semtree(mx_fit, data = partly_missing, control = ctrl)
  expect_equal(mx_tree$caption, lav_tree$caption)
  expect_equal(mx_tree$p, lav_tree$p, tolerance = 1e-3)
})

test_that("OpenMx models with definition variables and missing model variables are refused", {
  d <- data.frame(y = complete$y, x = complete$x2, z = complete$z)
  d$y[1:10] <- NA
  def_model <- mxModel(
    "def",
    type = "RAM",
    manifestVars = "y",
    mxPath("y", arrows = 2, free = TRUE, values = 1, labels = "v_y"),
    mxPath("one", "y", free = FALSE, labels = "data.x"),
    mxData(d, type = "raw")
  )
  def_fit <- mxRun(def_model, silent = TRUE)
  expect_output(
    try(
      semtree(def_fit, data = d, predictors = "z", control = ctrl),
      silent = TRUE
    ),
    "definition variables"
  )
})
