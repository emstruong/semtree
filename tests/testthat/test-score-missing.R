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

missing_covariate <- complete
missing_covariate$z[1:50] <- NA

test_that("covariate with missing values: tested on observed cases", {
  fit <- lavaan(lav_model, data = missing_covariate)
  expect_output(
    {
      tree <- semtree(
        fit,
        data = missing_covariate,
        predictors = "z",
        control = ctrl
      )
    },
    "Predictors with missing values: z"
  )
  expect_equal(tree$rule$name, "z")
  # cases missing on the split variable are dropped by default
  expect_equal(tree$left_child$N + tree$right_child$N, n - 50)
})

test_that("use.all is refused for lavaan models only with missing predictors", {
  fit <- lavaan(lav_model, data = missing_covariate)
  use_all <- semtree_control(method = "score", max.depth = 1, use.all = TRUE)
  expect_error(semtree(fit, data = missing_covariate, control = use_all))
  fit <- lavaan(lav_model, data = complete)
  tree <- semtree(fit, data = complete, control = use_all)
  expect_equal(tree$rule$name, "z")
})

test_that("covariate missing only on listwise-deleted cases equals the complete-case analysis", {
  set.seed(1)
  n <- 400
  z <- rnorm(n)
  y <- rnorm(n, 0.8 * (z > 0))
  x2 <- rnorm(n)
  y[1:30] <- NA
  z[1:10] <- NA
  d <- data.frame(y = y, x2 = x2, z = z)
  tree <- semtree(lavaan(lav_model, data = d), data = d, control = ctrl)
  cc <- d[stats::complete.cases(d), ]
  tree_cc <- semtree(lavaan(lav_model, data = cc), data = cc, control = ctrl)
  expect_equal(tree$caption, tree_cc$caption)
  expect_equal(tree$p, tree_cc$p)
  expect_equal(tree$lr, tree_cc$lr)
})

test_that("a covariate with missing values is tested on re-centred node scores with OPG", {
  set.seed(3)
  n <- 400
  z <- rnorm(n)
  y <- rnorm(n, 0.4 * (z > 0))
  x2 <- rnorm(n)
  y[sample(n, 40)] <- NA
  z[1:100] <- NA
  d <- data.frame(y = y, x2 = x2, z = z)
  fit <- lavaan(lav_model, data = d, missing = "ml")
  opg_ctrl <- semtree_control(
    method = "score",
    max.depth = 1,
    min.N = 20,
    min.bucket = 10,
    strucchange.to = 0.85
  )
  tree <- semtree(fit, data = d, predictors = "z", control = opg_ctrl)
  observed <- !is.na(d$z)
  scores <- lavScores(fit, remove.empty.cases = FALSE)[observed, ]
  scores <- sweep(scores, 2, colMeans(scores))
  index <- order(d$z[observed])
  scus <- gefp_semtree(
    x = fit,
    order.by = d$z[observed][index],
    vcov = NULL,
    scores = scores[index, ],
    decorrelate = TRUE,
    sandwich = FALSE
  )
  expected <- sctest_continuous(
    cov_sort = d$z[observed][index],
    scus = scus,
    from = opg_ctrl$strucchange.from,
    to = opg_ctrl$strucchange.to,
    min.bucket = opg_ctrl$min.bucket
  )
  expect_equal(tree$p, expected$p.value)
})

test_that("a sparsely observed covariate is skipped, not the whole node", {
  sparse <- missing_covariate
  sparse$z[-(1:4)] <- NA
  fit <- lavaan(lav_model, data = sparse)
  expect_output(
    {
      tree <- semtree(fit, data = sparse, control = ctrl)
    },
    "Skipping the score test of z"
  )
  expect_equal(tree$rule$name, "w")
})

test_that("cases missing on the split variable are routed by surrogates", {
  fit <- lavaan(lav_model, data = missing_covariate)
  surrogate_ctrl <- semtree_control(
    method = "score",
    max.depth = 1,
    num_surrogates = 1
  )
  tree <- semtree(
    fit,
    data = missing_covariate,
    predictors = c("z", "w"),
    control = surrogate_ctrl
  )
  expect_equal(tree$left_child$N + tree$right_child$N, n)
  leaf <- traverse(tree, missing_covariate[1:50, ])
  goes_right <- missing_covariate$w[1:50] > tree$rule_surrogates[[1]]$value
  expect_equal(leaf == tree$right_child$node_id, goes_right)
})
