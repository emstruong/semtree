# lavaan post-estimation switches (lavaan_fit_options, semtree_control(lavaan.fast))
# must leave every quantity semtree reads unchanged.

library(lavaan)

growth_syntax <- "I=~1*o1+1*o2+1*o3+1*o4+1*o5; S=~0*o1+1*o2+2*o3+3*o4+4*o5"

data(lgcm, package = "semtree", envir = environment())
lgcm_full <- lgcm
lgcm_full$agegroup <- as.factor(lgcm_full$agegroup)
lgcm_full$training <- as.factor(lgcm_full$training)
lgcm_full$noise <- as.factor(lgcm_full$noise)
lgcm_miss <- lgcm_full
set.seed(1234)
for (v in paste0("o", 1:5)) {
  lgcm_miss[[v]][stats::runif(nrow(lgcm_miss)) < 0.05] <- NA
}

lgcm_fit <- growth(growth_syntax, data = lgcm_full[, 1:5])
lgcm_fit_miss <- growth(growth_syntax, data = lgcm_miss[, 1:5], missing = "ml")
hs_fit <- cfa(
  "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6; speed =~ x7 + x8 + x9",
  data = HolzingerSwineford1939,
  meanstructure = TRUE
)

# refit `fit` from its own parTable, with extra lavaan options
refit_with <- function(fit, data, extra = list()) {
  fitfun <- getExportedValue("lavaan", fit@Options$model.type)
  pt <- lavaan::parTable(fit)
  do.call(
    "fitfun",
    c(
      list(quote(pt), data = quote(data), missing = fit@Options$missing),
      extra
    )
  )
}

node_summary <- function(fit) {
  list(
    coef = lavaan::coef(fit),
    loglik = lavaan::logLik(fit),
    converged = lavInspect(fit, "converged"),
    est = fit@Fit@est,
    scores = lavScores(fit),
    implied = lavInspect(fit, "implied"),
    vcov = fit@vcov$vcov,
    se = parameterEstimates(fit)$se
  )
}

# everything a tree reports, node by node
tree_rows <- function(tree) {
  fields <- c(
    "node_id",
    "N",
    "p",
    "lr",
    "caption",
    "rule",
    "params",
    "params_sd"
  )
  lapply(getNodeList(tree), .subset, fields)
}

grow <- function(fit, data, method, fast, ...) {
  ctl <- semtree_control(
    method = method,
    max.depth = 2,
    progress.bar = FALSE,
    lavaan.fast = fast
  )
  semtree(fit, data, control = ctl, ...)
}

test_that("helper returns only known, never-forbidden options", {
  known <- names(lavaan::lavOptions())
  forbidden <- c(
    "loglik",
    "implied",
    "h1",
    "check.gradient",
    "check.start",
    "check.post",
    "check.vcov",
    "se"
  )
  skipped <- lavaan_fit_options()
  expect_true(all(names(skipped) %in% known))
  expect_false(any(names(skipped) %in% forbidden))
  expect_identical(skipped, list(test = "none", baseline = FALSE))
  expect_identical(lavaan_fit_options(TRUE), skipped)
  expect_identical(lavaan_fit_options(FALSE), list())
  expect_identical(lavaan_fit_options(NULL), list())
})

test_that("option sets leave every read quantity identical per fit", {
  cases <- list(
    complete = list(fit = lgcm_fit, data = lgcm_full[, 1:5]),
    fiml = list(fit = lgcm_fit_miss, data = lgcm_miss[, 1:5]),
    cfa = list(
      fit = hs_fit,
      data = HolzingerSwineford1939[, paste0("x", 1:9)]
    )
  )
  for (case in cases) {
    ref <- refit_with(case$fit, case$data)
    alt <- refit_with(case$fit, case$data, lavaan_fit_options())
    expect_identical(node_summary(alt), node_summary(ref))
  }
})

test_that("call sites return the same values", {
  expect_equal(
    safeRunAndEvaluate(lgcm_fit),
    -2 * lavaan::logLik(lgcm_fit),
    tolerance = 1e-10
  )
  expect_equal(
    as.numeric(safeRunAndEvaluate(lgcm_fit)),
    3946.79931515405,
    tolerance = 1e-10
  )
  expect_equal(
    evaluateDataLikelihood(
      hs_fit,
      HolzingerSwineford1939[1:10, -(1:6)],
      loglik = "model"
    ),
    252.704946512928,
    tolerance = 1e-10
  )

  # lav_multigroup against the same multigroup fit with default options
  labelled <- cfa("visual =~ x1 + l2*x2 + l3*x3", data = HolzingerSwineford1939)
  s1 <- HolzingerSwineford1939[1:150, ]
  s2 <- HolzingerSwineford1939[151:301, ]
  fast_ll <- lav_multigroup(labelled, s1, s2, c("l2", "l3"))
  slow_ll <- local({
    local_mocked_bindings(lavaan_fit_options = function(...) list())
    lav_multigroup(labelled, s1, s2, c("l2", "l3"))
  })
  expect_identical(fast_ll, slow_ll)

  # exported fitSubmodels(return.models = TRUE) still returns full fits
  ctl <- semtree_control()
  ctl$sem.prog <- "lavaan"
  sub <- fitSubmodels(
    lgcm_fit,
    lgcm_full[1:200, 1:5],
    lgcm_full[201:400, 1:5],
    ctl,
    return.models = TRUE
  )
  expect_false(is.null(sub$model1@vcov$vcov))
  expect_true(is.numeric(lavaan::fitMeasures(sub$model1, "cfi")))
})

test_that("node models keep a compact call", {
  tmpl <- lavaan::lavaan(
    growth_syntax,
    data = lgcm_full[, 1:5],
    model.type = "lavaan",
    auto.var = TRUE,
    auto.fix.first = TRUE
  )
  tree <- semtree(
    tmpl,
    lgcm_full,
    control = semtree_control(max.depth = 0, progress.bar = FALSE)
  )
  expect_true(is.name(tree$model@call[[1]]))
  expect_true(is.name(tree$model@call$data))
  # a user template fitted with lavaan::lavaan() must not embed the
  # lavaan closure as call head
  expect_identical(tmpl@Options$model.type, "lavaan")
  fitfun <- lavaan::lavaan
  direct <- fitfun(lavaan::parTable(tmpl), data = lgcm_full)
  ratio <- length(serialize(tree$model, NULL)) /
    length(serialize(direct, NULL))
  expect_lt(abs(ratio - 1), 0.05)
})

test_that("trees are identical with and without lavaan.fast", {
  skip_on_cran()
  cases <- list(
    complete = list(fit = lgcm_fit, data = lgcm_full),
    fiml = list(fit = lgcm_fit_miss, data = lgcm_miss)
  )
  for (method in c("naive", "score")) {
    for (case in cases) {
      slow <- grow(case$fit, case$data, method, fast = FALSE)
      fast <- grow(case$fit, case$data, method, fast = TRUE)
      expect_identical(tree_rows(fast), tree_rows(slow))
    }
  }

  ref_score <- grow(lgcm_fit, lgcm_full, "score", fast = FALSE)
  expect_identical(ref_score$caption, "agegroup  in [ 0  ]")
  expect_length(tree_rows(ref_score), 5L)
  expect_equal(ref_score$p, 1.631123e-84, tolerance = 1e-6)
  ref_naive <- grow(lgcm_fit, lgcm_full, "naive", fast = FALSE)
  expect_equal(ref_naive$p, 4.250891e-264, tolerance = 1e-6)
})

test_that("local invariance trees are identical with lavaan.fast", {
  skip_on_cran()
  set.seed(345)
  n <- 600
  p1 <- factor(sample(c("retired", "in workforce", "unemployed"), n, TRUE))
  p2 <- factor(sample(c("north", "south"), n, TRUE))
  x <- MASS::mvrnorm(
    n = n,
    mu = rep(0, 4),
    Sigma = matrix(0.8, 4, 4) + diag(0.2, 4)
  )
  df <- data.frame(x + ifelse(p1 == "retired", 1, 0), p1, p2)
  names(df)[1:4] <- paste0("x", 1:4)
  inv_fit <- cfa("L =~ 1*x1+a*x2+b*x3+c*x4", df, meanstructure = TRUE)
  cons <- semtree.constraints(local.invariance = "a")
  slow <- grow(inv_fit, df, "naive", fast = FALSE, constraints = cons)
  fast <- grow(inv_fit, df, "naive", fast = TRUE, constraints = cons)
  expect_identical(tree_rows(fast), tree_rows(slow))
  expect_equal(slow$p, 9.86e-10, tolerance = 1e-2)
})

test_that("forests and variable importance are identical with lavaan.fast", {
  skip_on_cran()
  forest_with <- function(fast) {
    ctl <- semforest_control(
      num.trees = 3,
      control = semtree_control(
        method = "score",
        alpha = 1,
        max.depth = 2,
        progress.bar = FALSE,
        lavaan.fast = fast
      )
    )
    set.seed(7)
    suppressWarnings(semforest(lgcm_fit, lgcm_full, control = ctl))
  }
  slow <- forest_with(FALSE)
  fast <- forest_with(TRUE)
  expect_identical(
    lapply(fast$forest, tree_rows),
    lapply(slow$forest, tree_rows)
  )
  set.seed(8)
  vim_slow <- varimp(slow)
  set.seed(8)
  vim_fast <- varimp(fast)
  expect_identical(vim_fast$importance, vim_slow$importance)

  # loglik = "model" refits keep lavaan's post-checks: same warnings too
  model_loglik <- function(forest) {
    forest$control$semtree.control$loglik <- "model"
    set.seed(8)
    vim <- evaluate_promise(varimp(forest))
    list(importance = vim$result$importance, warnings = vim$warnings)
  }
  expect_identical(model_loglik(fast), model_loglik(slow))
})

test_that("fast node models keep SEs but have no fit measures", {
  tree <- grow(lgcm_fit, lgcm_full, "score", fast = TRUE)
  expect_error(
    lavaan::fitMeasures(tree$model),
    "fit measures not available",
    fixed = TRUE
  )
  expect_false(is.null(parameterEstimates(tree$model)$se))
})

test_that("lavaan.fast is validated, printed and optional", {
  expect_error(
    semtree_control(lavaan.fast = NA),
    "!is.na(lavaan.fast) is not TRUE",
    fixed = TRUE
  )
  expect_error(
    semtree_control(lavaan.fast = "yes"),
    "is.logical(lavaan.fast) is not TRUE",
    fixed = TRUE
  )
  expect_output(
    print(semtree_control(lavaan.fast = TRUE)),
    "lavaan fast node fits",
    fixed = TRUE
  )
  ctl <- semtree_control(max.depth = 1, progress.bar = FALSE)
  ctl$lavaan.fast <- NULL
  tree <- semtree(lgcm_fit, lgcm_full, control = ctl)
  expect_s3_class(tree, "semtree")
})
