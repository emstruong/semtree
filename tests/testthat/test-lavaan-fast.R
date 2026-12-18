# lavaan post-estimation switches (lavaan_fit_options, semtree_control(lavaan.fast))
# must leave every quantity semtree reads unchanged.

library(lavaan)

growth_syntax <- "I=~1*o1+1*o2+1*o3+1*o4+1*o5; S=~0*o1+1*o2+2*o3+3*o4+4*o5"

lgcm_data <- function() {
  data(lgcm, package = "semtree", envir = environment())
  lgcm$agegroup <- as.factor(lgcm$agegroup)
  lgcm$training <- as.factor(lgcm$training)
  lgcm$noise <- as.factor(lgcm$noise)
  lgcm
}

lgcm_missing_data <- function() {
  d <- lgcm_data()
  set.seed(1234)
  for (v in paste0("o", 1:5)) {
    d[[v]][stats::runif(nrow(d)) < 0.05] <- NA
  }
  d
}

lgcm_full <- lgcm_data()
lgcm_miss <- lgcm_missing_data()
lgcm_fit <- growth(growth_syntax, data = lgcm_full[, 1:5])
lgcm_fit_miss <- growth(growth_syntax, data = lgcm_miss[, 1:5], missing = "ml")
hs_fit <- cfa(
  "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6; speed =~ x7 + x8 + x9",
  data = HolzingerSwineford1939,
  meanstructure = TRUE
)

# refit `fit` from its own parTable, with extra lavaan options
refit_with <- function(fit, data, extra = list(), ...) {
  fitfun <- getExportedValue("lavaan", fit@Options$model.type)
  pt <- lavaan::parTable(fit)
  do.call(
    "fitfun",
    c(
      list(quote(pt), data = quote(data), missing = fit@Options$missing),
      list(...),
      extra
    )
  )
}

fit_summary <- function(fit) {
  list(
    coef = coef(fit),
    loglik = logLik(fit),
    converged = lavInspect(fit, "converged"),
    est = fit@Fit@est,
    scores = lavScores(fit),
    implied = lavInspect(fit, "implied")
  )
}

node_summary <- function(fit) {
  c(
    fit_summary(fit),
    list(vcov = fit@vcov$vcov, se = parameterEstimates(fit)$se)
  )
}

# recursive collector of everything a tree reports
tree_rows <- function(node) {
  row <- list(list(
    node_id = node$node_id,
    N = node$N,
    p = node$p,
    lr = node$lr,
    caption = node$caption,
    rule = node$rule,
    params = node$params,
    params_sd = node$params_sd
  ))
  if (isTRUE(node$caption != "TERMINAL") && !is.null(node$left_child)) {
    c(row, tree_rows(node$left_child), tree_rows(node$right_child))
  } else {
    row
  }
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
    "check.vcov"
  )
  sets <- list(
    lavaan_fit_options("discarded"),
    lavaan_fit_options("refit"),
    lavaan_fit_options("node", fast = TRUE),
    lavaan_fit_options("node", fast = FALSE)
  )
  for (s in sets) {
    expect_true(all(names(s) %in% known))
    expect_false(any(names(s) %in% forbidden))
  }
  expect_false("se" %in% names(lavaan_fit_options("node", fast = TRUE)))
  expect_identical(lavaan_fit_options("node", fast = FALSE), list())
  expect_identical(lavaan_fit_options("node", fast = NULL), list())
  expect_length(lavaan_fit_options("discarded"), 3L)
  expect_false("se" %in% names(lavaan_fit_options("refit")))
})

test_that("under-identification warns unless se is skipped (discarded)", {
  # x3 uncorrelated with x1 and x2: information matrix is singular
  set.seed(2)
  underid_cov <- diag(3)
  underid_cov[1, 2] <- underid_cov[2, 1] <- .5
  underid <- as.data.frame(
    MASS::mvrnorm(100, rep(0, 3), underid_cov, empirical = TRUE)
  )
  names(underid) <- paste0("x", 1:3)
  fit_with <- function(set) {
    warned <- character(0)
    fit <- withCallingHandlers(
      do.call(cfa, c(list("f =~ x1 + x2 + x3", data = underid), set)),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(fit = fit, warned = paste(warned, collapse = " "))
  }
  vcov_warning <- "Could not compute standard errors"
  user_visible <- list(
    refit = lavaan_fit_options("refit"),
    node = lavaan_fit_options("node", fast = FALSE),
    node_fast = lavaan_fit_options("node", fast = TRUE)
  )
  for (set in user_visible) {
    res <- fit_with(set)
    expect_true(grepl(vcov_warning, res$warned, fixed = TRUE))
    expect_identical(res$fit@vcov$se, "standard")
  }
  # documented trade-off: discarded fits compute no vcov, so no signal
  res <- fit_with(lavaan_fit_options("discarded"))
  expect_false(grepl(vcov_warning, res$warned, fixed = TRUE))
  expect_identical(res$fit@vcov$se, "none")
})

test_that("failed and inadmissible fits stay visible under every option set", {
  # loading of y1 must exceed 1: its residual variance turns negative
  set.seed(42)
  heywood_cov <- 2 * matrix(c(1, .8, .8, .8, 1, .4, .8, .4, 1), 3)
  heywood <- as.data.frame(
    MASS::mvrnorm(100, rep(0, 3), heywood_cov, empirical = TRUE)
  )
  names(heywood) <- paste0("y", 1:3)
  one_factor <- "F =~ y1 + y2 + y3"
  sets <- list(
    discarded = lavaan_fit_options("discarded"),
    refit = lavaan_fit_options("refit"),
    node = lavaan_fit_options("node", fast = FALSE),
    node_fast = lavaan_fit_options("node", fast = TRUE)
  )
  for (set in sets) {
    expect_warning(
      inadmissible <- do.call(cfa, c(list(one_factor, data = heywood), set)),
      "variances are negative",
      fixed = TRUE
    )
    # lavInspect() reruns the post-check and repeats its warning
    expect_false(suppressWarnings(lavInspect(inadmissible, "post.check")))
    expect_true(lavInspect(inadmissible, "converged"))

    unconverged <- suppressWarnings(do.call(
      cfa,
      c(
        list(one_factor, data = heywood, control = list(iter.max = 2)),
        set
      )
    ))
    expect_false(lavInspect(unconverged, "converged"))
  }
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
    for (purpose in c("discarded", "refit")) {
      alt <- refit_with(case$fit, case$data, lavaan_fit_options(purpose))
      expect_identical(fit_summary(alt), fit_summary(ref))
    }
    alt <- refit_with(
      case$fit,
      case$data,
      lavaan_fit_options("node", fast = TRUE)
    )
    expect_identical(node_summary(alt), node_summary(ref))
  }
})

test_that("node option set is neutral for an ordinal WLSMV model", {
  hs <- HolzingerSwineford1939
  for (v in paste0("x", 1:6)) {
    hs[[v]] <- cut(
      hs[[v]],
      stats::quantile(hs[[v]], c(0, .3, .6, 1)),
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  ord <- paste0("x", 1:6)
  base <- cfa(
    "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6",
    data = hs,
    ordered = ord,
    estimator = "WLSMV"
  )
  pt <- parTable(base)
  fit_ord <- function(extra) {
    do.call(
      cfa,
      c(list(pt, data = hs, ordered = ord, estimator = "WLSMV"), extra)
    )
  }
  ref <- fit_ord(list())
  alt <- fit_ord(lavaan_fit_options("node", fast = TRUE))
  expect_identical(coef(alt), coef(ref))
  expect_identical(parameterEstimates(alt)$se, parameterEstimates(ref)$se)
  expect_identical(alt@vcov$vcov, ref@vcov$vcov)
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
    Sigma = matrix(.8, 4, 4) + diag(.2, 4)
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
    warned <- character(0)
    set.seed(8)
    vim <- withCallingHandlers(
      varimp(forest),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(importance = vim$importance, warnings = warned)
  }
  expect_identical(model_loglik(fast), model_loglik(slow))
})

test_that("fast node models keep SEs but have no fit measures", {
  tree <- grow(lgcm_fit, lgcm_full, "score", fast = TRUE)
  expect_error(lavaan::fitMeasures(tree$model))
  expect_false(is.null(parameterEstimates(tree$model)$se))
})

test_that("lavaan.fast is validated, printed and optional", {
  expect_error(semtree_control(lavaan.fast = NA))
  expect_error(semtree_control(lavaan.fast = "yes"))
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
