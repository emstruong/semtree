# Permutation (conditional inference) score tests:
# semtree_control(score.test = "permutation")

skip_on_cran()
skip_if_not_installed("coin")

library(semtree)
library(lavaan)

# the bivariate fixture ties grp1 and x2 at p = 1/(B + 1); muffle only that
# warning where the test is about something else (it is tested on its own)
muffle_tie_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (
        stringr::str_detect(
          conditionMessage(w),
          stringr::fixed("tied at the best p-value")
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# ---- shared fixtures: linear growth curve model on lgcm ----

data(lgcm)
lgcm_model <- "
  i =~ 1*o1 + 1*o2 + 1*o3 + 1*o4 + 1*o5
  s =~ 0*o1 + 1*o2 + 2*o3 + 3*o4 + 4*o5
  i ~ 1
  s ~ 1
  o1 ~ 0*1
  o2 ~ 0*1
  o3 ~ 0*1
  o4 ~ 0*1
  o5 ~ 0*1
"
lgcm_fit <- lavaan::growth(lgcm_model, data = lgcm)
lgcm_n <- lavaan::nobs(lgcm_fit)
lgcm_scores <- lavaan::lavScores(lgcm_fit)
colnames(lgcm_scores) <- unique(names(lavaan::coef(lgcm_fit)))
lgcm_vcov <- semtree:::vcov_semtree.lavaan(lgcm_fit) * lgcm_n
lgcm_root <- lgcm_vcov |> solve() |> strucchange::root.matrix()

# covariate sorted and its cumulative score process, as in ScoreSplit()
sorted_process <- function(covariate) {
  index <- order(covariate)
  list(
    cov_sort = covariate[index],
    scus = semtree:::gefp_semtree(
      x = lgcm_fit,
      order.by = covariate[index],
      vcov = lgcm_root,
      scores = lgcm_scores[index, , drop = FALSE],
      decorrelate = TRUE,
      sandwich = FALSE,
      parm = NULL
    )
  )
}

# conditional quadratic form of the decorrelated score rows split after k
hand_quadratic_at <- function(scus, k) {
  h <- semtree:::permuted_scores(scus)
  n <- NROW(h)
  hc <- scale(h, center = TRUE, scale = FALSE)
  v <- crossprod(hc) / (n - 1) * k * (n - k) / n
  w <- colSums(hc[seq_len(k), , drop = FALSE])
  drop(t(w) %*% solve(v) %*% w)
}

# OPG-metric maxLM at the split after k (rowSums of the asymptotic CSP2)
hand_opg_lm_at <- function(scus, k) {
  h <- semtree:::permuted_scores(scus)
  n <- NROW(h)
  w <- colSums(h[seq_len(k), , drop = FALSE])
  drop(t(w) %*% solve(crossprod(h) * k * (n - k) / n^2) %*% w)
}

# Monte Carlo p-value b/B, or 1/(B + 1) for b = 0
expect_monte_carlo_p <- function(p, nresample) {
  expect_true(p > 0)
  on_grid <- isTRUE(all.equal(p * nresample, round(p * nresample)))
  expect_true(on_grid || isTRUE(all.equal(p, 1 / (nresample + 1))))
}

control_list <- function(...) {
  utils::modifyList(
    list(
      permutation.nresample = 999L,
      min.bucket = 0,
      strucchange.from = 0.15,
      strucchange.to = 0.85
    ),
    list(...)
  )
}

# ---- 1. control defaults and validation ----

test_that("semtree_control has asymptotic defaults and validates input", {
  ctrl <- semtree_control()
  expect_identical(ctrl$score.test, "asymptotic")
  expect_identical(ctrl$permutation.teststat, "quadratic")
  expect_identical(ctrl$permutation.nresample, 9999L)

  quiet_error <- function(...) {
    expect_error(utils::capture.output(semtree_control(...)))
  }
  quiet_error(permutation.teststat = "max")
  quiet_error(permutation.teststat = "scalar")
  quiet_error(permutation.teststat = c("maximum", "quadratic"))
  quiet_error(permutation.teststat = c(a = "maximum", a = "quadratic"))
  quiet_error(permutation.nresample = 0)
  quiet_error(permutation.nresample = 2.5)
  quiet_error(permutation.nresample = c(9, 99))
  quiet_error(score.test = "exact")

  expect_no_warning(semtree:::checkControl(
    semtree_control(permutation.nresample = 999)
  ))
  expect_true(semtree:::checkControl(semtree_control(
    score.test = "permutation",
    permutation.teststat = c("maximum", x2 = "quadratic")
  )))
})

# ---- 2. unknown covariate names ----

test_that("unknown covariate names in permutation.teststat are an error", {
  ctrl <- semtree_control(
    method = "score",
    score.test = "permutation",
    permutation.teststat = c(nope = "maximum")
  )
  expect_output(
    expect_error(semtree(lgcm_fit, data = lgcm, control = ctrl)),
    "nope"
  )
})

# ---- 3.-8. engines ----

test_that("metric permutation test is the conditional maxLM", {
  set.seed(10)
  metric <- sorted_process(rnorm(lgcm_n))

  set.seed(1)
  quad <- semtree:::sctest_continuous_permutation(
    metric$cov_sort,
    metric$scus,
    from = 0.15,
    to = 0.85,
    min.bucket = 0,
    teststat = "quadratic",
    nresample = 999L
  )
  expect_equal(quad$statistic, 18.31001, tolerance = 1e-4)
  expect_equal(quad$cutpoint, -0.8657028, tolerance = 1e-6)
  expect_equal(quad$statistic, hand_quadratic_at(metric$scus, quad$index))
  expect_equal(
    quad$statistic * lgcm_n / (lgcm_n - 1),
    hand_opg_lm_at(metric$scus, quad$index),
    tolerance = 1e-5
  )
  expect_monte_carlo_p(quad$p.value, 999)

  set.seed(1)
  maxi <- semtree:::sctest_continuous_permutation(
    metric$cov_sort,
    metric$scus,
    from = 0.15,
    to = 0.85,
    min.bucket = 0,
    teststat = "maximum",
    nresample = 999L
  )
  expect_equal(maxi$statistic, 2.626982, tolerance = 1e-5)
  expect_identical(maxi$index, 288L)
  expect_monte_carlo_p(maxi$p.value, 999)

  # par.contrib: asymptotic formula at the permutation cut point
  asym <- semtree:::sctest_continuous(
    metric$cov_sort,
    metric$scus,
    0.15,
    0.85,
    0
  )
  expect_identical(names(quad$par.contrib), names(asym$par.contrib))
})

test_that("metric permutation test only evaluates realizable splits", {
  noise <- sorted_process(lgcm$noise)
  set.seed(1)
  test <- semtree:::sctest_continuous_permutation(
    noise$cov_sort,
    noise$scus,
    from = 0.15,
    to = 0.85,
    min.bucket = 0,
    teststat = "quadratic",
    nresample = 999L
  )
  expect_equal(test$statistic, 12.86757, tolerance = 1e-4)
  expect_equal(test$cutpoint, 0.5)
  expect_identical(sum(noise$cov_sort <= test$cutpoint), 210L)
})

test_that("metric and ordinal engines reproduce libcoin's maxstat", {
  skip_if_not_installed("libcoin")
  set.seed(3)
  cases <- list(
    metric_ties = sorted_process(round(rnorm(lgcm_n), 1)),
    ordinal = sorted_process(factor(sample(1:6, lgcm_n, TRUE), ordered = TRUE))
  )
  for (case in cases) {
    values <- as.numeric(case$cov_sort)
    codes <- match(values, unique(values))
    for (teststat in c("quadratic", "maximum")) {
      ours <- semtree:::maxstat_permutation(
        codes,
        case$scus,
        lower = 40,
        upper = lgcm_n - 40,
        teststat = teststat,
        nresample = 99L
      )
      theirs <- libcoin::LinStatExpCov(
        X = codes,
        Y = semtree:::permuted_scores(case$scus),
        nresample = 99L
      ) |>
        libcoin::doTest(teststat = teststat, ordered = TRUE, minbucket = 40)
      expect_equal(ours$statistic, theirs$TestStatistic, tolerance = 1e-10)
      expect_identical(ours$index, as.integer(theirs$index))
    }
  }
})

test_that("metric admissible range is the one of sctest_continuous()", {
  # only one realizable cut, after 45 of 400 cases: inside [from * n, to * n]
  # for from = 0.1, outside for from = 0.15
  one_cut <- sorted_process(as.numeric(seq_len(lgcm_n) > 45))
  run <- function(from, to) {
    semtree:::sctest_continuous_permutation(
      one_cut$cov_sort,
      one_cut$scus,
      from = from,
      to = to,
      min.bucket = 0,
      teststat = "quadratic",
      nresample = 99L
    )
  }
  asym <- semtree:::sctest_continuous(
    one_cut$cov_sort,
    one_cut$scus,
    0.1,
    0.85,
    0
  )
  inside <- run(0.1, 0.85)
  expect_false(is.na(inside$statistic))
  expect_equal(inside$cutpoint, asym$cutpoint)
  expect_true(is.na(run(0.15, 0.85)$statistic))
})

test_that("asymmetric admissible ranges are passed to libcoin exactly", {
  set.seed(3)
  ties <- sorted_process(round(rnorm(lgcm_n), 1))
  values <- as.numeric(ties$cov_sort)
  codes <- match(values, unique(values))
  n_left <- cumsum(tabulate(codes))
  for (range in list(c(60, 300), c(150, 160), c(0, lgcm_n))) {
    set.seed(1)
    test <- semtree:::maxstat_permutation(
      codes,
      ties$scus,
      lower = range[1],
      upper = range[2],
      teststat = "quadratic",
      nresample = 99L
    )
    admissible <- which(
      n_left >= range[1] & n_left <= range[2] & n_left < lgcm_n
    )
    by_hand <- n_left[admissible] |>
      vapply(\(k) hand_quadratic_at(ties$scus, k), numeric(1))
    expect_equal(test$statistic, max(by_hand))
    expect_identical(test$index, admissible[which.max(by_hand)])
    expect_monte_carlo_p(test$p.value, 99)
  }
})

test_that("Monte Carlo p-values of 0 become 1 / (B + 1), others verbatim", {
  expect_identical(semtree:::monte_carlo_p_value(0, 99L), 1 / 100)
  expect_identical(semtree:::monte_carlo_p_value(1 / 99, 99L), 1 / 99)
  expect_identical(semtree:::monte_carlo_p_value(0.5, 9999L), 0.5)
  expect_identical(semtree:::monte_carlo_p_value(1, 9999L), 1)

  # a strong split: b = 0, so p is the floor for libcoin and coin alike
  strong <- sorted_process(as.numeric(lgcm$agegroup))
  set.seed(1)
  metric <- semtree:::sctest_continuous_permutation(
    strong$cov_sort,
    strong$scus,
    0.15,
    0.85,
    0,
    "quadratic",
    99L
  )
  expect_identical(metric$p.value, 1 / 100)
  dummy <- sorted_process(factor(lgcm$agegroup))
  set.seed(1)
  categorical <- semtree:::sctest_permutation(
    "dummy",
    "quadratic",
    dummy$cov_sort,
    dummy$scus,
    control_list(permutation.nresample = 99L)
  )
  expect_identical(categorical$p.value, 1 / 100)
})

test_that("dummy permutation test is coin's independence_test", {
  dummy <- sorted_process(factor(lgcm$training))
  h <- semtree:::permuted_scores(dummy$scus)
  g <- droplevels(dummy$cov_sort)
  asym <- semtree:::sctest_dummy(dummy$cov_sort, dummy$scus, 0)

  for (teststat in c("quadratic", "maximum")) {
    set.seed(2)
    test <- semtree:::sctest_permutation(
      "dummy",
      teststat,
      dummy$cov_sort,
      dummy$scus,
      control_list()
    )
    coin_stat <- coin::independence_test(h ~ g, teststat = teststat) |>
      coin::statistic() |>
      as.numeric()
    expect_equal(test$statistic, coin_stat)
    expect_identical(test$cutpoint, asym$cutpoint)
    expect_identical(test$par.contrib, asym$par.contrib)
    expect_monte_carlo_p(test$p.value, 999)
  }
  set.seed(2)
  quad <- semtree:::sctest_permutation(
    "dummy",
    "quadratic",
    dummy$cov_sort,
    dummy$scus,
    control_list()
  )
  expect_equal(quad$statistic, 24.2406, tolerance = 1e-4)
  set.seed(2)
  maxi <- semtree:::sctest_permutation(
    "dummy",
    "maximum",
    dummy$cov_sort,
    dummy$scus,
    control_list()
  )
  expect_equal(maxi$statistic, 3.261243, tolerance = 1e-5)
})

test_that("multinomial permutation test keeps the partition search", {
  set.seed(3)
  covariate <- factor(sample(c("a", "b", "c"), lgcm_n, replace = TRUE))
  multi <- sorted_process(covariate)
  asym <- semtree:::sctest_multinomial(
    covariate,
    "f3",
    0,
    lgcm_fit,
    lgcm_root,
    lgcm_scores,
    NULL,
    1,
    multi$cov_sort,
    multi$scus
  )
  set.seed(4)
  test <- semtree:::sctest_permutation(
    level = "multinomial",
    teststat = "quadratic",
    cov_sort = multi$cov_sort,
    scus = multi$scus,
    control = control_list(),
    covariate = covariate,
    cov_name = "f3",
    model = lgcm_fit,
    vcov = lgcm_root,
    scores = lgcm_scores,
    parm = NULL,
    cur_col = 1
  )
  expect_identical(test$best_partition, asym$best_partition)
  expect_identical(test$btn.matrix, asym$btn.matrix)
  expect_identical(test$cutpoint, asym$cutpoint)
  h <- semtree:::permuted_scores(multi$scus)
  g <- droplevels(multi$cov_sort)
  coin_stat <- coin::independence_test(h ~ g, teststat = "quadratic") |>
    coin::statistic() |>
    as.numeric()
  expect_equal(test$statistic, coin_stat)
})

test_that("ordinal permutation test is the conditional maxLMo", {
  set.seed(5)
  ordinal <- sorted_process(factor(sample(1:6, lgcm_n, TRUE), ordered = TRUE))
  set.seed(1)
  test <- semtree:::sctest_ordinal_permutation(
    ordinal$cov_sort,
    ordinal$scus,
    min.bucket = 0,
    teststat = "quadratic",
    nresample = 999L
  )
  expect_true(test$cutpoint %in% levels(ordinal$cov_sort))
  n_left <- sum(as.integer(ordinal$cov_sort) <= as.integer(test$cutpoint))
  expect_equal(
    test$statistic * lgcm_n / (lgcm_n - 1),
    hand_opg_lm_at(ordinal$scus, n_left),
    tolerance = 1e-5
  )
})

test_that("no admissible split gives statistic NA and p-value 1", {
  big <- lgcm_n / 2 + 1
  metric <- sorted_process(lgcm$noise + seq_len(lgcm_n) / 1000)
  ordinal <- sorted_process(ordered(lgcm$agegroup))
  dummy <- sorted_process(factor(lgcm$training))
  results <- list(
    semtree:::sctest_continuous_permutation(
      metric$cov_sort,
      metric$scus,
      0.15,
      0.85,
      big,
      "quadratic",
      99L
    ),
    semtree:::sctest_ordinal_permutation(
      ordinal$cov_sort,
      ordinal$scus,
      big,
      "maximum",
      99L
    ),
    semtree:::sctest_permutation(
      "dummy",
      "quadratic",
      dummy$cov_sort,
      dummy$scus,
      control_list(min.bucket = big)
    )
  )
  for (result in results) {
    expect_true(is.na(result$statistic))
    expect_identical(result$p.value, 1)
  }
})

test_that("permutation.teststat is resolved per covariate", {
  mixed <- c("maximum", x2 = "quadratic")
  expect_identical(semtree:::permutation_teststat_for("x2", mixed), "quadratic")
  expect_identical(semtree:::permutation_teststat_for("x1", mixed), "maximum")
  expect_identical(
    semtree:::permutation_teststat_for("x1", c(x2 = "maximum")),
    "quadratic"
  )
  expect_identical(
    semtree:::permutation_teststat_for("x1", "maximum"),
    "maximum"
  )
})

test_that("non-default nresample gives p-values on the 1/B grid", {
  set.seed(10)
  metric <- sorted_process(rnorm(lgcm_n))
  set.seed(1)
  test <- semtree:::sctest_continuous_permutation(
    metric$cov_sort,
    metric$scus,
    0.15,
    0.85,
    0,
    "quadratic",
    99L
  )
  expect_monte_carlo_p(test$p.value, 99)
})

# ---- 9. toy trees of test-score-tests.R ----

toy_control <- function(teststat) {
  semtree_control(
    method = "score",
    max.depth = 1,
    min.N = 40,
    min.bucket = 20,
    score.test = "permutation",
    permutation.teststat = teststat,
    permutation.nresample = 199
  )
}

toy_tree <- function(df, teststat) {
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)
  set.seed(1)
  semtree(model, data = df, control = toy_control(teststat))
}

noise <- rep(seq(-1, 1, length.out = 25), times = 4)

for (teststat in c("quadratic", "maximum")) {
  test_that(paste("permutation", teststat, "finds the toy splits"), {
    weather <- factor(rep(
      c("lightning", "rain", "sunshine", "snow"),
      each = 25
    ))
    unordered <- data.frame(
      x = noise + ifelse(weather %in% c("rain", "sunshine"), 20, 0),
      var_unordered = weather
    ) |>
      toy_tree(teststat)
    selected <- as.character(unordered$rule$value)
    expect_equal(unordered$rule$relation, "%in%")
    expect_true(
      setequal(selected, c("lightning", "snow")) ||
        setequal(selected, c("rain", "sunshine"))
    )

    group <- ordered(rep(c("A", "B", "C", "D"), each = 25))
    ordinal <- data.frame(
      x = noise + ifelse(group >= "C", 10, 0),
      var_ordered = group
    ) |>
      toy_tree(teststat)
    expect_equal(ordinal$rule$value, "B")
    expect_equal(ordinal$rule$relation, ">")

    predictor <- seq(-10, 10, length.out = 100)
    metric_noise <- rep(seq(-1, 1, length.out = 50), times = 2)
    metric <- data.frame(
      x = metric_noise + ifelse(predictor >= 0, 10, 0),
      var_metric = predictor
    ) |>
      toy_tree(teststat)
    expect_equal(metric$rule$relation, ">=")
    expect_equal(predictor >= metric$rule$value, predictor >= 0)
    expect_equal(metric$rule$value, 0)
  })
}

# ---- 10.-14. trees: mixed statistics, reproducibility, focus, OpenMx, forests ----

set.seed(123)
# ordered binary groups: the dummy p == 0 likelihood-ratio tie-break compares
# an unordered factor with "<=", which is a known, separate issue
biv_n <- 300
biv <- data.frame(
  grp1 = ordered(sample(c(0, 1), biv_n, replace = TRUE)),
  grp2 = ordered(sample(c(0, 1), biv_n, replace = TRUE)),
  x2 = rnorm(biv_n)
)
biv$y1 <- rnorm(biv_n) + ifelse(biv$grp1 == 1, 1.5, 0)
biv$y2 <- rnorm(biv_n) + ifelse(biv$x2 > 0, 1.5, 0)
biv_model <- "y1 ~~ a*y1; y2 ~~ b*y2; y1 ~~ c*y2; y1 ~ e*1; y2 ~ d*1"
biv_fit <- lavaan::lavaan(biv_model, data = biv)

biv_control <- function(max.depth = 2, ...) {
  semtree_control(
    method = "score",
    score.test = "permutation",
    permutation.nresample = 99,
    max.depth = max.depth,
    ...
  )
}

test_that("mixed statistics are labelled per covariate in verbose output", {
  skip_if_not_installed("stringr")
  ctrl <- biv_control(
    permutation.teststat = c("maximum", x2 = "quadratic"),
    verbose = TRUE
  )
  set.seed(1)
  output <- utils::capture.output(
    tree <- muffle_tie_warning(semtree(biv_fit, biv, control = ctrl))
  )
  expect_true(any(stringr::str_detect(
    output,
    stringr::fixed("(permutation, maximum)")
  )))
  expect_true(any(stringr::str_detect(
    output,
    stringr::fixed("(permutation, quadratic)")
  )))
})

test_that("permutation trees are reproducible with set.seed()", {
  grow <- function() {
    set.seed(1)
    utils::capture.output(
      tree <- muffle_tie_warning(semtree(biv_fit, biv, control = biv_control()))
    )
    tree
  }
  tree_a <- grow()
  tree_b <- grow()
  expect_identical(tree_a$p, tree_b$p)
  expect_identical(tree_a$rule, tree_b$rule)
  expect_identical(semtree:::getNumNodes(tree_a), semtree:::getNumNodes(tree_b))
  expect_true(tree_a$rule$name %in% c("grp1", "x2"))
})

test_that("focus parameters work with permutation score tests", {
  set.seed(1)
  tree_e <- semtree(
    biv_fit,
    biv,
    control = biv_control(max.depth = 1),
    constraints = semtree.constraints(focus.parameters = "e")
  )
  set.seed(1)
  tree_d <- semtree(
    biv_fit,
    biv,
    control = biv_control(max.depth = 1),
    constraints = semtree.constraints(focus.parameters = "d")
  )
  expect_identical(tree_e$rule$name, "grp1")
  expect_identical(tree_d$rule$name, "x2")
})

test_that("OpenMx models work with permutation score tests", {
  set.seed(1808)
  mx_data <- data.frame(
    y = c(rnorm(150, mean = -1), rnorm(150, mean = 1)),
    z = sort(rnorm(300))
  )
  mx_model <- OpenMx::mxModel(
    manifestVars = "y",
    type = "RAM",
    OpenMx::mxData(observed = mx_data, type = "raw"),
    OpenMx::mxPath(
      from = "y",
      arrows = 2,
      free = TRUE,
      values = 1,
      labels = "sigma2"
    ),
    OpenMx::mxPath(
      from = "one",
      to = "y",
      arrows = 1,
      free = TRUE,
      values = 0,
      labels = "mu"
    )
  ) |>
    OpenMx::mxRun(silent = TRUE)
  set.seed(1)
  tree <- semtree(
    mx_model,
    mx_data,
    control = biv_control(max.depth = 1)
  )
  expect_identical(tree$rule$name, "z")
  expect_equal(tree$rule$value, 0, tolerance = 0.3)
})

test_that("permutation score forests are reproducible with set.seed()", {
  skip_if_not_installed("future")
  old_plan <- future::plan(future::sequential)
  on.exit(future::plan(old_plan), add = TRUE)
  forest_control <- semforest_control(
    num.trees = 2,
    control = biv_control(max.depth = 1, alpha = 1)
  )
  grow <- function() {
    set.seed(2)
    # suppressWarnings: semforest() itself calls the deprecated
    # semforest.control() when checking the control object
    utils::capture.output(
      forest <- suppressWarnings(semforest(
        biv_fit,
        biv,
        control = forest_control
      ))
    )
    forest$forest |> lapply(\(tree) list(tree$rule, tree$p))
  }
  expect_identical(grow(), grow())
})

test_that("strong unordered binary covariates are selected without refits", {
  # the p == 0 likelihood-ratio tie-break subsets an unordered factor with
  # "<=" (a known issue of the asymptotic path); permutation p-values are
  # never 0, so it never fires and no submodels are fitted
  set.seed(5)
  n <- 400
  dat <- data.frame(
    grp = factor(sample(c("a", "b"), n, replace = TRUE)),
    noise = rnorm(n)
  )
  dat$y <- rnorm(n) + ifelse(dat$grp == "b", 1, 0)
  fit <- lavaan::lavaan("y ~~ y; y ~ 1", data = dat)
  # growTree() catches errors from ScoreSplit(), so count the calls
  refits <- 0
  testthat::local_mocked_bindings(
    fitSubmodels = function(...) {
      refits <<- refits + 1
      stop("no refits expected")
    },
    .package = "semtree"
  )
  set.seed(1)
  expect_no_warning(utils::capture.output(
    tree <- semtree(
      fit,
      dat,
      control = biv_control(max.depth = 1)
    )
  ))
  expect_identical(refits, 0)
  expect_identical(tree$rule$name, "grp")
  # b = 0: the floor 1 / (B + 1)
  expect_identical(tree$p, 1 / 100)
})

test_that("ties at the best p-value go to the larger statistic, with a warning", {
  skip_if_not_installed("stringr")
  set.seed(6)
  n <- 400
  dat <- data.frame(weak = rnorm(n), strong = rnorm(n), noise = rnorm(n))
  dat$y <- rnorm(n) + ifelse(dat$weak > 0, 1, 0) + ifelse(dat$strong > 0, 2, 0)
  fit <- lavaan::lavaan("y ~~ y; y ~ 1", data = dat)
  set.seed(1)
  warning_text <- character(0)
  utils::capture.output(
    tree <- withCallingHandlers(
      semtree(fit, dat, control = biv_control(max.depth = 1)),
      warning = function(w) {
        warning_text <<- c(warning_text, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )
  expect_identical(tree$rule$name, "strong")
  ties <- tree$result$score.ties
  expect_s3_class(ties, "data.frame")
  expect_identical(ties$covariate, c("weak", "strong"))
  expect_identical(ties$p.value, c(1 / 100, 1 / 100))
  expect_identical(ties$selected, c(FALSE, TRUE))
  expect_true(ties$statistic[2] > ties$statistic[1])
  warning_line <- warning_text[stringr::str_detect(
    warning_text,
    stringr::fixed("tied at the best p-value")
  )]
  expect_length(warning_line, 1)
  expect_true(all(stringr::str_detect(
    warning_line,
    stringr::fixed(c("weak (p = 0.01", "strong (p = 0.01", "statistic = "))
  )))

  # no ties: nothing stored
  set.seed(1)
  utils::capture.output(
    no_ties <- semtree(
      fit,
      dat[, c("y", "strong", "noise")],
      control = biv_control(max.depth = 1)
    )
  )
  expect_null(no_ties$result$score.ties)
})

test_that("ties above alpha are stored without a warning", {
  skip_if_not_installed("stringr")
  ties <- data.frame(
    covariate = c("a", "b"),
    p.value = c(0.37, 0.37),
    statistic = c(1, 2),
    selected = c(FALSE, TRUE)
  )
  expect_no_warning(warn_permutation_ties(ties, 0.05))
  ties$p.value <- c(0.05, 0.05)
  expect_warning(
    warn_permutation_ties(ties, 0.05),
    "tied at the best p-value",
    fixed = TRUE
  )
  # no ties without a selected split
  results <- ties[, c("covariate", "p.value", "statistic")]
  expect_null(permutation_ties(results, 0.05, "b", NA))
  expect_s3_class(permutation_ties(results, 0.05, "b", 1), "data.frame")
})

test_that("coin path drops score columns without variance", {
  n <- 50
  groups <- factor(rep(c("a", "b"), each = 25))
  fake_scus <- function(h) {
    list(process = zoo::zoo(rbind(0, apply(h, 2, cumsum))), nobs = nrow(h))
  }
  set.seed(1)
  h <- cbind(rnorm(n) + (groups == "b"), 0)
  for (teststat in c("quadratic", "maximum")) {
    set.seed(2)
    with_constant <- with_coin_lm_test(
      list(statistic = 1),
      groups,
      fake_scus(h),
      teststat,
      99
    )
    set.seed(2)
    without <- with_coin_lm_test(
      list(statistic = 1),
      groups,
      fake_scus(h[, 1, drop = FALSE]),
      teststat,
      99
    )
    expect_identical(with_constant$statistic, without$statistic)
    expect_identical(with_constant$p.value, without$p.value)
  }
  constant <- with_coin_lm_test(
    list(statistic = 1),
    groups,
    fake_scus(matrix(0, n, 2)),
    "maximum",
    99
  )
  expect_identical(constant, no_split_result())
})

test_that("permutation tree p-values are b/B or 1/(B + 1)", {
  set.seed(1)
  utils::capture.output(
    tree <- muffle_tie_warning(
      semtree(biv_fit, biv, control = biv_control(max.depth = 1))
    )
  )
  expect_monte_carlo_p(tree$p, 99)
})

# ---- 14. default behaviour unchanged ----

test_that("default control equals explicit asymptotic score tests", {
  tree_default <- semtree(
    biv_fit,
    biv,
    control = semtree_control(method = "score", max.depth = 2)
  )
  tree_asymptotic <- semtree(
    biv_fit,
    biv,
    control = semtree_control(
      method = "score",
      max.depth = 2,
      score.test = "asymptotic"
    )
  )
  expect_identical(tree_default$p, tree_asymptotic$p)
  expect_identical(tree_default$rule, tree_asymptotic$rule)
  expect_identical(tree_default$lr, tree_asymptotic$lr)
  expect_identical(
    semtree:::getNumNodes(tree_default),
    semtree:::getNumNodes(tree_asymptotic)
  )
})
