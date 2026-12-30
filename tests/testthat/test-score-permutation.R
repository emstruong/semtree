# semtree_control(score.test = "permutation")

skip_on_cran()
skip_if_not_installed("coin")
skip_if_not_installed("libcoin")

library(semtree)
library(lavaan)

# ---- fixtures: linear growth curve model on lgcm ----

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
lgcm_root <- strucchange::root.matrix(solve(
  vcov_semtree.lavaan(lgcm_fit) * lgcm_n
))

# sorted covariate and its cumulative score process, as in ScoreSplit()
sorted_process <- function(covariate) {
  index <- order(covariate)
  list(
    cov_sort = covariate[index],
    scus = gefp_semtree(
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

# conditional quadratic form of the decorrelated scores split after k cases
hand_quadratic_at <- function(scus, k) {
  h <- scale(diff(as.matrix(scus$process)), center = TRUE, scale = FALSE)
  n <- NROW(h)
  v <- crossprod(h) / (n - 1) * k * (n - k) / n
  w <- colSums(h[seq_len(k), , drop = FALSE])
  drop(t(w) %*% solve(v) %*% w)
}

control_list <- function(...) {
  utils::modifyList(
    list(
      permutation.nresample = 99L,
      min.bucket = 0,
      strucchange.from = 0.15,
      strucchange.to = 0.85
    ),
    list(...)
  )
}

# the bivariate trees below tie grp1 and x2 at p = 1 / (B + 1)
muffle_tie_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (
        grepl("tied at the best p-value", conditionMessage(w), fixed = TRUE)
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# ---- control object ----

test_that("semtree_control has asymptotic defaults and validates input", {
  ctrl <- semtree_control()
  expect_identical(ctrl$score.test, "asymptotic")
  expect_identical(ctrl$permutation.teststat, stats::setNames("quadratic", ""))
  expect_identical(ctrl$permutation.nresample, 9999L)

  quiet_error <- function(...) {
    expect_error(utils::capture.output(semtree_control(...)))
  }
  quiet_error(permutation.teststat = "max")
  quiet_error(permutation.teststat = c("maximum", "quadratic"))
  quiet_error(permutation.teststat = c(a = "maximum", a = "quadratic"))
  quiet_error(permutation.nresample = 0)
  quiet_error(permutation.nresample = 2.5)
  quiet_error(score.test = "exact")
})

test_that("semtree() resolves permutation.teststat to one per covariate", {
  resolve <- function(teststat) {
    ctrl <- semtree_control(permutation.teststat = teststat)
    parse_permutation_control(ctrl, c("x1", "x2"))$permutation.teststat
  }
  expect_identical(
    resolve(c("maximum", x2 = "quadratic")),
    c(x1 = "maximum", x2 = "quadratic")
  )
  expect_identical(
    resolve(c(x2 = "maximum")),
    c(x1 = "quadratic", x2 = "maximum")
  )
  # parsing a resolved control again changes nothing
  ctrl <- semtree_control(permutation.teststat = c(x2 = "maximum"))
  once <- parse_permutation_control(ctrl, c("x1", "x2"))
  expect_identical(parse_permutation_control(once, c("x1", "x2")), once)
})

test_that("hand-edited permutation settings are parsed again by semtree()", {
  ctrl <- semtree_control(method = "score", score.test = "permutation")
  edited <- function(name, value) {
    ctrl[[name]] <- value
    output <- suppressWarnings(utils::capture.output(
      expect_error(semtree(lgcm_fit, data = lgcm, control = ctrl))
    ))
    expect_true(any(grepl(name, output, fixed = TRUE)))
  }
  edited("permutation.teststat", "max")
  edited("permutation.teststat", c("maximum", "quadratic"))
  edited("permutation.nresample", 0)
  edited("permutation.nresample", "99")
})

test_that("unknown covariate names in permutation.teststat are an error", {
  ctrl <- semtree_control(
    method = "score",
    score.test = "permutation",
    permutation.teststat = c(nope = "maximum")
  )
  expect_output(
    expect_error(semtree(lgcm_fit, data = lgcm, control = ctrl)),
    "nope",
    fixed = TRUE
  )
})

# ---- tests per level of measurement ----

test_that("metric test maximizes over the admissible cut points only", {
  set.seed(3)
  ties <- sorted_process(round(rnorm(lgcm_n), 1))
  values <- as.numeric(ties$cov_sort)
  codes <- match(values, unique(values))
  n_left <- cumsum(tabulate(codes))
  for (range in list(c(60, 300), c(150, 160), c(0, lgcm_n))) {
    test <- maxstat_permutation(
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
    by_hand <- vapply(
      n_left[admissible],
      function(k) hand_quadratic_at(ties$scus, k),
      numeric(1)
    )
    expect_equal(test$statistic, max(by_hand))
    expect_identical(test$index, admissible[which.max(by_hand)])
  }
})

test_that("metric test uses the admissible range of sctest_continuous()", {
  # one cut, after 45 of 400 cases: admissible for from = 0.1, not for 0.15
  one_cut <- sorted_process(as.numeric(seq_len(lgcm_n) > 45))
  run <- function(from) {
    sctest_continuous_permutation(
      one_cut$cov_sort,
      one_cut$scus,
      from = from,
      to = 0.85,
      min.bucket = 0,
      teststat = "quadratic",
      nresample = 99L
    )
  }
  asym <- sctest_continuous(one_cut$cov_sort, one_cut$scus, 0.1, 0.85, 0)
  expect_equal(run(0.1)$cutpoint, asym$cutpoint)
  expect_true(is.na(run(0.15)$statistic))
})

test_that("ordinal test returns a level label as cut point", {
  set.seed(5)
  ordinal <- sorted_process(factor(sample(1:6, lgcm_n, TRUE), ordered = TRUE))
  test <- sctest_ordinal_permutation(
    ordinal$cov_sort,
    ordinal$scus,
    min.bucket = 0,
    teststat = "maximum",
    nresample = 99L
  )
  expect_true(test$cutpoint %in% levels(ordinal$cov_sort))
  expect_true(test$p.value > 0 && test$p.value <= 1)
})

test_that("categorical tests keep the asymptotic cut point and partition", {
  dummy <- sorted_process(factor(lgcm$training))
  scores <- diff(as.matrix(dummy$scus$process))
  groups <- droplevels(dummy$cov_sort)
  test <- sctest_permutation(
    "dummy",
    "maximum",
    dummy$cov_sort,
    dummy$scus,
    control_list()
  )
  coin_stat <- coin::statistic(
    coin::independence_test(scores ~ groups, teststat = "maximum")
  )
  expect_equal(test$statistic, as.numeric(coin_stat))
  expect_identical(
    test$cutpoint,
    sctest_dummy(dummy$cov_sort, dummy$scus, 0)$cutpoint
  )

  set.seed(3)
  covariate <- factor(sample(c("a", "b", "c"), lgcm_n, replace = TRUE))
  multi <- sorted_process(covariate)
  args <- list(
    covariate = covariate,
    cov_name = "f3",
    min.bucket = 0,
    model = lgcm_fit,
    vcov = lgcm_root,
    scores = lgcm_scores,
    parm = NULL,
    cur_col = 1,
    cov_sort = multi$cov_sort,
    scus = multi$scus
  )
  asym <- do.call(sctest_multinomial, args)
  args$min.bucket <- NULL
  test <- do.call(
    sctest_permutation,
    c(
      list(level = "multinomial", teststat = "quadratic"),
      args,
      list(control = control_list())
    )
  )
  expect_identical(test$best_partition, asym$best_partition)
  expect_identical(test$cutpoint, asym$cutpoint)
})

test_that("coin test drops score columns without variance", {
  groups <- factor(rep(c("a", "b"), each = 25))
  fake_scus <- function(h) {
    list(process = zoo::zoo(rbind(0, apply(h, 2, cumsum))), nobs = nrow(h))
  }
  set.seed(1)
  h <- cbind(rnorm(50) + (groups == "b"), 0)
  set.seed(2)
  with_constant <- with_coin_lm_test(
    list(statistic = 1),
    groups,
    fake_scus(h),
    "quadratic",
    99
  )
  set.seed(2)
  without <- with_coin_lm_test(
    list(statistic = 1),
    groups,
    fake_scus(h[, 1, drop = FALSE]),
    "quadratic",
    99
  )
  expect_identical(with_constant[1:2], without[1:2])
  expect_identical(
    with_coin_lm_test(
      list(statistic = 1),
      groups,
      fake_scus(matrix(0, 50, 2)),
      "maximum",
      99
    ),
    no_split_result()
  )
})

test_that("Monte Carlo p-values of 0 become 1 / (B + 1)", {
  strong <- sorted_process(as.numeric(lgcm$agegroup))
  metric <- sctest_continuous_permutation(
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
  categorical <- sctest_permutation(
    "dummy",
    "quadratic",
    dummy$cov_sort,
    dummy$scus,
    control_list()
  )
  expect_identical(categorical$p.value, 1 / 100)
})

test_that("no admissible split gives statistic NA and p-value 1", {
  big <- lgcm_n / 2 + 1
  metric <- sorted_process(lgcm$noise + seq_len(lgcm_n) / 1000)
  ordinal <- sorted_process(ordered(lgcm$agegroup))
  dummy <- sorted_process(factor(lgcm$training))
  results <- list(
    sctest_continuous_permutation(
      metric$cov_sort,
      metric$scus,
      0.15,
      0.85,
      big,
      "quadratic",
      99L
    ),
    sctest_ordinal_permutation(
      ordinal$cov_sort,
      ordinal$scus,
      big,
      "maximum",
      99L
    ),
    sctest_permutation(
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

# ---- trees ----

toy_tree <- function(df) {
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)
  control <- semtree_control(
    method = "score",
    max.depth = 1,
    min.N = 40,
    min.bucket = 20,
    score.test = "permutation",
    permutation.nresample = 199
  )
  set.seed(1)
  semtree(model, data = df, control = control)
}

test_that("permutation trees find the toy splits of test-score-tests.R", {
  noise <- rep(seq(-1, 1, length.out = 25), times = 4)
  weather <- factor(rep(c("lightning", "rain", "sunshine", "snow"), each = 25))
  unordered <- toy_tree(data.frame(
    x = noise + ifelse(weather %in% c("rain", "sunshine"), 20, 0),
    var_unordered = weather
  ))
  selected <- as.character(unordered$rule$value)
  expect_equal(unordered$rule$relation, "%in%")
  expect_true(
    setequal(selected, c("lightning", "snow")) ||
      setequal(selected, c("rain", "sunshine"))
  )

  group <- ordered(rep(c("A", "B", "C", "D"), each = 25))
  ordinal <- toy_tree(data.frame(
    x = noise + ifelse(group >= "C", 10, 0),
    var_ordered = group
  ))
  expect_equal(ordinal$rule$value, "B")

  predictor <- seq(-10, 10, length.out = 100)
  metric <- toy_tree(data.frame(
    x = rep(seq(-1, 1, length.out = 50), times = 2) +
      ifelse(predictor >= 0, 10, 0),
    var_metric = predictor
  ))
  expect_equal(metric$rule$relation, ">=")
  expect_equal(metric$rule$value, 0)
})

set.seed(123)
biv_n <- 300
biv <- data.frame(
  grp1 = ordered(sample(c(0, 1), biv_n, replace = TRUE)),
  grp2 = ordered(sample(c(0, 1), biv_n, replace = TRUE)),
  x2 = rnorm(biv_n)
)
biv$y1 <- rnorm(biv_n) + ifelse(biv$grp1 == 1, 1.5, 0)
biv$y2 <- rnorm(biv_n) + ifelse(biv$x2 > 0, 1.5, 0)
biv_fit <- lavaan::lavaan(
  "y1 ~~ a*y1; y2 ~~ b*y2; y1 ~~ c*y2; y1 ~ e*1; y2 ~ d*1",
  data = biv
)

biv_control <- function(max.depth = 1, ...) {
  semtree_control(
    method = "score",
    score.test = "permutation",
    permutation.nresample = 99,
    max.depth = max.depth,
    ...
  )
}

test_that("permutation trees are reproducible with set.seed()", {
  grow <- function() {
    set.seed(1)
    utils::capture.output({
      tree <- muffle_tie_warning(semtree(
        biv_fit,
        biv,
        control = biv_control(2)
      ))
    })
    tree
  }
  tree_a <- grow()
  tree_b <- grow()
  expect_identical(tree_a$p, tree_b$p)
  expect_identical(tree_a$rule, tree_b$rule)
  expect_identical(getNumNodes(tree_a), getNumNodes(tree_b))
})

test_that("verbose output labels the statistic per covariate", {
  ctrl <- biv_control(
    permutation.teststat = c("maximum", x2 = "quadratic"),
    verbose = TRUE
  )
  set.seed(1)
  output <- utils::capture.output({
    tree <- muffle_tie_warning(semtree(biv_fit, biv, control = ctrl))
  })
  expect_true(any(grepl("(permutation, maximum)", output, fixed = TRUE)))
  expect_true(any(grepl("(permutation, quadratic)", output, fixed = TRUE)))
})

test_that("focus parameters work with permutation score tests", {
  grow <- function(focus) {
    set.seed(1)
    semtree(
      biv_fit,
      biv,
      control = biv_control(),
      constraints = semtree.constraints(focus.parameters = focus)
    )
  }
  expect_identical(grow("e")$rule$name, "grp1")
  expect_identical(grow("d")$rule$name, "x2")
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
    OpenMx::mxPath(from = "y", arrows = 2, values = 1, labels = "sigma2"),
    OpenMx::mxPath(from = "one", to = "y", values = 0, labels = "mu")
  )
  mx_model <- OpenMx::mxRun(mx_model, silent = TRUE)
  set.seed(1)
  tree <- semtree(mx_model, mx_data, control = biv_control())
  expect_identical(tree$rule$name, "z")
  expect_equal(tree$rule$value, 0, tolerance = 0.3)
})

test_that("permutation score forests are reproducible with set.seed()", {
  skip_if_not_installed("future")
  old_plan <- future::plan(future::sequential)
  on.exit(future::plan(old_plan), add = TRUE)
  forest_control <- semforest_control(
    num.trees = 2,
    control = biv_control(alpha = 1)
  )
  grow <- function() {
    set.seed(2)
    # semforest() calls the deprecated semforest.control() internally
    utils::capture.output({
      forest <- suppressWarnings(
        semforest(biv_fit, biv, control = forest_control)
      )
    })
    lapply(forest$forest, function(tree) list(tree$rule, tree$p))
  }
  expect_identical(grow(), grow())
})

test_that("strong unordered binary covariates are selected without refits", {
  set.seed(5)
  n <- 400
  dat <- data.frame(
    grp = factor(sample(c("a", "b"), n, replace = TRUE)),
    noise = rnorm(n)
  )
  dat$y <- rnorm(n) + ifelse(dat$grp == "b", 1, 0)
  fit <- lavaan::lavaan("y ~~ y; y ~ 1", data = dat)
  # growTree() catches errors from ScoreSplit(), so count the calls
  calls <- new.env()
  calls$refits <- 0
  testthat::local_mocked_bindings(
    fitSubmodels = function(...) {
      calls$refits <- calls$refits + 1
      stop("no refits expected")
    },
    .package = "semtree"
  )
  set.seed(1)
  utils::capture.output({
    tree <- semtree(fit, dat, control = biv_control())
  })
  expect_identical(calls$refits, 0)
  expect_identical(tree$rule$name, "grp")
  expect_identical(tree$p, 1 / 100)
})

test_that("ties at the best p-value go to the larger statistic", {
  set.seed(6)
  n <- 400
  dat <- data.frame(weak = rnorm(n), strong = rnorm(n), noise = rnorm(n))
  dat$y <- rnorm(n) + ifelse(dat$weak > 0, 1, 0) + ifelse(dat$strong > 0, 2, 0)
  fit <- lavaan::lavaan("y ~~ y; y ~ 1", data = dat)
  set.seed(1)
  expect_warning(
    utils::capture.output({
      tree <- semtree(fit, dat, control = biv_control())
    }),
    "tied at the best p-value",
    fixed = TRUE
  )
  expect_identical(tree$rule$name, "strong")
  ties <- tree$result$score.ties
  expect_identical(ties$covariate, c("weak", "strong"))
  expect_identical(ties$p.value, c(1 / 100, 1 / 100))
  expect_identical(ties$selected, c(FALSE, TRUE))

  set.seed(1)
  utils::capture.output({
    no_ties <- semtree(
      fit,
      dat[, c("y", "strong", "noise")],
      control = biv_control()
    )
  })
  expect_null(no_ties$result$score.ties)

  # ties above alpha are stored without a warning
  above <- data.frame(
    covariate = c("a", "b"),
    p.value = c(0.37, 0.37),
    statistic = c(1, 2),
    stringsAsFactors = FALSE
  )
  expect_no_warning(permutation_ties(above, 0.37, "b", 1, 0.05))
})

test_that("default control equals explicit asymptotic score tests", {
  grow <- function(...) {
    semtree(
      biv_fit,
      biv,
      control = semtree_control(method = "score", max.depth = 2, ...)
    )
  }
  tree_default <- grow()
  tree_asymptotic <- grow(score.test = "asymptotic")
  expect_identical(tree_default$p, tree_asymptotic$p)
  expect_identical(tree_default$rule, tree_asymptotic$rule)
  expect_identical(getNumNodes(tree_default), getNumNodes(tree_asymptotic))
})
