# Shared fixtures come first because testthat runs each test_that() as read.

make_fixture <- function() {
  set.seed(2024)
  n <- 300
  df <- data.frame(matrix(rnorm(n * 6), ncol = 6))
  names(df) <- paste0("noise", 1:6)
  df$mod <- rnorm(n)
  df$x <- rnorm(n)
  df$y <- 0.2 * df$x + ifelse(df$mod > 0, 0.8, -0.8) * df$x + rnorm(n)
  model <- lavaan::sem("y ~ x", data = df[, c("x", "y")], meanstructure = TRUE)
  list(model = model, data = df)
}

fx <- make_fixture()

forest_control <- function(future.scheduling = 8, num.trees = 4) {
  semforest_control(
    num.trees = num.trees,
    mtry = 2,
    control = semtree_control(method = "score", max.depth = 2),
    future.scheduling = future.scheduling
  )
}

grow <- function(control = forest_control(), seed = 1, ...) {
  set.seed(seed)
  utils::capture.output(
    forest <- suppressMessages(
      semforest(fx$model, fx$data, control = control, ...)
    )
  )
  forest
}

grow_loudly <- function(control, ...) {
  suppressMessages(semforest(fx$model, fx$data, control = control, ...))
}

fingerprint <- function(forest) {
  forest$forest |> lapply(fingerprint_node)
}

fingerprint_node <- function(node) {
  if (is.null(node)) {
    return(NULL)
  }
  list(
    node_id = node$node_id,
    caption = node$caption,
    lr = node$lr,
    p = node$p,
    params = node$params,
    left = fingerprint_node(node$left_child),
    right = fingerprint_node(node$right_child)
  )
}

importance <- function(forest, seed = 2) {
  set.seed(seed)
  suppressMessages(varimp(forest))$importance
}

with_plan <- function(strategy, code, ...) {
  old <- future::plan()
  on.exit(future::plan(old), add = TRUE)
  future::plan(strategy, ...)
  force(code)
}

skip_if_workers_lack_semtree <- function() {
  skip_if_not(
    dir.exists(file.path(getNamespaceInfo("semtree", "path"), "Meta")),
    "workers need installed semtree"
  )
}

test_that("future.scheduling never changes trees or varimp", {
  with_plan(future::sequential, {
    ref <- grow(forest_control(1))
    for (sched in c(8, Inf)) {
      other <- grow(forest_control(sched))
      expect_identical(fingerprint(other), fingerprint(ref))
      expect_identical(importance(other), importance(ref))
    }
  })
})

test_that("explicit seeds are respected and independent of scheduling", {
  with_plan(future::sequential, {
    a1 <- grow(forest_control(1), seeds = 101:104)
    a2 <- grow(forest_control(Inf), seeds = 101:104)
    b <- grow(forest_control(1), seeds = 201:204)
    expect_identical(fingerprint(a1), fingerprint(a2))
    expect_false(identical(fingerprint(a1), fingerprint(b)))
  })
})

test_that("controls without future.scheduling keep static chunking", {
  ctl <- forest_control()
  ctl$future.scheduling <- NULL
  expect_identical(forest_scheduling(ctl), 1)
  forest <- with_plan(future::sequential, grow(ctl))
  expect_length(forest$forest, 4)
})

test_that("future.scheduling is validated", {
  expect_error(capture.output(semforest_control(future.scheduling = 0.5)))
  expect_error(capture.output(semforest_control(future.scheduling = c(1, 2))))
  expect_error(capture.output(semforest_control(future.scheduling = "8")))
  expect_identical(
    semforest_control(future.scheduling = Inf)$future.scheduling,
    Inf
  )
})

test_that("a single numeric seed is not treated as seeds = TRUE", {
  with_plan(future::sequential, {
    forest <- grow(forest_control(num.trees = 1), seeds = 1)
    expect_identical(forest$seeds, 1)
    expect_output(
      expect_error(grow_loudly(forest_control(), seeds = 1)),
      "Number of seeds",
      fixed = TRUE
    )
    expect_output(
      expect_error(grow_loudly(forest_control(num.trees = 1), seeds = "a")),
      "seeds must be",
      fixed = TRUE
    )
  })
})

test_that("semforest() with semforest_control() emits no deprecation warning", {
  with_plan(future::sequential, {
    expect_no_warning(grow(forest_control(num.trees = 1)))
  })
})

test_that("multisession gives the same forest as sequential", {
  skip_on_cran()
  skip_if_workers_lack_semtree()
  ref <- with_plan(future::sequential, grow())
  par <- with_plan(future::multisession, grow(), workers = 2)
  expect_identical(fingerprint(par), fingerprint(ref))
  ref_imp <- with_plan(future::sequential, importance(ref))
  par_imp <- with_plan(future::multisession, importance(ref), workers = 2)
  expect_identical(par_imp, ref_imp)
})

test_that("multicore gives the same forest as sequential", {
  skip_on_cran()
  skip_if_not(parallelly::supportsMulticore(), "multicore not supported")
  ref <- with_plan(future::sequential, grow())
  par <- with_plan(future::multicore, grow(), workers = 2)
  expect_identical(fingerprint(par), fingerprint(ref))
})

test_that("future.mirai gives the same forest as sequential", {
  skip_on_cran()
  skip_if_not_installed("future.mirai")
  skip_if_workers_lack_semtree()
  ref <- with_plan(future::sequential, grow())
  par <- with_plan(future.mirai::mirai_multisession, grow(), workers = 2)
  expect_identical(fingerprint(par), fingerprint(ref))
})

test_that("explicit seeds give the same forest under multisession", {
  skip_on_cran()
  skip_if_workers_lack_semtree()
  ref <- with_plan(future::sequential, grow(seeds = 101:104))
  par <- with_plan(future::multisession, grow(seeds = 101:104), workers = 2)
  expect_identical(fingerprint(par), fingerprint(ref))
})
