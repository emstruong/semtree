set.seed(1)
seed_data <- data.frame(x = rnorm(100), y = rnorm(100), p1 = rnorm(100))
seed_model <- lavaan::sem("y ~ x", data = seed_data)

small_control <- function(num.trees = 1) {
  semforest_control(
    num.trees = num.trees,
    control = semtree_control(method = "score", max.depth = 1)
  )
}

grow_forest <- function(control = small_control(), ...) {
  sink(tempfile())
  on.exit(sink())
  suppressMessages(semforest(seed_model, seed_data, control = control, ...))
}

test_that("semforest() emits no deprecation warning", {
  expect_no_warning(grow_forest())
  control <- small_control()
  local_mocked_bindings(semforest_control = function(...) control)
  expect_no_warning(grow_forest(control = NULL))
})

test_that("a single numeric seed is used as given", {
  forest <- grow_forest(seeds = 1)
  expect_identical(forest$seeds, 1)
  expect_error(grow_forest(small_control(num.trees = 2), seeds = 1))
})

test_that("stored NA seeds of a default forest can be reused", {
  forest <- grow_forest()
  expect_true(is.na(forest$seeds))
  again <- grow_forest(seeds = forest$seeds)
  expect_length(again$forest, 1)
})
