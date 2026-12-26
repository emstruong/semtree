set.seed(2024)
sched_data <- data.frame(
  x = rnorm(200),
  p1 = rnorm(200),
  p2 = rnorm(200),
  p3 = rnorm(200)
)
sched_data$y <- ifelse(sched_data$p1 > 0, 0.8, -0.8) * sched_data$x + rnorm(200)
sched_model <- lavaan::sem("y ~ x", data = sched_data)

sched_control <- function(future.scheduling = 1) {
  semforest_control(
    num.trees = 4,
    control = semtree_control(method = "score", max.depth = 2),
    future.scheduling = future.scheduling
  )
}

grow_sched <- function(control = sched_control()) {
  set.seed(1)
  sink(tempfile())
  on.exit(sink())
  suppressMessages(semforest(sched_model, sched_data, control))
}

splits <- function(forest) {
  lapply(forest$forest, node_splits)
}

node_splits <- function(node) {
  if (is.null(node)) {
    return(NULL)
  }
  list(
    caption = node$caption,
    lr = node$lr,
    params = node$params,
    left = node_splits(node$left_child),
    right = node_splits(node$right_child)
  )
}

test_that("future.scheduling is validated", {
  expect_error(capture.output(semforest_control(future.scheduling = 0.5)))
  expect_error(capture.output(semforest_control(future.scheduling = "2")))
  expect_identical(
    semforest_control(future.scheduling = Inf)$future.scheduling,
    Inf
  )
})

test_that("controls without future.scheduling use one chunk per worker", {
  control <- sched_control()
  control$future.scheduling <- NULL
  expect_identical(forest_scheduling(control), 1)
  expect_length(grow_sched(control)$forest, 4)
})

test_that("future.scheduling does not change the forest", {
  expect_identical(
    splits(grow_sched(sched_control(Inf))),
    splits(grow_sched())
  )
})

test_that("multisession gives the same forest as sequential", {
  skip_on_cran()
  skip_if_not(
    dir.exists(file.path(getNamespaceInfo("semtree", "path"), "Meta")),
    "workers need an installed semtree"
  )
  reference <- grow_sched()
  old_plan <- future::plan(future::multisession, workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  expect_identical(splits(grow_sched(sched_control(2))), splits(reference))
})
