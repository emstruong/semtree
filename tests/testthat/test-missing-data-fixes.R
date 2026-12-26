test_that("traverse() uses a single surrogate split", {
  leaf <- function(id) list(caption = "TERMINAL", node_id = id)
  tree <- list(
    caption = "x > 0",
    node_id = 1,
    rule = list(name = "x", relation = ">", value = 0),
    rule_surrogates = list(list(name = "w", relation = ">", value = 0)),
    left_child = leaf(2),
    right_child = leaf(3)
  )
  rows <- data.frame(x = c(NA, NA, NA, 1), w = c(1, -1, NA, -1))
  expect_equal(traverse(tree, rows), c(3, 2, 1, 3))
})

test_that("missingDataModel() keeps the missing option of lavaan models", {
  set.seed(1)
  d <- data.frame(y = rnorm(50), x = rnorm(50), z = rnorm(50))
  d$y[1:10] <- NA
  d$z[41:50] <- NA
  fit <- lavaan::lavaan(
    "y ~~ y; x ~~ x; y ~ 1; x ~ 1",
    data = d,
    missing = "ml"
  )
  pared <- missingDataModel(fit, d, 3)
  expect_equal(pared@Options$missing, "ml")
  expect_equal(lavaan::lavInspect(pared, "nobs"), 40)
})
