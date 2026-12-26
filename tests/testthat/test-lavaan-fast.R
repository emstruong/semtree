# lavaan_fit_options() and semtree_control(lavaan.fast) must leave every
# quantity semtree reads unchanged.

library(lavaan)

data(lgcm, package = "semtree", envir = environment())
lgcm$agegroup <- as.factor(lgcm$agegroup)
lgcm$training <- as.factor(lgcm$training)
lgcm$noise <- as.factor(lgcm$noise)
lgcm_fit <- growth(
  "I =~ 1*o1 + 1*o2 + 1*o3 + 1*o4 + 1*o5
   S =~ 0*o1 + 1*o2 + 2*o3 + 3*o4 + 4*o5",
  data = lgcm[, 1:5]
)

grow <- function(fast) {
  ctl <- semtree_control(
    method = "score",
    max.depth = 2,
    progress.bar = FALSE,
    lavaan.fast = fast
  )
  semtree(lgcm_fit, lgcm, control = ctl)
}

test_that("helper skips only the test statistic and baseline model", {
  expect_identical(lavaan_fit_options(), list(test = "none", baseline = FALSE))
  expect_identical(lavaan_fit_options(FALSE), list())
  expect_identical(lavaan_fit_options(NULL), list())
})

test_that("trees are identical with and without lavaan.fast", {
  fields <- c("node_id", "N", "p", "lr", "caption", "params", "params_sd")
  rows <- function(tree) lapply(getNodeList(tree), .subset, fields)
  slow <- grow(FALSE)
  fast <- grow(TRUE)
  expect_identical(rows(fast), rows(slow))
  expect_identical(slow$caption, "agegroup  in [ 0  ]")
  expect_equal(slow$p, 1.631123e-84, tolerance = 1e-6)
})

test_that("fast node models keep SEs but have no fit measures", {
  tree <- grow(TRUE)
  expect_error(
    lavaan::fitMeasures(tree$model),
    "fit measures not available",
    fixed = TRUE
  )
  expect_false(anyNA(parameterEstimates(tree$model)$se))
})

test_that("lavaan.fast is validated", {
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
})
