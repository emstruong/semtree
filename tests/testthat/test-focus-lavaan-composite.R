# Focus parameters on composite weights (`<~`) in lavaan models.
# The weight of x2 (w2) differs by grp1, the weight of x3 (w3) differs by grp2.

skip_if_not_installed("lavaan")

set.seed(1)
N <- 1000
grp1 <- factor(sample(0:1, N, replace = TRUE))
grp2 <- factor(sample(0:1, N, replace = TRUE))
noise <- factor(sample(0:1, N, replace = TRUE))
x1 <- rnorm(N)
x2 <- rnorm(N)
x3 <- rnorm(N)
y <- x1 + ifelse(grp1 == 1, 2, 0.2) * x2 + ifelse(grp2 == 1, 2, 0.2) * x3 + rnorm(N)
df.comp <- data.frame(y, x1, x2, x3, grp1, grp2, noise)

# first weight is fixed to 1 for identification
raw_model <- "comp <~ 1*x1 + w2*x2 + w3*x3
y ~ b*comp
y ~~ v*y"

fitted <- lavaan::lavaan(raw_model, df.comp,
                         auto.var = TRUE, auto.cov.lv.x = TRUE, auto.cov.y = TRUE)

test_that("composite model fits and unconstrained tree runs", {
  expect_true(lavaan::lavInspect(fitted, "converged"))
  expect_no_error(semtree(fitted, df.comp))
})

test_that("lav_multigroup refits a composite model with a focus weight", {
  s1 <- df.comp[df.comp$grp1 == 1, ]
  s2 <- df.comp[df.comp$grp1 != 1, ]
  m2ll <- semtree:::lav_multigroup(fitted, s1, s2, "w2")
  expect_true(is.numeric(m2ll) && is.finite(as.numeric(m2ll)))
})

test_that("focus parameters on composite weights select the right covariate", {
  tree_w2 <- semtree(fitted, df.comp,
                     constraints = semtree.constraints(focus.parameters = "w2"))
  tree_w3 <- semtree(fitted, df.comp,
                     constraints = semtree.constraints(focus.parameters = "w3"))
  expect_identical(tree_w2$rule$name, "grp1")
  expect_identical(tree_w3$rule$name, "grp2")
})
