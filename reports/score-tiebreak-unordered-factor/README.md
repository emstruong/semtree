# Score-test p == 0 tie-break drops significant unordered binary factors

## Summary

With `method = "score"` (default asymptotic tests), when the score test
p-value of an **unordered two-level factor** underflows to 0, `ScoreSplit()`
falls back to a likelihood-ratio (LR) tie-break. That tie-break builds the two
subsets with `covariate <= cutpoint` / `covariate > cutpoint`. For an unordered
factor these comparisons are NA (`'<=' not meaningful for factors`), so both
subsets are all-NA rows, the submodel refit fails, the p-value becomes `NA`, and
the factor is never selected. The more significant the factor, the more likely
it is dropped: in the example below a factor with an 8 SD mean difference is
selected at n = 400 but ignored at n = 3000, where a weak covariate wins.

## Environment

- semtree 0.11.0 at commit `906d872` (`R/scoreSplit.R`)
- R 4.6.2, lavaan 0.7.4, OpenMx 2.23.3, strucchange 1.6.0, sandwich 3.1.3
- Linux

## Minimal reproducible example

`reprex.R` (runtime about 5 s). Run with an installed semtree, or against a
source tree:

```sh
git archive 906d872 | tar -x -C /tmp/semtree-906d872
SEMTREE_SRC=/tmp/semtree-906d872 Rscript reprex.R
```

```r
# semtree: the p == 0 likelihood-ratio tie-break in ScoreSplit() drops a
# strongly significant unordered binary factor.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex.R
# Runtime: about 5 seconds.

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
suppressMessages(library(lavaan))

# One normal outcome. The unordered factor g shifts its mean by 8 SD;
# z is a weak numeric covariate.
simulate <- function(n) {
  g <- factor(rep(c("a", "b"), each = n / 2))
  z <- rnorm(n)
  y <- rnorm(n, mean = ifelse(g == "b", 8, 0)) + 0.3 * z
  data.frame(y, g, z)
}

grow <- function(d, verbose = FALSE) {
  fit <- sem("y ~~ y; y ~ 1", data = d)
  ctrl <- semtree_control(method = "score", max.depth = 1, verbose = verbose)
  semtree(fit, data = d, control = ctrl)
}

# n = 400: the score test p-value for g is tiny but > 0, so g is selected.
set.seed(1)
d_small <- simulate(400)
grow(d_small) |> print()

# n = 3000: the score test p-value for g underflows to 0. The tie-break then
# subsets the factor with <= / >, which yields NA rows, the refit fails,
# p becomes NA and g is never selected. The weak covariate z wins instead.
set.seed(1)
d_large <- simulate(3000)
grow(d_large, verbose = TRUE) |> print()

# What the tie-break should have computed: the LR test of splitting by level.
lr_by_level <- function(d) {
  m0 <- sem("y ~~ y; y ~ 1", data = d)
  m1 <- sem("y ~~ y; y ~ 1", data = d[d$g == "a", ])
  m2 <- sem("y ~~ y; y ~ 1", data = d[d$g != "a", ])
  ll <- c(logLik(m0), logLik(m1), logLik(m2)) |> as.numeric()
  lr <- -2 * (ll[1] - ll[2] - ll[3])
  c(LR = lr, p = pchisq(lr, df = 2, lower.tail = FALSE))
}
lr_by_level(d_large) |> print()
```

Output:

```
<U+221A> Tree construction finished [took less than a second].
SEMtree with numbered nodes
 |-[1] g  in [ a  ] [N=400 LR=370.32, df=2]
 |   |-[2] TERMINAL [N=200]
 |   |-[3] TERMINAL [N=200]
lavaan model estimation selected!
> Growing level 0 n = 3000
Empty model variable found(y) in subset1, cannot estimate model
> Score test of :g (
> Level of measurement:dummy)
>      |--- LM, test statistic: 2803.65342136203, p-value: NA
>      |--- Best so far: NA (NA), NA: -Inf, p-value: 1 split point: NA
>      |--- 99
> Score test of :z (
> Level of measurement:metric)
>      |--- maxLM, test statistic: c(`-0.6192` = 21.5798965866247), p-value: 0.000562214232133984
>      |--- Best so far: z (metric), maxLM: c(`-0.6192` = 21.5798965866247), p-value: 0.000562214232133984 split point: -0.61749546861601
>      |--- 2
<U+221A> Best split is  z with statistic = c(`-0.6192` = 21.58)
> Growing level 1 n = 805
> Max user defined tree depth reached.
> Growing level 1 n = 2195
> Max user defined tree depth reached.
<U+221A> Tree construction finished [took less than a second].
SEMtree with numbered nodes
 |-[1] z >= -0.617495 [N=3000 LR=21.58, df=2]
 |   |-[2] TERMINAL [N=805]
 |   |-[3] TERMINAL [N=2195]
Warning messages:
1: In Ops.factor(mydata_sorted[, cur_col], test.results$cutpoint) :
  '<=' not meaningful for factors
2: In Ops.factor(mydata_sorted[, cur_col], test.results$cutpoint) :
  '>' not meaningful for factors
     LR       p 
8181.67    0.00 
```

## Observed vs expected

| | n = 400 | n = 3000 |
|---|---|---|
| score-test p for `g` | > 0 | underflows to 0 |
| tie-break LR for `g` | not used | `NA` (refit on all-NA subsets: "Empty model variable found(y) in subset1") |
| selected split | `g in [a]` | `z >= -0.617` (weak covariate) |

**Observed:** at n = 3000 the verbose log shows `p-value: NA` for `g`, two
`'<=' / '>' not meaningful for factors` warnings, and the root splits on `z`.

**Expected:** `g` is selected (LM statistic 2804; LR test of the level split:
LR = 8181.67, p = 0), as it is at n = 400.

## Cause

`R/scoreSplit.R`, the `p.value == 0` branch:

```r
} else {
  subset1 <- mydata_sorted[mydata_sorted[, cur_col] <= test.results$cutpoint,
                           -meta$covariate.ids, drop = FALSE]
  subset2 <- mydata_sorted[mydata_sorted[, cur_col] > test.results$cutpoint,
                           -meta$covariate.ids, drop = FALSE]
}
```

For `level == "dummy"`, `sctest_dummy()` returns `cutpoint <- levels_cov[1]`
(a level label). `Ops.factor` returns `NA` for `<=` and `>` on an unordered
factor, and indexing a data frame with an all-`NA` logical vector gives
`nrow(mydata)` rows of `NA`. `fitSubmodels()` then returns `NA`, so
`LL.ratio` and `pchisq(LL.ratio, ...)` are `NA`, and
`isTRUE(pval < p.max | ...)` is `FALSE`: the covariate can never become the
best split. Ordered factors (`<=` is defined) and numeric covariates are not
affected; multi-level unordered factors use `best_partition` and are not
affected.

## Suggested fix

Split a dummy covariate by level, as `growTree()` does when it applies the
`%in%` rule:

```r
} else if (level == "dummy") {
  in_level <- mydata[, cur_col] == test.results$cutpoint
  subset1 <- mydata[in_level, -meta$covariate.ids, drop = FALSE]
  subset2 <- mydata[!in_level, -meta$covariate.ids, drop = FALSE]
} else {
  # unchanged: <= / > for metric and ordinal covariates
}
```

With this change applied to `906d872`, the n = 3000 run reports
`LM, test statistic: 2803.65, p-value: 0` for `g` and the tree is
`g in [ a ] [N=3000 LR=2803.65, df=2]` with two nodes of 1500.
`tests/testthat/test-score-tests.R`, `test-dummy-split.R` and
`test-splitting-unordered.R` still pass. A regression test could assert that
the reprex at n = 3000 splits on `g`.
