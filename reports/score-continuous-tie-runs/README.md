# Continuous score test evaluates cut positions inside runs of ties

## Summary

`sctest_continuous()` (the default asymptotic `maxLM` test for numeric
covariates with `method = "score"`) takes the maximum of the LM statistic over
**every row position** in the trimmed window, including positions in the middle
of a run of tied covariate values. A split `x <= c` can only separate the data
after the *last* row of a tie run, so those interior positions are not
realizable. Within a tie run the rows keep their storage order, so the
statistic there depends on how the data happen to be sorted, not on `x`.

For a pure-noise binary numeric covariate (210 zeros / 190 ones) with the rows
stored in outcome order, the reported statistic is 113.65 (p = 0) while the
statistic at the only realizable split is 2.26 (chi-square p = 0.32). With ML
the p == 0 likelihood-ratio tie-break hides this; with an estimator that has no
log-likelihood (e.g. WLS) the tree splits on noise. The same pattern was first
seen on the shipped `lgcm` data: `lgcm$noise` (binary numeric, 210/190) gave
maxLM 146 at a row inside the 0-block of a linear growth model, hence p = 0.

## Environment

- semtree 0.11.0 at commit `906d872` (`R/sctest_continuous.R`)
- R 4.6.2, lavaan 0.7.4, OpenMx 2.23.3, strucchange 1.6.0, sandwich 3.1.3
- Linux

## Minimal reproducible example

`reprex.R` (runtime about 5 s). It calls the internal functions
`gefp_semtree()`, `vcov_semtree.lavaan()` and `sctest_continuous()` the same
way `ScoreSplit()` does (fetched with `getFromNamespace()`). Run it with an
installed semtree or against a source tree:

```sh
git archive 906d872 | tar -x -C /tmp/semtree-906d872
SEMTREE_SRC=/tmp/semtree-906d872 Rscript reprex.R
```

```r
# semtree: sctest_continuous() maximises the maxLM statistic over cut
# positions inside runs of tied covariate values, which cannot be realized
# as splits.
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
vcov_semtree.lavaan <- getFromNamespace("vcov_semtree.lavaan", "semtree")
gefp_semtree <- getFromNamespace("gefp_semtree", "semtree")
sctest_continuous <- getFromNamespace("sctest_continuous", "semtree")
suppressMessages(library(lavaan))

# Pure noise: x is a binary numeric covariate (210 zeros, 190 ones) that is
# independent of y. The rows happen to be stored sorted by y (e.g. a data set
# exported in outcome order); order() keeps that order within ties of x.
set.seed(1)
n <- 400
d <- data.frame(y = rnorm(n), x = sample(rep(c(0, 1), c(210, 190))))
d <- d[order(d$y), ]
fit <- sem("y ~~ y; y ~ 1", data = d)

# Score process ordered by x, exactly as ScoreSplit() builds it.
scores <- lavScores(fit)
colnames(scores) <- unique(names(coef(fit)))
vcov_root <- (vcov_semtree.lavaan(fit) * n) |>
  solve() |>
  strucchange::root.matrix()
ord <- order(d$x)
x_sorted <- d$x[ord]
scus <- gefp_semtree(
  x = fit,
  order.by = x_sorted,
  vcov = vcov_root,
  scores = scores[ord, , drop = FALSE],
  decorrelate = TRUE,
  sandwich = FALSE,
  parm = NULL
)

# LM statistic at every cut position k (first k rows vs. the rest).
csp <- as.matrix(scus$process)[-1, , drop = FALSE]
tt <- seq_len(n) / n
lm_k <- rowSums(csp^2) / (tt * (1 - tt))

# The only split x can realize is after the last 0 (k = 210).
k_real <- sum(x_sorted == 0)
k_from <- floor(0.15 * n) # first position sctest_continuous() scans
k_max <- which.max(lm_k[k_from:k_real]) + k_from - 1
data.frame(
  position = c(
    "max inside the 0-block (unrealizable)",
    "end of 0-block (x <= 0.5)"
  ),
  k = c(k_max, k_real),
  x_at_k = x_sorted[c(k_max, k_real)],
  x_at_k_plus_1 = x_sorted[c(k_max, k_real) + 1],
  LM = lm_k[c(k_max, k_real)],
  row.names = NULL,
  stringsAsFactors = FALSE
) |>
  print()

# What semtree's continuous score test reports: the inflated maximum, p = 0.
test <- sctest_continuous(
  x_sorted,
  scus,
  from = 0.15,
  to = 0.85,
  min.bucket = 20
)
test[c("statistic", "p.value", "cutpoint")] |> str()

# Correct asymptotic p-value at the only realizable split (chi-square, 2 df).
pchisq(lm_k[k_real], df = 2, lower.tail = FALSE) |> print()

# ML: p = 0 triggers the likelihood-ratio tie-break at cutpoint 0.5, which
# masks the bug (no split). WLS has no log-likelihood, so p = 0 is kept and
# the tree splits on pure noise.
grow <- function(estimator) {
  fit <- sem("y ~~ y; y ~ 1", data = d, estimator = estimator)
  ctrl <- semtree_control(method = "score", max.depth = 1)
  suppressMessages(semtree(fit, data = d, control = ctrl))
}
grow("ML") |> print()
grow("WLS") |> print()

# Shuffling the rows (same data, different storage order) removes the effect.
set.seed(2)
d <- d[sample(n), ]
grow("WLS") |> print()
```

Output:

```
                               position   k x_at_k x_at_k_plus_1         LM
1 max inside the 0-block (unrealizable)  60      0             0 113.654612
2             end of 0-block (x <= 0.5) 210      0             1   2.259079
List of 3
 $ statistic: Named num 114
  ..- attr(*, "names")= chr "0"
 $ p.value  : num 0
 $ cutpoint : num 0.5
       0 
0.323182 
x Variable x is numeric but has only few unique values. Consider recoding as ordered factor.
<U+221A> Tree construction finished [took less than a second].
SEMtree with numbered nodes
 |-[1] TERMINAL [N=400]
x Variable x is numeric but has only few unique values. Consider recoding as ordered factor.
<U+221A> Tree construction finished [took less than a second].
SEMtree with numbered nodes
 |-[1] x >= 0.5 [N=400 LR=110.09, df=2]
 |   |-[2] TERMINAL [N=210]
 |   |-[3] TERMINAL [N=190]
x Variable x is numeric but has only few unique values. Consider recoding as ordered factor.
<U+221A> Tree construction finished [took less than a second].
SEMtree with numbered nodes
 |-[1] TERMINAL [N=400]
```

## Observed vs expected

| | observed | expected |
|---|---|---|
| position of the maximum | k = 60, between two rows with `x = 0` | k = 210, after the last `x = 0` |
| maxLM statistic | 113.65 | 2.26 |
| asymptotic p-value | 0 | not significant (0.97 from `supLM`, 0.32 from chi-square at the single split) |
| tree, ML | no split (masked by LR tie-break) | no split |
| tree, WLS | `x >= 0.5`, splits on noise | no split |
| tree, WLS, rows shuffled | no split | no split |

The result for one data set changes with the row order, which a split rule
on `x` cannot see.

## Cause

`R/sctest_continuous.R`:

```r
CSP_sub <- CSP[n1:n2, , drop = FALSE]
CSP2_sub <- CSP_sub^2
tt <- n1:n2 / n
CSP2_sub <- CSP2_sub / (tt * (1 - tt))
cov_sort2_sub <- cov_sort2[n1:n2]
rows <- rowSums(CSP2_sub)
max_row <- which.max(rows)
```

`rows` holds one LM value per row position `n1:n2`. When `x` has ties, most of
these positions lie inside a run of equal values. The code afterwards maps the
maximising row to `max_cov` and sets the cutpoint halfway to the next distinct
value, so the reported cutpoint is realizable but the reported statistic (and
`par.contrib`) belongs to a different, unrealizable position. The existing
"first_outside" check only handles a run that crosses the upper trimming bound.
Because `order()` is stable, the order within a tie run is the storage order of
the data; if that correlates with the outcome (sorted files, data appended by
group, IDs), the interior partial sums are large.

When p underflows to 0, `ScoreSplit()` refits the model at the (realizable)
cutpoint and replaces p with the LR p-value, which masks the problem for ML
fits. It does not mask it for non-likelihood estimators, and it still costs
two extra refits per affected covariate per node.

## Suggested fix

Only consider positions at the end of a tie run. Since `cov_sort2` is sorted,
the last row of each run is `!duplicated(cov_sort2, fromLast = TRUE)`:

```r
cov_sort2 <- round(cov_sort, digits = 14)
# a split can only be realized after the last row of a run of ties
run_end <- !duplicated(cov_sort2, fromLast = TRUE)
...
rows <- rowSums(CSP2_sub)
rows[!run_end[n1:n2]] <- -Inf
max_row <- which.max(rows)
```

applied at both places where `rows` is computed. A guard is needed for the
case where no run ends inside `n1:n2` (`all(rows == -Inf)`), returning the
existing `statistic = NA, p.value = 1` result. With this change applied to
`906d872`, the reprex reports statistic 2.26, p = 0.973, and none of the
three trees split; `tests/testthat/test-score-tests.R`, `test-dummy-split.R`
and `test-splitting-unordered.R` still pass.

The `supLM` p-value still assumes a continuum of cut positions in
`[from, to]`, so it is conservative when only a few positions are
realizable. For covariates with few distinct values, treating them as ordered
factors (`sctest_ordinal()`, as the existing message already suggests) or
using a test over the realizable positions only would be more accurate.
