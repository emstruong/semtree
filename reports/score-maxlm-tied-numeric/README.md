# Asymptotic maxLM re-windows `to` after looking at the maximum, so tied numeric covariates get conservative p-values and are under-selected

## Summary

`sctest_continuous()` (the default asymptotic `maxLM` test for numeric
covariates with `method = "score"`) first maximises the LM statistic over
rows `n1..n2` (`n2 = floor(to * n)`). If the maximising row lies in the run
of tied covariate values that contains row `n2`, it shortens the window to
the row before that run, takes the maximum again and computes the p-value
from `supLM(from, (s - 1) / n)`, where `s` is the first row of that run.
Otherwise it uses `supLM(from, to)`.

The decision depends on where the maximum falls. The reported statistic is
always the maximum over the shorter window `n1..s - 1`. In most data sets it
is still judged against the null distribution of the full window
`[from, to]`. So for a numeric covariate with ties near `to`, the p-value is
stochastically too large under H0. When several covariates compete, the
smallest p wins, so such a covariate is selected too rarely. The defect does
not shrink with n: it depends on how many cases the straddling run holds,
not on the sample size.

The size of the effect, under H0 with n = 100, q = 6 and
x = `round(runif(n), 1)` (11 values), is shown in `reprex.out`:

- P(p <= .5) drops from .446 to .424. The paired difference is -2.20 pp
  (MCSE .10).
- P(p <= .05) drops from .0379 to .0357. The paired difference is -0.22 pp
  (.03).
- Against an independent continuous covariate tested on the same scores, x
  wins .485 of the time instead of .500. The paired difference is
  +1.55 pp (.09).

## Environment

- semtree 0.11.0 at commit `906d872` (`R/sctest_continuous.R`, lines 43-68)
- R 4.6.2, lavaan 0.7.4, OpenMx 2.23.3, strucchange 1.6.0, sandwich 3.1.3
- Linux

## Minimal reproducible example

`reprex.R` (runtime about 35 s, one core, fixed seeds). It uses null score
processes (iid normal score rows, independent of the covariates) in the
format `ScoreSplit()` passes to the internal `sctest_continuous()`, so no
model is fitted. Run it against a source tree:

```sh
git archive 906d872 | tar -x -C /tmp/semtree-906d872
SEMTREE_SRC=/tmp/semtree-906d872 Rscript reprex.R
```

```r
# semtree: sctest_continuous() re-windows the upper trimming bound `to`
# depending on where the maximum falls, which makes the asymptotic maxLM
# p-value of a numeric covariate with ties conservative and biases variable
# selection against it.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex.R
# Runtime: about 35 seconds (one core).

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
sctest_continuous <- getFromNamespace("sctest_continuous", "semtree")

n <- 100
q <- 6 # parameters, as in a linear growth curve model
from <- 0.15
to <- 0.85
min_bucket <- 10

# Null score process: n iid score rows (independent of every covariate),
# centred, cumulated in the order of the covariate and scaled by 1 / sqrt(n),
# in the format ScoreSplit() passes to sctest_continuous().
process_by <- function(scores, covariate) {
  ord <- order(covariate) # stable: ties keep the row order
  centred <- sweep(scores, 2, colMeans(scores))
  cusum <- apply(centred[ord, , drop = FALSE], 2, cumsum) / sqrt(n)
  list(
    covariate_sorted = covariate[ord],
    scus = list(process = rbind(0, cusum))
  )
}

# The same test without the data-dependent re-window (906d872,
# R/sctest_continuous.R lines 43-68): maxLM over all positions n1..n2,
# p-value from supLM(from, to).
lm_positions <- function(scus) {
  csp <- as.matrix(scus$process)[-1, , drop = FALSE]
  n1 <- floor(from * n)
  n2 <- floor(to * n)
  tt <- n1:n2 / n
  rowSums(csp[n1:n2, , drop = FALSE]^2) / (tt * (1 - tt))
}
p_no_rewindow <- function(scus) {
  strucchange::supLM(from = from, to = to)$computePval(
    x = max(lm_positions(scus)),
    nproc = q
  )
}

# ---- 1. One data set ---------------------------------------------------------
# x has 11 values (U[0, 1] rounded to one digit). The run of x = 0.8 straddles
# row floor(.85 n) = 85; here the maximum over rows 15..85 falls inside it.
set.seed(3)
repeat {
  x <- round(runif(n), 1)
  scores <- matrix(rnorm(n * q), n, q)
  pr <- process_by(scores, x)
  lm_k <- lm_positions(pr$scus)
  xs <- pr$covariate_sorted
  s <- match(xs[85], xs) # first row of the run that contains row 85
  if (xs[86] == xs[85] && which.max(lm_k) + 14 >= s) break
}
shipped <- sctest_continuous(xs, pr$scus, from, to, min_bucket)
data.frame(
  quantity = c(
    "first row s of the run containing row 85",
    "argmax over rows 15..85",
    "max LM over rows 15..85",
    "max LM over rows 15..(s - 1)",
    "shipped statistic",
    "shipped p-value: supLM(.15, (s - 1) / n)",
    "p of the shipped statistic under supLM(.15, .85)",
    "p without re-window: max over 15..85, supLM(.15, .85)"
  ),
  value = c(
    s,
    which.max(lm_k) + 14,
    max(lm_k),
    max(lm_k[seq_len(s - 15)]),
    unname(shipped$statistic),
    shipped$p.value,
    strucchange::supLM(from, to)$computePval(shipped$statistic, nproc = q),
    p_no_rewindow(pr$scus)
  ),
  stringsAsFactors = FALSE
) |>
  print(digits = 4, right = FALSE)

# ---- 2. Monte Carlo under H0 ---------------------------------------------------
# Every replication: one set of null scores, a tied covariate x (as above) and
# an independent continuous covariate u, both tested on the same scores.
set.seed(20061)
R <- 20000
one <- function(i) {
  scores <- matrix(rnorm(n * q), n, q)
  tied <- process_by(scores, round(runif(n), 1))
  cont <- process_by(scores, runif(n))
  c(
    tied_shipped = sctest_continuous(
      tied$covariate_sorted,
      tied$scus,
      from,
      to,
      min_bucket
    )$p.value,
    tied_no_rewindow = p_no_rewindow(tied$scus),
    cont_shipped = sctest_continuous(
      cont$covariate_sorted,
      cont$scus,
      from,
      to,
      min_bucket
    )$p.value
  )
}
p <- vapply(seq_len(R), one, numeric(3)) |> t()

est <- \(z) sprintf("%.4f (%.4f)", mean(z), sd(z) / sqrt(length(z)))
cat("\nR =", R, "null replications, n =", n, ", q =", q, "\n")
data.frame(
  p_value = c(
    "tied x, shipped",
    "tied x, no re-window",
    "continuous u, shipped"
  ),
  `P(p <= .05)` = apply(p <= 0.05, 2, est),
  `P(p <= .5)` = apply(p <= 0.5, 2, est),
  `mean p` = apply(p, 2, est),
  check.names = FALSE,
  row.names = NULL,
  stringsAsFactors = FALSE
) |>
  print(right = FALSE)

fired <- abs(p[, "tied_shipped"] - p[, "tied_no_rewindow"]) > 1e-12
cat("re-window fired:", est(fired), "\n")
cat(
  "P(p <= .5) for tied x where it fired: shipped",
  sprintf("%.3f", mean(p[fired, "tied_shipped"] <= 0.5)),
  "| no re-window",
  sprintf("%.3f", mean(p[fired, "tied_no_rewindow"] <= 0.5)),
  "\n"
)

# Selection between the two covariates (smallest p), as ScoreSplit() does.
# Under H0 both are equally likely to be selected (target .5).
wins_shipped <- p[, "tied_shipped"] < p[, "cont_shipped"]
wins_no_rewindow <- p[, "tied_no_rewindow"] < p[, "cont_shipped"]
cat(
  "P(tied x selected over u): shipped",
  est(wins_shipped),
  "| no re-window",
  est(wins_no_rewindow),
  "| paired difference",
  est(wins_no_rewindow - wins_shipped),
  "\n"
)
for (level in c(0.5, 0.05)) {
  cat(
    "paired P(p <=",
    level,
    "), tied x, shipped - no re-window:",
    est((p[, "tied_shipped"] <= level) - (p[, "tied_no_rewindow"] <= level)),
    "\n"
  )
}
```

Output (`reprex.out`):

```
  quantity                                              value  
1 first row s of the run containing row 85              79.0000
2 argmax over rows 15..85                               85.0000
3 max LM over rows 15..85                               16.6612
4 max LM over rows 15..(s - 1)                          13.8650
5 shipped statistic                                     13.8650
6 shipped p-value: supLM(.15, (s - 1) / n)               0.2907
7 p of the shipped statistic under supLM(.15, .85)       0.3190
8 p without re-window: max over 15..85, supLM(.15, .85)  0.1470

R = 20000 null replications, n = 100 , q = 6 
  p_value               P(p <= .05)     P(p <= .5)      mean p         
1 tied x, shipped       0.0357 (0.0013) 0.4240 (0.0035) 0.5590 (0.0021)
2 tied x, no re-window  0.0379 (0.0014) 0.4460 (0.0035) 0.5434 (0.0021)
3 continuous u, shipped 0.0406 (0.0014) 0.4415 (0.0035) 0.5431 (0.0021)
re-window fired: 0.1255 (0.0023) 
P(p <= .5) for tied x where it fired: shipped 0.248 | no re-window 0.423 
P(tied x selected over u): shipped 0.4852 (0.0035) | no re-window 0.5008 (0.0035) | paired difference 0.0155 (0.0009) 
paired P(p <= 0.5 ), tied x, shipped - no re-window: -0.0220 (0.0010) 
paired P(p <= 0.05 ), tied x, shipped - no re-window: -0.0022 (0.0003) 
```

## Observed vs expected

| Under H0 (n = 100, x = `round(runif(n), 1)`) | Observed (shipped) | Expected |
|---|---|---|
| P(p <= .5), tied x | .424 | the same as a continuous covariate (.4415 here; .446 without the re-window) |
| P(p <= .05), tied x | .0357 | .0406 (continuous), .0379 without the re-window |
| P(tied x selected over continuous u) | .485 | .500 |
| p when the re-window fires | P(p <= .5) = .248 | .423 |

Section 1 of the reprex shows one data set. The maximum over rows 15..85 is
16.66, at row 85, inside the run of x = 0.8 that starts at row 79. The
function drops rows 79..85, reports 13.87 and computes p = .29 from
`supLM(.15, .78)`. Without the re-window the test gives p = .147.

### The same effect in a full tree

The simulation branch (`claude/permutation-score-tests`,
`simulation/check-x5-ties.R`) shows the effect in a full tree. Its setup
follows Hothorn, Hornik and Zeileis (2006, Table 1), with a linear growth
curve model fitted in lavaan:

- n = 100 and 1000
- five numeric covariates; X5 = `round(runif(n), 1)`
- one binary factor
- a forced root split, selecting the smallest p

Both variants are evaluated on the same score process in each replication,
and pooled over independent runs:

- Removing lines 43-68 raises X5's selection by +1.16 pp (MCSE .05) at
  n = 100 and +0.97 pp (.10) at n = 1000 (three runs each, paired). The
  target is 16.7 percent.
- It closes the gap to the four continuous covariates: X5 minus their mean
  goes from -1.14 pp (.19) to +0.25 pp (.19) at n = 100.

## Cause

`R/sctest_continuous.R`, lines 43-68 at `906d872`:

```r
tab <- table(cov_sort2)
freq <- proportions(tab)
cum_prop <- cumsum(freq)
# largest accepted unique value of the covariate
first_outside <- cov_sort2[!duplicated(cov_sort2)][cum_prop > to][1]
if (max_cov >= first_outside) {
  first_inside <- rev(cov_sort2[!duplicated(cov_sort2)][cum_prop <= to])[1]
  ...
  n2 <- sum(cov_sort2 <= first_inside)
  to <- n2 / n
  ...
  rows <- rowSums(CSP2_sub)
  max_row <- which.max(rows)
  max_cov <- cov_sort2_sub[max_row]
}
...
functional <- strucchange::supLM(from = from, to = to)
```

The block appears to exist to keep the cut point legal. Without it, a
maximum in the straddling run would put the cut point after that run, which
can leave fewer than `min.bucket` cases (or fewer than `1 - to` of them) on
the right. But it changes the test as well as the cut point:

- **Not fired:** the maximum lies before `s`, so it equals the maximum over
  `n1..s - 1`, and p comes from `supLM(from, to)`.
- **Fired:** the maximum over `n1..s - 1` is taken again, and p comes from
  `supLM(from, (s - 1) / n)`.

So the statistic is always a shorter-window maximum, but the null
distribution it is judged against is the shorter window's only when the
maximum fell in the dropped run. A shorter-window maximum judged against the
full-window null is conservative.

Under H0 the rows are exchangeable and independent of x, so the stable
`order()` used by `ScoreSplit()` is a uniformly random permutation of the
score rows. The process at every position `n1..n2`, including positions
inside tie runs, then has exactly the distribution it has for a continuous
covariate. Without the block, the test of a tied covariate is therefore
exactly as calibrated as that of a continuous one (rows 2 and 3 of the
table).

There is also a float quirk. `cumsum(proportions(tab)) > to` can be TRUE by
rounding when exactly `floor(to * n)` cases are at or below a value. That
marks a run ending exactly at `n2` as straddling. In the simulation this
happened in 1.8 percent of X5 tests at n = 100, but changed the p-value in
only 0.4 percent. Integer counts avoid it:
`cumsum(as.vector(tab)) > floor(to * n)`.

## Suggested fix

Separate the test from the cut-point search, as `partykit::ctree()` does:

1. Compute the statistic over every position `n1..n2` and its p-value from
   `supLM(from, to)`. That is, drop the re-window for the test.
2. Choose the reported cut point separately: the best realizable position,
   i.e. the last row of a tie run, inside `n1..n2`.

The following sketch replaces the block from `max_row <- which.max(rows)`
through the end of the `if (max_cov >= first_outside) { ... }` block:

```r
max_row <- which.max(rows)
# the test uses every position n1..n2 and supLM(from, to); the cut point
# is chosen separately among realizable cuts (the last row of a run of
# ties) inside the window
run_end <- !duplicated(cov_sort2, fromLast = TRUE)[n1:n2]
if (!any(run_end)) {
  return(list(statistic = NA,
              p.value = 1,
              cutpoint = NA,
              par.contrib = NA))
}
cut_rows <- which(run_end)
cut_row <- cut_rows[which.max(rows[cut_rows])]
max_cov <- cov_sort2_sub[cut_row]
```

What this change does, applied to `906d872`:

- `reprex.R` gives identical results for "shipped" and "no re-window".
  P(tied x selected over u) becomes .5008 (.0035).
- `tests/testthat/test-score-tests.R` and `test-splitting-unordered.R`
  still pass (run with `NOT_CRAN=true`).
- `test-score-minN.R` fails both with and without the change. It is an
  unseeded forest and already fails at `906d872`.

### Interaction with `score-continuous-tie-runs`

The fix suggested in `reports/score-continuous-tie-runs/` is different. It
restricts the maximum to run ends but keeps the `supLM` p-value. Under H0
with random row order that makes tied covariates much more conservative. In
the simulation above it halves X5's forced selection, to about 8 percent
instead of 16.7 (one run, R = 20,000; not replicated).

The two issues pull in opposite directions:

- Evaluating positions inside tie runs is what keeps a tied covariate
  calibrated when the row order is random.
- But it makes the test depend on the storage order when that order is
  related to the outcome.

A test over the realizable cuts only would need a null distribution for
that discrete set of positions, not Hansen's continuous `supLM`
approximation. One option is a simulated maximum over the realizable
positions, as `sctest_ordinal()` does for ordered factors. That test's
calibration at small and large n would have to be checked first.
