# Score trees split on non-converged or inadmissible node models

## Summary

With `semtree_control(method = "score")` (default asymptotic score tests),
`growTree()` fits the node model and passes it to `ScoreSplit()` without
checking whether that fit converged or is admissible. It only stops on a run
error (`try-error`) or a `NULL` model. `checkModel()`, which implements
`exclude.heywood`, `exclude.code` and `check.convergence`, is called only on
candidate child fits in `fitSubmodels()` (naive / fair path). So a score tree
can choose a split from the scores of an inadmissible model (here: a negative
residual variance), even with `exclude.heywood = TRUE` and
`check.convergence = TRUE` (the defaults), and the user is not told. For
lavaan, the node refit is wrapped in `suppressWarnings()`, which also hides
lavaan's own warnings about the solution.

Both examples below show an inadmissible (Heywood) node with a converged
optimizer. Neither shows a non-converged node; the claim for
`check.convergence` rests on `checkModel()` never being called on the score
path (see "Where in the code").

In a SimDesign simulation of Arnold et al. (2021) growth-curve and CFA models
this happened in 1-3 of 9900 trees per method.

## Environment

- semtree 0.11.0 at commit `906d872`
- R 4.6.2, lavaan 0.7.4, OpenMx 2.23.3, strucchange 1.6.0, sandwich 3.1.3,
  MASS 7.3.66, pkgload 1.5.3
- Linux

## How to run

Each script runs in under 10 s. Run with an installed semtree, or against a
source tree:

```sh
mkdir -p /tmp/semtree-906d872
git archive 906d872 | tar -x -C /tmp/semtree-906d872
SEMTREE_SRC=/tmp/semtree-906d872 Rscript reprex-lavaan.R
SEMTREE_SRC=/tmp/semtree-906d872 Rscript reprex-openmx.R
```

Both are deterministic. Only the `semtree source:` line and semtree's own
progress line (`Tree construction finished [took ...]`) differ between runs
and machines. Full outputs: `reprex-lavaan.out`, `reprex-openmx.out`.

## lavaan example (`reprex-lavaan.R`)

One-factor CFA `f =~ y1 + y2 + y3` with meanstructure, N = 800, `set.seed(1)`.
In group `g1 = "b"` the population correlations are r12 = .2,
r13 = r23 = .6, so a one-factor model needs lambda3^2 = r13 r23 / r12 > 1:
the residual variance of `y3` must be negative. `g2` shifts the mean of `y2`
inside `g1 = "b"` (which also lowers the realised r12 to .152, implied
lambda3^2 = 2.06).

```r
fit <- cfa("f =~ y1 + y2 + y3", data = d, meanstructure = TRUE)
ctrl <- semtree_control(method = "score", max.depth = 2)
options(warn = 1)
tree <- semtree(fit, data = d, control = ctrl)

node <- g1_b_child(tree) # child of the root holding the g1 = "b" rows
lavInspect(node$model, "converged")
lavInspect(node$model, "post.check")
semtree:::checkModel(node$model, ctrl)
node$rule
```

```
exclude.heywood = TRUE  check.convergence = TRUE  (defaults)
SEMtree with numbered nodes
 |-[1] g1  in [ a  ] [N=800 LR=353.35, df=9]
 |   |-[2] g2  in [ x  ] [N=400 LR=92.03, df=9]
 |   |   |-[3] TERMINAL [N=200]
 |   |   |-[4] TERMINAL [N=200]
 |   |-[5] TERMINAL [N=400]

Node 2 (the g1 = 'b' child of the root)
  N: 400
  converged: TRUE
  post.check: FALSE
  negative variances: y3 ~~ y3 = -1.146
  semtree:::checkModel(node model, ctrl): FALSE
  yet it is split on: g2 %in% x  p = 6.36e-16
```

Refitting node 2's data with the same call `growTree()` uses, but capturing
instead of suppressing warnings, shows what semtree hides:

```
  - lavaan->lav_step11_estoptim():
   the optimizer claimed the model converged, but the solution seems to have
   run away: the estimated residual variance of y3 is -1.146, while its
   observed variance is only 1.082; [...]
  - lavaan->lav_object_post_check():
   some estimated ov variances are negative
```

No warning or message is raised during `semtree()` (with `options(warn = 1)`).
Seeds 2-4 behave the same: root split on `g1`, the `g1 = "b"` node has
`post.check` FALSE and is split on `g2`. (The "run away" wording is from
lavaan 0.7.4; older versions only give the post.check warning.)

## OpenMx example (`reprex-openmx.R`)

One-factor RAM model on `x1`-`x3`, ML, raw data, no lbounds on variances.
Binary covariates `g` and `z`, 150 rows per (g, z) cell generated with
`MASS::mvrnorm(empirical = TRUE)`, so sample moments are exact. In `g = 1`,
x1 correlates .8 with x2 and x3 while x2 and x3 correlate .5, so the ML
residual variance of x1 is 1 - .64 / .5 = -0.28. `z = 1` shifts the mean of
x2 inside `g = 1`.

```r
ctrl_score <- semtree_control(method = "score", max.depth = 2)
score <- grow(ctrl_score) # semtree(), recording all warnings/messages
report(score)             # per node: N, status code, negative variances, split
semtree:::checkModel(node2$model, ctrl_score)
```

```
== Root model fitted to all data ==
status code: 0
   l2    l3    e1    e2    e3    vf    m1    m2    m3
0.833 0.587 0.719 0.606 0.717 1.523 1.000 0.375 0.000

== method = 'score'; exclude.heywood = TRUE ; check.convergence = TRUE ==
SEMtree with numbered nodes
 |-[1] g  in [ 0  ] [N=600 LR=429.23, df=9]
 |   |-[2] z  in [ 0  ] [N=300 LR=194.86, df=9]
 |   |   |-[3] TERMINAL [N=150]
 |   |   |-[4] TERMINAL [N=150]
 |   |-[5] TERMINAL [N=300]
node 1 | N = 600 | status code = 0 | negative variances: none | containsHeywoodCases = FALSE | split on g, p = 7.87e-87
node 2 | N = 300 | status code = 0 | negative variances: e1 = -0.278 | containsHeywoodCases = TRUE | split on z, p = 3.96e-37
[...]
warnings/messages raised during semtree(): 0

== Refit of node 2 data (g == 1, N = 300 ) ==
              l2    l3     e1    e2    e3    vf m1   m2 m3
node_model 0.625 0.625 -0.278 1.059 0.497 1.271  2 0.75  0
mxTryHard  0.625 0.625 -0.278 1.059 0.497 1.271  2 0.75  0
mxRun      0.625 0.625 -0.278 1.059 0.497 1.271  2 0.75  0
e1 estimate -0.278 SE 0.091 | analytic value 1 - .8 * .8 / .5 = -0.28
checkModel(node model, default control): FALSE
```

OpenMx does not warn about a negative variance, and this path only wraps the
fit in `suppressMessages()`, so here the silence comes from the missing
admissibility check, not from suppressed warnings.

## Where in the code (906d872)

- `R/growTree.R:113-145`: the node model is refit (`mxTryHard()` for OpenMx;
  `try(suppressWarnings(fitfun(parTable(model), ...)))` for lavaan,
  line 137).
- `R/growTree.R:175-185`: the only checks on the node model are
  `is(node$model, "try-error")` and `is.null(node$model)`.
- `R/growTree.R:321`: `ScoreSplit(node$model, mydata, control, ...)` is
  called with nothing in between.
- `checkModel()` (`R/checkModel.R`) is called only in `R/fitSubmodels.R`
  (lines 54, 63, 176, 201, 309; a TODO at 330), i.e. on candidate child fits.
- `R/semtree.control.R:116, 125, 136`: defaults `exclude.heywood = TRUE`,
  `exclude.code = NA`, `check.convergence = TRUE`. The documentation of
  `check.convergence` says "Should convergence be checked when growing a
  tree".

## Contrast with `method = "naive"`

Naive applies `checkModel()` to every candidate child fit, so a split whose
child is a Heywood case is rejected (silently unless `verbose = TRUE`, which
prints "Model ignored because of Heywood Case").

- lavaan: naive splits the root on `g2` (LR = 56.35, df = 9) instead of `g1`;
  its two N = 400 children stay terminal. No inadmissible node is split, but
  the strongest heterogeneity (`g1`) is passed over without notice.
- OpenMx: naive splits the root on `z` (p = 1.13e-34); both children are
  admissible. With `exclude.heywood = FALSE`, naive takes the same shape as
  the score tree: `g`, then `z` inside the Heywood node 2 (e1 = -0.278,
  p = 2.14e-62). So the check works on the naive path and is skipped on the
  score path.

## Secondary defects (confirmed at 906d872)

1. `R/hasConverged.R:11` contains a stray `browser()`, in the MxModel branch
   taken when `output`, `output$status` or `output$status$code` is `NULL`
   (e.g. an unrun model), just before `warning("Could not check
   convergence!")`. In an interactive session this drops the user into the
   debugger; in `Rscript` the following script lines are consumed as
   debugger commands. No internal call path reaching it was shown; fitted
   node models always carry a status code.
2. `R/checkModel.R` tests `inherits(model, "OpenMx")`. OpenMx models have
   class `MxRAMModel` / `MxModel` (package attribute `"OpenMx"`), so
   `inherits(mxModel("m", type = "RAM"), "OpenMx")` is `FALSE` and the
   `exclude.code` block never runs on any path.
3. For lavaan, `containsHeywoodCases()` only checks for negative diagonal
   variance estimates. A non-positive-definite latent covariance matrix with
   positive variances (lavaan `post.check` FALSE) is not caught even where
   `checkModel()` is used.

## Expected behaviour / suggested fix

After the node model is fitted in `growTree()` and before any split is
evaluated (all methods, at least `"score"`), check it:

- lavaan: `lavInspect(model, "converged")` and `lavInspect(model,
  "post.check")`;
- OpenMx: status code (honouring `exclude.code`) and `containsHeywoodCases()`;
- i.e. call `checkModel(node$model, control)`, so `check.convergence`,
  `exclude.heywood` and `exclude.code` apply to the node model as documented.

If the check fails, make the node terminal, set `node$term.reason` (e.g.
"Node model did not converge" / "Node model is inadmissible (Heywood
case)"), and tell the user (`ui_warn()` or a warning collected on the tree),
rather than suppressing lavaan's warnings unseen. Fixing secondary defect 2
(`inherits(model, "MxModel")`) and removing the `browser()` are needed for
these checks to work for OpenMx. The same hook is the natural place for a
later fallback, e.g. refitting an inadmissible node with a SAM-based
estimator before scoring.
