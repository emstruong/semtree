# `mxScores_df()` returns wrong case-wise scores for covariance parameters

## Summary

For OpenMx models with definition variables, `mxScores()` dispatches to
`mxScores_df()` (`R/mxScores.R`, `if (OpenMx::imxHasDefinitionVariable(x))`).
On **complete data**, the scores it returns for every parameter that enters
the model-implied covariance matrix (variances, covariances, loadings,
regressions among latent variables) do not match the case-wise gradient of
the log-likelihood. Their column sums are far from zero at the ML estimate.
Scores for mean parameters and for the definition-variable effect on the
means are correct.

`ScoreSplit()` uses these scores for the score-based tests
(`control$method = "score"`), so the test statistics for any OpenMx model with
definition variables are computed from wrong scores.

The bug is present at base commit `906d872`, and `mxScores_df()` is unchanged
up to `50f024c` (main) and on `claude/score-missing-data`.

## Environment

- R 4.6.2 (2026-10-29), x86_64-pc-linux-gnu, Ubuntu 24.04.5 LTS
- OpenMx 2.23.3, lavaan 0.7.4
- semtree 0.11.0 at `50f024c` (same `R/` code as `906d872`), loaded with
  `devtools::load_all()`
- `control$linear = TRUE` (the default), the analytic-Jacobian branch

## Reprex

`reports/mxscores-df/reprex.R`. Run it with an installed semtree, or point
`SEMTREE_SRC` at a source checkout:

```sh
SEMTREE_SRC=/path/to/semtree Rscript reports/mxscores-df/reprex.R
```

It fits three models on complete simulated data and compares
`mxScores()` with `OpenMx::imxRowGradients(model) / -2` (numerical row
gradients of the -2 log-likelihood, converted to log-likelihood scores):

1. a one-factor model where the definition variable `data.x` is the mean of a
   fixed latent variable that regresses on both indicators (definition
   variable in `M`);
2. a linear growth curve with individually varying time loadings
   `data.t1`, `data.t2` (definition variables in `A`);
3. control: model 1 without the definition variable, which goes through
   `mxScores_standard()`.

Output (OpenMx's "Running ..." lines removed, sessionInfo shortened):

```
== Model 1: definition variable in M ==
definition variable: TRUE | linear: TRUE
max |analytic - numeric| per parameter:
       b       e1       e2       vF      mu1      mu2
1.19e-10 6.19e-01 6.48e-01 1.44e+00 1.18e-10 4.15e-11
column sums of analytic scores (should be ~0 at the MLE):
      b      e1      e2      vF     mu1     mu2
 0.0000  4.2968  2.6200 14.1185  0.0001  0.0000

== Model 2: definition variable in A ==
definition variable: TRUE | linear: TRUE
max |analytic - numeric| per parameter:
       e       vI      cIS       vS       mI       mS
3.12e+00 3.20e-01 2.21e+00 2.33e+00 4.30e-10 3.15e-10
column sums of analytic scores (should be ~0 at the MLE):
      e      vI     cIS      vS      mI      mS
22.3408  0.7987 10.1394 40.4818  0.0000  0.0000

== Control: no definition variable (mxScores_standard) ==
definition variable: FALSE | linear: TRUE
max |analytic - numeric| per parameter:
      e1       e2       vF      mu1      mu2
2.36e-08 2.01e-07 1.39e-07 5.21e-11 3.91e-11
column sums of analytic scores (should be ~0 at the MLE):
 e1  e2  vF mu1 mu2
  0   0   0   0   0
R version 4.6.2 (2026-10-29)
Platform: x86_64-pc-linux-gnu
other attached packages:
[1] semtree_0.11.0 testthat_3.3.2 OpenMx_2.23.3
```

## Observed vs expected

- **Expected:** `mxScores()` equals the numerical row gradients up to
  numerical error (as in the control model, where differences are at most
  about 2e-7), and every score column sums to about zero at the MLE.
- **Observed:** with definition variables, the covariance-parameter scores
  differ from the row gradients by up to 1.44 (model 1) and 3.12 (model 2)
  per case, and their column sums are 2.6 to 40.5. Mean-parameter scores
  match to about 1e-10.

## Cause

The covariance part of the case-wise score uses the deviation
`vech((y_i - mu_i)(y_i - mu_i)') - vech(Sigma_i)`, where `mu_i` is the
model-implied mean of case `i`. `mxScores_df()` instead centres the data once,
before the loop over definition-variable groups, at the **sample means**:

```r
cd <- scale(x = data_obs, center = TRUE, scale = FALSE)
...
md[group_rows, 1:p_star] <- mc[group_rows, ] - vech_cov
```

With definition variables, `mu_i = F B m_i` changes from group to group, so
the overall sample mean is not the model-implied mean of any case. The
mean part of `md` is already correct, because it uses `FB %*% m` from inside
the loop. That is why only the covariance parameters are wrong.

The same centring is used in `mxScores_standard()`. There it is exact only
when the model-implied means equal the sample means (for example, saturated
means, as in the control model). For a growth curve without definition
variables, whose means are constrained, `mxScores_standard()` is off by
about 0.028 for the residual variance (side check, not part of the reprex).
That is a smaller, related issue.

## Suggested fix

Inside the group loop of `mxScores_df()`, after `FB` and `m` have been updated
for the group, centre the group's rows at their model-implied means. Then
drop the global `cd`/`mc`:

```r
    cd_group <- sweep(as.matrix(data_obs[group_rows, , drop = FALSE]), 2, c(FB %*% m))
    mc_group <- apply(X = cd_group, MARGIN = 1,
                      FUN = function(x) {lavaan::lav_matrix_vech(x %*% t(x))}) |>
      matrix(ncol = group_n) |>
      t()
    md[group_rows, 1:p_star] <- mc_group - vech_cov
```

I checked this change on a scratch copy of the package (the repository code
is unchanged). With it, the reprex gives a maximum absolute difference of at
most 5.9e-10 for every parameter of models 1 and 2. Doing the same in
`mxScores_standard()` (centring at
`mxGetExpected(x, "means")` instead of the sample means) would also fix the
constrained-means case.
