# Simulation: asymptotic vs permutation score tests in SEM trees

A replication of Simulations I-IV of Arnold, Voelkle & Brandmaier (2021),
"Score-guided structural equation model trees", *Frontiers in Psychology*
11:564403 (doi:10.3389/fpsyg.2020.564403), with SimDesign and lavaan,
extended by a small-sample condition N = 96 for Simulations I-IV and by
**Simulation V**, the variable-selection-bias experiment of Hothorn, Hornik
& Zeileis (2006, "Unbiased recursive partitioning: a conditional inference
framework", *JCGS* 15:651-674, section "Estimation accuracy", Table 1 and
Figure 4) with the paper's growth curve model in place of a normal
outcome. It compares three score-guided methods, grown on the **same**
simulated data and the **same** template fit in every replication:

| Method | `semtree_control()` | Metric / ordinal / categorical test |
|---|---|---|
| asymptotic | `score.test = "asymptotic"` (default) | maxLM / maxLMo / LM (strucchange) |
| quadratic | `score.test = "permutation", permutation.teststat = "quadratic"` | libcoin maxstat / libcoin maxstat (ordered) / coin independence test |
| maximum | `score.test = "permutation", permutation.teststat = "maximum"` | the same with the maximum statistic |

The paper's likelihood-ratio methods (naive, fair, maxLR) are not rerun.

## Files

| File | Purpose |
|---|---|
| `sim-design.R` | `Design`: 168 rows. Rows 1-99 the paper's (Sim I 18, Sim II 72, Sim III 3, Sim IV 6), rows 100-153 the same at N = 96 (9 + 36 + 3 + 6), rows 154-168 Sim V (15 values of mu); `replications_per_row()` |
| `sim-functions.R` | `tree_controls()`, `Generate()`, `Analyse()`, `Summarise()` and their helpers, top-down |
| `run-pilot.R` | stages smoke, timing, timing_added, pilot and pilot_added in this container; `nresample`, `replications`, `sim5_null` and `sim5_grid` are the first settings |
| `check-mg-baseline.R` | checks that the MG baseline's LR equals the separate-group LR, with df = 6 |
| `check-sim5-mechanism.R` | Sim V mechanisms: supLM calibration at n = 100 / 1000 / 10,000, the asymptotic null selection at n = 100 vs 1000, alpha = 1 vs .05 equivalence, trimming windows and X5's cuts |
| `check-x5-ties.R` | why the asymptotic test under-selects X5 (section 10): the Sim V null path with the shipped `sctest_continuous()` and the same test without its re-window of `to`, paired on identical score processes, at n = 100 and 1000 |
| `check-permutation-window.R` | which cut points the permutation test should search (section 12): null quantiles of the max-over-cuts statistic by window, and libcoin permutation tests with the trimmed window, `min.bucket` only, all cuts and the linear statistic on simulated scores; writes `results/permutation-window.txt` |
| `sim-results.R` | reshapes SimDesign output to one row per condition (or replication) and method |
| `tables.R`, `figures.R` | tinytable (HTML + LaTeX) and ggplot2 (PDF + PNG) into `results/tables/` and `results/figures/` |
| `hpc/` | SLURM job array for the full run (see `hpc/README.md`); `hpc/check-array.R` checks the `runArraySimulation(parallel = TRUE)` path locally |

Run everything from the repository root, with the branch installed into a
library the SimDesign workers see (no `load_all()`; the path must be
absolute and is set at the top of `run-pilot.R`):

R 4.4 or later is needed (base `%||%`).

```sh
R CMD INSTALL -l /abs/path/simlib .
git rev-parse --short HEAD > /abs/path/simlib/semtree/GIT_HEAD  # printed by run-pilot.R
Rscript simulation/check-mg-baseline.R  # MG baseline: LR and df = 6
Rscript simulation/run-pilot.R smoke    # S0: R = 2, B = 99, a few minutes
Rscript simulation/run-pilot.R timing   # T: R = 5, B = 9999, writes results/pilot-timing.csv
Rscript simulation/run-pilot.R pilot    # P: R = 100, B = 999, ~5 core-hours (83 min on 4 cores)
Rscript simulation/run-pilot.R timing_added  # T for rows 100-168, merged into pilot-timing.csv
Rscript simulation/run-pilot.R pilot_added   # P for rows 100-168, ~6 core-hours (95 min on 4 cores)
Rscript simulation/check-sim5-mechanism.R    # optional, ~6 min on 4 cores
Rscript simulation/check-x5-ties.R           # optional, ~19 min on 4 cores
Rscript simulation/check-permutation-window.R  # optional, ~15 min on 4 cores
Rscript simulation/tables.R && Rscript simulation/figures.R
```

`pilot_added` merges its results with `pilot-summary.rds` into
`pilot-all-summary.rds`, which `tables.R` and `figures.R` read when it
exists. The committed results are the full SimDesign objects
(`pilot.rds`, `pilot_added.rds`, `timing.rds`, `timing_added.rds`) and
their `-summary.rds` files, plus `pilot-all-summary.rds` and
`pilot-timing.csv`; smoke-test outputs stay local (`simulation/.gitignore`).
A second argument runs a subset of a stage's rows, e.g.
`Rscript simulation/run-pilot.R smoke 100:168` or `... smoke 19,150:152`
(comma-separated integers and ranges; outputs named
`smoke_rows100to168`).

`tables.R` and `figures.R` take an optional input file and output
directory, e.g. `Rscript simulation/tables.R simulation/results/smoke-summary.rds simulation/results/smoke/tables`.

## 1. Aim and design

**Simulation I (type I error, runtime).** The linear LGCM of Figure 3 at
ages 6, 7, 9 and 11: mu = Lambda alpha and Sigma = Lambda Phi Lambda' + e I
with Lambda = [1, (0, 1, 3, 5)], mI = 19.697565, mS = 5.540746,
varI = 31.579718, varS = 0.935791, covIS = 3.527334, e = 10.104290 (the
authors' script; mean 19.6976, 25.2383, 36.3198, 47.4013). No group
differences. 1, 3 or 5 noise covariates, all continuous N(0, 1), ordinal
(6 levels, N/6 each) or dichotomous (unordered 0/1, N/2 each), always in
random order; N = 504 or 1008 (18 rows). Outcome: trees with a root split.

**Simulation II (power, cut points, ARI).** Two LGCM groups stacked in
order; group 1 has `cut` rows with cut = N/2, or N/3 or 2N/3, or N/6 or 5N/6
(drawn at random per replication). Fixed-slope difference: mS = 5.386746
vs 5.694746. Random-effects difference: varI / covIS / varS = 25.1374555 /
2.8077579 / 0.7448896 vs 38.021980 / 4.246910 / 1.126692. One informative
covariate `covariate`: continuous `sort(rnorm(N))`, ordinal (6 levels in
order) or dichotomous (unordered, the group). With noise, one noise
covariate `noise1` whose level is drawn per replication, in the paper's
deterministic alternating patterns. 2 x 2 x 3 x 3 x 2 = 72 rows. Outcomes:
power (the informative covariate splits at any node, the paper's
definition), root split on the informative covariate, cut-point error, ARI,
and the multigroup baseline (MG: LR test of the two-group model with the
true groups, 6 parameters free per group, against the template).

**Simulation III (focus parameters).** The two-factor CFA of Figure 4 on
the observed scale: lambda = sqrt(0.7), residual variances 0.3, so
indicator variances are 1 and within-factor covariances 0.7; the factor
correlation is 0 for z <= 0 and 0.4714 (covariance 0.33) above, with
z = `sort(rnorm(500))`. 13 free parameters (6 loadings, the factor
covariance, 6 residuals; factor variances 1, means 0). Focus on the
measurement model (loadings and residuals; a type I error rate), on the
covariance, or no focus (3 rows).

**Simulation IV (global equality constraints).** The same CFA; either the
covariance differs (as in III) or x1's loading (0.837 vs 0.54) differs with
the factor correlation 0.4714 in both groups. Constraint: none, the
heterogeneous parameter (`cov` or `l11`), or the measurement model of f2
(`l12, l22, l32, e4, e5, e6`) (6 rows).

Common settings: `method = "score"`, `bonferroni = TRUE`, `alpha = 0.05`,
`min.N = 20`, `min.bucket = 10`, `max.depth = NA`,
`exclude.heywood = TRUE`, `strucchange.from = 0.15`,
`strucchange.nrep = 50000`; B = 999 (pilot) or 9999 (full run).

**Small-sample condition N = 96 (rows 100-153).** The conditions of the
smallest N of each study (504 in I and II, 500 in III and IV) at N = 96,
so 9 + 36 + 3 + 6 = 54 rows. 96 is divisible by 6 (ordinal covariates
6 x 16) and by 2 (dichotomous 48 / 48), and gives Sim II group-1 sizes
48 (cut 1/2), 32 or 64 (1/3) and 16 or 80 (1/6). The maxLM trimming window
is positions floor(.15 x 96) = 14 to floor(.85 x 96) = 81 (68 cuts;
`min.bucket = 10` does not bind at the root), and in children of 21-30
cases min.bucket = 10 leaves only 2-11 cuts. Sims III / IV group sizes are
`sum(z <= 0)` ~ Binomial(96, .5). The MG baseline with 16-case groups at
cut 1/6 is inadmissible (lavaan `post.check`) in about 35 percent of the
draws, and in about 20-25 percent at cuts 1/2 and 1/3 (review check, 200
draws per row among admissible templates; pilot: 18.8, 21.8 and 36.6
percent at cuts 1/2, 1/3 and 1/6); it is still used (the rule is
unchanged: only a non-converged baseline gives NA, so `mg_power` includes
the inadmissible fits) and counted (`mg_inadmissible`, Table 4). A failed
LGCM template at N = 96 is redrawn: 2.0-4.5 percent of draws in Sims I and
II in a review check (highest in the Sim II rows with cut 1/6); in the
pilot 0 of 900 in Sim I and 47 of 3600 (1.3 percent) in Sim II. The CFA
template of Sims III and IV never failed (0 of 200 draws per row in the
review check, 0 of 900 in the pilot).

**Simulation V (rows 154-168; Hothorn et al., 2006).** n = 100 cases and
six mutually independent covariates: X1, X2, X3, X4 ~ U[0, 1] numeric;
X5 ~ U[0, 1] rounded to one digit, numeric with 11 values (0 and 1 have
half the probability of the inner values, as in Hothorn); X6 an unordered
binary factor. Decisions:

- **X6 has exactly 50 zeros** (`rep(0:1, each = n / 2)`), in random order:
  Hothorn's "50% of the observations being equal to zero", the same
  construction as Sim I's dichotomous noise, and fixed group sizes.
- **Rows are in random order**, never stacked by X6: maxLM evaluates cut
  positions inside X5's tie runs in row order (section 5(a)), so stacking
  would leak X6 into X5's statistic.
- **X4 is complete** (user decision). Hothorn's X4 had 25 percent missing
  values; the simulation branch refuses NA covariates. The target is 1/6
  for every covariate.
- **Outcome model.** The Sim I LGCM; the cases with X6 = 1 have the slope
  mean shifted, mS + mu sqrt(varS). **mu is in SD units of the latent
  slope factor**, sqrt(varS) = 0.967, so mu = 1 is 0.967 raw points per
  year: the analogue of Hothorn's N(0, 1) vs N(mu, 1). It is a population
  effect size; no data or parameters are standardized. For reference,
  Sim II's fixed-slope difference (5.386746 vs 5.694746) is mu = 0.318.
- **mu grid**: (0:10) / 10 as Hothorn's Figure 4, extended by 1.25, 1.5,
  1.75 and 2 (user decision; default) because asymptotic power at mu = 1
  is only about .55-.63 (maximum about .82), so a curve that stops at 1
  never reaches the plateau. Tables and figures mark mu <= 1 as Hothorn's
  range.
- **Forcing the root split.** Hothorn applies no stopping criterion at
  mu = 0. Here every Sim V tree is grown with `alpha = 1` and
  `max.depth = 1` (`tree_controls(forced = TRUE)`); everything else is
  unchanged (Bonferroni over k = 6, `min.N = 20`, `min.bucket = 10`,
  `strucchange.from = .15`, the larger-statistic tie-break and the
  1/(B + 1) floor). ScoreSplit selects the covariate with the smallest raw
  p before the stopping rule runs; the rule stops only if the Bonferroni
  p exceeds alpha, and that p is at most 1, so the root always splits on
  the covariate the alpha = .05 tree would choose, and the alpha = .05 tree
  splits exactly when that Bonferroni p is at most .05
  (`check-sim5-mechanism.R`, step 3). So one forced tree per method gives
  both Table 1 (selection) and Figure 4 (power = 1{root Bonferroni
  p <= .05}). The children are fitted but never tested. `split` must be
  100 percent (Table 12 footer).
- **Outcomes.** `selected` (index of the selected covariate; Table 12 with
  simultaneous 95 percent Goodman (1965) intervals and a chi-square test
  against 1/6), `root_sig` (power; type I error at mu = 0),
  `informative_sig` (significant root split on X6) and its conditional
  rate given a root split (`given_sig`, MCSE sqrt(p (1 - p) / n_split)),
  `informative_root` (forced selection of X6), paired differences against
  the asymptotic test. At mu = 0 only, each covariate's own null p-value
  (`p_cov1`-`p_cov6`) from a tree on the four indicators and that covariate
  (alpha = 0, max.depth = 1, so the p is raw; Table 13, Figure 8). For the
  asymptotic test these p-values are deterministic and the forced
  selection must be their argmin (`argmin_mismatch` = 0); the permutation
  p-values are fresh resamples, so there the check is a diagnostic only.
- **Replications**: 10,000 at every mu (Hothorn) in the full run; 5000 at
  mu = 0 and 500 per mu > 0 in the pilot.
- A non-converged or inadmissible template (about 2-3 percent at n = 100)
  is redrawn; results are conditional on an admissible template.
- **Untested children.** A forced tree (`max.depth = 1`) still fits its two
  children, but never tests them. Their fits fail often at n = 100 (in the pilot
  about 15 percent of children, so 23-26 percent of trees have a failed
  node, about equally for the three methods). Selection is not
  affected: the root is chosen before the children are fitted, and the
  root never failed. In Table 9, study V's `failed_nodes` and `failed_any`
  therefore count untested children; `failed_root` is the relevant count
  for Simulation V. The child fits are wasted work (part of Sim V's cost),
  but avoiding them would need a package change.

**Deviations from Hothorn et al. (2006)**: X4 complete; trimming
`from = .15` and `min.bucket = 10` (ctree used 1 percent and 20 cases);
the Monte Carlo quadratic (and maximum) statistic of libcoin / coin
instead of ctree's asymptotic quadratic test; the LGCM instead of a normal
Y; no rpart arm (the paper's biased exhaustive-search comparison; the
naive LR method would be its analogue); template redraws; the extended mu
grid.

**Deviations from the paper**

- Table 3 of the paper mislabels the random-effects rows; the values used
  are those of the authors' script.
- The x1 loading in group 2 of Simulation IV is 0.54 (the authors' script);
  the paper says 0.640. FLAG: the two disagree.
- Group sizes in III/IV are random (`sum(z <= 0)`), as in the authors' code,
  not exactly 250.
- The CFA data are not centred (the paper centred them). The population
  means are 0 and the model fixes the means at 0, so the ML covariance
  matrix is S + x̄x̄' instead of S: estimates and scores differ from the
  centred analysis by O(1/n) (on one Simulation III draw with N = 500, at
  most 7.8e-4 in the estimates and 0.22 in a case-wise score). The effect
  on the rates is negligible, and leaving the data untransformed follows
  the rule that semtree never standardizes or transforms data.
- Bonferroni is p x k (current semtree); the paper's semtree version used
  Sidak, 1 - (1 - p)^k, which differs by less than 0.1 percentage points at
  5 percent.
- Global invariance (IV) is emulated as in the paper's semtree version:
  the parameter is estimated on the full sample and then fixed at that
  estimate in the template. Current semtree has no `global.invariance`
  argument.
- lavaan instead of OpenMx, with lavaan's default start values (the paper
  used `mxTryHard` with population start values).
- `min.N = 20` and `min.bucket = 10` are set explicitly; current semtree
  would otherwise derive them from the number of parameters (30 / 65 here).

## 2. Paired design

In each replication `Analyse()` fits the template once and grows the three
trees on the same data and the same template fit. Methods are therefore
not a design factor, and differences between methods are paired:
`Summarise()` reports the mean of permutation minus asymptotic (percentage
points), its MCSE sd(d)/sqrt(R), and the discordant counts n10 (only the
permutation test rejects) and n01 (only the asymptotic test rejects).

Rates are reported in percent with MCSE sqrt(p (1 - p) / R). A type I
error rate is flagged as nominal if it lies inside 5 +- 1.96 sqrt(4.75 / R)
percent: [4.573, 5.427] at R = 10,000, [4.04, 5.96] at R = 2,000 and
[0.73, 9.27] at R = 100, so **pilot type I error rates are descriptive
only**. Cut-point bias, SD and RMSE are computed over the R' replications
with a root split on the informative covariate (reported), with MCSEs
SD/sqrt(R'), SD/sqrt(2 (R' - 1)) and sd(d^2) / (2 RMSE sqrt(R')). The
cut-point error is the smallest covariate value above the estimated split
minus the smallest value of group 2, in z units (continuous) or level
numbers 1-6 (ordinal).

## 3. The permutation p == 0 override

libcoin and coin return the Monte Carlo p-value b/B, which is 0 when no
resample reaches the observed statistic. semtree replaces exactly p == 0 by
1/(B + 1) and passes every p > 0 through as b/B. The code carries a
`# TODO` to remove the override once Hothorn's coin/libcoin no longer
return 0.

- The p-value stays increasing in b (b = 0 gives 1/(B + 1), which is
  smaller than 1/B for b = 1), but the grid is uneven at the bottom: the
  first step is 1/B - 1/(B + 1) = 1/(B (B + 1)) instead of 1/B. It only
  matters for which of two very strong covariates wins. (The project spec
  stated this the wrong way round; the code comment in
  `monte_carlo_p_value()` is correct.)
- b/B is slightly liberal under Bonferroni: with B = 999 and k = 3,
  b <= 16 rejects at 5 percent versus b <= 15 for (b + 1)/(B + 1), about
  +0.1 percentage points. Negligible at B = 9999.
- `p_root_floor` records how often the raw root p sits at 1/(B + 1)
  (Table 9).

## 4. Ties

Covariates tied at the best permutation p are ranked by the larger test
statistic, as in partykit::ctree, and are stored in
`node$result$score.ties`. Ties are common at the floor 1/(B + 1) when
several covariates are strong. Pitfalls of this rule:

- the statistics are not on one scale across covariate types (a maximum
  over cut points; q or q (K - 1) degrees of freedom; quadratic vs
  maximum), across numbers of cut points or across numbers of levels;
- so it reintroduces some of the variable-selection bias that the
  conditional-inference framework removes;
- floor ties depend on B: they get rarer as B grows.

Per replication the simulation records the number of tied covariates at
the root (`ties_root`) and the nodes with ties (`ties_nodes`), each also
restricted to nodes whose best Bonferroni p is at most alpha (raw p at most
alpha/k; `ties_root_sig`, `ties_nodes_sig`), because ties at large p are
common and uninformative. `ties_changed` counts the splits where the
larger-statistic rule chose another covariate than the first tied one in
column order, i.e. where the rule changed the outcome. Table 9 reports
these rates and counts and the mean tie size. semtree raises
an R warning at nodes with ties that can split. The pilot was run while
this was still a printed notice; SimDesign now also tallies the warning, but
the tables read the ties from the tree (`node$result$score.ties`), so the
results do not depend on it.

## 5. Known asymptotic issues and whether they affect these results

From `reports/` on the development branch:

- (a) *score-continuous-tie-runs*: maxLM is evaluated inside runs of tied
  values of a numeric covariate. Not triggered in Simulations I-IV: every
  continuous covariate is `rnorm()` without ties, and every discrete
  covariate is a factor. Recoding a discrete covariate as numeric would
  bias the asymptotic arm. **Simulation V triggers it by design** through
  X5 (11 values, runs of about 10 cases): maxLM evaluates all positions in
  its window, inside tie runs too, in row order. Because the rows are in
  random order and independent of X5 under H0, this by itself is harmless
  (section 10). The reported X5 cut is the midpoint between the selected
  value and the next one, so the split itself is valid.
- (a') *score-maxlm-tied-numeric* (filed from this simulation): when the
  maximum falls in the tie run that straddles `floor(.85 n)`,
  `sctest_continuous()` shortens the window to the row before that run and
  recomputes the p-value on it (`R/sctest_continuous.R`, lines 43-68 at
  906d872, unchanged on this branch). The reported statistic is thereby
  always the maximum over the shorter window, but it is judged against
  `supLM(.15, .85)` whenever the maximum fell before the run. So the
  asymptotic p of a tied numeric covariate is too large under H0. **This
  is why the asymptotic arm under-selects X5 in Simulation V** (section
  10, `check-x5-ties.R`). Not triggered in Simulations I-IV (no tied
  numeric covariates); the permutation arms do not use this code.
- (b) *score-tiebreak-unordered-factor*: when an asymptotic p is 0,
  ScoreSplit refits the two children at the chosen cut and replaces the
  score p by a likelihood-ratio p, `pchisq(LR, df = number of parameters)`
  (all parameters, even under focus), which then also decides between
  covariates. That refit compares covariate values with `<=` and drops
  unordered binary factors. Because the score p is overwritten before it is
  stored, the stored p is almost never 0; the simulation detects the refit
  from `node$result$LL.ratio.max`, which is finite only when the refit ran
  for a covariate that was the best one when it was tested (normally the
  winner): `asy_lr_root` (root) and `asy_lr_nodes` (all nodes), Tables 9
  and 10. When it fires, `p_root_raw` of the asymptotic arm is that naive LR
  p at the chosen cut, not a score p. maxLMo's p is simulated
  (nrep = 50000) and is often 0 in strong ordinal cells (13 percent of root
  nodes in a check of Sim II random effects, N = 1008, cut 1/2, ordinal,
  with noise), and maxLM's p is 0 for strong metric covariates too
  (`strucchange::supLM(0.15)$computePval(100, 6)` is exactly 0); for these
  ordered covariates the refit is valid. For the dichotomous LM test (a
  chi-square p) underflow to 0 needs a statistic above about 1400, so the
  unordered-factor bug cannot fire in these designs. The bug is fixed only
  on the permutation path (user decision).
- (c) *libcoin-memory*: libcoin's memory is quadratic in N q, about 1 GB at
  N <= 1008; fine here, but relevant for larger N.
- (d) *mxscores-df*: OpenMx only; not applicable (lavaan).
- In addition, `vcov_semtree()` failed for lavaan models with equality
  labels under lavaan 0.7 (an internal function was renamed), and semtree
  then silently returned a root-only tree. The LGCM shares `e` across the
  four occasions, so Simulations I and II would have shown 0 percent type I
  error and 0 percent power without an error. Fixed on this branch before
  the simulation; `Analyse()` also stops if a root has no test result.

## 6. Differences between the engines

- The permutation metric tests use the same 0.15-0.85 window as maxLM, but
  only realizable cut points.
- The permutation ordinal tests restrict cut points only by `min.bucket`.
- "quadratic" is approximately maxLM x (n - 1)/n; "maximum" is the maximum
  absolute standardized statistic, a double-maximum (DM) type statistic.
- libcoin counts strictly larger resampled statistics, coin counts larger
  or equal ones; with continuous indicators this is irrelevant.

## 7. Failure handling

A template that does not converge or is inadmissible (lavaan's
`post.check`) is an error: SimDesign redraws the replication and counts it
(`ERRORS`, Tables 9 and 11). This is rare at N >= 500 and a few percent at
N = 96 and in Simulation V (n = 100, LGCM); those results are conditional
on an admissible template. Pairing is preserved, because all three
methods share the redrawn data. A root without a test result is also an
error.

Deeper in a tree, semtree's score path stops at a node only when the node
model fails to run (a run error or no model). It does **not** check
convergence or admissibility of the node model (`checkModel()` and
`hasConverged()` are used only on the naive/fair likelihood-ratio paths,
in `prune()` and in `plot()`), so a non-converged or inadmissible node
model is still score-tested and can split. The simulation counts such
nodes per tree (`failed_nodes`: missing, non-converged or inadmissible
node models) and those that split anyway (`failed_split`), without
changing semtree's behaviour. A future structural-after-measurement (SAM)
fallback for failed node fits could be compared against these counts.

semtree also refits the root model in every tree (`refit = TRUE`, its
default), so the template is not literally the root model; the refit is
deterministic, so pairing is unaffected, and a failed root refit would be
counted in `failed_nodes`. A non-converged multigroup baseline gives
`mg_p = NA`; a converged but inadmissible one is used and counted
(`mg_admissible`, summarised as `mg_inadmissible` and `mg_na`, Table 4).
`failed_any` is the percentage of trees with at least one failed node fit
and `failed_root` the number of failed root refits (Table 9). In Simulation
V the children of the forced root split are fitted (about 50 cases each)
but never tested, so `failed_nodes` there counts untested children.

## 8. Results

`tables.R` writes the analogues of the paper's tables, per method, with
MCSEs (`results/tables/`):

| Table | Content |
|---|---|
| 1 | Sim I type I error (percent), bold inside the nominal band |
| 2 | Sim I median runtime [IQR] |
| 3 | paired differences against the asymptotic test, n10/n01 |
| 4 | Sim II power (percent) and the MG baseline |
| 5, 5b | Sim II cut-point bias, SD, RMSE; no-noise cells (primary), noise cells (secondary) |
| 6 | Sim II adjusted Rand index |
| 7 | Sim III focus parameters |
| 8 | Sim IV global constraints |
| 9 | ties (all and significant), splits changed by the tie-break, p at the 1/(B + 1) floor, asymptotic LR refits, failed node fits (and those that split), redraws |
| 10 | Sim II asymptotic LR refits (score p = 0) by cell |
| 11 | SimDesign errors and warnings, if any (Sim V's tie warnings are expected: alpha = 1) |
| 12 | Sim V, Hothorn's Table 1: P(select Xj) under the null with simultaneous 95 percent Goodman intervals, bold where 1/6 is excluded; footer: R, forced-split rate (must be 100), goodness of fit to 1/6, type I error at .05, ties, redraws |
| 13 | Sim V null calibration of each covariate's own p-value: P(p <= .05), P(p <= .5), mean p, KS D; asymptotic argmin mismatches (must be 0) |
| 14 | Sim V, Hothorn's Figure 4: power, P(X6 \| root split), root splits, forced selection of X6 and paired power differences by mu |

Every table includes the N = 96 rows: Tables 1, 2, 4-6 and 10 by their
N column, Table 7 by focus x N, Table 8 by difference x constraint x N,
Table 9 by study x N x method (Sim V pooled over mu). Table 4 adds the
number of inadmissible MG baselines.

`figures.R` draws the type I error with the nominal band, power against N
by cut location (with MG), the cut-point RMSE, the ARI and the runtime
(all with N = 96), and for Simulation V the selection probabilities with
Goodman intervals (`fig6-selection`), power and P(X6 | root split)
against mu (`fig7-hothorn-power`, Hothorn's range shaded) and
ECDF(p) - p of the single-covariate null p-values by covariate type
(`fig8-pvalues`) (`results/figures/`).

**Validation anchor.** The asymptotic arm should reproduce the paper's
maxLM, maxLMo and LM columns (Tables 1, 4-8) and the MG column within
Monte Carlo error, up to the deviations listed in section 1 (p x k instead
of Sidak, lavaan instead of OpenMx, current semtree code).

**Pilot caveat.** The pilot (R = 100, B = 999) is for illustrating the
pipeline, not for conclusions: its type I error band is [0.73, 9.27]
percent, a single power cell has an MCSE of up to 5 percentage points, and
the cut-point summaries rest on R' = 16-89 replications per cell. The
smoke stage writes its outputs under `results/` with the prefix `smoke`
and is not committed.

The committed tables and figures are drawn from `pilot-all-summary.rds`:
rows 1-99 from stage P (`pilot-summary.rds`, unchanged, not rerun) and
rows 100-168 from stage `pilot_added` (results below the stage P
results). Rows 1-99 were run before the `failed_any`, `failed_root`,
`root_sig` and `mg_admissible` outcomes existed, so those cells are blank
for N = 504, 1008 and 500.


### Pilot results (stage P)

Run on 2026-12-19 in a 4-core container: semtree 0.11.0 built from commit
76b02a7 (library and worktree HEAD agree), lavaan 0.7-4, SimDesign,
R 4.6.2; `nresample = 999`, `replications = 100`, `iseed = 1219L`,
`plan(multisession, workers = 4)`. All 99 rows x 100 replications
finished in 83 minutes wall (`SIM_TIME` summed over rows 4,978 s).

**Failures.** No SimDesign errors, so no template was redrawn for
non-convergence or inadmissibility. 49 warnings, all lavaan
`post_check` warnings ("covariance matrix of latent variables is not
positive definite" in group 1 or 2), from the Sim II multigroup baseline
(the score path never warns); such a baseline is still used, as only a
non-converged one gives `mg_p = NA`. Node models that failed to converge or
failed `post.check`: 55 (asymptotic), 68 (quadratic), 49 (maximum) over
9,900 trees per method, almost all in Sim II (49 / 63 / 41); 1, 3 and 2 of
them were nevertheless split (`failed_split`, see section 7).

**Simulation I, type I error (percent; paper's score columns maxLM /
maxLMo / LM).** Mean over the 18 rows: asymptotic 4.9, quadratic 5.1,
maximum 5.9 (paper 5.2). By noise level:

| Noise | Paper | Asymptotic | Quadratic | Maximum |
|---|---|---|---|---|
| continuous | 5.3 | 6.2 | 5.0 | 5.8 |
| ordinal | 5.4 | 3.2 | 3.3 | 4.8 |
| dichotomous | 4.8 | 5.3 | 6.8 | 7.2 |

Six of the 54 cell x method rates lie above the pilot band (about 3
would be expected by chance): N = 1008 with one continuous noise covariate
(asymptotic 10), N = 504 with one dichotomous noise covariate (11 / 11 /
12, the same draws for all three methods) and N = 504 with three
dichotomous noise covariates (quadratic and maximum 10). Paired differences against
the asymptotic test: quadratic +0.17 pp (MCSE 0.34; n10 = 20, n01 = 17),
maximum +1.06 pp (MCSE 0.55; 58 vs 39), so the maximum statistic is
borderline liberal in the pilot; at R = 1,000 per row the pooled MCSE
shrinks by sqrt(10), to about 0.17 pp, enough to resolve +1 pp.

**Simulation II, power (percent; informative covariate at any node).**
Mean over the 36 no-noise cells (paper Table 4):

| Covariate | Paper (score test) | Asymptotic | Quadratic | Maximum |
|---|---|---|---|---|
| continuous (maxLM) | 49.4 | 47.3 | 47.5 | 48.2 |
| ordinal (maxLMo) | 52.1 | 49.3 | 48.7 | 48.9 |
| dichotomous (LM) | 64.7 | 62.8 | 61.8 | 64.2 |
| all | 55.4 | 53.1 | 52.6 | 53.8 |
| MG baseline | 66.0 | 63.6 | | |

The trees fall 2-3 points short of the paper, but so does the
method-free MG baseline computed on the same data (63.6 vs 66.0), and the
gap between tree and MG is the paper's (-10.5 vs -10.6 points), so the
shortfall is a property of the pilot's draws, not of the asymptotic arm.
With a noise covariate, mean power drops to 43.9 / 43.9 / 44.9 and the
noise covariate splits in 3.9 / 3.7 / 4.5 percent of trees. Paired
differences over all 72 cells: quadratic -0.25 pp (MCSE 0.24; n10 = 143,
n01 = 161), maximum +0.81 pp (MCSE 0.47; 604 vs 546). The two statistics
trade power by effect type: for a fixed-slope difference maximum has
53.1 against 46.5 (asymptotic) and 46.4 (quadratic); for random-effects
differences it has 54.4 against 59.8 and 58.9. This matches the paper's
contrast between DM/WDM (a maximum-type statistic, strongest for a single
parameter) and the maxLM family (strongest when several parameters
differ).

**Simulation II, cut points (no noise; paper Table 5).** Mean RMSE over
the 12 cells per covariate type:

| Covariate | Paper (maxLM / maxLMo) | Asymptotic | Quadratic | Maximum |
|---|---|---|---|---|
| continuous (z units) | 0.420 | 0.479 | 0.481 | 0.434 |
| ordinal (levels) | 0.822 | 0.895 | 0.820 | 0.748 |

The asymptotic bias reproduces the paper's sign pattern: positive (cut
too late) for random-effects differences (+0.06 to +0.28), near 0 for the
fixed slope. With R' as small as 16 the RMSEs are noisy; the maximum
statistic is lower mainly in the fixed-slope cells.

**Simulation II, ARI (no noise; paper Table 6).** Means: continuous 0.348 /
0.346 / 0.356 (paper 0.370), ordinal 0.416 / 0.416 / 0.414 (0.442),
dichotomous 0.627 / 0.618 / 0.643 (0.647). The small shortfall tracks the
power shortfall.

**Simulations III and IV (percent with a root split; paper Tables 7-8,
maxLM column).**

| Scenario | Paper | Asymptotic | Quadratic | Maximum |
|---|---|---|---|---|
| III focus: measurement model (type I error) | 4.85 | 3 | 2 | 4 |
| III focus: latent covariance | 99.18 | 98 | 98 | 97 |
| III no focus | 81.21 | 84 | 81 | 90 |
| IV cov differs, no constraint | 81.13 | 84 | 81 | 90 |
| IV cov differs, cov constrained | 5.52 | 3 | 4 | 5 |
| IV cov differs, f2 measurement constrained | 90.40 | 86 | 86 | 94 |
| IV loading differs, no constraint | 81.44 | 85 | 81 | 90 |
| IV loading differs, loading constrained | 22.65 | 22 | 23 | 10 |
| IV loading differs, f2 measurement constrained | 90.92 | 95 | 89 | 96 |

All asymptotic values are within 2 MCSE of the paper. The maximum
statistic is more powerful when one parameter differs and every score is
tested (90 vs 84), and markedly less powerful (10 vs 22) when the loading
is constrained and the difference has to show up through the remaining
parameters.

**Runtime (seconds per tree, all 9,900 replications).** Median / mean /
max: asymptotic 0.24 / 0.47 / 7.5, quadratic 0.29 / 0.55 / 7.8, maximum
0.29 / 0.54 / 6.5. In Simulation I the asymptotic test is fastest with
continuous noise (median 0.08 vs 0.90 / 0.85 s, as libcoin builds the
covariance over all cut points) but slowest with ordinal noise (1.27 vs
0.15 / 0.15 s, as maxLMo simulates its p-value with 50,000 draws). The
paper reports 0.2 s for all score tests (OpenMx, 2020 hardware).

**Permutation p floor, ties and the asymptotic LR refit.** The raw root
p equalled 1/(B + 1) (libcoin/coin returned 0, section 3) in 12.8 percent
(quadratic) and 14.5 percent (maximum) of trees: 0.3-0.4 percent in
Sim I, 15 in Sim II, 29-40 in Sim III and 18-36 in Sim IV. Ties at equal
permutation p were rare: at the root in 3 (quadratic) and 6 (maximum) of
9,900 trees, at any node in 8 and 7, and the larger-statistic rule
changed the selected covariate once per permutation method. The
asymptotic LR refit (score p == 0) ran at the root in 100 trees (1
percent), all with the ordinal covariate in Sim II (93 of them at
N = 1008): maxLMo's simulated p underflows to 0 for strong effects, and
the LR refit then ranks the candidates, which is valid for an ordered
covariate; it never fired for a dichotomous covariate, as section 5(b)
predicts; see Table 10.

### Pilot results for rows 100-168 (stage `pilot_added`)

Run on 2026-12-21 in the same 4-core container: semtree 0.11.0 built from
commit 3c0b09f (library and worktree HEAD agree; the package code is that
of 400eae9), lavaan 0.7-4, R 4.6.2; `nresample = 999`, `iseed = 1219L`,
`plan(multisession, workers = 4)`; R = 100 for the 54 N = 96 rows, 5000
for Simulation V at mu = 0 and 500 for each of its 14 mu > 0 rows (the
spec's pilot counts; none had to be reduced). All 69 rows finished in
95 minutes wall (`SIM_TIME` summed over rows 5,558 s; the N = 96 rows
about 20 minutes, the Sim V null row about 42 minutes).

**Simulation V, selection under the null (Table 12, Figure 6; Hothorn's
Table 1).** P(select Xj) with simultaneous 95 percent Goodman intervals,
R = 5000 forced root splits per method on the same data; bold: the
interval excludes 1/6.

| Covariate | Asymptotic | Quadratic | Maximum | Hothorn ctree | Hothorn rpart |
|---|---|---|---|---|---|
| X1 ~ U[0,1] | 0.169 (0.155, 0.183) | 0.173 (0.160, 0.188) | 0.170 (0.157, 0.185) | 0.168 | 0.231 |
| X2 ~ U[0,1] | 0.169 (0.155, 0.183) | 0.162 (0.149, 0.176) | 0.173 (0.159, 0.187) | 0.167 | 0.225 |
| X3 ~ U[0,1] | 0.156 (0.143, 0.170) | 0.171 (0.157, 0.185) | 0.170 (0.156, 0.184) | 0.162 | 0.227 |
| X4 ~ U[0,1] (complete here) | 0.155 (0.142, 0.169) | 0.166 (0.152, 0.180) | 0.157 (0.144, 0.171) | 0.169 (missings) | 0.197 |
| X5, one digit (ties) | 0.156 (0.143, 0.170) | 0.169 (0.155, 0.183) | 0.167 (0.154, 0.182) | 0.166 | 0.100 |
| X6, binary | **0.196 (0.181, 0.211)** | 0.160 (0.147, 0.174) | 0.163 (0.149, 0.177) | 0.169 | 0.020 |
| goodness of fit to 1/6, p (df 5) | **< .001** (7.8e-7) | .55 | .39 | | |
| type I error at .05 (MCSE) | 5.18 (0.31) | 5.46 (0.32) | 5.78 (0.33) | 4.35 | 8.93 |

- **The user's observation is confirmed for the asymptotic score tests**:
  the binary X6 (LM test) is selected in 19.6 percent of forced splits
  instead of 16.7, and its Goodman interval excludes 1/6; the four
  continuous / tied covariates tested with maxLM share the remaining 80.4
  percent (15.5-16.9 each). The bias is mild compared with rpart's
  (Hothorn: 0.020-0.231) and in the opposite direction (rpart penalises
  the binary and the tied covariate, the asymptotic score test favours
  the binary one).
- **Both permutation statistics are unbiased** within Monte Carlo error,
  like Hothorn's conditional inference trees (0.162-0.169): every
  interval contains 1/6 (quadratic 0.160-0.173, maximum 0.157-0.173),
  goodness-of-fit p = .55 and .39.
- **Why (Table 13, Figure 8).** Each covariate's own null p-value (single
  covariate trees, R = 5000): the asymptotic maxLM p-values of X1-X4 are
  conservative in the bulk (P(p <= .5) = 41.4-43.5 percent, KS D
  0.078-0.089), X5's are the most conservative (P(p <= .5) = 40.6, KS D
  0.107), while X6's LM p is close to uniform (P(p <= .5) = 49.3, KS D
  0.014). A calibrated p competing against conservative ones is the
  minimum too often (section 10). X5's extra conservatism, and its lower
  selection rate (0.156 here; 0.149, MCSE 0.0012, pooled over 92,000
  replications in section 10), comes from the re-window of `to` in
  `sctest_continuous()` (section 5(a'), section 10). The permutation p-values are uniform
  for every covariate type (P(p <= .5) 49.0-51.3, KS D 0.010-0.018). The
  asymptotic forced selection equals the argmin of the six single
  covariate p-values in all 5000 trees (`argmin_mismatch` = 0); for the
  permutation arms the fresh resamples disagree in 209 and 220 trees, as
  expected.
- **The tail is calibrated better than the bulk.** At p <= .05 the
  asymptotic arm is only slightly conservative (X1-X6: 4.0-5.0 percent;
  X5 4.0, X6 4.3), so among the 259 null trees with a significant
  asymptotic root split X6 is chosen in 13.5 percent (MCSE 2.1), not
  over-selected. The selection bias of the asymptotic test is thus a
  property of the forced split (no stopping rule), as in Hothorn's
  design, and has little effect on which covariate a significant split
  uses at alpha = .05.
- The forced root split happened in 100 percent of trees for all
  methods; permutation ties at the root occurred in 0.26 (quadratic) and
  0.34 (maximum) percent of trees (the tie warnings of Table 11), and 143
  of the null row's replications (2.8 percent; 228 over all Sim V rows)
  were redrawn for an inadmissible LGCM template.
- Type I error at the Bonferroni root test: 5.18 / 5.46 / 5.78 percent;
  the asymptotic rate is nominal, the permutation rates are 1-2 MCSE
  above 5, as predicted for B = 999 (section 10: about 5.3 percent
  expected).

**Simulation V, power and P(X6 | root split) by mu (Table 14, Figure 7;
Hothorn's Figure 4).** Percent (MCSE), R = 500 per mu > 0:

| mu | Power asy / quad / max | P(X6 \| split) asy / quad / max | paired power diff. quad, max (pp) |
|---|---|---|---|
| 0 | 5.2 / 5.5 / 5.8 | 13.5 / 17.2 / 18.0 | +0.3, +0.6 |
| 0.3 | 7.4 / 7.6 / 6.6 | 21.6 / 23.7 / 45.5 | +0.2, -0.8 |
| 0.5 | 11.2 / 12.4 / 15.0 | 50.0 / 58.1 / 78.7 | +1.2, +3.8 |
| 0.7 | 24.4 / 26.6 / 36.4 | 79.5 / 85.0 / 92.9 | +2.2, +12.0 |
| 1.0 | 58.6 / 63.2 / 78.4 | 94.5 / 97.2 / 98.0 | +4.6 (1.5), +19.8 (2.0) |
| 1.25 | 83.0 / 86.4 / 95.0 | 97.3 / 99.1 / 99.6 | +3.4, +12.0 |
| 1.5 | 96.8 / 97.8 / 99.4 | 99.6 / 99.6 / 100 | +1.0, +2.6 |
| 2.0 | 100 / 100 / 100 | 100 / 100 / 100 | 0, 0 |

- Power rises from the nominal level to about 60 percent (asymptotic) at
  mu = 1, the end of Hothorn's range, and reaches the plateau only at
  mu = 1.5-1.75, which is why the grid was extended. The LGCM with a
  shift in one latent mean is a harder problem per case than Hothorn's
  univariate N(mu, 1) (with 50 cases per group a two-sample test of
  d = 1 has power of about .99 even at .05 / 6).

- **Maximum is the most powerful** test of a single-parameter (slope
  mean) difference, by up to 21.6 points (mu = .9), as for the fixed
  slope in Sim II; quadratic gains 1-6 points over the asymptotic test,
  of which about 0.3-0.7 is the B = 999 Bonferroni liberality.
- **P(X6 | root split) is lowest for the asymptotic test** at every mu
  in (0, 1.5), not highest: the over-selection of X6 does not carry over
  to significant splits (previous list), and the less powerful test has
  more of its significant splits from noise covariates. Section 10's
  prediction that the asymptotic preference for binary covariates would
  flatter this curve is not borne out.

**Simulations I-IV at N = 96 against the larger N (Tables 1-9).** Rates
in percent, asymptotic / quadratic / maximum, means over the rows of a
block; R = 100 per row, so single cells are descriptive (type I band
[0.73, 9.27]).

| Outcome | N = 96 | N = 504 (III / IV: 500) | N = 1008 |
|---|---|---|---|
| Sim I type I error (18 / 9 rows) | 5.0 / 5.2 / 4.3 | 4.4 / 5.3 / 7.1 | 5.3 / 4.8 / 4.8 |
| Sim I, continuous noise | 3.7 / 2.7 / 4.3 | 3.7 / 3.3 / 6.3 | 8.7 / 6.7 / 5.3 |
| Sim I, ordinal noise | 6.7 / 6.3 / 4.0 | 3.0 / 3.3 / 5.0 | 3.3 / 3.3 / 4.7 |
| Sim I, dichotomous noise | 4.7 / 6.7 / 4.7 | 6.7 / 9.3 / 10.0 | 4.0 / 4.3 / 4.3 |
| Sim II power, no noise (36 / 18 cells) | 8.6 / 8.0 / 8.1 | 35.5 / 35.2 / 35.3 | 70.8 / 70.1 / 72.3 |
| continuous / ordinal / dichotomous (asy) | 6.8 / 9.0 / 10.0 | 30.3 / 31.7 / 44.5 | 64.3 / 67.0 / 81.0 |
| cut 1/2 / 1/3 / 1/6 (asy) | 12.3 / 7.8 / 5.7 | 41.5 / 40.8 / 24.2 | 83.5 / 79.2 / 49.7 |
| MG baseline power | 12.8 | 45.5 | 81.3 |
| Sim II with noise: informative / noise covariate | 4.2 / 4.4 / 3.7; 2.8 / 2.5 / 1.9 | 26.1 / 26.1 / 25.9; 2.3 / 2.7 / 3.5 | 61.8 / 61.8 / 63.8; 5.5 / 4.7 / 5.6 |
| cut RMSE continuous (z), mean R' | 0.71 / 0.57 / 0.61, R' 7 | 0.57 / 0.58 / 0.51, R' 31 | 0.39 / 0.38 / 0.36, R' 65 |
| cut RMSE ordinal (levels), mean R' | 1.40 / 1.21 / 1.50, R' 6-9 | 1.11 / 1.10 / 0.83, R' 30 | 0.68 / 0.54 / 0.66, R' 67 |
| ARI continuous / ordinal / dichotomous (asy) | .027 / .042 / .100 | .196 / .242 / .445 | .500 / .591 / .810 |
| III focus measurement (type I) | 2 / 3 / 2 | 3 / 2 / 4 | |
| III focus covariance / no focus | 38 / 44 / 41; 10 / 10 / 12 | 98 / 98 / 97; 84 / 81 / 90 | |
| IV cov: none / constrained / f2 constrained | 10 / 10 / 12; 2 / 4 / 2; 17 / 14 / 18 | 84 / 81 / 90; 3 / 4 / 5; 86 / 86 / 94 | |
| IV loading: none / constrained / f2 constrained | 7 / 9 / 5; 2 / 6 / 3; 15 / 13 / 15 | 85 / 81 / 90; 22 / 23 / 10; 95 / 89 / 96 | |

- **Type I error** stays near 5 percent for all three methods at N = 96
  (5.0 / 5.2 / 4.3); no cell lies outside the pilot band. The predicted
  conservatism of maxLM at small N shows only weakly (continuous noise
  3.7 percent; the single-covariate check of Simulation V, Table 13,
  gives the clearer picture). Paired differences against the asymptotic
  test: quadratic +0.2 pp (n10 = 24, n01 = 22), maximum -0.7 pp (23 vs
  29).
- **Power collapses**: Sim II power is 8-9 percent at N = 96 against
  about 35 at N = 504 and 71 at N = 1008; the MG baseline with the true
  groups reaches only 12.8 percent. The three methods are
  indistinguishable (paired differences -0.2 and -0.5 pp, MCSE about 2).
  The maximum statistic's advantage for a fixed slope at N >= 504 is not
  visible at N = 96 (9.4 vs 8.7 percent).
- Sims III and IV: the latent-covariance focus still splits in 38-44
  percent, the unconstrained and f2-constrained alternatives in 5-18
  percent; the type I error scenarios (measurement focus, constrained
  covariance) are at 2-4 percent, and the constrained loading (22 percent
  at N = 500) falls to 2-6 percent.
- **Cut points and ARI** rest on R' = 6-9 replications per cell at
  N = 96 (Table 5 shows R'); RMSE is larger than at N = 504 and ARI is
  close to 0 (0.03-0.10) because most trees do not split.
- **Failures (Table 9).** Failed node fits (non-converged or
  inadmissible) per method, asymptotic / quadratic / maximum, at N = 96:
  Sim I 19 / 19 / 13 in 900 trees (2.0 / 2.0 / 1.2 percent of trees),
  Sim II 121 / 119 / 111 in 3600 (3.2 / 3.0 / 2.8 percent), Sim III
  8 / 10 / 8 in 300, Sim IV 8 / 10 / 3 in 600; failed fits that were
  split anyway: 0-1 per study and method. At N = 504 the counts were
  4 / 3 / 5 (Sim I) and 25 / 36 / 28 (Sim II), so the failure rate rises
  about 5-fold, equally for the three methods. No root refit failed.
  Template redraws: Sim I 0, Sim II 47 of 3600 (1.3 percent), Sims III /
  IV 0. MG baseline inadmissible: 18.8 / 21.8 / 36.6 percent at cuts
  1/2 / 1/3 / 1/6 (never non-converged). In Simulation V (n = 100,
  untested children) 23-26 percent of trees have a failed child fit,
  and no root failed.

## 9. Reproducibility and HPC


- Seeds: `genSeeds(Design, iseed)` gives every Design row its own
  L'Ecuyer-CMRG stream (pilot `iseed = 1219L`; stage T `2412L`). The N = 96
  and Simulation V rows are appended after the original 99, and
  `genSeeds()` is prefix-stable, so rows 1-99 keep their streams: the
  existing pilot stays valid and is not rerun. A stage runs
  `Design[rows, ]` with `genSeeds(Design, iseed)[rows]`, so a subset of rows
  reproduces the full-Design streams of those rows (checked: the smoke run
  of rows 1, 19, 91 and 94 alone reproduces all 92 outcome columns of the
  earlier all-rows smoke run).
- Replications per row (`replications_per_row()` in `sim-design.R`, set in
  `hpc/plan-array.R`): the full run uses 1000 for every row of Sims I-IV
  (rows 1-153, including the N = 96 rows; MCSE of a 5 percent rate 0.69
  pp) and 10,000 for all 15 rows of Simulation V (mu = 0 and every
  mu > 0, as Hothorn); the pilot uses 100 for the N = 96
  rows (as for the original rows), 5000 for Sim V at mu = 0 (Goodman
  half-width about 1.35 points, enough to exclude 1/6 at about 0.195) and
  500 per mu > 0.
- Stage `pilot_added` runs only rows 100-168 (B = 999; measured 95
  minutes wall on 4 cores, `SIM_TIME` summed over rows 5,558 s, of which
  the Sim V null row about 42 minutes and the N = 96 rows about 20)
 and merges with `pilot-summary.rds` into
  `pilot-all-summary.rds` (`merge_results()`: `rbind()` fills the new
  columns with NA for the old rows; the stored replications, errors and
  warnings travel as attributes, as `rbind()` drops them; it refuses to
  merge rows that are already in the first result, so merging twice
  cannot duplicate rows). Stages `timing` (rows 1-99) and `timing_added`
  (rows 100-168, R = 5, B = 9999) each replace their own rows in
  `pilot-timing.csv` and keep the other's, so they can run in either
  order; `plan-array.R` needs all 168 rows.
- The pilot cannot catch a global object that PSOCK workers do not see
  (see `hpc/README.md`, step 4); `hpc/check-array.R` runs the HPC path
  locally.
- The pilot uses `parallel = "future"` with `plan(multisession)`: every
  replication has its own stream, so results are identical for any number
  of workers (checked for 1, 2 and 3).
- The HPC run uses `runArraySimulation(parallel = TRUE)`, whose results
  depend on `--cpus-per-task`; never change it between submission and
  resubmission (see `hpc/README.md`).
- Measured cost (stage T, R = 5, B = 9999, 4 workers on 4 cores,
  commit 76b02a7): **438 core-seconds** per replication of all 99 rows
  (per row median 3.5 s, max 19.7 s), against 181 core-seconds at B = 999
  in stage P (ratio 2.4, not 10). R's peak heap is 307-949 MB per worker
  (`gc()` max used; resident memory is about 0.2 GB more). `plan-array.R`
  (1.25x safety, 16 cores per task, 2.25 h target) gives for rows 1-99
  alone at B = 9999: **R = 1,000: 152 core-hours in 5 array tasks; R = 2,000:
  304 core-hours in 9 tasks**; both run as one wave on 192 cores, about
  2.25 h per task plus queueing. R = 10,000 (the paper's) needs ~1,520
  core-hours, about 43 tasks, 4 waves at `%12`. `--mem-per-cpu=3G`
  leaves a margin of about 2x over the measured peak.
- Measured cost of rows 100-168 (stage `timing_added`, 2026-12-21,
  commit 3c0b09f, R = 5, B = 9999, 4 workers on 4 cores): one replication
  of all 54 N = 96 rows costs 58.7 core-seconds (per row 0.4-2.6 s), Sim
  V's null row 4.4 s (including its 18 single-covariate trees) and each
  grid row 1.7-2.2 s (27.1 s for the 14); peak heap 304-402 MB per
  worker.
- **Full-run cost (current setting): `plan-array.R` for all 168 rows at
  B = 9999, R = 1000 per row for Sims I-IV and 10,000 for all 15 Sim V
  rows, gives 282 core-hours in 8 array tasks of 16 cores x 2.25 h
  (`sbatch --array=1-8%12`), one wave on 192 cores.** With the 1.25x
  safety factor, on the pilot container's cores: Sims I-IV original rows
  152 core-hours, the N = 96 rows 20, the Sim V null row 15 and the 14 Sim
  V mu > 0 rows 94 (checked 2026-12-22 by running
  `Rscript simulation/hpc/plan-array.R` from the repository root).
  Earlier settings for comparison: R = 2000 per row with 10,000 for the
  Sim V null row only, 379 core-hours in 11 tasks; R = 1000 with 10,000
  for the null row only, 197 in 6. `hpc/array-plan.rds` is not tracked:
  run `plan-array.R` before `sbatch`.

- `pilot-timing.csv` (stage T) takes the seconds per replication from
  `common.t_total`, measured inside the worker, not from wall time x
  workers / R, which overstated the cost 2-4x in the smoke run;
  `plan-array.R` adds a 1.25x safety factor.
- To switch the pilot to the full settings, edit `nresample` (9999),
  `replications` (1000), `sim5_null` and `sim5_grid` (10,000 each) at the
  top of `run-pilot.R`; for the cluster use
  `hpc/` instead.
- SimDesign warns that package versions "differ across clusters" when the
  future workers start; the workers load semtree from the same library as
  the master (the absolute `lib` in `run-pilot.R`), so this is benign.
- `control = list(allow_na = TRUE, include_replication_index = TRUE)`:
  `cut_error`, `ari` and `mg_p` are NA by design in some studies. The
  stored `REPLICATION` column of `SimResults()` stays 0 in SimDesign 2.29;
  the replication index is stored as `common.replication`.

## 10. Mechanisms of selection bias (Simulation V)

The user reported that score-based tests had biased variable selection in
Hothorn's setting; Simulation V is built to show whether and why.

- **A forced split is the argmin of p.** Under the null each covariate's p
  is a draw from its own null distribution; the forced split takes the
  smallest. Selection is unbiased (1/6 each) only if the six null
  distributions are identical, in practice if every p is exactly (or
  equally) calibrated. Table 13 and Figure 8 show each covariate's own null
  p-value (single-covariate trees), Table 12 and Figure 6 the selection.
- **Asymptotic arm: different approximations per covariate type.**
  - Numeric X1-X4: maxLM over the 71 positions 15-85 at n = 100, with
    Hansen's (1997) approximation of the continuous supremum of a squared
    Bessel process (`strucchange::supLM(.15)$computePval`). A finite
    number of discrete cuts has a smaller supremum than the continuous
    process, so the p-values are conservative in the bulk at n = 100
    (`check-sim5-mechanism.R`, step 1: for a discrete Brownian bridge with
    q = 6, P(p <= .5) is about .44 at n = 100 and about .51-.52 at n = 1000
    and 10,000). Estimated parameters and the estimated information add to
    this at small n.
  - Binary X6: the LM test is a single quadratic form with an (asymptotic)
    chi-square(6) null; there is no supremum, and it is close to
    calibrated at n = 100. A calibrated p competing against five
    conservative ones is the smallest too often, so **X6 is over-selected**
    (prototype runs: 0.19-0.20 against 1/6, about +3 points).
  - X5 (11 values, ties): maxLM evaluates positions inside tie runs in row
    order (section 5(a)). Under H0 that alone would make X5 exactly as
    calibrated as a continuous covariate (unlike rpart, which loses cuts
    to ties), but `sctest_continuous()` also re-windows `to` at the tie run
    that straddles .85, and that makes X5's p too large; X5 is
    under-selected by about 1 point at every n (see "Why X5 is
    under-selected" below).
  - The asymptotic over-selection of X6 shrinks with n
    (`check-sim5-mechanism.R`, step 2: n = 100 vs n = 1000).

  Results of `check-sim5-mechanism.R` (2026-12-21, this
  commit, seeds in the script, R = 2000 per cell):

  | Step | Result |
  |---|---|
  | 1. supLM, q = 6, P(p <= .05) / P(p <= .5) / mean p | n = 100: .041 / .438 / .552; n = 1000: .044 / .500 / .501; n = 10,000: .051 / .518 / .485 |
  | 2. asymptotic forced selection, percent X1 ... X6 (Goodman CI of X6), gof p, type I error | n = 100: 17.1, 16.2, 17.1, 15.6, 13.9, **20.1** (17.8, 22.5), p = .0002, 4.8; n = 1000: 16.6, 19.1, 16.3, 16.3, 14.3, 17.4 (15.3, 19.7), p = .011, 5.6 |
  | 3. forced vs alpha = .05 trees, 200 replications at mu = .3 | same covariate, same p and same split decision in 100 percent, for all three methods; the forced root always split |
  | 4. windows | n = 100: positions 15-85 (71 cuts); n = 96: 14-81 (68); X5 has 6-7 realizable cuts in the window, but maxLM evaluates all positions |

  At n = 100 the binary X6 is over-selected (its Goodman interval excludes
  1/6); at n = 1000 X6's excess has shrunk to within its interval. Step 2's
  X5 rates (13.9 and 14.3 percent at R = 2000) are low draws; pooled over
  larger runs of the same code path the shipped X5 rate is 0.149 (MCSE
  0.0012) at n = 100 and 0.156 (0.0033, including step 2) at n = 1000
  (next bullets).
- **Permutation arms: conditionally exact given the scores.** libcoin's
  maxstat and coin's independence test give Monte Carlo p-values that are
  exact under permutation for every covariate type, so the six null
  distributions agree up to the B-grid. The only departures are ties at
  equal p (about 3/B per comparison), broken by the larger statistic,
  which slightly disfavours X5 and X6 (fewer cuts, smaller maxima), and
  the 1/(B + 1) floor. Prototype runs at B = 999 found no evidence of
  permutation selection bias (quadratic X6 0.165 pooled over 11,938
  replications; X1-X5 0.152-0.180 in a 3000-replication run). Bonferroni
  over k = 6 with b/B p-values is slightly liberal at B = 999 (type I error
  5.3-5.9 percent in the prototypes; section 3); this is reported, not a
  defect. With p = b/B, P(p <= .05/6) = 9/1000 = .009 instead of .0083,
  so the familywise rate is about 1 - (1 - .009)^6 = .053; at B = 9999 it
  is 84/10,000 per covariate, about .049 familywise. For this reason alone
  the pilot's (B = 999) paired power differences near the null favour the
  permutation arms by about 0.3-0.7 points; the full run (B = 9999)
  removes this.
- **Small n, and what does not go away with n.** The two asymptotic
  departures behave differently:
  - The over-selection of the binary X6 is a small-sample effect: the
    supLM approximation is conservative in the bulk at n = 100 but close
    at n = 1000 (step 1), and X6's excess shrinks to within its interval
    at n = 1000 (step 2). The N = 96 condition of Simulation I shows the
    same direction (the asymptotic maxLM / maxLMo arms are predicted to be
    conservative there).
  - The under-selection of X5 does not vanish with n; it is a fixed
    defect of the asymptotic code, explained in the next bullet.
- **Why X5 is under-selected (asymptotic arm; `check-x5-ties.R`).**
  - *Cause.* The data-dependent re-window of `to` in
    `sctest_continuous()` (`R/sctest_continuous.R`, lines 43-68,
    identical to upstream 906d872; filed as
    `reports/score-maxlm-tied-numeric/` on the development branch). Let s
    be the first row of the tie run of X5 that contains row
    n2 = floor(.85 n) = 85. If the maximum over rows 15..85 falls in that
    run, the function drops rows s..85, takes the maximum again over
    15..(s - 1) and computes p from supLM(.15, (s - 1) / n); otherwise it
    uses supLM(.15, .85). Either way the reported statistic is the
    maximum over 15..(s - 1) (in 99.6 percent of replications at n = 100,
    all exceptions being the float quirk below; 100 percent at n = 1000),
    but in the roughly 86 percent of replications where the block does
    not fire this shorter-window maximum is judged against the
    full-window null. So X5's p is stochastically too large, and the
    forced split, which takes the smallest p, picks X5 too rarely. The
    effect depends on the share of cases in the dropped run (mean
    (85 - s + 1) / n = .048 at n = 100 and .049 at n = 1000), not on n.
  - *Why removing the block is exactly fair.* Under H0 the score rows are
    exchangeable and independent of X5 (template redraws depend on the
    outcomes only), so the stable `order()` by X5 is a uniformly random
    permutation of the rows, and the process at every position 15..85,
    inside tie runs included, has the same joint distribution as for a
    continuous covariate. Ties, the evaluation of positions inside tie
    runs, their row order and the uncorrected `from` side therefore
    contribute nothing; only the re-window does.
  - *Experiment.* `check-x5-ties.R` runs the Sim V null path
    (`generate_sim5()`, `fit_template()`, a forced asymptotic tree) and
    evaluates, for every numeric covariate, the shipped function (S) and
    the same test without lines 43-68 (N: maximum over 15..85,
    supLM(.15, .85)) on the identical score process. The tree's selection
    equals the argmin of the recorded S p-values in every replication,
    and S = N for X1-X4 in every call. The table pools three independent
    runs (the analysis runs of 2026-12-22 at n = 100 with R = 20,000 and
    24,000 and at n = 1000 with R = 4000 and 4000, and the script's own
    run, seeds 20261224 / 20261225, R = 8000 / 2000, 19 minutes on 4
    cores); inverse-variance pooled, MCSE in parentheses:

    | | n = 100 (R = 52,000) | n = 1000 (R = 10,000) | script run, n = 100 / 1000 |
    |---|---|---|---|
    | X5 selection, paired N - S (pp) | **+1.16 (0.05)** | **+0.97 (0.10)** | +1.29 (0.13) / +0.85 (0.21) |
    | re-window fired (percent of replications) | 13.6 (0.15) | 12.7 (0.3) | 13.4 / 13.0 |
    | own X5 P(p <= .5), paired S - N (pp) | -2.16 (0.06) | -2.31 (0.15) | -2.14 / -2.10 |
    | own X5 P(p <= .05), paired S - N (pp) | -0.56 (0.03) | -0.42 (0.06) | -0.54 / -0.35 |
    | own X5 P(p <= .05/6), paired S - N (pp) | -0.14 (0.02) | -0.10 (0.05) in one earlier run | -0.06 / 0.00 |
    | P(Bonferroni split on X5), paired N - S (pp) | +0.14 (0.02) | +0.05 (0.035), +0.10 (0.05) in the earlier runs | +0.06 / 0.00 |

    Every change of the selected covariate happens in a replication where
    the block fired (0 changes elsewhere, in every run). Where it fires at
    n = 100, P(p <= .05) for X5 is .024 shipped vs .063 without the
    re-window (one run, R = 20,000).
  - *Removing the block closes the gap.* X5's forced selection minus the
    mean of X1-X4 at n = 100, pooled over the three runs: S -1.14 pp
    (0.19), N +0.25 (0.19). In real trees grown with the patched function
    (R = 8000) the selection equals argmin(N) in every replication and
    X5 is selected at 0.162, X5 - mean(X1-X4) = +0.24 pp (0.50). The
    unpaired contrasts vary between runs more than their MCSEs suggest
    (heterogeneity p = .014 for both S and N; the script run alone gives
    S -0.15 (0.50) and N +1.41 (0.51)), and the deep-tail rows of the
    table do too (runs 0.06 to 0.20 pp in absolute value, heterogeneity
    p = .002 and .004), so their pooled MCSEs are optimistic. The paired main effect is
    homogeneous across runs (p = .57 at n = 100, .58 at n = 1000).
  - *Size and where it matters.* About -1.1 points of forced selection
    against a target of 16.7 at n = 100, and about -1.0 at n = 1000: it
    does not shrink with n. In absolute points it acts mostly in the bulk
    of the p distribution (P(p <= .5) -2.2 pp), but relative to the level
    the tail is hit harder (-5 percent at .5, -12 at .05, about -14 at
    .05/6, n = 100). The familywise type I error of the Bonferroni tree is
    unaffected (5.2-5.6 percent for S and N at n = 100).
  - *Pilot vs `check-sim5-mechanism.R`.* The pilot's 0.156 (R = 5000) and
    step 2's 0.139 (R = 2000) run the same code path as this experiment
    (generator and controls unchanged since 2924b9a apart from the
    `sim_alpha()` wrapper). Against the pooled 0.149 (five runs, 92,000
    replications, MCSE 0.0012) they are z = +1.4 and -1.3: Monte Carlo
    error. At n = 1000 the four runs (4000, 4000, step 2's 2000 and the
    script's 2000) give 0.162, 0.161, 0.143 and 0.145, pooled 0.156
    (0.0033); they scatter somewhat more than expected (heterogeneity
    p = .09).
  - *Ruled out on the code path.* No NA p-values; no exact ties at the
    minimum p, so the larger-statistic tie-break is never used;
    `min.bucket = 10` does not bind (n1 = 15, n2 = 85); the Bonferroni
    factor is monotone and cannot change the argmin; X5's half-mass end
    levels 0 and 1 lie outside 15..85 and matter only through where the
    run of 0.8 ends.
  - *Float quirk.* The block finds the straddling run with
    `cumsum(proportions(table()))`, which can exceed .85 by rounding when
    exactly 85 cases are at or below a value. That marks a run ending at
    row 85 as straddling in 1.8 percent of X5 tests at n = 100 (0.03 percent
    at n = 1000) and changes the p in 0.4 percent (never at n = 1000).
    Integer counts avoid it.
  - *Fix (not applied; semtree's code is unchanged on this branch).*
    Compute the statistic over all positions n1..n2 with p from
    supLM(from, to), and choose the realized cut point separately as the
    best run end inside the window, as ctree separates the test from the
    cut-point search. The bug report's patch does this; with it the
    report's reprex gives identical results for the tied covariate with
    and without the re-window, and `test-score-tests.R` and
    `test-splitting-unordered.R` still pass. Restricting the maximum to
    run ends while keeping the supLM p-value (the fix suggested in
    `score-continuous-tie-runs`) is not a remedy here: in a single
    analysis run (R = 20,000, not replicated) it halved X5's forced
    selection, to about 0.08.
- **Consequence under the alternative.** It was expected that the
  asymptotic preference for a binary covariate would flatter the
  asymptotic P(X6 | root split) curve in Hothorn's alternative, where X6
  is the informative covariate. The pilot shows the opposite (Table 14,
  Figure 7): the asymptotic curve is the lowest, because a significant
  split is decided in the lower tail (raw p <= .05 / 6), where the
  asymptotic p-values of all six covariates are close to calibrated, and
  the asymptotic test is the least powerful of the three. A mirrored
  alternative with the effect on a numeric covariate was not run (a user
  decision).
- **Pilot summary** (section 8, stage `pilot_added`): asymptotic X6
  0.196 (Goodman 0.181-0.211), the other five 0.155-0.169, goodness of
  fit p < .001; quadratic and maximum 0.157-0.173 with p = .55 and .39.

## 11. The small-sample condition N = 96

N = 96 is a near-null, low-power regime for these models. In the pilot
(section 8, stage `pilot_added`) Sim II power was 8-9 percent for all
three methods (MG baseline 12.8) and Sims III / IV root splits 2-18
percent except the latent-covariance focus (38-44), so the cut-point and
ARI summaries rest on a tiny R' (6-9 per cell; Table 5 reports R'; R' = 0
leaves the cell blank). Type I error stayed near 5 percent (Sim I
5.0 / 5.2 / 4.3).
 Interpret them as descriptive. Failed node fits (non-converged or
inadmissible node models) become more frequent: Table 9 counts them per
study, N and method (`failed_nodes`, `failed_any`, `failed_split`), with
the template redraws. Children with 21-30 cases are still tested
(`min.N = 20`), but `min.bucket = 10` leaves only 2-11 cut positions in
them, so maxLM's supLM approximation is far from its asymptotic regime
there. The MG baseline at cut 1/6 rests on a 16-case group and is
inadmissible in about 35 percent of the draws, and in about 20-25
percent at cuts 1/2 and 1/3 (Table 4, `MG inadmissible`; still used, user
decision, so `mg_power` includes the inadmissible fits). Sims III / IV group sizes are
Binomial(96, .5).
A failed LGCM template is redrawn in 2.0-4.5 percent of draws at N = 96
(Sims I and II; Sim II's cut-1/6 rows highest); the CFA template of Sims
III and IV practically never fails (0 of 200 per row in a review check).

## 12. Which cut points the permutation test searches

`check-permutation-window.R` (results in `results/permutation-window.txt`;
simulated decorrelated scores, q = 6, a mean shift in one score of the
same noncentrality in every alternative, libcoin, R = 1000, B = 999).
The asymptotic maxLM test needs a window: its p-value comes from the
supremum of a standardized Brownian bridge over `[from, to]`, which grows
without bound as the window widens. The simulated null 95% quantile
settles at about 20.0 for the window .15-.85 (supLM: 20.01), but rises
from 18.6 to 23.7 (n = 100 to 10,000) over the `min.bucket` cuts, where
supLM's approximation stops at 22.22. The permutation p-value is valid
for any set of cut points fixed in advance, so the window only changes
power and where the split lands. H0 rejection is 4.3-6.9 percent per
cell; pooled over n and covariate type it is 5.2-5.4 percent for the
quadratic and 5.9-6.0 percent for the maximum statistic (MCSE 0.34; the
same replications enter every window, so the four maximum-statistic
excesses are one shared deviation). Rejection rates (percent), n = 500,
distinct covariate,
quadratic / maximum:

| Change in the covariate | trimmed .15-.85 | `min.bucket` only | all cuts | linear, no cut search |
|---|---|---|---|---|
| none (H0) | 4.9 / 5.8 | 4.8 / 5.9 | 5.0 / 6.2 | 5.1 / 5.9 |
| break at 50% | 64.4 / 75.2 | 56.5 / 68.0 | 53.7 / 65.6 | 65.4 / 74.3 |
| break at 10% | 33.5 / 41.7 | 52.7 / 65.4 | 51.0 / 62.2 | 24.5 / 26.4 |
| break at 90% | 34.7 / 41.4 | 54.4 / 64.7 | 52.2 / 62.2 | 24.6 / 25.7 |
| linear trend | 70.3 / 77.7 | 63.3 / 72.6 | 60.0 / 70.3 | 79.9 / 86.6 |
| U-shape | 25.1 / 30.3 | 29.1 / 35.0 | 26.4 / 32.9 | 4.5 / 4.5 |

The linear statistic (a correlation between covariate and scores, as in
`partykit::ctree()`) has no power against the U-shape (3.9-6.6 percent
in all four n x type cells, the level): the scores shift the same way at
both ends, the statistic weights the low end negatively and the high end
positively, and the two cancel. Every cut-point search detects it
(20.8-35.1 percent). With trimming, a break at 10% is split near the
window edge (median share .18-.26; about .10 with `min.bucket` only at
n = 500).
Caveat: the same window does not make the asymptotic and permutation
statistics identical. In a separate check on 40 lavaan fits (not in this
script) with the same window, the permutation quadratic statistic was
0.56-1.36 times maxLM and chose the same cut in 30-90 percent of fits per
n x type cell.
