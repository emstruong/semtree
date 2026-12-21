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
Rscript simulation/run-pilot.R pilot_added   # P for rows 100-168, ~7 core-hours (~2 h on 4 cores)
Rscript simulation/check-sim5-mechanism.R    # optional, ~6 min on 4 cores
Rscript simulation/tables.R && Rscript simulation/figures.R
```

`pilot_added` merges its results with `pilot-summary.rds` into
`pilot-all-summary.rds`, which `tables.R` and `figures.R` read when it
exists. A second argument runs a subset of a stage's rows, e.g.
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
draws per row among admissible templates); it is still used (the rule is
unchanged: only a non-converged baseline gives NA, so `mg_power` includes
the inadmissible fits) and counted (`mg_inadmissible`, Table 4). A failed
LGCM template at N = 96 is redrawn: 2.0-4.5 percent of draws in Sims I and
II (highest in the Sim II rows with cut 1/6); the CFA template of Sims III
and IV failed in 0 of 200 draws per row.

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
- **Replications**: 10,000 at mu = 0 (Hothorn) and 2000 per mu > 0 in the
  full run; 5000 and 500 in the pilot.
- A non-converged or inadmissible template (about 2-3 percent at n = 100)
  is redrawn; results are conditional on an admissible template.
- **Untested children.** A forced tree (`max.depth = 1`) still fits its two
  children, but never tests them. Their fits fail often at n = 100 (about
  20 percent of children, so about 40 percent of trees have a failed node
  in a review run, equally for the three methods). Selection is not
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
  its window, inside tie runs too, in row order, and narrows `to` at the
  run that straddles it; the reported X5 cut is the midpoint between the
  selected value and the next one, so the split itself is valid (section
  10).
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

The N = 96 rows and Simulation V (stage `pilot_added`) have so far only
passed the smoke stage (R = 2, B = 99); their pilot results are added when
`pilot_added` has run. The committed tables and figures below are
those of rows 1-99 (`pilot-summary.rds`), redrawn with the current
`tables.R` / `figures.R` (Table 9 now by study x N).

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
borderline liberal in the pilot; R = 2,000 resolves +1 pp at about 4 MCSE.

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
- Replications per row (`replications_per_row()` in `sim-design.R`): the
  full run uses 2000 for every row except Simulation V's null row
  (mu = 0), which uses 10,000 as Hothorn; the pilot uses 100 for the N = 96
  rows (as for the original rows), 5000 for Sim V at mu = 0 (Goodman
  half-width about 1.35 points, enough to exclude 1/6 at about 0.195) and
  500 per mu > 0.
- Stage `pilot_added` runs only rows 100-168 (B = 999, about 7 core-hours:
  Sim V null about 3.9, the grid about 1.6, N = 96 about 1.5; about 2 h
  wall on 4 cores) and merges with `pilot-summary.rds` into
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
  (1.25x safety, 16 cores per task, 2.25 h target) gives for the full run
  at B = 9999: **R = 1,000: 152 core-hours in 5 array tasks; R = 2,000:
  304 core-hours in 9 tasks**; both run as one wave on 192 cores, about
  2.25 h per task plus queueing. R = 10,000 (the paper's) needs ~1,520
  core-hours, about 43 tasks, 4 waves at `%12`. `--mem-per-cpu=3G`
  leaves a margin of about 2x over the measured peak.
- Full-run increment for rows 100-168 (estimate from the prototypes;
  stage `timing_added` replaces it): Sim V null about 17 core-hours
  (10,000 replications including 18 single-covariate trees each), the 14
  grid rows about 17 (2000 x about 2.2 s), N = 96 about 60, so about 94 x
  1.25 = **about 120 core-hours**; the full run then needs about 425
  core-hours, about 12-13 tasks of 16 cores x 2.25 h (two waves at
  `%12`).
- `pilot-timing.csv` (stage T) takes the seconds per replication from
  `common.t_total`, measured inside the worker, not from wall time x
  workers / R, which overstated the cost 2-4x in the smoke run;
  `plan-array.R` adds a 1.25x safety factor.
- To switch the pilot to the full settings, edit `nresample` (9999) and
  `replications` (2000) at the top of `run-pilot.R`; for the cluster use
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
    order (section 5(a)), so X5 behaves almost like a continuous covariate
    (unlike rpart, which loses cuts to ties), with `to` narrowed at the run
    that straddles it.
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
  1/6) and X5 is slightly under-selected; at n = 1000 X6's excess has
  shrunk to within its interval.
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
  - The under-selection of X5 is a feature of the tie handling and does
    not vanish with n: step 2 gives 13.9 percent at n = 100 and 14.3
    percent at n = 1000 (about 2.9 SE below 1/6; gof p = .011 at
    n = 1000). `sctest_continuous()` narrows `to` only when the argmax
    falls at or beyond the tie run that straddles .85, and then
    recomputes the p-value on the narrower window. That re-windowing
    depends on the data and removes large maxima, so X5's p is
    conservative in its lower tail, the tail that decides the forced
    selection. Only the `to` side is corrected; the `from` side still
    evaluates positions inside tie runs. A direct check (Brownian-bridge
    scores with q = 6 passed through `semtree:::sctest_continuous()`,
    3000 replications) gave P(p <= .05) of .043 (continuous) vs .037 (X5)
    at n = 100 and .056 vs .048 at n = 1000, with P(p <= .5) equal at
    n = 1000 (.475 each); the n = 1000 gap alone is only about 1.5 SE, but
    together with step 2 it points to a persistent lower-tail
    conservatism for tied covariates.
- **Consequence under the alternative.** The asymptotic preference for a
  binary covariate also flatters the asymptotic P(X6 | root split) curve
  in Hothorn's alternative, where X6 is the informative covariate (Table
  14, Figure 7); a mirrored alternative with the effect on a numeric
  covariate would penalise it instead (not run; a user decision).

## 11. The small-sample condition N = 96

N = 96 is a near-null, low-power regime for these models. In prototype
runs (asymptotic tree only, small R) Sim II power was about 5-11 percent
and Sims III / IV root splits 0-20 percent, so the cut-point and ARI
summaries rest on a tiny R' (Table 5 reports R'; R' = 0 leaves the cell
blank). Interpret them as descriptive. Failed node fits (non-converged or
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
