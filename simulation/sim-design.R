# Design of the replication of Arnold, Voelkle & Brandmaier (2021),
# "Score-guided structural equation model trees", Front. Psychol. 11:564403.
#
# One row per condition; `study` says which of the paper's four simulations
# the row belongs to. Columns that do not apply to a study are NA.
# Rows 1-99 are the paper's conditions, rows 100-153 the same conditions at
# N = 96 (Simulations I-IV), rows 154-168 Simulation V (Hothorn et al.,
# 2006). Every row is analysed with the same three methods (sim-functions.R):
# asymptotic score test, permutation "quadratic", permutation "maximum".

library(SimDesign)

# Simulation I: type I error and runtime (no group differences)
design_sim1 <- createDesign(
  study = "I",
  N = c(504, 1008),
  n_noise = c(1, 3, 5),
  noise_level = c("continuous", "ordinal", "dichotomous")
)

# Simulation II: power, cut points and group recovery (two groups)
design_sim2 <- createDesign(
  study = "II",
  N = c(504, 1008),
  effect = c("fixed_slope", "random_effects"),
  cut_location = c("1/2", "1/3", "1/6"),
  covariate_level = c("continuous", "ordinal", "dichotomous"),
  noise = c(FALSE, TRUE)
)

# Simulation III: focus parameters (two-factor CFA, latent covariance differs)
design_sim3 <- createDesign(
  study = "III",
  N = 500,
  focus = c("measurement", "latent_covariance", "none")
)

# Simulation IV: global equality constraints (two-factor CFA)
design_sim4 <- createDesign(
  study = "IV",
  N = 500,
  difference = c("latent_covariance", "loading_x1"),
  constraint = c("none", "heterogeneous", "f2_measurement")
)

# rbind() of SimDesign designs fills the columns a study lacks with NA
design_original <- rbind(design_sim1, design_sim2, design_sim3, design_sim4)

# Small-sample condition N = 96 for Simulations I-IV: the conditions of the
# smallest N of each study, at N = 96 (divisible by 6 for the ordinal
# covariate; group sizes 48, 32 or 64, 16 or 80 for the cut locations)
small_sample <- function(design) {
  design <- design[design$N == min(design$N), ]
  design$N <- 96
  design
}
design_small <- rbind(
  small_sample(design_sim1),
  small_sample(design_sim2),
  small_sample(design_sim3),
  small_sample(design_sim4)
)

# Simulation V: the variable-selection experiment of Hothorn, Hornik &
# Zeileis (2006, Table 1 at mu = 0, Figure 4 for mu > 0) with the LGCM of
# Simulations I and II. mu shifts the slope mean of the cases with X6 = 1,
# in SD units of the latent slope factor (sqrt(varS) = 0.967); Hothorn's
# range is mu <= 1, extended to 2 so that power reaches its plateau.
design_sim5 <- createDesign(
  study = "V",
  N = 100,
  mu = c((0:10) / 10, 1.25, 1.5, 1.75, 2)
)

# New rows are appended, so the original 99 rows keep their seeds:
# genSeeds() gives one stream per row and is prefix-stable
Design <- rbind(design_original, design_small, design_sim5)
original_rows <- seq_len(nrow(design_original))
added_rows <- setdiff(seq_len(nrow(Design)), original_rows)
stopifnot(
  nrow(design_original) == 99,
  nrow(design_small) == 54,
  nrow(Design) == 168
)

# Replications per Design row: Simulation V's null row (mu = 0) has its own
# count (Hothorn used 10,000), its mu > 0 rows another, all others `default`
replications_per_row <- function(design, default, sim5_null, sim5_grid) {
  ifelse(
    design$study %in% "V",
    ifelse(design$mu %in% 0, sim5_null, sim5_grid),
    default
  )
}
