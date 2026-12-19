# Design of the replication of Arnold, Voelkle & Brandmaier (2021),
# "Score-guided structural equation model trees", Front. Psychol. 11:564403.
#
# One row per condition; `study` says which of the paper's four simulations
# the row belongs to. Columns that do not apply to a study are NA.
# Every row is analysed with the same three methods (sim-functions.R):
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
Design <- rbind(design_sim1, design_sim2, design_sim3, design_sim4)
