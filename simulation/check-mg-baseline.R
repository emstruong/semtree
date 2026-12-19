# Check of the Simulation II multigroup baseline (MG): its likelihood ratio
# must equal the one from two separate group fits, with df = 6 (the 6 free
# parameters of the LGCM, once more per extra group). Run from the
# repository root:
#   Rscript simulation/check-mg-baseline.R
source("simulation/sim-design.R")
source("simulation/sim-functions.R")

set.seed(1)
condition <- Design[Design$study %in% "II", ][1, ]
dat <- generate_sim2(condition)
truth <- attr(dat, "truth")
template <- fit_template(condition, dat)

# reference: the two groups fitted separately with the one-group syntax
loglik <- function(fit) lavaan::fitMeasures(fit, "logl") |> unname()
npar <- function(fit) lavaan::fitMeasures(fit, "npar") |> unname()
separate <- split(as.data.frame(dat), truth$group) |>
  lapply(\(group) lavaan::lavaan(lgcm_syntax(), data = group))
lr <- 2 * (sum(vapply(separate, loglik, numeric(1))) - loglik(template))
df <- sum(vapply(separate, npar, numeric(1))) - npar(template)

stopifnot(
  npar(template) == 6,
  df == 6,
  all.equal(
    multigroup_baseline(condition, dat, truth, template),
    stats::pchisq(lr, df = 6, lower.tail = FALSE),
    tolerance = 1e-6
  )
)
cat("MG baseline: LR =", round(lr, 3), "df =", df, "-- OK\n")
