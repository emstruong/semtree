# Reshape SimDesign output for tables.R and figures.R.
# Summarise() and Analyse() name every value "<method>.<outcome>" or
# "common.<outcome>"; these helpers turn the wide columns into one row per
# condition (or replication) and method, with the common columns repeated.

# sim_methods and mean_or_na() come from sim-functions.R
source("simulation/sim-functions.R")

# the pilot of all rows if stage pilot_added has run, else that of rows 1-99
default_input <- function() {
  all_rows <- "simulation/results/pilot-all-summary.rds"
  if (file.exists(all_rows)) {
    all_rows
  } else {
    "simulation/results/pilot-summary.rds"
  }
}

method_labels <- c(
  asymptotic = "Asymptotic (strucchange)",
  quadratic = "Permutation, quadratic",
  maximum = "Permutation, maximum"
)

design_columns <- c(
  "study",
  "N",
  "n_noise",
  "noise_level",
  "effect",
  "cut_location",
  "covariate_level",
  "noise",
  "focus",
  "difference",
  "constraint",
  "mu"
)

# one row per condition x method
summary_long <- function(results) {
  results <- as.data.frame(results)
  sim_methods |>
    lapply(\(method) method_columns(results, method)) |>
    do.call(what = rbind)
}

# one row per replication x method (needs store_results = TRUE); results
# combined by simulation/hpc/collect.R carry them as an attribute. NULL if
# no replications were stored.
replications_long <- function(results) {
  stored <- attr(results, "replications") %||% SimDesign::SimResults(results)
  if (is.null(stored)) {
    return(NULL)
  }
  stored |>
    as.data.frame() |>
    summary_long()
}

# Combine two SimDesign results (e.g. the pilot of the original rows and
# the pilot of the added rows). rbind() fills the columns one of them lacks
# with NA; the stored replications, errors and warnings do not survive it,
# so they travel along as attributes (read by replications_long() and
# tables.R).
merge_results <- function(old, new) {
  # not idempotent: merging rows that are already in `old` would duplicate
  # them, so refuse that
  shared <- intersect(design_columns, intersect(names(old), names(new)))
  design_key <- function(results) do.call(paste, c(results[shared], sep = "|"))
  stopifnot(!any(design_key(new) %in% design_key(old)))
  stored <- function(results, type) {
    attr(results, type) %||% SimDesign::SimExtract(results, type)
  }
  replications <- list(old, new) |>
    lapply(\(results) {
      attr(results, "replications") %||% SimDesign::SimResults(results)
    }) |>
    dplyr::bind_rows()
  errors <- list(old, new) |> lapply(stored, "errors") |> dplyr::bind_rows()
  warnings <- list(old, new) |>
    lapply(stored, "warnings") |>
    dplyr::bind_rows()
  merged <- suppressWarnings(rbind(old, new))
  attr(merged, "replications") <- replications
  attr(merged, "errors") <- errors
  attr(merged, "warnings") <- warnings
  merged
}

method_columns <- function(results, method) {
  design <- results[intersect(design_columns, names(results))]
  meta <- results[intersect(c("REPLICATIONS", "ERRORS"), names(results))] |>
    stats::setNames(tolower(intersect(
      c("REPLICATIONS", "ERRORS"),
      names(results)
    )))
  cbind(
    design,
    method = factor(method, levels = sim_methods),
    meta,
    prefixed_columns(results, paste0(method, ".")),
    prefixed_columns(results, "common.")
  )
}

# the columns starting with `prefix`, with the prefix dropped
prefixed_columns <- function(results, prefix) {
  columns <- names(results)[startsWith(names(results), prefix)]
  results[columns] |>
    stats::setNames(substring(columns, nchar(prefix) + 1))
}

# Monte Carlo 95% interval around a nominal 5% rate, in percent:
# 5 +- 1.96 sqrt(4.75 / R)
nominal_interval <- function(replications, alpha = 0.05) {
  half <- stats::qnorm(0.975) * sqrt(alpha * (1 - alpha) / replications)
  (100 * (alpha + c(-1, 1) * half)) |> pmax(0)
}

# paired comparison of each permutation method with the asymptotic test,
# one row per condition x permutation method x outcome. Outcomes without
# diff_ columns (e.g. root_sig in a pilot run before Simulation V) are
# skipped.
paired_long <- function(
  long,
  outcomes = c("split", "informative_any", "root_sig", "informative_root")
) {
  permutation <- long[long$method != "asymptotic", ]
  outcomes[paste0("diff_", outcomes) %in% names(long)] |>
    lapply(\(outcome) {
      columns <- paste0(c("diff_", "diff_se_", "n10_", "n01_"), outcome)
      cbind(
        permutation[intersect(c(design_columns, "method"), names(long))],
        outcome = outcome,
        permutation[columns] |>
          stats::setNames(c("diff", "diff_se", "n10", "n01"))
      )
    }) |>
    do.call(what = rbind)
}

# "estimate (MCSE)" strings for tables
with_se <- function(estimate, se, digits) {
  ifelse(
    is.na(estimate),
    "",
    paste0(
      formatC(estimate, format = "f", digits = digits),
      " (",
      formatC(se, format = "f", digits = digits),
      ")"
    )
  )
}

# character design columns as factors in Design order, so that facets and
# legends follow the design rather than the alphabet
design_factors <- function(long) {
  columns <- intersect(design_columns, names(long))
  columns <- columns[vapply(long[columns], is.character, logical(1))]
  long[columns] <- lapply(long[columns], \(x) factor(x, levels = unique(x)))
  long
}
