# Permutation (conditional inference) versions of the score tests.
#
# Parallel to sctest_continuous(), sctest_ordinal(), sctest_dummy() and
# sctest_multinomial(): the node model is fitted once, its case-wise scores
# are decorrelated once (scus, from gefp_semtree()), and the Monte Carlo
# resamples permute the assignment of covariate values to these score rows
# (Hothorn, Hornik & Zeileis, 2006). There is no refitting.
# Returns the same list as the asymptotic siblings: statistic, p.value,
# cutpoint, par.contrib, btn.matrix (and best_partition for multinomial).
sctest_permutation <- function(
  level,
  teststat,
  cov_sort,
  scus,
  control,
  covariate,
  cov_name,
  model,
  vcov,
  scores,
  parm,
  cur_col
) {
  nresample <- control$permutation.nresample
  switch(
    level,
    metric = sctest_continuous_permutation(
      cov_sort = cov_sort,
      scus = scus,
      from = control$strucchange.from,
      to = control$strucchange.to,
      min.bucket = control$min.bucket,
      teststat = teststat,
      nresample = nresample
    ),
    ordinal = sctest_ordinal_permutation(
      cov_sort = cov_sort,
      scus = scus,
      min.bucket = control$min.bucket,
      teststat = teststat,
      nresample = nresample
    ),
    # dummy and multinomial: the asymptotic sibling supplies the min.bucket
    # gate, cutpoint, par.contrib, btn.matrix and best_partition; only the
    # omnibus LM statistic and its p-value are replaced
    dummy = sctest_dummy(
      cov_sort = cov_sort,
      scus = scus,
      min.bucket = control$min.bucket
    ) |>
      with_coin_lm_test(cov_sort, scus, teststat, nresample),
    multinomial = sctest_multinomial(
      covariate = covariate,
      cov_name = cov_name,
      min.bucket = control$min.bucket,
      model = model,
      vcov = vcov,
      scores = scores,
      parm = parm,
      cur_col = cur_col,
      cov_sort = cov_sort,
      scus = scus
    ) |>
      with_coin_lm_test(cov_sort, scus, teststat, nresample)
  )
}

# metric covariate: permutation analogue of maxLM
sctest_continuous_permutation <- function(
  cov_sort,
  scus,
  from,
  to,
  min.bucket,
  teststat,
  nresample
) {
  n <- scus$nobs
  # same admissible range of left-group sizes as sctest_continuous():
  # strucchange trimming, widened to min.bucket on each side
  lower <- max(floor(from * n), min.bucket)
  upper <- min(floor(to * n), n - min.bucket)
  # same rounding as sctest_continuous(); cov_sort is sorted, so are the values
  cov_rounded <- round(cov_sort, digits = 14)
  cov_values <- unique(cov_rounded)
  test <- cov_rounded |>
    match(cov_values) |>
    maxstat_permutation(scus, lower, upper, teststat, nresample)
  if (is.na(test$index)) {
    return(no_split_result())
  }
  # midpoint convention of sctest_continuous()
  test$cutpoint <- (cov_values[test$index] + cov_values[test$index + 1]) / 2
  test
}

# ordered factor: permutation analogue of maxLMo
sctest_ordinal_permutation <- function(
  cov_sort,
  scus,
  min.bucket,
  teststat,
  nresample
) {
  cov_sort <- droplevels(cov_sort)
  n <- scus$nobs
  test <- cov_sort |>
    as.integer() |>
    maxstat_permutation(scus, min.bucket, n - min.bucket, teststat, nresample)
  if (is.na(test$index)) {
    return(no_split_result())
  }
  # level-label convention of sctest_ordinal()
  test$cutpoint <- levels(cov_sort)[test$index]
  test
}

# ---- helpers, named for what they return ----

# libcoin: maximum over the admissible ordered cut points of the per-cut
# conditional statistic (as in partykit::ctree), with its Monte Carlo
# p-value. cov_codes are the sorted covariate codes 1..K, aligned with the
# score rows. A cut after code a puts n_left[a] cases on the left; it is
# admissible if lower <= n_left[a] <= upper. libcoin only offers a
# symmetric minbucket, so the admissible range is passed through the codes
# instead: the codes before the first admissible cut are merged into one
# code, and so are the codes after the last one. This removes exactly the
# inadmissible cuts and leaves the statistics at the admissible cuts
# unchanged. libcoin's memory grows with the square of the number of
# (merged) codes times the number of score columns.
maxstat_permutation <- function(
  cov_codes,
  scus,
  lower,
  upper,
  teststat,
  nresample
) {
  n_left <- cumsum(tabulate(cov_codes))
  cuts <- which(n_left >= lower & n_left <= upper & n_left < length(cov_codes))
  if (length(cuts) == 0) {
    return(list(statistic = NA, p.value = 1, index = NA))
  }
  # n_left increases with the code, so the admissible cuts are contiguous
  first <- min(cuts)
  merged_codes <- cov_codes |> pmax(first) |> pmin(max(cuts) + 1L)
  merged_codes <- merged_codes - first + 1L
  test <- libcoin::LinStatExpCov(
    X = merged_codes,
    Y = permuted_scores(scus),
    nresample = nresample
  ) |>
    libcoin::doTest(teststat = teststat, ordered = TRUE, minbucket = 0)
  # libcoin returns index NA if no cut point is admissible (e.g. scores
  # without variance); the callers return no_split_result() in that case.
  # libcoin's Monte Carlo p-value counts resampled statistics strictly
  # larger than the observed one (coin counts ties as well), so it is too
  # small when the scores take few distinct values (e.g. binary or Likert
  # indicators); used as returned (see semtree_control(score.test))
  index <- test$index + first - 1L
  list(
    statistic = test$TestStatistic,
    p.value = monte_carlo_p_value(test$p.value, nresample),
    index = index,
    par.contrib = if (is.na(index)) {
      NA
    } else {
      contributions_at(scus, n_left[index])
    },
    btn.matrix = NA
  )
}

# coin: permutation analogue of the LM test for categorical covariates
with_coin_lm_test <- function(
  test.results,
  cov_sort,
  scus,
  teststat,
  nresample
) {
  # inherit the min.bucket gate of the asymptotic sibling
  if (is.na(test.results$statistic)) {
    return(test.results)
  }
  # score columns without variance carry no information (and coin's
  # p-value errors on them); libcoin handles them by itself
  scores <- permuted_scores(scus)
  has_variance <- apply(scores, 2, stats::var) > 0
  if (!any(has_variance)) {
    return(no_split_result())
  }
  scores <- scores[, has_variance, drop = FALSE]
  groups <- droplevels(cov_sort)
  test <- coin::independence_test(
    scores ~ groups,
    teststat = teststat,
    distribution = coin::approximate(nresample = nresample)
  )
  test.results$statistic <- coin::statistic(test) |> as.numeric()
  test.results$p.value <- coin::pvalue(test) |>
    as.numeric() |>
    monte_carlo_p_value(nresample)
  test.results
}

# the Monte Carlo p-value b/B as coin/libcoin return it, except that p = 0
# (b = 0) becomes 1 / (B + 1), i.e. (b + 1) / (B + 1) at b = 0, so that a
# permutation p-value is never 0.
# TODO: remove the p == 0 override once Hothorn's coin/libcoin return
# (b + 1) / (B + 1) themselves (or never return 0).
# Known inconsistency at the extreme: b = 0 gives 1 / (B + 1), b = 1 gives
# the verbatim 1 / B, so the first step of the p-value grid is
# 1 / (B (B + 1)) instead of 1 / B. 1 / (B + 1) is smaller than 1 / B, so p
# stays increasing in b and ScoreSplit() prefers the covariate with b = 0.
# This only matters when two very strong covariates are both near the
# minimum p.
monte_carlo_p_value <- function(p, nresample) {
  if (p == 0) {
    return(1 / (nresample + 1))
  }
  p
}

# decorrelated (and focus-selected) score rows, i.e. the increments of the
# cumulative score process the asymptotic tests use
permuted_scores <- function(scus) {
  as.matrix(scus$process) |> diff()
}

# asymptotic per-parameter contributions at a split with n_left cases on
# the left (same formula as sctest_continuous())
contributions_at <- function(scus, n_left) {
  share <- n_left / scus$nobs
  as.matrix(scus$process)[n_left + 1, ]^2 / (share * (1 - share))
}

no_split_result <- function() {
  list(statistic = NA, p.value = 1, cutpoint = NA, par.contrib = NA)
}

# covariates tied at the best permutation p-value p_best, with their
# p-values and statistics and which one was selected (the larger statistic);
# NULL without ties or without a selected split. results has one row per
# tested covariate.
permutation_ties <- function(results, p_best, selected, split) {
  if (is.null(results) || is.na(selected) || is.na(split)) {
    return(NULL)
  }
  ties <- results[results$p.value %in% p_best, , drop = FALSE]
  if (NROW(ties) < 2) {
    return(NULL)
  }
  ties$selected <- ties$covariate == selected
  rownames(ties) <- NULL
  ties
}

# one warning per node that names the tied covariates, only if the node
# can split (best p <= alpha before any Bonferroni adjustment): with small B,
# ties at large p-values are common and uninformative
warn_permutation_ties <- function(ties, alpha) {
  if (ties$p.value[1] > alpha) {
    return(invisible(NULL))
  }
  tied <- paste0(
    ties$covariate,
    " (p = ",
    signif(ties$p.value, 4),
    ", statistic = ",
    signif(ties$statistic, 4),
    ")"
  )
  warning(
    "Permutation score tests tied at the best p-value: ",
    paste(tied, collapse = ", "),
    ". Selected by the larger test statistic: ",
    ties$covariate[ties$selected],
    call. = FALSE
  )
}

# statistic for one covariate from semtree_control(permutation.teststat):
# a listed name wins, then the unnamed element, then "quadratic"
permutation_teststat_for <- function(cov_name, teststat) {
  nm <- names(teststat)
  if (is.null(nm)) {
    nm <- rep("", length(teststat))
  }
  if (cov_name %in% nm) {
    return(teststat[[match(cov_name, nm)]])
  }
  if (any(nm == "")) {
    return(teststat[nm == ""][[1]])
  }
  "quadratic"
}

# called by semtree() before growing a permutation score tree
check_permutation_control <- function(control, covariate_names) {
  has_coin <- requireNamespace("coin", quietly = TRUE) &&
    requireNamespace("libcoin", quietly = TRUE)
  if (!has_coin) {
    ui_stop(
      "score.test = \"permutation\" requires the packages coin and libcoin. ",
      "Please install them."
    )
  }
  listed <- names(control$permutation.teststat)
  unknown <- setdiff(listed[listed != ""], covariate_names)
  if (length(unknown) > 0) {
    ui_stop(
      "permutation.teststat names unknown covariates: ",
      paste(unknown, collapse = ", ")
    )
  }
  invisible(TRUE)
}
