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
  # strucchange trimming and min.bucket as one symmetric minimum group size
  minbucket <- max(min.bucket, floor(from * n), n - floor(to * n))
  # same rounding as sctest_continuous(); cov_sort is sorted, so are the values
  cov_rounded <- round(cov_sort, digits = 14)
  cov_values <- unique(cov_rounded)
  test <- cov_rounded |>
    match(cov_values) |>
    maxstat_permutation(scus, minbucket, teststat, nresample)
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
  test <- cov_sort |>
    as.integer() |>
    maxstat_permutation(scus, min.bucket, teststat, nresample)
  if (is.na(test$index)) {
    return(no_split_result())
  }
  # level-label convention of sctest_ordinal()
  test$cutpoint <- levels(cov_sort)[test$index]
  test
}

# ---- helpers, named for what they return ----

# libcoin: maximum over admissible ordered cut points of the per-cut
# conditional statistic (as in partykit::ctree)
maxstat_permutation <- function(
  cov_codes,
  scus,
  minbucket,
  teststat,
  nresample
) {
  test <- libcoin::LinStatExpCov(
    X = cov_codes,
    Y = permuted_scores(scus),
    nresample = nresample
  ) |>
    libcoin::doTest(teststat = teststat, ordered = TRUE, minbucket = minbucket)
  # libcoin returns p = 0 and index NA if no cut point is admissible;
  # the callers return no_split_result() in that case
  n_left <- sum(cov_codes <= test$index)
  list(
    statistic = test$TestStatistic,
    # Monte Carlo p-value as libcoin returns it (currently b/B)
    p.value = test$p.value,
    index = test$index,
    par.contrib = if (is.na(test$index)) NA else contributions_at(scus, n_left),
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
  scores <- permuted_scores(scus)
  groups <- droplevels(cov_sort)
  test <- coin::independence_test(
    scores ~ groups,
    teststat = teststat,
    distribution = coin::approximate(nresample = nresample)
  )
  test.results$statistic <- coin::statistic(test) |> as.numeric()
  # Monte Carlo p-value as coin returns it (currently b/B)
  test.results$p.value <- coin::pvalue(test) |> as.numeric()
  test.results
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
