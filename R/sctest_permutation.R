# Monte Carlo permutation versions of the score tests
# (semtree_control(score.test = "permutation")). The covariate values are
# permuted against the decorrelated case-wise scores of the node model, so
# there is no refitting. Returns the same list as the asymptotic tests.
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
    # categorical: the asymptotic test supplies the cut point or partition,
    # coin replaces the statistic and p-value
    dummy = with_coin_lm_test(
      sctest_dummy(
        cov_sort = cov_sort,
        scus = scus,
        min.bucket = control$min.bucket
      ),
      cov_sort,
      scus,
      teststat,
      nresample
    ),
    multinomial = with_coin_lm_test(
      sctest_multinomial(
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
      ),
      cov_sort,
      scus,
      teststat,
      nresample
    )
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
  # same admissible left-group sizes and rounding as sctest_continuous()
  lower <- max(floor(from * n), min.bucket)
  upper <- min(floor(to * n), n - min.bucket)
  cov_rounded <- round(cov_sort, digits = 14)
  cov_values <- unique(cov_rounded)
  test <- maxstat_permutation(
    match(cov_rounded, cov_values),
    scus,
    lower,
    upper,
    teststat,
    nresample
  )
  if (is.na(test$index)) {
    return(no_split_result())
  }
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
  test <- maxstat_permutation(
    as.integer(cov_sort),
    scus,
    min.bucket,
    n - min.bucket,
    teststat,
    nresample
  )
  if (is.na(test$index)) {
    return(no_split_result())
  }
  test$cutpoint <- levels(cov_sort)[test$index]
  test
}

# libcoin maximum of the per-cut statistics over the cut points with
# lower <= left-group size <= upper. libcoin only has a symmetric minbucket,
# so the codes outside the admissible cuts are merged instead.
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
  first <- min(cuts)
  merged_codes <- pmin(pmax(cov_codes, first), max(cuts) + 1L) - first + 1L
  process <- as.matrix(scus$process)
  linstat <- libcoin::LinStatExpCov(
    X = merged_codes,
    Y = diff(process),
    nresample = nresample
  )
  test <- libcoin::doTest(
    linstat,
    teststat = teststat,
    ordered = TRUE,
    minbucket = 0
  )
  index <- test$index + first - 1L
  # asymptotic per-parameter contributions, as in sctest_continuous()
  par.contrib <- NA
  if (!is.na(index)) {
    share <- n_left[index] / scus$nobs
    par.contrib <- process[n_left[index] + 1, ]^2 / (share * (1 - share))
  }
  list(
    statistic = test$TestStatistic,
    p.value = max(test$p.value, 1 / (nresample + 1)),
    index = index,
    par.contrib = par.contrib,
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
  if (is.na(test.results$statistic)) {
    return(test.results)
  }
  # coin's p-value fails on score columns without variance
  scores <- diff(as.matrix(scus$process))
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
  test.results$statistic <- as.numeric(coin::statistic(test))
  test.results$p.value <- max(
    as.numeric(coin::pvalue(test)),
    1 / (nresample + 1)
  )
  test.results
}

# covariates tied at the best p-value, or NULL; warns if the node can split
permutation_ties <- function(results, p_best, selected, split, alpha) {
  if (is.null(results) || is.na(selected) || is.na(split)) {
    return(NULL)
  }
  ties <- results[results$p.value %in% p_best, , drop = FALSE]
  if (NROW(ties) < 2) {
    return(NULL)
  }
  ties$selected <- ties$covariate == selected
  rownames(ties) <- NULL
  if (p_best <= alpha) {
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
      selected,
      call. = FALSE
    )
  }
  ties
}

# semtree_control() and, again for hand-edited control lists, semtree():
# permutation.teststat as valid statistics with at most one unnamed element
# (named "") and permutation.nresample as an integer. With covariate_names,
# also coin and libcoin installed and the statistic resolved to one per
# covariate.
parse_permutation_control <- function(control, covariate_names = NULL) {
  teststat <- control$permutation.teststat
  invalid <- setdiff(teststat, c("quadratic", "maximum"))
  if (!is.character(teststat) || length(teststat) == 0 || length(invalid) > 0) {
    ui_stop(
      "permutation.teststat must be \"quadratic\" or \"maximum\", not: ",
      paste(invalid, collapse = ", ")
    )
  }
  if (is.null(names(teststat))) {
    names(teststat) <- rep("", length(teststat))
  }
  nm <- names(teststat)
  listed <- nm[nm != ""]
  if (sum(nm == "") > 1) {
    ui_stop(
      "permutation.teststat may contain at most one unnamed element ",
      "(the statistic for unlisted covariates)."
    )
  }
  if (anyDuplicated(listed) > 0) {
    ui_stop(
      "permutation.teststat contains duplicated covariate names: ",
      paste(unique(listed[duplicated(listed)]), collapse = ", ")
    )
  }
  nresample <- control$permutation.nresample
  is_count <- is.numeric(nresample) &&
    length(nresample) == 1 &&
    is.finite(nresample) &&
    nresample >= 1 &&
    nresample == round(nresample)
  if (!is_count) {
    ui_stop("permutation.nresample must be a single positive whole number.")
  }
  control$permutation.nresample <- as.integer(nresample)
  control$permutation.teststat <- teststat
  if (is.null(covariate_names)) {
    return(control)
  }
  has_coin <- requireNamespace("coin", quietly = TRUE) &&
    requireNamespace("libcoin", quietly = TRUE)
  if (!has_coin) {
    ui_stop(
      "score.test = \"permutation\" requires the packages coin and libcoin. ",
      "Please install them."
    )
  }
  unknown <- setdiff(listed, covariate_names)
  if (length(unknown) > 0) {
    ui_stop(
      "permutation.teststat names unknown covariates: ",
      paste(unknown, collapse = ", ")
    )
  }
  default <- if (any(nm == "")) teststat[[match("", nm)]] else "quadratic"
  resolved <- stats::setNames(
    rep(default, length(covariate_names)),
    covariate_names
  )
  resolved[listed] <- teststat[listed]
  control$permutation.teststat <- resolved
  control
}
