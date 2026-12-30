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
  n <- scus$nobs
  process <- as.matrix(scus$process)
  # libcoin's statistics are undefined if no score column has variance
  if (!any(apply(diff(process), 2, stats::var) > 0)) {
    return(no_split_result())
  }
  if (level %in% c("dummy", "multinomial")) {
    # the asymptotic test supplies the cut point or partition and par.contrib
    res <- if (level == "dummy") {
      sctest_dummy(
        cov_sort = cov_sort,
        scus = scus,
        min.bucket = control$min.bucket
      )
    } else {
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
      )
    }
    if (is.na(res$statistic)) {
      return(res)
    }
    linstat <- libcoin::LinStatExpCov(
      X = droplevels(cov_sort),
      Y = diff(process),
      nresample = nresample
    )
    test <- libcoin::doTest(linstat, teststat = teststat, maxselect = FALSE)
    res$statistic <- test$TestStatistic
    res$p.value <- max(test$p.value, 1 / (nresample + 1))
    return(res)
  }
  # metric and ordinal: maximum of the per-cut statistics over the cut points
  # with lower <= left-group size <= upper, as in sctest_continuous() and
  # sctest_ordinal()
  if (level == "metric") {
    cov_sort <- round(cov_sort, digits = 14)
    values <- unique(cov_sort)
    lower <- max(floor(control$strucchange.from * n), control$min.bucket)
    upper <- min(floor(control$strucchange.to * n), n - control$min.bucket)
  } else {
    cov_sort <- droplevels(cov_sort)
    values <- levels(cov_sort)
    lower <- control$min.bucket
    upper <- n - control$min.bucket
  }
  codes <- match(cov_sort, values)
  # libcoin only has a symmetric minbucket: merge the codes outside the
  # admissible cuts instead
  n_left <- cumsum(tabulate(codes))
  cuts <- which(n_left >= lower & n_left <= upper & n_left < n)
  if (length(cuts) == 0) {
    return(no_split_result())
  }
  merged <- pmin(pmax(codes, min(cuts)), max(cuts) + 1L) - min(cuts) + 1L
  linstat <- libcoin::LinStatExpCov(
    X = merged,
    Y = diff(process),
    nresample = nresample,
    varonly = TRUE
  )
  test <- libcoin::doTest(
    linstat,
    teststat = teststat,
    ordered = TRUE,
    minbucket = 0
  )
  index <- test$index + min(cuts) - 1L
  # asymptotic per-parameter contributions, as in sctest_continuous()
  share <- n_left[index] / n
  list(
    statistic = test$TestStatistic,
    p.value = max(test$p.value, 1 / (nresample + 1)),
    cutpoint = if (level == "metric") {
      (values[index] + values[index + 1]) / 2
    } else {
      values[index]
    },
    par.contrib = process[n_left[index] + 1, ]^2 / (share * (1 - share)),
    btn.matrix = NA
  )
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
# also libcoin installed and the statistic resolved to one per covariate.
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
  if (!requireNamespace("libcoin", quietly = TRUE)) {
    ui_stop(
      "score.test = \"permutation\" requires the package libcoin. ",
      "Please install it."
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
