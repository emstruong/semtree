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

# maximum over the admissible ordered cut points of the per-cut conditional
# statistic (as libcoin::doTest(ordered = TRUE) and partykit::ctree), with
# its Monte Carlo p-value. cov_codes are the sorted covariate codes 1..K,
# aligned with the score rows. A cut after code a puts n_left[a] cases on
# the left; it is admissible if lower <= n_left[a] <= upper. For a two-group
# split, the conditional covariance of the left sum of the centred score
# rows hc is n_left * n_right / (n * (n - 1)) * crossprod(hc), so all cuts
# follow from cumulative sums of (permuted, standardized) score rows. Memory
# and time are O(n * q) per resample, whatever the number K of distinct
# covariate values.
maxstat_permutation <- function(
  cov_codes,
  scus,
  lower,
  upper,
  teststat,
  nresample
) {
  rows <- standardized_score_rows(scus, teststat)
  n <- NROW(rows)
  n_left <- cumsum(tabulate(cov_codes))
  cuts <- which(n_left >= lower & n_left <= upper & n_left < n)
  if (length(cuts) == 0) {
    return(list(statistic = NA, p.value = 1, index = NA))
  }
  observed <- cut_statistics(rows, cov_codes, n_left, cuts, teststat) |>
    as.vector()
  best <- which.max(observed)
  resampled_max <- resampled_max_statistics(
    rows,
    cov_codes,
    n_left,
    cuts,
    teststat,
    nresample
  )
  # tolerance as in libcoin
  exceed <- resampled_max >= observed[best] - sqrt(.Machine$double.eps)
  list(
    statistic = observed[best],
    # Monte Carlo p-value b/B, as coin/libcoin return it
    p.value = mean(exceed),
    index = cuts[best],
    par.contrib = contributions_at(scus, n_left[cuts[best]]),
    btn.matrix = NA
  )
}

# centred, decorrelated score rows, standardized so that the statistic at a
# cut is a plain sum of squares ("quadratic", via the Moore-Penrose root of
# crossprod, as libcoin) or a plain maximum ("maximum", unit diagonal)
standardized_score_rows <- function(scus, teststat) {
  centred <- permuted_scores(scus) |>
    unname() |>
    scale(center = TRUE, scale = FALSE)
  cross <- crossprod(centred)
  if (teststat == "maximum") {
    sds <- sqrt(diag(cross))
    sds[sds == 0] <- 1
    return(sweep(centred, 2, sds, "/"))
  }
  eig <- eigen(cross, symmetric = TRUE)
  keep <- eig$values > max(eig$values) * sqrt(.Machine$double.eps)
  inverse_root <- eig$vectors[, keep, drop = FALSE] %*%
    diag(1 / sqrt(eig$values[keep]), nrow = sum(keep))
  centred %*% inverse_root
}

# statistic at each admissible cut for score rows in the order given by
# rows_order (several resamples stacked: one block of n rows each); returns
# a length(cuts) x n_blocks matrix
cut_statistics <- function(
  rows,
  cov_codes,
  n_left,
  cuts,
  teststat,
  rows_order = seq_len(NROW(rows))
) {
  n <- NROW(rows)
  n_codes <- length(n_left)
  n_blocks <- length(rows_order) / n
  block_offset <- rep(seq_len(n_blocks) - 1, each = n) * n_codes
  # left sums: per-code sums (rows themselves without ties), accumulated
  # within each block
  code_sums <- rows[rows_order, , drop = FALSE]
  if (n_codes < n) {
    code_sums <- code_sums |>
      rowsum(group = block_offset + cov_codes, reorder = TRUE) |>
      unname()
  }
  running <- apply(code_sums, 2, cumsum)
  at_cut <- rep(seq_len(n_blocks) - 1, each = length(cuts)) * n_codes + cuts
  block_start <- rep(seq_len(n_blocks) - 1, each = length(cuts)) * n_codes
  left_sums <- running[at_cut, , drop = FALSE] -
    rbind(0, running)[block_start + 1, , drop = FALSE]
  n_l <- n_left[cuts]
  inverse_variance <- n * (n - 1) / (n_l * (n - n_l))
  statistic <- if (teststat == "quadratic") {
    rowSums(left_sums^2) * inverse_variance
  } else {
    (abs(left_sums) |> as.data.frame() |> do.call(what = pmax)) *
      sqrt(inverse_variance)
  }
  matrix(statistic, nrow = length(cuts))
}

# maximum over cuts of the statistic in each of nresample permutations,
# processed in blocks of about 10^6 score-row entries
resampled_max_statistics <- function(
  rows,
  cov_codes,
  n_left,
  cuts,
  teststat,
  nresample
) {
  n <- NROW(rows)
  block_size <- max(1L, floor(1e6 / (n * NCOL(rows))))
  seq_len(nresample) |>
    split(ceiling(seq_len(nresample) / block_size)) |>
    lapply(\(block) {
      rows_order <- lapply(block, \(b) sample.int(n)) |> unlist()
      cut_statistics(rows, cov_codes, n_left, cuts, teststat, rows_order) |>
        apply(2, max)
    }) |>
    unlist(use.names = FALSE)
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
  # Monte Carlo p-value as coin returns it (b/B)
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
  if (!requireNamespace("coin", quietly = TRUE)) {
    ui_stop(
      "score.test = \"permutation\" requires the package coin. ",
      "Please install it."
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
