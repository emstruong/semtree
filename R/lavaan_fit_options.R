#' lavaan options that skip post-estimation work semtree never reads
#'
#' The test statistic and baseline model are computed after estimates,
#' log-likelihood and standard errors and do not change them. Convergence and
#' admissibility checks and standard errors are never skipped.
#' @param skip `TRUE` to skip; anything else returns no options.
#' @return Named list of options known to the installed lavaan.
#' @noRd
lavaan_fit_options <- function(skip = TRUE) {
  if (!isTRUE(skip)) {
    return(list())
  }
  skipped <- list(test = "none", baseline = FALSE)
  skipped[names(skipped) %in% names(lavaan::lavOptions())]
}
