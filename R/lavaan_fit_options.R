#' lavaan options that skip post-estimation work semtree never reads
#'
#' lavaan computes the test statistic and the baseline model *after*
#' estimates, convergence, log-likelihood, implied moments and standard errors;
#' neither step writes back into them (lavaan 0.6-19, 0.7.x).
#' Never skipped: se (its vcov check and the "could not compute standard
#' errors" warning are the signal of non-identification), loglik, implied
#' (logLik/lavScores/implied break), h1 (feeds start values; no gain), and the
#' admissibility and convergence checks check.post, check.vcov,
#' check.gradient and check.start. Every fit therefore still reports
#' converged, post.check and a vcov/se failure as such; the latter only as
#' a NULL fit@vcov$vcov, because lavaan stores no warnings in the fit and
#' semtree's call sites suppress them.
#' @param skip TRUE for candidate-split and other internal fits; for node
#'   models pass semtree_control()$lavaan.fast. Anything but TRUE skips
#'   nothing.
#' @return named list of lavaan options known to the installed lavaan
#' @noRd
lavaan_fit_options <- function(skip = TRUE) {
  if (!isTRUE(skip)) {
    return(list())
  }
  skipped <- list(test = "none", baseline = FALSE)
  skipped[names(skipped) %in% names(lavaan::lavOptions())]
}
