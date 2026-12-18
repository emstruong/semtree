#' lavaan options that skip post-estimation work semtree never reads
#'
#' lavaan computes standard errors, test statistics, the baseline model and
#' post-checks *after* estimates, convergence, log-likelihood and implied
#' moments; none of these steps writes back into them (lavaan 0.6-19, 0.7.x).
#' Never skipped: loglik, implied (logLik/lavScores/implied break),
#' check.gradient (sets converged), check.start (rewrites start values),
#' h1 (feeds start values; no gain).
#' @param purpose "discarded": fit only read via logLik()/convergence/@Fit@est
#'   and warnings are suppressed by the caller. "refit": same, but warnings
#'   reach the user (keep post-checks). "node": fit stored as node$model.
#' @param fast semtree_control()$lavaan.fast; only used for "node".
#' @return named list of lavaan options known to the installed lavaan
#' @noRd
lavaan_fit_options <- function(
  purpose = c("discarded", "refit", "node"),
  fast = FALSE
) {
  purpose <- match.arg(purpose)
  skipped <- switch(
    purpose,
    discarded = c(skipped_results(se = TRUE), skipped_checks()),
    refit = skipped_results(se = TRUE),
    node = if (isTRUE(fast)) {
      c(skipped_results(se = FALSE), skipped_checks())
    } else {
      list()
    }
  )
  skipped[names(skipped) %in% names(lavaan::lavOptions())]
}

skipped_results <- function(se) {
  c(if (se) list(se = "none"), list(test = "none", baseline = FALSE))
}

skipped_checks <- function() list(check.post = FALSE, check.vcov = FALSE)
