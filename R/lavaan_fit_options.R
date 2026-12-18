#' lavaan options that skip post-estimation work semtree never reads
#'
#' lavaan computes standard errors, test statistics and the baseline model
#' *after* estimates, convergence, log-likelihood and implied moments; none of
#' these steps writes back into them (lavaan 0.6-19, 0.7.x).
#' Never skipped: loglik, implied (logLik/lavScores/implied break),
#' h1 (feeds start values; no gain), and the admissibility and convergence
#' checks check.post, check.vcov, check.gradient and check.start, so that a
#' failed or inadmissible fit is always visible as such (converged,
#' post.check and lavaan's warnings).
#' Caveat for "discarded": with se = "none" lavaan computes no vcov, so the
#' vcov check and the "could not compute standard errors" warning (a sign of
#' non-identification) do not run; such a fit cannot be told apart from an
#' identified one. Only converged, post.check, gradient and start checks
#' remain. "refit" and "node" keep se, so that warning still reaches the user.
#' @param purpose "discarded": fit only read via logLik()/convergence/@Fit@est,
#'   and warnings are suppressed by the caller. "refit": warnings reach the
#'   user; skips test and baseline only. "node": fit stored as node$model.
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
    discarded = skipped_results(se = TRUE),
    refit = skipped_results(se = FALSE),
    node = if (isTRUE(fast)) skipped_results(se = FALSE) else list()
  )
  skipped[names(skipped) %in% names(lavaan::lavOptions())]
}

skipped_results <- function(se) {
  c(if (se) list(se = "none"), list(test = "none", baseline = FALSE))
}
