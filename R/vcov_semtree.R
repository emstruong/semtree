vcov_semtree <- function(x, ...) {
  UseMethod("vcov_semtree")
}

vcov_semtree.default <- function(x, ...) {
  vcov(x, ...)
}

vcov_semtree.lavaan <- function(x, ...) {
  K <- lavaan_constraint_reduction(x)
  if (is.null(K)) {
    return(x@vcov$vcov)
  }
  info <- lavaan::lavInspect(x, what = "information.expected")
  n <- lavaan::lavInspect(x, what = "ntotal")
  solve(t(K) %*% info %*% K * n)
}

# Matrix K that maps the free parameters onto the unconstrained ones under
# equality constraints (labels shared by several parameters); NULL without
# constraints. lavaan stores K differently with ceq.simple = TRUE.
lavaan_constraint_reduction <- function(x) {
  if (x@Model@eq.constraints) {
    return(lavaan_r2k()(x@Model))
  }
  if (
    methods::.hasSlot(x@Model, "ceq.simple.only") &&
      isTRUE(x@Model@ceq.simple.only)
  ) {
    return(x@Model@ceq.simple.K)
  }
  NULL
}

# lavaan's internal constraint-reduction function: lav_con_r2k() since
# lavaan 0.7, lav_constraints_R2K() before
lavaan_r2k <- function() {
  name <- if (exists("lav_con_r2k", envir = asNamespace("lavaan"))) {
    "lav_con_r2k"
  } else {
    "lav_constraints_R2K"
  }
  utils::getFromNamespace(name, "lavaan")
}

vcov_semtree.ctsemFit <- function(x, ...) {
  ids <- which(colnames(x$mxobj$data$observed) %in%
    grep(
      pattern = "^intervalID_T*",
      x = colnames(x$mxobj$data$observed),
      value = TRUE
    ))

  dat <- x$mxobj$data$observed[, -ids]

  fit_untransformed <- ctsemOMX::ctFit(
    dat = dat,
    ctmodelobj = x$ctmodelobj,
    dataform = "wide",
    stationary = x$ctfitargs$stationary,
    fit = FALSE,
    omxStartValues = coef.ctsemFit(x),
    transformedParams = FALSE
  )

  fit_untransformed <- OpenMx::mxModel(
    model = fit_untransformed$mxobj,
    OpenMx::mxComputeSequence(steps = list(
      OpenMx::mxComputeNumericDeriv(
        checkGradient = FALSE,
        hessian = TRUE,
        analytic = FALSE
      )
    ))
  )

  fit_untransformed <- OpenMx::mxRun(model = fit_untransformed, silent = TRUE)

  2 * solve(fit_untransformed$output$calculatedHessian)
}
