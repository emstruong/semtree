vcov_semtree <- function(x, ...) {
  UseMethod("vcov_semtree")
}

vcov_semtree.default <- function(x, ...) {
  vcov(x, ...)
}

vcov_semtree.lavaan <- function(x, ...) {
  # matrix K maps the free parameters onto the unconstrained ones under
  # equality constraints (labels shared by several parameters)
  K <- NULL
  if (x@Model@eq.constraints) {
    # lavaan's internal function: lav_con_r2k() since lavaan 0.7,
    # lav_constraints_R2K() before
    r2k <- if (exists("lav_con_r2k", envir = asNamespace("lavaan"))) {
      "lav_con_r2k"
    } else {
      "lav_constraints_R2K"
    }
    K <- utils::getFromNamespace(r2k, "lavaan")(x@Model)
  } else if (
    methods::.hasSlot(x@Model, "ceq.simple.only") &&
      isTRUE(x@Model@ceq.simple.only)
  ) {
    # with ceq.simple = TRUE, lavaan stores K in the model
    K <- x@Model@ceq.simple.K
  }
  if (!is.null(K)) {
    res <- solve(t(K) %*% lavaan::lavInspect(x, what = "information.expected") %*% K *
      nobs(x))
  } else {
    res <- x@vcov$vcov
  }
  res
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
