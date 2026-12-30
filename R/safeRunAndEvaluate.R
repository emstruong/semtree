#'
#' Fit a model and return the negative two log-likelihood
#'
#' @noRd
safeRunAndEvaluate <- function(
  model,
  return.model = FALSE,
  lavaan.options = lavaan_fit_options()
)
{
	# this is to trick the strict CRAN check which hates
  # OpenMx style, actually this can be removed in future
	objective <- NULL
	#
	
  if(inherits(model,"MxModel") || inherits(model,"MxRAMModel")){
    modelrun <- try(
      {
      mxRun(model,silent=TRUE, suppressWarnings=TRUE)
      },silent=TRUE # suppress error messages in the try block
      )
    if (is(modelrun,"try-error")) {
      return(NA)
    }  else {
      if (return.model) {
        result <- c()
        result$model <- modelrun
        result$LL <- getLikelihood(modelrun)
        return(result)
      } else {
        return(getLikelihood(modelrun))
      }
    }  
  }
  else if(inherits(model,"lavaan")){
    data <- data.frame(model@Data@X[[1]])
    colnames(data) <- model@Data@ov$name
    fitfun <- getExportedValue("lavaan", model@Options$model.type)
    modelrun <- try(
      suppressWarnings(do.call(
        "fitfun",
        c(
          list(
            quote(lavaan::parTable(model)),
            data = quote(data),
            missing = model@Options$missing
          ),
          lavaan.options
        )
      )),
      silent = TRUE
    )
    if (is(modelrun,"try-error")) {
      #if(control$verbose){message("try error found...")}
      return(NA)
    }  
    else if(modelrun@Fit@converged) {
      if (return.model) {
        result <- c()
        result$model <- modelrun
        result$LL <- -2*lavaan::logLik(modelrun)
        return(result)
      } else {
        return(-2*lavaan::logLik(modelrun))
      }
    }
    else { return(NA)}
  }
}
