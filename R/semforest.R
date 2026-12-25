#' Create a SEM Forest
#' 
#' Grows a SEM Forest from a template model and a dataset. This may take some
#' time.
#' 
#' 
#' @aliases semforest print.semforest plot.semforest
#' @param model A template SEM. Same as in \code{semtree}.
#' @param data A dataframe to create a forest from. Same as in \code{semtree}.
#' @param control A semforest control object to set forest parameters.
#' @param predictors An optional list of covariates. See semtree code example.
#' @param constraints An optional list of covariates. See semtree code example.
#' @param \dots Optional parameters. \code{seeds} can be \code{NULL}
#'   (default; every tree uses its own parallel-safe random number stream
#'   derived from the caller's \code{set.seed()}), \code{TRUE} (draw one seed
#'   per tree with \code{runif()} and store it in the result), or a numeric
#'   vector with one seed per tree (\code{length(seeds) == num.trees}).
#' @return A semforest object.
#' @section Parallel computation and reproducibility:
#' Trees are grown with \code{future.apply::future_mapply()}, so the
#' parallel backend is chosen with \code{future::plan()}, for example
#' \code{plan(sequential)}, \code{plan(multisession, workers = 4)},
#' \code{plan(multicore, workers = 4)} (not on Windows or in RStudio), or
#' \code{plan(future.mirai::mirai_multisession, workers = 4)}.
#'
#' Each tree gets an independent L'Ecuyer-CMRG random number stream that
#' depends only on the tree's index and the caller's random number state
#' (\code{future.seed = TRUE}). Bootstrap or subsample rows are drawn in the
#' main session before dispatch. Hence, for a fixed \code{set.seed()}, trees,
#' splits and variable importance are the same whatever the plan, the
#' number of workers or the chunking. They are bit-identical only if the main
#' session and the workers use the same thread settings (see below);
#' otherwise they agree up to floating-point rounding. We recommend calling
#' \code{set.seed()} before \code{semforest()} and leaving
#' \code{seeds = NULL}. Growing a forest moves the caller's random number
#' state forward.
#'
#' Explicit \code{seeds} override the per-tree stream: each worker calls
#' \code{set.seed(seeds[i])} while the L'Ecuyer-CMRG generator is active.
#' Tree \code{i} is therefore not identical to a single \code{semtree()}
#' grown with the same seed under the default Mersenne-Twister generator,
#' and streams created by \code{set.seed()} are not guaranteed to be
#' independent. With mirai backends, \code{mirai::daemons(seed = )} has no
#' effect on the results because every tree's stream is set by future.
#'
#' Load balancing is controlled by \code{future.scheduling} in
#' \code{\link{semforest_control}}: the average number of futures (chunks)
#' per worker. The default \code{1} is future.apply's static chunking with
#' the lowest overhead. With \code{plan(multisession)} or
#' \code{plan(multicore)}, larger values (e.g., \code{4} or \code{8}) can
#' help when a few trees take much longer than the rest; with
#' \code{future.mirai} backends, each extra future currently costs about
#' 0.2 seconds, so keep \code{future.scheduling = 1} there. This setting
#' affects speed only.
#'
#' Threads: OpenMx reads \code{OMP_NUM_THREADS} in every worker, and
#' multithreaded BLAS libraries (e.g., OpenBLAS) are not limited in
#' multisession workers, so \code{W} workers can start many more threads
#' than cores. To avoid oversubscription, limit threads in workers, e.g.,
#' \code{plan(multisession, workers = 4, rscript_envs =
#' c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1"))}. For sequential and
#' parallel runs to match bit for bit, set these variables before R starts
#' (e.g., in \file{.Renviron}) rather than with \code{Sys.setenv()} during
#' the session, which reaches new workers but not the running main session.
#'
#' Warning: with OpenMx models, \code{plan(multicore)} hangs when OpenMx
#' uses more than one thread (\code{OMP_NUM_THREADS} or
#' \code{mxOption(key = "Number of Threads")} above 1), because forked
#' workers block in the OpenMP runtime. Use \code{plan(multisession)} or a
#' mirai backend, or keep OpenMx at one thread with \code{plan(multicore)}.
#' @author Andreas M. Brandmaier, John J. Prindle
#' @seealso \code{\link{semtree}}
#' @references Brandmaier, A.M., Prindle, J. J., McArdle, J. J., &
#' Lindenberger, U. (2016). Theory-guided exploration with structural equation
#' model forests. \emph{Psychological Methods}, 21(4), 566--582.
#' 
#' Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U. (2013).
#' Structural equation model trees. \emph{Psychological Methods}, 18(1),
#' 71--86.
#' @keywords tree models multivariate
#' @export
semforest <- function(model,
                      data,
                      control = NULL,
                      predictors = NULL,
                      constraints = NULL ,
                      ...)
{
  arguments <- list(...)
  
  # this is just for internal debugging use
  debugtree <- NULL
  
  
  covariates <- predictors
  
  # backwards-compatibility
  if ((!is.null(arguments)) &
      ("covariates" %in% names(arguments))) {
    if (is.null(predictors)) {
      #report(paste("Setting arguments to ",paste(arguments$covariates)),1)
      covariates <- arguments$covariates
    } else {
      stop("Cannot have predictors and covariates in SEM Tree model.")
    }
  }
  
  if ("semforest.control" %in% names(arguments)) {
    control <- arguments$semforest.control
    warning("Warning! Deprecated use of semforest.control!")
  }
  
  
  
  if ("seeds" %in% names(arguments)) {
    seeds <- arguments$seeds
  } else {
    seeds <- NULL
  }
  
  if ("with.error.handler" %in% names(arguments)) {
    with.error.handler <- arguments$with.error.handler
  } else {
    with.error.handler <- TRUE
  }
  
  result <- list()
  class(result) <- "semforest"
  
  result$param.names <- getOCParameterNames(model, data)
  if (is.null(covariates)) {
    covariates <- result$param.names$covariates
    covariate.ids <-
      sapply(covariates, function(cv) {
        which(cv == names(data))
      })
  } else {
    covariate.ids <-
      sapply(covariates, function(cv) {
        which(cv == names(data))
      })
  }
  
  # if there is no forest control object, create default, otherwise check
  # whether it is valid
  if (is.null(control)) {
    control <- semforest_control()
    ui_message("Default SEM forest settings established since no semforest.controls provided.")
  } else {
    if (checkControl(control) != TRUE) {
      stop("Unknown options in semforest.control object!")
    }
  }
  semforest.control <- control
  
  
  if (!is.na(semforest.control$semtree.control$seed)) {
    stop(
      paste(
        "Error! semtree.control object inside semforest.control has a seed.\n",
        "Instead, use the `seeds` argument of semforest() function to specify seeds for reproducible analysis!"
      )
    )
  }
  
  #
  # check whether the semtree object is valid
  if (!checkControl(semforest.control$semtree.control)) {
    ui_stop("Unknown options in semforest.control$semtree.control object!")
    
  }
  
  # set mtry heuristically if not set manually
  if (is.null(semforest.control$mtry)) {
    num_covariates <- length(covariate.ids)
    mtry <- ceiling(sqrt(num_covariates))
    ui_message("Setting mtry = ",mtry," based on ",num_covariates," predictors.\n")
  }
  
  # pass mtry from forest to tree control
  if (!is.na(semforest.control$semtree.control$mtry)) {
    ui_stop(
      "mtry manually set in semforest.control$semtree.control object! Please set mtry in semforest.control object only!"
    )
  }
  semforest.control$semtree.control$mtry <- semforest.control$mtry
  
  # check whether all model variables are present in the
  # data file
  #  TODO
  
  # for score tests, model needs to run once
  if (inherits(model, "MxModel") || inherits(model, "MxRAMModel")) {
    if (!summary(model)$wasRun) {
      if (semforest.control$semtree.control$verbose) {
        ui_message("Model was not run. Estimating parameters now before running the forest.")
      }
      model <- suppressMessages(OpenMx::mxTryHard(model,silent = TRUE, paste=FALSE))
    }
    warn_multicore_threads(model)
  }
  
  # create list of resampled data
  forest.data <- list()
  
  # resample data to grow forest with
  forest.data <-
    replicate(
      semforest.control$num.trees,
      forest.sample(
        data,
        mtry = semforest.control$premtry,
        covariates,
        return.oob = T,
        type = semforest.control$sampling
      ),
      simplify = F
    )
  
  
  
  
  
  # seeds
  if (is.null(seeds)) {
    seeds <- rep(NA, semforest.control$num.trees)
  } else if (isTRUE(seeds)) {
    seeds <-
      runif(n = semforest.control$num.trees, max = .Machine$integer.max)
  }  else {
    if (!is.numeric(seeds) && !all(is.na(seeds))) {
      ui_stop(
        "seeds must be NULL, TRUE, or a numeric vector with one seed per tree."
      )
    }
    if (length(seeds) != semforest.control$num.trees) {
      ui_stop("Number of seeds given does not match number of trees!")
    }
  }
  
  if (!is.null(debugtree)) {
    skip <- rep(TRUE, semforest.control$num.trees)
    skip[debugtree] <- FALSE
  } else {
    skip <- rep(FALSE, semforest.control$num.trees)
  }
  
  # store start time for computing time elapsed later
  start.time <- proc.time()
  
  # run the actual tree growing algorithm with a futurized version of apply
  # allows for parallel computation with different future::plan() strategies
  trees <- future.apply::future_mapply(
    FUN = semtreeApplyWrapper,
    forest.data,
    seeds,
    skip,
    MoreArgs = list(
      model = model,
      semtree.control = semforest.control$semtree.control,
      with.error.handler,
      predictors = covariates,
      constraints = constraints,
      logfile=semforest.control$write.logfile
    ),
    SIMPLIFY = FALSE,
    future.seed = TRUE,
    future.scheduling = forest_scheduling(semforest.control)
  )
  
  # give trees names
  for (i in 1:length(trees)) {
    if (!is.null(trees[[i]])) {
      trees[[i]]$name <- paste0("Tree #", i)
    }
  }
  
  # compute time elapsed
  elapsed <- proc.time() - start.time
  
  # postprocess to correct any erroneous trees
  trees <- lapply(X = trees, FUN = postprocess)
  
  # remove NULL trees
  if (semforest.control$remove_dead_trees) {
    null_trees <- sapply(FUN=is.null, trees)
    if (sum(null_trees)>0) ui_warn("Removing ", sum(null_trees)," trees with errors.")
    trees[null_trees]<-NULL
    forest.data[null_trees]<-NULL
  }
  
  # store all results in result object
  result$covariates <- covariates
  result$data <- data
  result$model <- model
  result$forest.data <- forest.data
  result$forest <- trees
  result$control <- semforest.control
  result$constraints <- constraints
  result$elapsed <- elapsed
  result$seeds <- seeds
  
  # tell the user that everything is fine
  ui_ok("Forest completed [took ", human_readable_time(elapsed[3]), "]")
  
  
  return(result)
}

# Forked workers hang in libgomp once OpenMx has used several OpenMP
# threads in the parent process.
warn_multicore_threads <- function(model) {
  threads <- OpenMx::mxOption(model, "Number of Threads")
  multicore <- requireNamespace("future", quietly = TRUE) &&
    inherits(future::plan(), "multicore") &&
    future::nbrOfWorkers() > 1
  if (multicore && isTRUE(threads > 1)) {
    ui_warn(
      "plan(multicore) with OpenMx using ",
      threads,
      " threads may hang. ",
      "Use plan(multisession) or set ",
      "mxOption(key = \"Number of Threads\", value = 1)."
    )
  }
}

# Chunks per worker for future.apply; old control objects lack the field
# and keep the previous static chunking.
forest_scheduling <- function(control) {
  if (is.null(control$future.scheduling)) 1 else control$future.scheduling
}
