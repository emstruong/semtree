#' SEM Tree Control Object
#' 
#' A \code{semtree_control} object contains parameters that determine the tree
#' growing process. These parameters include choices of different split
#' candidate selection procedures and hyperparameters of those. Calling the
#' constructor without parameters creates a default control object. A number of
#' tree growing methods are included in with this package: 1. 'naive' splitting
#' takes the best split value of all possible splits on each covariate. 2.
#' 'fair' selection is so called because it tests all splits on half of the
#' data, then tests the best split value for each covariate on the other half
#' of the data. The equal footing of each covariate in this two phase test
#' removes bias from testing variables with many possible splits compared to
#' those with few. 3. "fair3" does the phases described above, with an
#' additional step of retesting all of the split values on the best covariate
#' found in the second phase. Variations in the sample from subsetting are
#' removed and bias in split selection further reduced. 4. 'score'
#' implements modern score-based statistics.
#' 
#' 
#' @aliases semtree.control print.semtree.control semtree_control
#' @param method Default: 'naive'. One of
#' \code{c("score","fair","naive")} for a score-based testing
#' scheme, an unbiased multi-step selection algorithm, or a naive
#' take-the-best strategy.
#' @param min.N Integer. Default: `NULL` heuristically selects this number based on the number of parameters in the model. Minimum sample size per
#' node used to determine whether splitting can continue. It is recommended to set `min.N` explicitly.
#' @param max.depth Integer. Default: NA. Maximum levels per a branch. Parameter for
#' limiting tree growth.
#' @param alpha Numeric. Default: 0.05. Significance level for splitting at a given
#' node.
#' @param alpha.invariance Numeric. alpha.invariance Default: NA. Significance level for invariance
#' tests. If NA, the value of alpha is used.
#' @param exclude.heywood Default: TRUE. Reports whether there is an
#' identification problem in the covariance structure of an SEM tested.
#' @param progress.bar Boolean. Default: TRUE. Option to enable or disable the progress
#' bar for tree growth.
#' @param verbose Boolean. Default: FALSE. Option to turn on or off \emph{all} model
#' messages during tree growth.
#' @param bonferroni Boolean. Default: FALSE. Correct for multiple tests with Bonferroni
#' type correction. p-values are adjusted for the number of variables tested.
#' @param seed Default: `NA`. Set a random-number seed to make randomized parts
#' of tree analysis reproducible (for example, in fair splitting or subsampling
#' procedures).
#' @param custom.stopping.rule Default: NA. Otherwise, this can be a boolean
#' function with a custom stopping rule for tree growing.
#' @param exclude.code Default: NA. NPSOL error code for exclusion from model
#' fit evaluations when finding best split. Default: Models with errors during
#' fitting are retained.
#' @param mtry Default: NA. Number of sample columns to use in SEMforest
#' analysis.
#' @param report.level Integer. Default: 0. Values up to 99 increase console reporting
#' detail during tree growth and can help diagnose fitting or split-selection
#' issues. This is rather appropriate for debugging than for end users.
#' @param use.all Boolean. Treatment of missing variables. By default, missing values
#' stay in a decision node. If TRUE, cases are distributed according to a
#' maximum likelihood principle to the child nodes.
#' @param linear Boolean. If TRUE (default), the structural equation model is assumed to
#' not contain any nonlinear parameter constraints and scores are computed
#' analytically, resulting in a shorter runtime. Only relevant for models fitted
#' with OpenMx.
#' @param min.bucket Integer. Minimum bucket size. This is the minimum size any node
#' must have, such that a given split is considered valid. Minimum bucket size
#' is a lower bound to the sample size in the terminal nodes of a tree.
#' @param missing Missing value treatment. Default is ignore
#' @param use.maxlr Boolean. Use MaxLR statistic for split point selection (as proposed by Arnold et al., 2021). This corrects the bias in the LR statistics incurred by testing multiple split points within one variable.
#' @param strucchange.from Strucchange argument. See their package
#' documentation.
#' @param strucchange.to Strucchange argument. See their package documentation.
#' @param strucchange.nrep Strucchange argument. See their package
#' documentation.
#' @param refit If TRUE (default) the initial model is fitted on the data
#' provided to \code{\link{semtree}}.
#' @param ctsem_sd If FALSE (default) no standard errors of CT model parameters
#' are computed. Requesting standard errors increases runtime. 
#' @param loglik  Character.Character. Algorithm to compute log likelihood. `"default"`
#' depends on the chosen SEM package: `"mvn"` for lavaan and `"model"` for
#' all other packages. `"model"` refers to model-based computation and is more
#' general. `"mvn"` computes likelihood from the multivariate normal density
#' using model-implied means and covariance matrices.
#' multivariate normal density and the model-implied mean and covariance matrix.
#' @param check.convergence Boolean. Should convergence be checked when growing a tree. Default: TRUE
#' @param chunk.random.samples Integer. Experimental feature. Not for productive use. Controlling split-point subsampling for
#' `method = "naive"`. `0` (default) evaluates all eligible split points.
#' Values `> 0` evaluate random chunks of split points, which can speed up tree
#' growth on very large datasets at the cost of a less exhaustive search.
#' @param num_surrogates Integer. Experimental feature. Not for productive use. Number of surrogates for surrogate splitting
#' @param score.test Character. Distribution of the score tests used by
#' `method = "score"` (ignored for other methods). `"asymptotic"` (default)
#' uses the asymptotic strucchange tests (maxLM for metric, maxLMo for
#' ordered and LM for unordered covariates). `"permutation"` uses Monte Carlo
#' conditional inference (permutation) tests (Hothorn, Hornik &
#' Zeileis, 2006): libcoin for metric and ordered covariates (maximum over
#' the admissible ordered cut points, `libcoin::doTest(ordered = TRUE)`, as
#' in `partykit::ctree()`) and `coin::independence_test()` for unordered
#' covariates. The node model is fitted once and its case-wise scores are
#' computed and decorrelated once; the resamples permute the assignment of
#' covariate values to the decorrelated score rows, so there is no
#' refitting. Requires the suggested packages coin and libcoin. The p-values
#' are the Monte Carlo p-values b/B (b of B resampled statistics at least as
#' large as the observed one) as coin/libcoin return them, except that a
#' p-value of 0 is replaced by 1/(B + 1), so permutation p-values are never
#' 0 and the likelihood-ratio tie-break of the asymptotic tests (for p = 0)
#' never applies (no refits). This override is temporary until coin/libcoin
#' return (b + 1)/(B + 1) themselves; it makes the p-value grid uneven at
#' the extreme (1/(B + 1) for b = 0, then 1/B for b = 1), which only
#' matters when two very strong covariates are both near the minimum. The
#' smallest p-value is 1/(B + 1), which matters with `bonferroni = TRUE`.
#' Because p > 0 is b/B, P(p <= alpha) under the null hypothesis is
#' (floor(alpha B) + 1)/(B + 1), which is slightly larger than alpha when
#' alpha B is a whole number (e.g. 0.059 for B = 100 and alpha = 0.05);
#' choose B such that alpha (B + 1) is a whole number (e.g. 99, 999 or
#' 9999). libcoin (metric and ordered covariates) counts only resampled
#' statistics strictly larger than the observed one, whereas coin
#' (unordered covariates) also counts equal ones. With continuous
#' indicators this makes no practical difference, but with discrete
#' indicators (e.g. binary or Likert items) the case-wise scores take few
#' distinct values, ties with the observed statistic are frequent, and the
#' libcoin p-values are too small (liberal).
#' Covariates with equal permutation p-values (e.g. several at 1/(B + 1))
#' are ranked by their permutation test statistic, the larger one wins.
#' These statistics are on different scales for different covariate types,
#' even with a single `permutation.teststat`: metric and ordered covariates
#' give the maximum over their cut points, binary factors a statistic with
#' q degrees of freedom and factors with K levels one with q (K - 1)
#' degrees of freedom (q: number of (focus) parameters). Ties are therefore
#' won more often by covariates with many cut points or many levels (e.g. a
#' fine-grained recoding of a coarser covariate), which reintroduces some of
#' the variable-selection bias that comparing p-values avoids. This is the
#' rule partykit::ctree uses (it breaks ties in its p-value criterion by the
#' raw test statistic). Further pitfalls: with a per-covariate
#' `permutation.teststat`, a "quadratic" statistic is compared with a
#' "maximum" one, which are on different scales altogether; ties at the
#' 1/(B + 1) floor only say that both covariates beat every resample, so
#' which one wins says little about which effect is stronger, and the result
#' can depend on `permutation.nresample` (a larger B makes such ties rarer).
#' Inspect `node$result$score.ties` before interpreting the chosen covariate
#' at a tied node. Ties are
#' stored in the node as `node$result$score.ties`, a data frame with
#' columns `covariate`, `p.value`, `statistic` and `selected` (absent
#' without ties). If the tied p-value is at most `alpha`, the tie is also
#' reported once per node as a message (printed with the other semtree
#' messages, not an R warning).
#' `par.contrib` holds the asymptotic per-parameter contributions at the
#' cut point selected by the permutation test; they do not sum to the
#' permutation statistic. For metric covariates, `strucchange.from`,
#' `strucchange.to` and `min.bucket` give the same range of left-group sizes
#' as in the asymptotic test, but only cut points that can actually be made
#' (between distinct covariate values) are evaluated; for ordered covariates
#' only `min.bucket` applies, and (unlike the asymptotic test) a single
#' admissible cut point is tested. For reproducible trees and forests call
#' `set.seed()` before `semtree()` or `semforest()`.
#' @param permutation.teststat Character. Test statistic of the permutation
#' score tests (used only with `score.test = "permutation"`). `"quadratic"`
#' (default) is the conditional quadratic form, which equals the OPG-metric
#' LM/maxLM/maxLMo statistic times (n-1)/n; `"maximum"` is the maximum
#' absolute standardized linear statistic (like the double-maximum
#' statistic). Either a single value for all covariates, or a named
#' character vector such as `c(age = "maximum", site = "quadratic")`. One
#' optional unnamed element sets the statistic for unlisted covariates, e.g.
#' `c("maximum", site = "quadratic")`; without it, unlisted covariates use
#' `"quadratic"`. The `"scalar"` statistic of coin is not offered because
#' it needs a one-dimensional linear statistic (it is not an analogue of
#' maxLM or LM, and signs cancel across parameters). For metric and ordered
#' covariates the cut point is selected by the same statistic; for unordered
#' covariates with more than two levels the partition is always selected by
#' the asymptotic (quadratic) LM search of the asymptotic test, and only the
#' omnibus statistic and its p-value come from coin.
#' @param permutation.nresample Integer. Number of Monte Carlo resamples B of
#' the permutation score tests (default: 9999). The cost is roughly 2 seconds
#' per metric covariate per node for n = 400 and B = 9999. libcoin's memory
#' grows with the square of the number K of distinct covariate values (cut
#' points) times the number q of (focus) parameters, about (K q)^2 / 2
#' doubles for the covariance, plus K q B doubles for the resampled
#' statistics, so metric covariates with thousands of distinct values in a
#' node can need several gigabytes.
#' @return A control object containing a list of the above parameters.
#' @author Andreas M. Brandmaier, John J. Prindle, Manuel Arnold
#' @seealso \code{\link{semtree}}
#' @references Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger,
#' U. (2013). Structural equation model trees. \emph{Psychological Methods},
#' 18(1), 71--86.
#' @references 
#' Arnold, M., Voelkle, M. C., & Brandmaier, A. M. (2021). Score-guided structural equation model trees. \emph{Frontiers in Psychology}, 11, Article 564403. https://doi.org/10.3389/fpsyg.2020.564403
#' @references
#' Hothorn, T., Hornik, K., & Zeileis, A. (2006). Unbiased recursive partitioning: A conditional inference framework. \emph{Journal of Computational and Graphical Statistics}, 15(3), 651--674. https://doi.org/10.1198/106186006X133933

#' @examples
#' 
#' 
#' 	# create a control object with an alpha level of 1%
#' 	my_control <- semtree_control(alpha=0.01)
#' 
#' 	# set the minimum number of cases per node to ten
#' 	my_control$min.N <- 10
#' 	
#' 	# print contents of the control object
#' 	print(my_control)
#' 
#' 
#' @export
semtree_control <-
  function(method = c("naive","score","fair","fair3"),
           min.N = NULL,
           max.depth = NA,
           alpha = .05,
           alpha.invariance = NA,
           exclude.heywood = TRUE,
           progress.bar = TRUE,
           verbose = FALSE,
           bonferroni = FALSE,
           use.all = FALSE,
           seed = NA,
           custom.stopping.rule = NA,
           mtry = NA,
           report.level = 0,
           exclude.code = NA,
           linear = TRUE,
           min.bucket = NULL,
           missing = 'ignore',
           use.maxlr = FALSE,
           strucchange.from = 0.15,
           strucchange.to = NULL,
           strucchange.nrep = 50000,
           refit = TRUE,
           ctsem_sd = FALSE,
           loglik = c("default", "model", "mvn"),
           check.convergence = TRUE,
           chunk.random.samples = 0,
           num_surrogates = 0,
           score.test = c("asymptotic", "permutation"),
           permutation.teststat = "quadratic",
           permutation.nresample = 9999)
  {
    options <- list()
    # verbose output during generation of SEMTree
    options$verbose <- verbose
    # For OpenMx models: Is the model linear?
    ### Global Invariant parameters are currently not working with the speed up
    options$linear <- linear
    # exclude heywood cases from further evaluation
    options$exclude.heywood <- exclude.heywood
    # minimum number of cases for SEM evaluation
    options$min.N <- min.N
    # minimum number of cases in leaf
    options$min.bucket <- min.bucket
    # method
    options$method <- match.arg(method)
    # maximal depth of the tree , set to NA for unrestricted trees
    options$max.depth <- max.depth
    # test invariance of strong restrictions
    #options$test.invariance <- test.invariance
    # alpha level
    options$alpha <- alpha
    # invariance alpha
    options$alpha.invariance <- alpha.invariance
    # progress bar
    options$progress.bar <- progress.bar
    # validation function for models
    options$validator.function <- NULL
    # bonferroni
    options$bonferroni <- bonferroni
    #Use all cases with NA on split vars
    options$use.all <- use.all
    # model fit exclusion (6 = Status RED)
    options$exclude.code <- exclude.code
    
    # Seed value
    options$seed <- seed
    # mtry (for forests only)
    options$mtry <- mtry
    # custom stopping rule
    options$custom.stopping.rule <- custom.stopping.rule
    # report level (similar to verbose but prettier)
    options$report.level <- report.level
    # missing data treatment
    options$missing <- missing
    # max LM stat
    options$use.maxlr <- use.maxlr
    # from (for strucchange)
    options$strucchange.from <- strucchange.from
    # to (for strucchange)
    if (is.null(strucchange.to)) {
      strucchange.to <- 1 - strucchange.from
    }
    options$strucchange.to <- strucchange.to
    # nrep (for strucchange)
    options$strucchange.nrep <- strucchange.nrep
    # refit the initial model
    options$refit <- refit
    # should standard errors of CT models be computed? Increases runtime.
    options$ctsem_sd <- ctsem_sd
    # algorithm to compute log likelihood
    options$loglik <- match.arg(loglik)
    # check convergence during tree growth
    options$check.convergence = check.convergence
    # should split points in naive splitting be selected from random subsets?
    options$chunk.random.samples =  chunk.random.samples
    # number of surrogates
    options$num_surrogates = num_surrogates
    # distribution of the score tests (method = "score" only)
    options$score.test <- match.arg(score.test)
    # permutation score tests: statistic per covariate and number of resamples
    options$permutation.teststat <- checked_permutation_teststat(permutation.teststat)
    options$permutation.nresample <- checked_permutation_nresample(permutation.nresample)
    
    class(options) <- "semtree.control"
    
    return(options)
  }

# permutation.teststat: valid values, at most one unnamed element, no
# duplicated names
checked_permutation_teststat <- function(teststat) {
  invalid <- setdiff(teststat, c("quadratic", "maximum"))
  if (!is.character(teststat) || length(teststat) == 0 || length(invalid) > 0) {
    ui_stop("permutation.teststat must be \"quadratic\" or \"maximum\", not: ",
            paste(invalid, collapse = ", "))
  }
  nm <- names(teststat)
  if (is.null(nm)) nm <- rep("", length(teststat))
  if (sum(nm == "") > 1) {
    ui_stop("permutation.teststat may contain at most one unnamed element ",
            "(the statistic for unlisted covariates).")
  }
  listed <- nm[nm != ""]
  if (anyDuplicated(listed) > 0) {
    ui_stop("permutation.teststat contains duplicated covariate names: ",
            paste(unique(listed[duplicated(listed)]), collapse = ", "))
  }
  teststat
}

# permutation.nresample: one positive whole number, stored as integer
checked_permutation_nresample <- function(nresample) {
  is_count <- is.numeric(nresample) && length(nresample) == 1 &&
    is.finite(nresample) && nresample >= 1 && nresample == round(nresample)
  if (!is_count) {
    ui_stop("permutation.nresample must be a single positive whole number.")
  }
  as.integer(nresample)
}

#' deprecated since version 0.10.0
#' @param \dots Arguments passed to the control object. Please see \link{\code{semtree_control}}
#' @noRd
#' @export
semtree.control <- function(...) {
  warning("Calling semtree.control() is deprecated! Please use semtree_control() instead.")
  semtree_control(...)
}