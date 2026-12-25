# Reprex: mxScores_df() returns wrong case-wise scores on complete data.
# Compares semtree's analytic scores with OpenMx's numerical row gradients
# of the -2 log-likelihood (divided by -2 to get log-likelihood scores).
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex.R

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
OpenMx_scores_input <- getFromNamespace("OpenMx_scores_input", "semtree")
mxScores <- getFromNamespace("mxScores", "semtree")
suppressMessages(library(OpenMx))
mxOption(key = "Number of Threads", value = 1)

compare_scores <- function(model) {
  control <- semtree_control(method = "score")
  control$sem.prog <- "OpenMx"
  control$scores_info <- OpenMx_scores_input(x = model, control = control)
  analytic <- mxScores(x = model, control = control)
  numeric <- (imxRowGradients(model) / -2) |>
    `colnames<-`(names(omxGetParameters(model)))
  numeric <- numeric[, colnames(analytic), drop = FALSE]
  cat(
    "definition variable:",
    imxHasDefinitionVariable(model),
    "| linear:",
    control$linear,
    "\n"
  )
  cat("max |analytic - numeric| per parameter:\n")
  print(signif(apply(abs(analytic - numeric), 2, max), 3))
  cat("column sums of analytic scores (should be ~0 at the MLE):\n")
  print(round(colSums(analytic), 4))
  invisible(NULL)
}

set.seed(1)
N <- 300

# Model 1: definition variable in M (covariate effect on the means) ----------
x <- rnorm(N)
eta <- rnorm(N)
d1 <- data.frame(
  y1 = 1 + 0.5 * x + eta + rnorm(N),
  y2 = 2 + 0.5 * x + eta + rnorm(N),
  x = x
)
m1 <- mxModel(
  "m1",
  type = "RAM",
  manifestVars = c("y1", "y2"),
  latentVars = c("F", "defx"),
  mxPath("F", c("y1", "y2"), free = FALSE, values = 1),
  mxPath("F", arrows = 2, free = TRUE, values = 1, labels = "vF"),
  mxPath(
    c("y1", "y2"),
    arrows = 2,
    free = TRUE,
    values = 1,
    labels = c("e1", "e2")
  ),
  mxPath(
    "one",
    c("y1", "y2"),
    free = TRUE,
    values = 0,
    labels = c("mu1", "mu2")
  ),
  mxPath("one", "defx", free = FALSE, labels = "data.x"),
  mxPath("defx", c("y1", "y2"), free = TRUE, values = 0, labels = c("b", "b")),
  mxData(d1, type = "raw")
) |>
  mxRun(silent = TRUE)
cat("\n== Model 1: definition variable in M ==\n")
compare_scores(m1)

# Model 2: definition variable in A (individually varying time loading) ------
t2 <- runif(N, 0.5, 2)
i <- rnorm(N, 1, 1)
s <- rnorm(N, 0.5, 0.5)
d2 <- data.frame(
  y0 = i + rnorm(N, sd = 0.5),
  y1 = i + s * t2 + rnorm(N, sd = 0.5),
  y2 = i + s * 2 * t2 + rnorm(N, sd = 0.5),
  t1 = t2,
  t2 = 2 * t2
)
m2 <- mxModel(
  "m2",
  type = "RAM",
  manifestVars = c("y0", "y1", "y2"),
  latentVars = c("I", "S"),
  mxPath("I", c("y0", "y1", "y2"), free = FALSE, values = 1),
  mxPath("S", "y0", free = FALSE, values = 0),
  mxPath("S", c("y1", "y2"), free = FALSE, labels = c("data.t1", "data.t2")),
  mxPath(
    c("I", "S"),
    arrows = 2,
    connect = "unique.pairs",
    free = TRUE,
    values = c(1, 0, 0.5),
    labels = c("vI", "cIS", "vS")
  ),
  mxPath(
    c("y0", "y1", "y2"),
    arrows = 2,
    free = TRUE,
    values = 0.5,
    labels = c("e", "e", "e")
  ),
  mxPath("one", c("I", "S"), free = TRUE, values = 0, labels = c("mI", "mS")),
  mxData(d2, type = "raw")
) |>
  mxRun(silent = TRUE)
cat("\n== Model 2: definition variable in A ==\n")
compare_scores(m2)

# Control: same as model 1 without the definition variable (mxScores_standard)
m0 <- mxModel(m1, name = "m0", remove = TRUE, mxPath("defx", c("y1", "y2"))) |>
  mxModel(
    mxPath("defx", arrows = 2, free = FALSE, values = 0),
    mxPath("one", "defx", free = FALSE, values = 0, labels = NA)
  ) |>
  mxRun(silent = TRUE)
cat("\n== Control: no definition variable (mxScores_standard) ==\n")
compare_scores(m0)

sessionInfo() |> print()
