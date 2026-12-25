# semtree: with method = "score", growTree() splits a node whose own model is
# inadmissible (negative residual variance, Heywood case). The node model is
# never passed to checkModel(), so exclude.heywood (default TRUE) has no
# effect on the score path and nothing tells the user. (OpenMx itself does
# not warn about a negative variance, so the silence comes from the missing
# admissibility check, not from suppressed warnings.)
#
# The demonstrated case is inadmissible, not non-converged: every fit here
# has OpenMx status code 0.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex-openmx.R
# Runtime: about 10 seconds.

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
checkModel <- getFromNamespace("checkModel", "semtree")
containsHeywoodCases <- getFromNamespace("containsHeywoodCases", "semtree")
mxAddNewModelData <- getFromNamespace("mxAddNewModelData", "semtree")
suppressMessages(library(OpenMx))
mxOption(NULL, "Number of Threads", 1)

cat("R:", R.version.string, "\n")
cat(
  "semtree:",
  format(packageVersion("semtree")),
  if (nzchar(semtree_src)) paste0("(source: ", semtree_src, ")"),
  "\n"
)
cat("OpenMx:", format(packageVersion("OpenMx")), "\n")
cat("strucchange:", format(packageVersion("strucchange")), "\n")
cat("sandwich:", format(packageVersion("sandwich")), "\n")
cat("MASS:", format(packageVersion("MASS")), "\n\n")

# ---------------------------------------------------------------------------
# Data. Three indicators x1-x3, two binary covariates g and z, 150 rows per
# (g, z) cell. MASS::mvrnorm(empirical = TRUE) makes each cell's sample mean
# and covariance exact, so the example does not depend on the RNG.
#   g = 0: a clean one-factor model (loadings 1, residual variances 0.5).
#   g = 1: x1 correlates .8 with x2 and x3, but x2 and x3 correlate only .5.
#          A one-factor model then needs a residual variance of
#          1 - .8 * .8 / .5 = -0.28 for x1 (a Heywood case).
#          z = 1 shifts the mean of x2 by 1.5, so z is a strong split
#          candidate inside the g = 1 node.
# g = 1 also shifts the mean of x1 by 2, so the root splits on g first.
# ---------------------------------------------------------------------------
manifests <- c("x1", "x2", "x3")
healthy <- matrix(c(1.5, 1, 1, 1, 1.5, 1, 1, 1, 1.5), 3)
heywood <- matrix(c(1, 0.8, 0.8, 0.8, 1, 0.5, 0.8, 0.5, 1), 3)

cell <- function(n, mu, sigma, g, z) {
  x <- MASS::mvrnorm(n, mu, sigma, empirical = TRUE)
  colnames(x) <- manifests
  data.frame(x, g = g, z = z)
}

set.seed(1)
d <- rbind(
  cell(150, c(0, 0, 0), healthy, g = 0, z = 0),
  cell(150, c(0, 0, 0), healthy, g = 0, z = 1),
  cell(150, c(2, 0, 0), heywood, g = 1, z = 0),
  cell(150, c(2, 1.5, 0), heywood, g = 1, z = 1)
)
d$g <- factor(d$g)
d$z <- factor(d$z)

# One-factor RAM model, ML, raw data. Residual variances have no lbound
# (OpenMx default), so ML is free to return a negative variance.
model <- mxModel(
  "cfa",
  type = "RAM",
  manifestVars = manifests,
  latentVars = "f",
  mxPath(
    "f",
    manifests,
    free = c(FALSE, TRUE, TRUE),
    values = 1,
    labels = paste0("l", 1:3)
  ),
  mxPath(manifests, arrows = 2, values = 0.5, labels = paste0("e", 1:3)),
  mxPath("f", arrows = 2, values = 1, labels = "vf"),
  mxPath("one", manifests, labels = paste0("m", 1:3)),
  mxData(d[, manifests], type = "raw")
)
fit <- mxRun(model, silent = TRUE)

# Grow a tree, recording every warning and message raised. mxTryHard's
# progress lines go to stdout and are captured separately.
grow <- function(control) {
  caught <- new.env()
  caught$conditions <- character()
  console <- capture.output({
    tree <- withCallingHandlers(
      semtree(fit, data = d, control = control),
      warning = function(w) {
        caught$conditions <- c(
          caught$conditions,
          paste("warning:", conditionMessage(w))
        )
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        caught$conditions <- c(
          caught$conditions,
          paste("message:", conditionMessage(m))
        )
        invokeRestart("muffleMessage")
      }
    )
  })
  list(tree = tree, conditions = caught$conditions, console = console)
}

variances <- c("e1", "e2", "e3", "vf")

# Print one line per node: id, N, OpenMx status code, negative variances,
# Heywood flag (semtree's internal containsHeywoodCases()), and the split.
describe <- function(node) {
  if (is.null(node)) {
    return(invisible())
  }
  est <- omxGetParameters(node$model)[variances]
  negative <- est[est < 0]
  split <- if (node$caption == "TERMINAL") {
    "TERMINAL"
  } else {
    paste0("split on ", node$result$name.max, ", p = ", signif(node$p, 3))
  }
  cat(
    "node",
    node$node_id,
    "| N =",
    node$N,
    "| status code =",
    node$model$output$status$code,
    "| negative variances:",
    if (length(negative) == 0) {
      "none"
    } else {
      paste(names(negative), "=", round(negative, 3))
    },
    "| containsHeywoodCases =",
    containsHeywoodCases(node$model),
    "|",
    split,
    "\n"
  )
  describe(node$left_child)
  describe(node$right_child)
}

report <- function(run) {
  print(run$tree)
  describe(run$tree)
  cat(
    "warnings/messages raised during semtree():",
    length(run$conditions),
    "\n"
  )
  run$conditions |> unique() |> head(5) |> writeLines()
  cat("\n")
}

# ---------------------------------------------------------------------------
# 1. The root model is converged and admissible.
# ---------------------------------------------------------------------------
cat("== Root model fitted to all data ==\n")
cat("status code:", fit$output$status$code, "\n")
omxGetParameters(fit) |> round(3) |> print()
cat("\n")

# ---------------------------------------------------------------------------
# 2. Score-guided tree, default checks (exclude.heywood = TRUE,
#    check.convergence = TRUE). Node 2 (the g = 1 rows) has e1 = -0.278 and
#    is still split on z, silently.
# ---------------------------------------------------------------------------
ctrl_score <- semtree_control(method = "score", max.depth = 2)
cat(
  "== method = 'score'; exclude.heywood =",
  ctrl_score$exclude.heywood,
  "; check.convergence =",
  ctrl_score$check.convergence,
  "==\n"
)
score <- grow(ctrl_score)
report(score)

# ---------------------------------------------------------------------------
# 3. Refit the data of the split node exactly as growTree() does
#    (mxAddNewModelData() + mxTryHard()) and with plain mxRun().
# ---------------------------------------------------------------------------
node2 <- score$tree$right_child
if (node2$N != 300 || node2$caption == "TERMINAL") {
  node2 <- score$tree$left_child
}
d_g1 <- d[d$g == "1", c(manifests, "g", "z")]
invisible(capture.output({
  refit_tryhard <- suppressMessages(mxTryHard(
    mxAddNewModelData(fit, data = d_g1, name = "BASE MODEL"),
    paste = FALSE,
    silent = TRUE,
    bestInitsOutput = FALSE
  ))
}))
refit_run <- mxRun(
  mxModel(model, mxData(d_g1[, manifests], type = "raw")),
  silent = TRUE
)

cat(
  "== Refit of node",
  node2$node_id,
  "data (g == 1, N =",
  nrow(d_g1),
  ") ==\n"
)
rbind(
  node_model = omxGetParameters(node2$model),
  mxTryHard = omxGetParameters(refit_tryhard),
  mxRun = omxGetParameters(refit_run)
) |>
  round(3) |>
  print()
cat(
  "status codes (mxTryHard, mxRun):",
  refit_tryhard$output$status$code,
  refit_run$output$status$code,
  "\n"
)
cat(
  "e1 estimate",
  round(omxGetParameters(refit_run)["e1"], 3),
  "SE",
  round(refit_run$output$standardErrors["e1", 1], 3),
  "| analytic value 1 - .8 * .8 / .5 =",
  1 - 0.8 * 0.8 / 0.5,
  "\n"
)
cat(
  "checkModel(node model, default control):",
  checkModel(node2$model, ctrl_score),
  "\n\n"
)

# ---------------------------------------------------------------------------
# 4. Contrast: method = "naive" applies checkModel() to every candidate
#    child fit, so splits that produce a Heywood child are rejected.
# ---------------------------------------------------------------------------
cat("== method = 'naive' (default exclude.heywood = TRUE) ==\n")
report(grow(semtree_control(method = "naive", max.depth = 2)))

cat("== method = 'naive', exclude.heywood = FALSE ==\n")
report(grow(semtree_control(
  method = "naive",
  max.depth = 2,
  exclude.heywood = FALSE
)))
