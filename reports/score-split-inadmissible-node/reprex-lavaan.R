# semtree: score-guided trees split nodes whose lavaan model is inadmissible.
#
# With semtree_control(method = "score") growTree() refits the node model and
# hands it straight to ScoreSplit(). It never asks whether that fit converged
# or is admissible; checkModel() (exclude.heywood, check.convergence) is only
# applied to candidate child fits in the naive/fair path. The lavaan refit is
# wrapped in suppressWarnings(), so lavaan's own warnings never reach the user.
#
# Run with an installed semtree, or point SEMTREE_SRC at a source checkout:
#   SEMTREE_SRC=/path/to/semtree Rscript reprex-lavaan.R
# Runtime: a few seconds.
#
# Output is deterministic under set.seed(), except semtree's own progress
# line ("Tree construction finished [took ...]") and the "semtree source:"
# line, which differ between runs and machines.
#
# Expected: the g1 = "b" node is a Heywood case (residual var(y3) < 0,
# post.check FALSE, checkModel() FALSE), yet with method = "score" semtree
# splits it on g2 without any warning. With method = "naive" checkModel()
# rejects the g1 split, so the inadmissible node never arises.

semtree_src <- Sys.getenv("SEMTREE_SRC")
if (nzchar(semtree_src)) {
  suppressMessages(devtools::load_all(semtree_src, quiet = TRUE))
} else {
  suppressMessages(library(semtree))
}
checkModel <- getFromNamespace("checkModel", "semtree")
suppressMessages(library(lavaan))

cat("R:", R.version.string, "\n")
cat("semtree:", as.character(packageVersion("semtree")), "\n")
cat("lavaan:", as.character(packageVersion("lavaan")), "\n")
cat(
  "semtree source:",
  if (nzchar(semtree_src)) semtree_src else "installed",
  "\n\n"
)

# ---- Data -------------------------------------------------------------------
# One-factor CFA with three indicators.
# g1 = "a": a proper one-factor model.
# g1 = "b": population correlations r12 = .2, r13 = r23 = .6. A one-factor
#   model needs lambda3^2 = r13 * r23 / r12 = 1.8 > 1, so residual var(y3)
#   must be negative: a Heywood case by construction.
# g2 shifts the mean of y2 inside g1 = "b", which lowers the realised r12
#   further and gives the score test a reason to split that node again.
simulate <- function(n) {
  sigma_a <- matrix(0.64, 3, 3) + diag(0.36, 3)
  sigma_b <- matrix(c(1, 0.2, 0.6, 0.2, 1, 0.6, 0.6, 0.6, 1), 3)
  y <- rbind(
    MASS::mvrnorm(n, mu = rep(0, 3), Sigma = sigma_a),
    MASS::mvrnorm(n, mu = rep(1, 3), Sigma = sigma_b)
  )
  colnames(y) <- c("y1", "y2", "y3")
  d <- data.frame(
    y,
    g1 = factor(rep(c("a", "b"), each = n)),
    g2 = factor(rep(c("x", "y"), times = n))
  )
  d$y2 <- d$y2 + ifelse(d$g1 == "b" & d$g2 == "y", 1, 0)
  d
}

model <- "f =~ y1 + y2 + y3"

negative_variances <- function(fit) {
  pe <- parameterEstimates(fit)
  neg <- pe[pe$op == "~~" & pe$lhs == pe$rhs & pe$est < 0, ]
  if (nrow(neg) == 0) {
    return("none")
  }
  paste0(neg$lhs, " ~~ ", neg$rhs, " = ", round(neg$est, 3), collapse = "; ")
}

# The child of the root that holds the g1 = "b" rows (their means are near 1).
g1_b_child <- function(tree) {
  children <- list(tree$left_child, tree$right_child)
  mean_y1 <- vapply(
    children,
    \(node) lavInspect(node$model, "sampstat")$mean[["y1"]],
    numeric(1)
  )
  children[[which.max(mean_y1)]]
}

set.seed(1)
d <- simulate(400)
d_b <- d[d$g1 == "b", ]
fit <- cfa(model, data = d, meanstructure = TRUE)

r_b <- cor(d_b[, c("y1", "y2", "y3")])
cat(
  "Realised correlations in g1 = 'b': r12 =",
  round(r_b[1, 2], 3),
  " r13 =",
  round(r_b[1, 3], 3),
  " r23 =",
  round(r_b[2, 3], 3),
  "\n  implied lambda3^2 = r13 * r23 / r12 =",
  round(r_b[1, 3] * r_b[2, 3] / r_b[1, 2], 2),
  "(> 1 means Heywood)\n\n"
)

# ---- method = "score" (the bug) ---------------------------------------------
ctrl <- semtree_control(method = "score", max.depth = 2)
cat(
  "exclude.heywood =",
  ctrl$exclude.heywood,
  " check.convergence =",
  ctrl$check.convergence,
  " (defaults)\n"
)
# options(warn = 1) prints any warning at once: semtree emits none.
options(warn = 1)
tree <- semtree(fit, data = d, control = ctrl)
print(tree)

node <- g1_b_child(tree)
cat("\nNode", node$node_id, "(the g1 = 'b' child of the root)\n")
cat("  N:", node$N, "\n")
cat("  converged:", lavInspect(node$model, "converged"), "\n")
cat(
  "  post.check:",
  suppressWarnings(lavInspect(node$model, "post.check")),
  "\n"
)
cat("  negative variances:", negative_variances(node$model), "\n")
cat(
  "  checkModel(node model, ctrl):",
  checkModel(node$model, ctrl),
  "\n"
)
cat(
  "  yet it is split on:",
  node$rule$name,
  node$rule$relation,
  paste(node$rule$value, collapse = ","),
  " p =",
  format(node$p, digits = 3),
  "\n\n"
)

# The same fit as growTree() makes, but with warnings captured, not suppressed.
caught <- new.env()
caught$hidden <- character()
withCallingHandlers(
  cfa(
    parTable(fit),
    data = d_b,
    ordered = lavNames(fit, "ov.ord"),
    estimator = fit@Options$estimator,
    parameterization = fit@Options$parameterization,
    missing = fit@Options$missing
  ),
  warning = function(w) {
    caught$hidden <- c(caught$hidden, trimws(conditionMessage(w)))
    invokeRestart("muffleWarning")
  }
) |>
  invisible()
cat("lavaan warnings that semtree suppressed for this node:\n")
cat(paste0("  - ", caught$hidden), sep = "\n")
cat("\n")

# ---- Other seeds: structural, not seed-specific ------------------------------
for (seed in 2:4) {
  set.seed(seed)
  d_s <- simulate(400)
  fit_s <- cfa(model, data = d_s, meanstructure = TRUE)
  tree_s <- suppressMessages(semtree(fit_s, data = d_s, control = ctrl))
  node_s <- g1_b_child(tree_s)
  cat(
    "seed",
    seed,
    ": root split on",
    tree_s$rule$name,
    "| g1 = 'b' node post.check:",
    suppressWarnings(lavInspect(node_s$model, "post.check")),
    "| split on:",
    if (is.null(node_s$rule)) "none (terminal)" else node_s$rule$name,
    "\n"
  )
}

# ---- method = "naive" (contrast) --------------------------------------------
# checkModel() runs on candidate child fits here, so the g1 split is rejected
# (silently unless verbose = TRUE) and no inadmissible node is ever split.
cat("\n=== method = 'naive' ===\n")
naive <- semtree(
  fit,
  data = d,
  control = semtree_control(method = "naive", max.depth = 2)
)
print(naive)
