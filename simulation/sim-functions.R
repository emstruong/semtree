# Generate, Analyse and Summarise for the SimDesign replication of
# Arnold, Voelkle & Brandmaier (2021). Read top-down: each step comes first,
# its helpers directly below it. No data or parameters are standardized and
# no data are centred.

library(SimDesign)

# ---- Methods -----------------------------------------------------------------

sim_methods <- c("asymptotic", "quadratic", "maximum")

# The three methods compared, all with Bonferroni across covariates. They are
# grown on the SAME data set and the SAME template fit in every replication,
# so comparisons are paired. min.N and min.bucket are the paper's values,
# set explicitly (current semtree would otherwise derive them from the
# number of parameters).
tree_controls <- function(nresample) {
  common <- list(
    method = "score",
    bonferroni = TRUE,
    alpha = 0.05,
    min.N = 20,
    min.bucket = 10,
    max.depth = NA,
    exclude.heywood = TRUE,
    strucchange.from = 0.15,
    strucchange.nrep = 50000,
    progress.bar = FALSE,
    verbose = FALSE
  )
  permutation <- function(teststat) {
    c(
      common,
      score.test = "permutation",
      permutation.teststat = teststat,
      permutation.nresample = nresample
    )
  }
  list(
    asymptotic = c(common, score.test = "asymptotic"),
    quadratic = permutation("quadratic"),
    maximum = permutation("maximum")
  ) |>
    lapply(\(args) do.call(semtree::semtree_control, args))
}

# ---- Generate ----------------------------------------------------------------

# The start time travels with the data so that Analyse() can report the
# time of the whole replication (t_total).
Generate <- function(condition, fixed_objects) {
  started <- proc.time()[["elapsed"]]
  dat <- switch(
    condition$study,
    I = generate_sim1(condition),
    II = generate_sim2(condition),
    III = generate_sim3(condition),
    IV = generate_sim4(condition)
  )
  attr(dat, "started") <- started
  dat
}

# Simulation I: one homogeneous LGCM population plus independent noise
generate_sim1 <- function(condition) {
  n <- condition$N
  outcomes <- lgcm_parameters() |>
    lgcm_moments() |>
    draw_normal(n = n)
  noise <- seq_len(condition$n_noise) |>
    lapply(\(k) shuffled_noise(condition$noise_level, n)) |>
    stats::setNames(paste0("noise", seq_len(condition$n_noise))) |>
    as.data.frame()
  cbind(outcomes, noise) |>
    with_truth(group = rep(1L, n), cut = NA_integer_, informative = NA)
}

# Simulation II: two LGCM groups stacked in order, one informative covariate
# and optionally one noise covariate whose level is drawn per replication
generate_sim2 <- function(condition) {
  n <- condition$N
  cut <- group1_size(condition$cut_location, n)
  groups <- lgcm_group_parameters(condition$effect)
  outcomes <- rbind(
    groups$group1 |> lgcm_moments() |> draw_normal(n = cut),
    groups$group2 |> lgcm_moments() |> draw_normal(n = n - cut)
  )
  dat <- cbind(
    outcomes,
    covariate = informative_covariate(condition$covariate_level, n, cut)
  )
  noise_type <- NA_character_
  if (condition$noise) {
    noise_type <- sample(c("dichotomous", "ordinal", "continuous"), 1)
    dat$noise1 <- patterned_noise(noise_type, n)
  }
  dat |>
    with_truth(
      group = rep(1:2, c(cut, n - cut)),
      cut = cut,
      informative = "covariate",
      noise_type = noise_type
    )
}

# Simulation III: two-factor CFA; the latent covariance differs at z = 0
generate_sim3 <- function(condition) {
  generate_cfa_groups(condition$N, difference = "latent_covariance")
}

# Simulation IV: as III, the difference is the covariance or x1's loading
generate_sim4 <- function(condition) {
  generate_cfa_groups(condition$N, difference = condition$difference)
}

# z = sort(rnorm(N)); group 1 is z <= 0, so group sizes are random (as in
# the authors' code). Means are 0 in both groups and the model fixes them at
# 0, so the data are not centred (the paper centred them).
generate_cfa_groups <- function(n, difference) {
  z <- sort(stats::rnorm(n))
  cut <- sum(z <= 0)
  sigmas <- cfa_group_covariances(difference)
  rbind(
    mvtnorm::rmvnorm(cut, sigma = sigmas$group1),
    mvtnorm::rmvnorm(n - cut, sigma = sigmas$group2)
  ) |>
    as.data.frame() |>
    stats::setNames(cfa_indicators()) |>
    cbind(z = z) |>
    with_truth(group = rep(1:2, c(cut, n - cut)), cut = cut, informative = "z")
}

# ---- Generate helpers: populations -------------------------------------------

# Figure 3 LGCM (McArdle & Epstein, 1987), the values of the authors' script
lgcm_parameters <- function() {
  list(
    mI = 19.697565,
    mS = 5.540746,
    varI = 31.579718,
    varS = 0.935791,
    covIS = 3.527334,
    e = 10.104290
  )
}

# Simulation II groups. Table 3 of the paper mislabels these rows; the
# values are those of the authors' script (see the README).
lgcm_group_parameters <- function(effect) {
  base <- lgcm_parameters()
  if (effect == "fixed_slope") {
    return(list(
      group1 = utils::modifyList(base, list(mS = 5.386746)),
      group2 = utils::modifyList(base, list(mS = 5.694746))
    ))
  }
  list(
    group1 = utils::modifyList(
      base,
      list(varI = 25.1374555, covIS = 2.8077579, varS = 0.7448896)
    ),
    group2 = utils::modifyList(
      base,
      list(varI = 38.021980, covIS = 4.246910, varS = 1.126692)
    )
  )
}

# model-implied moments of the linear LGCM at ages 6, 7, 9 and 11:
# mu = Lambda alpha, Sigma = Lambda Phi Lambda' + e I
lgcm_moments <- function(par) {
  loadings <- cbind(1, c(0, 1, 3, 5))
  latent_cov <- matrix(c(par$varI, par$covIS, par$covIS, par$varS), 2)
  list(
    mean = drop(loadings %*% c(par$mI, par$mS)),
    sigma = loadings %*% latent_cov %*% t(loadings) + diag(par$e, 4),
    names = lgcm_indicators()
  )
}

lgcm_indicators <- function() c("T6", "T7", "T9", "T11")

draw_normal <- function(moments, n) {
  mvtnorm::rmvnorm(n, mean = moments$mean, sigma = moments$sigma) |>
    as.data.frame() |>
    stats::setNames(moments$names)
}

# Figure 4 CFA on the observed scale: lambda = sqrt(0.7), residual 0.3, so
# indicator variances are 1, within-factor covariances 0.7 and cross-factor
# covariances 0.7 * phi (phi = 0.33 / 0.7 gives 0.33).
cfa_group_covariances <- function(difference) {
  loading <- sqrt(0.7)
  phi <- 0.33 / 0.7
  loadings_g1 <- rep(loading, 6)
  loadings_g2 <- if (difference == "loading_x1") {
    c(0.54, rep(loading, 5)) # authors' script; the paper says 0.640
  } else {
    loadings_g1
  }
  phi_g1 <- if (difference == "latent_covariance") 0 else phi
  list(
    group1 = cfa_covariance(loadings_g1, phi_g1),
    group2 = cfa_covariance(loadings_g2, phi)
  )
}

cfa_covariance <- function(loadings, phi) {
  lambda <- cbind(c(loadings[1:3], 0, 0, 0), c(0, 0, 0, loadings[4:6]))
  lambda %*% matrix(c(1, phi, phi, 1), 2) %*% t(lambda) + diag(0.3, 6)
}

cfa_indicators <- function() c("x1", "x2", "x3", "y1", "y2", "y3")

# ---- Generate helpers: covariates --------------------------------------------

# size of group 1; non-central cut points are counterbalanced at random
group1_size <- function(cut_location, n) {
  switch(
    cut_location,
    "1/2" = n / 2,
    "1/3" = sample(c(n / 3, 2 * n / 3), 1),
    "1/6" = sample(c(n / 6, 5 * n / 6), 1)
  )
}

# rows are ordered by group, so the true split is between rows cut and cut + 1
informative_covariate <- function(level, n, cut) {
  switch(
    level,
    continuous = sort(stats::rnorm(n)),
    ordinal = factor(rep(1:6, each = n / 6), ordered = TRUE),
    dichotomous = factor(rep(0:1, c(cut, n - cut)))
  )
}

# Simulation I noise: equal level frequencies in random order
shuffled_noise <- function(level, n) {
  switch(
    level,
    continuous = stats::rnorm(n),
    ordinal = factor(rep(1:6, each = n / 6), ordered = TRUE)[sample.int(n)],
    dichotomous = factor(rep(0:1, each = n / 2))[sample.int(n)]
  )
}

# Simulation II noise: the deterministic alternating patterns of the paper
patterned_noise <- function(level, n) {
  switch(
    level,
    continuous = stats::rnorm(n),
    ordinal = factor(rep(1:6, times = n / 6), ordered = TRUE),
    dichotomous = factor(rep(0:1, times = n / 2))
  )
}

# the truth travels with the data as an attribute, never as a column, so
# semtree cannot use it as a covariate
with_truth <- function(dat, group, cut, informative, noise_type = NA) {
  attr(dat, "truth") <- list(
    group = group,
    cut = cut,
    informative = informative,
    noise_type = noise_type
  )
  dat
}

# ---- Analyse -----------------------------------------------------------------

# One named numeric vector per replication: "<method>.<outcome>" for each
# tree, "common.<outcome>" for what does not depend on the method.
Analyse <- function(condition, dat, fixed_objects) {
  # peak memory is measured only when asked (stage T): each full gc() costs
  # about 0.25 s in a loaded worker; its time is left out of t_total
  measure_memory <- isTRUE(fixed_objects$measure_memory)
  gc_seconds <- 0
  if (measure_memory) {
    gc_seconds <- system.time(gc(reset = TRUE))[["elapsed"]]
  }
  truth <- attr(dat, "truth")
  template <- fit_template(condition, dat)
  constraints <- tree_constraints(condition)
  trees <- tree_controls(fixed_objects$nresample) |>
    lapply(\(control) {
      grow_tree(template, dat, control, constraints) |>
        tree_outcomes(dat, truth, condition, control)
    }) |>
    unlist()
  mg_p <- multigroup_baseline(condition, dat, truth, template)
  t_total <- proc.time()[["elapsed"]] - attr(dat, "started") - gc_seconds
  common <- c(
    replication = condition$REPLICATION, # include_replication_index = TRUE
    noise_type = noise_type_code(truth$noise_type),
    cut = truth$cut,
    mg_p = mg_p,
    mg_power = mg_p < 0.05,
    t_total = t_total,
    mem_mb = if (measure_memory) sum(gc()[, 6]) else NA_real_
  )
  c(trees, stats::setNames(common, paste0("common.", names(common))))
}

# The template is fitted once per replication (lavaan defaults, including
# its start values) and shared by the three methods. A non-converged or
# inadmissible template is an error: SimDesign records it and draws new data.
fit_template <- function(condition, dat) {
  syntax <- if (condition$study %in% c("I", "II")) {
    lgcm_syntax()
  } else {
    cfa_syntax()
  }
  fit <- lavaan::lavaan(syntax, data = dat)
  stop_if_inadmissible(fit)
  fixed <- globally_invariant(condition)
  if (length(fixed) == 0) {
    return(fit)
  }
  # Simulation IV: global invariance as in the paper's semtree version,
  # estimate once on all data, then hold fixed in every node
  fit <- lavaan::coef(fit)[fixed] |>
    cfa_syntax() |>
    lavaan::lavaan(data = dat)
  stop_if_inadmissible(fit)
  fit
}

stop_if_inadmissible <- function(fit) {
  if (!lavaan::lavInspect(fit, "converged")) {
    stop("template model did not converge")
  }
  if (!suppressWarnings(lavaan::lavInspect(fit, "post.check"))) {
    stop("template model has an inadmissible solution")
  }
}

# 6 free parameters: two latent means, three latent (co)variances and one
# residual variance `e` shared by all occasions. With groups = 2 every
# label gets one value per group (the multigroup baseline, 12 parameters).
lgcm_syntax <- function(groups = 1) {
  label <- function(name) {
    if (groups == 1) {
      return(name)
    }
    paste0("c(", name, "1, ", name, "2)")
  }
  indicators <- lgcm_indicators()
  c(
    "i =~ 1*T6 + 1*T7 + 1*T9 + 1*T11",
    "s =~ 0*T6 + 1*T7 + 3*T9 + 5*T11",
    paste0("i ~ ", label("mI"), "*1"),
    paste0("s ~ ", label("mS"), "*1"),
    paste0("i ~~ ", label("varI"), "*i"),
    paste0("s ~~ ", label("varS"), "*s"),
    paste0("i ~~ ", label("covIS"), "*s"),
    paste0(indicators, " ~~ ", label("e"), "*", indicators),
    paste0(indicators, " ~ 0*1")
  ) |>
    paste(collapse = "\n")
}

# 13 free parameters: 6 loadings, the latent covariance, 6 residuals; factor
# variances 1, means 0. `fixed` holds parameters at given values (named by
# label), which is how Simulation IV's global constraints are expressed.
cfa_syntax <- function(fixed = numeric()) {
  term <- function(label, variable) {
    value <- if (label %in% names(fixed)) fixed[[label]] else label
    paste0(value, "*", variable)
  }
  indicators <- cfa_indicators()
  loadings <- c("l11", "l21", "l31", "l12", "l22", "l32") |>
    mapply(FUN = term, indicators, USE.NAMES = FALSE)
  residuals <- paste0("e", 1:6) |>
    mapply(FUN = term, indicators, USE.NAMES = FALSE)
  c(
    paste0("f1 =~ ", paste(loadings[1:3], collapse = " + ")),
    paste0("f2 =~ ", paste(loadings[4:6], collapse = " + ")),
    "f1 ~~ 1*f1",
    "f2 ~~ 1*f2",
    paste0("f1 ~~ ", term("cov", "f2")),
    paste0(indicators, " ~~ ", residuals),
    paste0(indicators, " ~ 0*1")
  ) |>
    paste(collapse = "\n")
}

# Simulation III: focus parameters (NULL: all parameters)
tree_constraints <- function(condition) {
  focus <- if (identical(condition$focus, "measurement")) {
    c("l11", "l21", "l31", "l12", "l22", "l32", paste0("e", 1:6))
  } else if (identical(condition$focus, "latent_covariance")) {
    "cov"
  }
  semtree::semtree.constraints(focus.parameters = focus)
}

# Simulation IV: parameters held equal across all nodes
globally_invariant <- function(condition) {
  if (!identical(condition$study, "IV")) {
    return(character())
  }
  switch(
    condition$constraint,
    none = character(),
    heterogeneous = if (condition$difference == "latent_covariance") {
      "cov"
    } else {
      "l11"
    },
    f2_measurement = c("l12", "l22", "l32", "e4", "e5", "e6")
  )
}

# semtree prints progress with cat(); keep the log clean. Ties raise an R
# warning, but they are recorded from the tree itself (node$result$score.ties).
# Runtime is elapsed time. semtree refits the root model in every tree
# (refit = TRUE, its default), which is deterministic, so pairing holds.
grow_tree <- function(template, dat, control, constraints) {
  start <- proc.time()[["elapsed"]]
  utils::capture.output(
    tree <- semtree::semtree(
      model = template,
      data = dat,
      control = control,
      constraints = constraints
    )
  )
  attr(tree, "seconds") <- proc.time()[["elapsed"]] - start
  tree
}

# ---- Analyse helpers: reading a tree -----------------------------------------

# One named numeric vector per method. Rates are 0/1 per replication.
tree_outcomes <- function(tree, dat, truth, condition, control) {
  # semtree returns a root-only tree without node$result when the score
  # tests themselves fail (e.g. vcov not invertible): an error, not "no split"
  if (is.null(tree$result)) {
    stop(
      "score tests failed at the root: ",
      node_value(tree$term.reason, "no result")
    )
  }
  nodes <- tree_nodes(tree)
  root <- nodes[1, ]
  splits <- nodes[nodes$split, , drop = FALSE]
  informative <- truth$informative
  permutation <- identical(control$score.test, "permutation")
  c(
    split = root$split, # type I error (Sim I) or power (Sims III, IV)
    informative_any = isTRUE(informative %in% splits$covariate), # Sim II power
    informative_root = root$split && identical(root$covariate, informative),
    noise_any = any(startsWith(splits$covariate, "noise")),
    p_root = root$p,
    p_root_raw = root$p_raw,
    stat_root = root$statistic,
    p_root_floor = if (permutation) p_at_floor(root$p_raw, control) else NA,
    # asymptotic p == 0: ScoreSplit refitted the two children and replaced
    # the score p by a likelihood-ratio p (so p_root_raw is that LR p)
    asy_lr_root = if (permutation) NA else root$lr_refit,
    asy_lr_nodes = if (permutation) NA else sum(nodes$lr_refit),
    n_nodes = nrow(nodes),
    depth = max(nodes$depth),
    ties_root = root$n_ties,
    # a tie at a significant root: Bonferroni p <= alpha (raw p <= alpha/k)
    ties_root_sig = root$n_ties > 0 && isTRUE(root$p <= control$alpha),
    ties_nodes = sum(nodes$n_ties > 0),
    ties_nodes_sig = sum(
      nodes$n_ties > 0 & nodes$p <= control$alpha,
      na.rm = TRUE
    ),
    # splits where the larger-statistic rule chose another covariate than
    # the first tied one in column order
    ties_changed = sum(splits$tie_changed),
    failed_nodes = sum(!nodes$converged),
    # semtree's score path does not check convergence or admissibility of
    # a node model: such a node is still tested and can split
    failed_split = sum(!nodes$converged & nodes$split),
    cut_error = cut_error(tree, dat, truth, condition),
    ari = group_recovery(tree, dat, truth, condition),
    seconds = attr(tree, "seconds")
  )
}

# Flatten a semtree into one row per node, depth-first, root first.
# A TERMINAL node that was tested still carries its best covariate, p-value
# and ties in node$result: `split` says whether the split was made.
tree_nodes <- function(node, depth = 0) {
  result <- node$result
  row <- data.frame(
    node_id = node_value(node$node_id, NA_integer_),
    depth = depth,
    N = node_value(node$N, NA_real_),
    split = !isTRUE(node$caption == "TERMINAL"),
    covariate = node_value(result$name.max, NA_character_),
    statistic = node_value(result$LL.max, NA_real_),
    p = node_value(node$p, NA_real_), # Bonferroni-adjusted
    p_raw = node_value(node$p.uncorrected, node_value(node$p, NA_real_)),
    cutpoint = node_value(as.character(result$split.max), NA_character_),
    n_ties = NROW(result$score.ties),
    tie_changed = NROW(result$score.ties) > 0 &&
      !result$score.ties$selected[1],
    # set only when the p == 0 likelihood-ratio refit ran for a covariate
    # that was the best one when it was tested (normally the winner)
    lr_refit = isTRUE(is.finite(result$LL.ratio.max[1])),
    converged = node_converged(node),
    term_reason = node_value(node$term.reason, NA_character_)
  )
  if (!row$split) {
    return(row)
  }
  rbind(
    row,
    tree_nodes(node$left_child, depth + 1),
    tree_nodes(node$right_child, depth + 1)
  )
}

# NULL or zero-length fields become NA, so every node gives one row
node_value <- function(value, missing) {
  if (length(value) == 0 || all(is.na(value))) missing else value[[1]]
}

# FALSE when a node model failed to run, did not converge, or is
# inadmissible. semtree stops only at a node whose model failed to run; a
# non-converged or inadmissible node model is still score-tested and can
# split (no checks on the score path). The simulation counts these nodes.
node_converged <- function(node) {
  if (is.null(node$model)) {
    return(FALSE)
  }
  lavaan::lavInspect(node$model, "converged") &&
    suppressWarnings(lavaan::lavInspect(node$model, "post.check"))
}

# raw permutation p at the 1 / (B + 1) floor, i.e. libcoin/coin returned 0
p_at_floor <- function(p, control) {
  isTRUE(all.equal(p, 1 / (control$permutation.nresample + 1)))
}

# Table 5: estimated minus true cut point, in covariate units (continuous)
# or level numbers (ordinal), for root splits on the informative covariate.
# Both are the smallest covariate value in the upper group. split.max is a
# numeric midpoint (metric) or a level label (ordinal); `x > split.max`
# works for both (an ordered factor compares with a level label).
cut_error <- function(tree, dat, truth, condition) {
  if (
    !identical(condition$study, "II") ||
      condition$covariate_level == "dichotomous" ||
      isTRUE(tree$caption == "TERMINAL") ||
      !identical(tree$result$name.max, "covariate")
  ) {
    return(NA_real_)
  }
  x <- dat$covariate
  estimate <- x[x > tree$result$split.max] |> as.numeric() |> min()
  true <- as.numeric(x)[truth$cut + 1]
  estimate - true
}

# adjusted Rand index of the leaf partition against the true groups;
# a root-only tree has ARI 0, as in the paper
group_recovery <- function(tree, dat, truth, condition) {
  if (!identical(condition$study, "II")) {
    return(NA_real_)
  }
  semtree::getLeafs(tree, dat) |> mclust::adjustedRandIndex(truth$group)
}

# ---- Analyse helpers: method-free outcomes -----------------------------------

# Simulation II "MG" column of the paper: the true groups are known, all 6
# parameters are free per group; likelihood-ratio test against the template
# (df = 6). The LR is taken from the log-likelihoods: lavTestLRT() would
# difference chi-squares whose saturated models differ (one vs two groups).
# A non-converged multigroup fit gives NA, not an error.
multigroup_baseline <- function(condition, dat, truth, template) {
  if (!identical(condition$study, "II")) {
    return(NA_real_)
  }
  grouped <- as.data.frame(dat)
  grouped$g <- truth$group
  fit_mg <- lavaan::lavaan(lgcm_syntax(groups = 2), data = grouped, group = "g")
  if (!lavaan::lavInspect(fit_mg, "converged")) {
    return(NA_real_)
  }
  loglik <- function(fit) lavaan::fitMeasures(fit, "logl") |> unname()
  lr <- 2 * (loglik(fit_mg) - loglik(template))
  # npar, not length(coef()): coef() repeats the equality-labelled `e` once
  # per occasion (9 entries for 6 parameters), which would give df = 9
  df <- list(fit_mg, template) |>
    vapply(\(fit) lavaan::fitMeasures(fit, "npar"), numeric(1)) |>
    diff() |>
    abs()
  stats::pchisq(lr, df = df, lower.tail = FALSE)
}

# Sim II noise level drawn in Generate, as a number (Analyse returns a
# numeric vector): 1 dichotomous, 2 ordinal, 3 continuous, NA none
noise_type_code <- function(noise_type) {
  match(noise_type, noise_types())
}

noise_types <- function() c("dichotomous", "ordinal", "continuous")

# ---- Summarise ---------------------------------------------------------------

# Per method: rates in percent with Monte Carlo SEs, paired differences
# against the asymptotic test, cut-point bias/SD/RMSE, ARI, runtime, ties,
# failures. Then the method-free MG power and total time.
Summarise <- function(condition, results, fixed_objects) {
  results <- as.data.frame(results)
  per_method <- sim_methods |>
    lapply(\(method) summarise_method(results, method)) |>
    unlist()
  common <- c(
    mg_power = rate(results$common.mg_power),
    mg_power_se = rate_se(results$common.mg_power),
    t_total_mean = mean(results$common.t_total),
    mem_mb_max = max_or_na(results$common.mem_mb)
  )
  c(per_method, stats::setNames(common, paste0("common.", names(common))))
}

summarise_method <- function(results, method) {
  column <- function(outcome) results[[paste0(method, ".", outcome)]]
  rates <- c("split", "informative_any", "informative_root", "noise_any") |>
    lapply(\(outcome) {
      c(rate(column(outcome)), rate_se(column(outcome))) |>
        stats::setNames(paste0(outcome, c("", "_se")))
    }) |>
    unlist()
  # NA for the asymptotic test itself, so all methods have the same columns
  paired <- c("split", "informative_any") |>
    lapply(\(outcome) {
      paired_difference(
        column(outcome),
        results[[paste0("asymptotic.", outcome)]],
        outcome
      )
    }) |>
    unlist()
  if (method == "asymptotic") {
    paired[] <- NA
  }
  tied <- column("ties_root") > 0
  c(
    rates,
    paired,
    cut_point_summary(column("cut_error")),
    ari = mean_or_na(column("ari")),
    ari_se = stats::sd(column("ari")) / sqrt(sum(!is.na(column("ari")))),
    seconds_median = stats::median(column("seconds")),
    seconds_mean = mean(column("seconds")),
    seconds_iqr = stats::IQR(column("seconds")),
    ties_root = rate(tied),
    ties_root_sig = rate(column("ties_root_sig")),
    ties_any = rate(column("ties_nodes") > 0),
    ties_any_sig = rate(column("ties_nodes_sig") > 0),
    ties_root_size = mean_or_na(column("ties_root")[tied]),
    ties_changed = sum(column("ties_changed")),
    p_floor = rate(column("p_root_floor")),
    asy_lr = rate(column("asy_lr_root")),
    asy_lr_nodes = sum(column("asy_lr_nodes")),
    failed_nodes = sum(column("failed_nodes")),
    failed_split = sum(column("failed_split")),
    n_nodes = mean(column("n_nodes")),
    depth = mean(column("depth"))
  ) |>
    (\(x) stats::setNames(x, paste0(method, ".", names(x))))()
}

# rate of a 0/1 outcome in percent, and its Monte Carlo SE sqrt(p(1-p)/R);
# NA outcomes (a failed multigroup fit, or an outcome that only one kind of
# test has) are left out
rate <- function(x) 100 * mean_or_na(x)

rate_se <- function(x) {
  p <- mean_or_na(x)
  100 * sqrt(p * (1 - p) / sum(!is.na(x)))
}

mean_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

max_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

# permutation minus asymptotic, in percentage points, with the MCSE of the
# paired difference and the discordant counts (n10: only the permutation
# test rejects; n01: only the asymptotic test rejects)
paired_difference <- function(x, reference, outcome) {
  d <- 100 * (x - reference)
  c(
    diff = mean(d),
    diff_se = stats::sd(d) / sqrt(length(d)),
    n10 = sum(x == 1 & reference == 0),
    n01 = sum(x == 0 & reference == 1)
  ) |>
    (\(v) stats::setNames(v, paste0(names(v), "_", outcome)))()
}

# cut-point error d over the R' replications with a root split on the
# informative covariate: bias, SD and RMSE with their MCSEs
cut_point_summary <- function(cut_error) {
  d <- cut_error[!is.na(cut_error)]
  n <- length(d)
  if (n == 0) {
    return(c(
      cut_n = 0,
      cut_bias = NA,
      cut_bias_se = NA,
      cut_sd = NA,
      cut_sd_se = NA,
      cut_rmse = NA,
      cut_rmse_se = NA
    ))
  }
  rmse <- sqrt(mean(d^2))
  c(
    cut_n = n,
    cut_bias = mean(d),
    cut_bias_se = stats::sd(d) / sqrt(n),
    cut_sd = stats::sd(d),
    cut_sd_se = stats::sd(d) / sqrt(2 * (n - 1)),
    cut_rmse = rmse,
    cut_rmse_se = stats::sd(d^2) / (2 * rmse * sqrt(n))
  )
}
