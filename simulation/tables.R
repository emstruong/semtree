# Tables of the replication, as HTML and LaTeX (tinytable), numbered after
# the paper's tables. Run from the repository root:
#   Rscript simulation/tables.R [results.rds] [output directory]
# Defaults: the pilot (simulation/results/pilot-all-summary.rds, all rows,
# if stage pilot_added has run, else pilot-summary.rds, rows 1-99) and
# simulation/results/tables. For the HPC run use
# simulation/results/sim-results.rds.

library(tinytable)
source("simulation/sim-results.R") # also default_input()

args <- commandArgs(trailingOnly = TRUE)
input <- if (is.na(args[1])) default_input() else args[1]
out_dir <- if (is.na(args[2])) "simulation/results/tables" else args[2]

make_tables <- function(raw, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  long <- summary_long(raw)
  sim2_rows <- c("covariate_level", "effect", "noise", "N", "cut_location")

  # ---- Table 1: type I error (percent), Simulation I -------------------------
  sub <- long[long$study == "I", ]
  if (nrow(sub) > 0) {
    interval <- nominal_interval(max(sub$replications))
    sub$cell <- with_se(sub$split, sub$split_se, 1)
    method_wide(sub, c("noise_level", "n_noise", "N"), "cell") |>
      tt(
        caption = paste0(
          "Simulation I: type I error rate in percent (Monte Carlo SE). ",
          "Bold: inside the 95 percent Monte Carlo interval around 5 percent [",
          paste(formatC(interval, format = "f", digits = 2), collapse = ", "),
          "] for R = ",
          max(sub$replications),
          "."
        )
      ) |>
      bold_inside(
        values = method_wide(sub, c("noise_level", "n_noise", "N"), "split"),
        interval = interval,
        n_rows = 3
      ) |>
      save_both(out_dir, "table1-type1")
  }

  # ---- Table 2: runtime (s), Simulation I ------------------------------------
  if (nrow(sub) > 0) {
    sub$cell <- paste0(
      formatC(sub$seconds_median, format = "f", digits = 2),
      " [",
      formatC(sub$seconds_iqr, format = "f", digits = 2),
      "]"
    )
    method_wide(sub, c("noise_level", "n_noise", "N"), "cell") |>
      tt(
        caption = paste0(
          "Simulation I: median runtime of one semtree() call in seconds ",
          "[interquartile range]."
        )
      ) |>
      save_both(out_dir, "table2-runtime")
  }

  # ---- Table 3: paired differences against the asymptotic test ---------------
  sub <- paired_long(long)
  sub <- sub[
    (sub$study == "I" & sub$outcome == "split") |
      (sub$study == "II" & sub$outcome == "informative_any") |
      (sub$study %in% c("III", "IV") & sub$outcome == "split") |
      (sub$study == "V" & sub$outcome == "root_sig"),
  ]
  if (nrow(sub) > 0) {
    sub$cell <- paste0(
      with_se(sub$diff, sub$diff_se, 1),
      "; ",
      sub$n10,
      "/",
      sub$n01
    )
    rows <- intersect(design_columns, names(sub))
    sub$condition <- condition_label(sub[rows])
    sub <- sub[order_rows(sub[rows]), ]
    data.frame(
      study = sub$study[sub$method == "quadratic"],
      condition = sub$condition[sub$method == "quadratic"],
      quadratic = sub$cell[sub$method == "quadratic"],
      maximum = sub$cell[sub$method == "maximum"]
    ) |>
      stats::setNames(c("Study", "Condition", method_labels[-1])) |>
      tt(
        caption = paste0(
          "Paired differences, permutation minus asymptotic, in percentage ",
          "points (Monte Carlo SE); n10/n01: replications where only the ",
          "permutation / only the asymptotic test rejects. Outcome: root split ",
          "(I, III, IV), informative covariate split at any node (II), or ",
          "power at alpha = .05 (V: Bonferroni p of the forced root split at ",
          "most .05)."
        )
      ) |>
      save_both(out_dir, "table3-paired")
  }

  # ---- Table 4: power (percent), Simulation II -------------------------------
  sub <- long[long$study == "II", ]
  if (nrow(sub) > 0) {
    sub$cell <- with_se(sub$informative_any, sub$informative_any_se, 1)
    wide <- method_wide(sub, sim2_rows, "cell")
    mg <- sub[sub$method == "asymptotic", ]
    mg <- mg[order_rows(mg[sim2_rows]), ]
    wide[["MG (known groups)"]] <- with_se(mg$mg_power, mg$mg_power_se, 1)
    # MG fits that converged but are inadmissible (still used), and those
    # that did not converge (NA); absent in a pilot run before N = 96
    if (!is.null(mg$mg_inadmissible)) {
      wide[["MG inadmissible"]] <- blank_na(mg$mg_inadmissible)
    }
    if (any(mg$mg_na > 0, na.rm = TRUE)) {
      wide[["MG not converged"]] <- blank_na(mg$mg_na)
    }
    wide |>
      tt(
        caption = paste0(
          "Simulation II: power in percent (Monte Carlo SE), informative ",
          "covariate split at any node. MG: likelihood-ratio test of the ",
          "two-group model with the true groups; MG inadmissible: ",
          "replications whose converged MG fit fails lavaan's post.check ",
          "(e.g. a non-positive-definite latent covariance matrix in a group ",
          "of 16 cases at N = 96), still used; MG not converged: excluded ",
          "(NA). Blank: not recorded."
        )
      ) |>
      save_both(out_dir, "table4-power")
  }

  # ---- Table 5: cut points, Simulation II ------------------------------------
  sub <- long[
    long$study %in% "II" & long$covariate_level %in% c("continuous", "ordinal"),
  ]
  for (noise in c(FALSE, TRUE)) {
    cells <- sub[sub$noise == noise, ]
    if (nrow(cells) > 0) {
      cells$R <- cells$cut_n
      cells$bias <- with_se(cells$cut_bias, cells$cut_bias_se, 3)
      cells$SD <- with_se(cells$cut_sd, cells$cut_sd_se, 3)
      cells$RMSE <- with_se(cells$cut_rmse, cells$cut_rmse_se, 3)
      method_wide(cells, sim2_rows, c("R", "bias", "SD", "RMSE")) |>
        tt(
          caption = paste0(
            "Simulation II: cut-point bias, SD and RMSE (Monte Carlo SE), ",
            "estimated minus true, in covariate units (continuous) or level ",
            "numbers (ordinal); R: replications with a root split on the ",
            "informative covariate. ",
            if (noise) {
              "Secondary: cells with a noise covariate."
            } else {
              "Primary: cells without noise (paper Table 5)."
            }
          )
        ) |>
        group_methods(n_rows = length(sim2_rows), n_columns = 4) |>
        save_both(
          out_dir,
          if (noise) "table5b-cutpoints-noise" else "table5-cutpoints"
        )
    }
  }

  # ---- Table 6: adjusted Rand index, Simulation II ---------------------------
  sub <- long[long$study == "II", ]
  if (nrow(sub) > 0) {
    sub$cell <- with_se(sub$ari, sub$ari_se, 3)
    method_wide(sub, sim2_rows, "cell") |>
      tt(
        caption = paste0(
          "Simulation II: mean adjusted Rand index of the leaves against the ",
          "true groups (Monte Carlo SE); root-only trees count as 0."
        )
      ) |>
      save_both(out_dir, "table6-ari")
  }

  # ---- Table 7: focus parameters, Simulation III -----------------------------
  sub <- long[long$study == "III", ]
  if (nrow(sub) > 0) {
    sub$cell <- with_se(sub$split, sub$split_se, 1)
    method_wide(sub, c("focus", "N"), "cell") |>
      tt(
        caption = paste0(
          "Simulation III: trees with a root split in percent (Monte Carlo ",
          "SE). Focus on the measurement model is a type I error rate; the ",
          "other rows are power."
        )
      ) |>
      save_both(out_dir, "table7-focus")
  }

  # ---- Table 8: global equality constraints, Simulation IV -------------------
  sub <- long[long$study == "IV", ]
  if (nrow(sub) > 0) {
    sub$cell <- with_se(sub$split, sub$split_se, 1)
    method_wide(sub, c("difference", "constraint", "N"), "cell") |>
      tt(
        caption = paste0(
          "Simulation IV: trees with a root split in percent (Monte Carlo ",
          "SE) under global equality constraints."
        )
      ) |>
      save_both(out_dir, "table8-constraints")
  }

  # ---- Table 9: ties, p-value floor and failures -----------------------------
  if (nrow(long) > 0) {
    pooled <- split(long, list(long$study, long$N, long$method), drop = TRUE) |>
      lapply(pool_diagnostics) |>
      do.call(what = rbind)
    pooled <- pooled[
      order(
        match(pooled$study, unique(long$study)),
        pooled$N,
        match(pooled$method, method_labels)
      ),
    ]
    pooled[c(
      "study",
      "N",
      "method",
      "ties_root",
      "ties_root_sig",
      "ties_any",
      "ties_any_sig",
      "ties_root_size",
      "ties_changed",
      "p_floor",
      "asy_lr",
      "asy_lr_nodes",
      "failed_nodes",
      "failed_any",
      "failed_split",
      "failed_root",
      "errors"
    )] |>
      stats::setNames(c(
        "Study",
        "N",
        "Method",
        "Tie at root (percent)",
        "Tie at significant root (percent)",
        "Tie at any node (percent)",
        "Tie at any significant node (percent)",
        "Covariates per root tie",
        "Splits changed by tie-break",
        "Root p at 1/(B+1) (percent)",
        "Asymptotic LR refit at root (percent)",
        "Asymptotic LR refits (nodes)",
        "Failed node fits",
        "Trees with a failed node fit (percent)",
        "Failed node fits that split",
        "Failed root fits",
        "Redrawn replications"
      )) |>
      tt(
        caption = paste0(
          "Diagnostics per study, N and method, pooled over conditions ",
          "(Simulation V: over mu). Ties: ",
          "covariates tied at the best permutation p, broken by the larger ",
          "statistic; significant: Bonferroni p at most alpha. Changed: the ",
          "larger-statistic rule chose another covariate than the first tied ",
          "one in column order. Asymptotic LR refit: the score p was 0, so ",
          "semtree refitted the children and used a likelihood-ratio p. ",
          "Failed node fits: node models that are missing, did not converge ",
          "or are inadmissible; semtree's score path does not check ",
          "convergence or admissibility, so such nodes are still tested and ",
          "can split. In Simulation V the forced root split's children are ",
          "fitted but never tested (max.depth = 1), so its failed node fits ",
          "are untested children (they do not affect selection); for ",
          "Simulation V the failed root fits are the relevant count. ",
          "Redrawn replications: template fits that failed to converge or ",
          "were inadmissible (SimDesign errors; shared by the methods); at ",
          "N = 96 and in Simulation V (N = 100) these are almost all LGCM ",
          "templates. Blank: not recorded in that run."
        )
      ) |>
      save_both(out_dir, "table9-diagnostics")
  }

  # ---- Table 10: asymptotic LR refits by cell, Simulation II -----------------
  sub <- long[long$study == "II" & long$method == "asymptotic", ]
  if (nrow(sub) > 0) {
    sub <- sub[order_rows(sub[sim2_rows]), ]
    sub$asy_lr <- formatC(sub$asy_lr, format = "f", digits = 1)
    sub[c(sim2_rows, "asy_lr", "asy_lr_nodes")] |>
      stats::setNames(c(
        sim2_rows,
        "Root LR refit (percent)",
        "LR refits (nodes)"
      )) |>
      tt(
        caption = paste0(
          "Simulation II, asymptotic test: replications whose root score p ",
          "was 0, in percent, and the number of nodes where this happened. ",
          "semtree then refits the two children at the chosen cut and ",
          "replaces the score p by a likelihood-ratio p (df = all ",
          "parameters); the LR also decides between covariates with p = 0."
        )
      ) |>
      save_both(out_dir, "table10-asymptotic-lr")
  }

  # ---- Table 11: SimDesign errors and warnings -------------------------------
  # merge_results() and collect.R carry them as attributes
  for (type in c("errors", "warnings")) {
    sub <- (attr(raw, type) %||% SimDesign::SimExtract(raw, type)) |>
      as.data.frame()
    messages <- setdiff(names(sub), design_columns)
    counts <- sub[messages] |> as.matrix() |> rowSums(na.rm = TRUE)
    sub <- sub[counts > 0, , drop = FALSE]
    sub[] <- lapply(sub, \(x) ifelse(is.na(x), "", as.character(x)))
    if (nrow(sub) > 0 && length(messages) > 0) {
      sub[c(intersect(design_columns, names(sub)), messages)] |>
        tt(
          caption = paste0(
            "SimDesign ",
            type,
            " per condition (counts); errors are replications that were ",
            "redrawn. Simulation V grows its trees with alpha = 1 (forced ",
            "split), so semtree's warning about permutation ties at a node ",
            "that can split fires for every tie there: these warnings are ",
            "expected and harmless (ties are counted from the trees, Table 9)."
          )
        ) |>
        save_both(out_dir, paste0("table11-", type))
    }
  }

  # ---- Simulation V: Hothorn et al. (2006), Table 1 and Figure 4 -------------
  sim5 <- long[long$study %in% "V", ]
  null <- sim5[sim5$mu %in% 0, ]
  if (nrow(null) > 0) {
    selection_table(null) |> save_both(out_dir, "table12-selection")
    calibration_table(null) |> save_both(out_dir, "table13-calibration")
  }
  if (nrow(sim5) > 0) {
    hothorn_power_table(sim5) |> save_both(out_dir, "table14-hothorn-power")
  }
}

# ---- Simulation V tables -----------------------------------------------------

hothorn_covariate_labels <- c(
  "X1 ~ U[0,1]",
  "X2 ~ U[0,1]",
  "X3 ~ U[0,1]",
  "X4 ~ U[0,1] (complete; Hothorn: 25% missing)",
  "X5 ~ U[0,1], one digit (11 values, ties)",
  "X6 binary factor"
)

# Table 12 (Hothorn's Table 1): P(select Xj) of the forced root split with
# simultaneous 95 percent Goodman intervals per method, bold where the
# interval excludes 1/6; footer rows with R and the checks of the design
selection_table <- function(null) {
  proportion <- function(x) formatC(x / 100, format = "f", digits = 3)
  body <- data.frame(Covariate = hothorn_covariate_labels)
  excludes <- list()
  for (method in sim_methods) {
    row <- null[null$method == method, ]
    estimate <- unlist(row[paste0("select_X", 1:6)])
    lower <- unlist(row[paste0("select_X", 1:6, "_lower")])
    upper <- unlist(row[paste0("select_X", 1:6, "_upper")])
    body[[paste0("Estimate (", method, ")")]] <- proportion(estimate)
    body[[paste0("95% CI (", method, ")")]] <- paste0(
      "(",
      proportion(lower),
      ", ",
      proportion(upper),
      ")"
    )
    excludes[[method]] <- which(lower > 100 / 6 | upper < 100 / 6)
  }
  footer <- c(
    "Replications R",
    "Forced root split (percent)",
    "Goodness of fit to 1/6, p (df = 5)",
    "Type I error at .05, Bonferroni (percent, MCSE)",
    "Tie at the root (percent)",
    "Template redraws"
  )
  footer_rows <- data.frame(Covariate = footer)
  for (method in sim_methods) {
    row <- null[null$method == method, ]
    footer_rows[[paste0("Estimate (", method, ")")]] <- c(
      format(sum(unlist(row[paste0("sel_n_", 1:6)]))),
      formatC(row$split, format = "f", digits = 1),
      formatC(row$gof_p, format = "f", digits = 3),
      with_se(row$root_sig, row$root_sig_se, 2),
      formatC(row$ties_root, format = "f", digits = 2),
      format(row$errors %||% 0)
    )
    footer_rows[[paste0("95% CI (", method, ")")]] <- ""
  }
  table <- rbind(body, footer_rows) |>
    stats::setNames(c("Covariate", rep(c("Estimate", "95% CI"), 3))) |>
    tt(
      caption = paste0(
        "Simulation V (Hothorn, Hornik & Zeileis 2006, Table 1, with the ",
        "LGCM): probability that the forced root split selects each of six ",
        "mutually independent covariates under the null (mu = 0), with ",
        "simultaneous 95 percent Goodman (1965) intervals; unbiased ",
        "selection is 1/6 = 0.167, bold where the interval excludes it. ",
        "n = 100; root split forced with alpha = 1 and max.depth = 1; ",
        "Bonferroni over k = 6. Tests per covariate: asymptotic maxLM ",
        "(strucchange supLM, from = .15) for X1-X4, maxLM on a numeric ",
        "covariate with tie runs for X5, LM (chi-square, 6 df) for X6; ",
        "permutation: libcoin maxstat (X1-X5) or coin independence test ",
        "(X6) with the quadratic or maximum statistic, B = ",
        format(null$nresample[1] %||% NA),
        " Monte Carlo resamples. Footer: forced ",
        "split rate (must be 100), chi-square test of the six counts ",
        "against 1/6, the alpha = .05 decision of the same trees, ties at ",
        "the best permutation p, and redrawn templates."
      )
    ) |>
    group_methods(n_rows = 1, n_columns = 2)
  for (k in seq_along(sim_methods)) {
    rows <- excludes[[sim_methods[k]]]
    if (length(rows) > 0) {
      table <- style_tt(table, i = rows, j = 1 + 2 * k - 1 + 0:1, bold = TRUE)
    }
  }
  table
}

# Table 13: calibration of each covariate's own null p-value (single-
# covariate trees, mu = 0): P(p <= .05), P(p <= .5), mean p and the KS
# distance to U(0, 1); footer: forced selections that are not the argmin
calibration_table <- function(null) {
  statistics <- c("pcov_rej05_", "pcov_le50_", "pcov_mean_", "pcov_ks_")
  digits <- c(1, 1, 3, 3)
  body <- data.frame(
    Covariate = c(hothorn_covariate_labels, "Argmin mismatches")
  )
  for (method in sim_methods) {
    row <- null[null$method == method, ]
    for (k in seq_along(statistics)) {
      values <- unlist(row[paste0(statistics[k], 1:6)])
      footer <- if (k == 1) blank_na(row$argmin_mismatch) else ""
      body[[paste0(statistics[k], method)]] <- c(
        formatC(values, format = "f", digits = digits[k]),
        footer
      )
    }
  }
  body |>
    stats::setNames(c(
      "Covariate",
      rep(c("P(p <= .05)", "P(p <= .5)", "Mean p", "KS D"), 3)
    )) |>
    tt(
      caption = paste0(
        "Simulation V, mu = 0: calibration of each covariate's own null ",
        "p-value, from a tree on the four indicators and that covariate only ",
        "(alpha = 0, max.depth = 1, so the p is raw). Calibrated: 5 and 50 ",
        "percent, mean 0.5, KS D near 0 (about 1.36 / sqrt(R) is the 95 ",
        "percent critical value). A forced split selects the covariate ",
        "with the smallest p, so selection is unbiased only if the six null ",
        "distributions agree. Argmin mismatches: forced selections that are ",
        "not the covariate with the smallest of these p-values; 0 is ",
        "required for the asymptotic test (deterministic p-values), while ",
        "the permutation p-values are fresh resamples, so mismatches there ",
        "are expected."
      )
    ) |>
    group_methods(n_rows = 1, n_columns = 4)
}

# Table 14 (Hothorn's Figure 4): power and P(X6 | root split) by mu
hothorn_power_table <- function(sim5) {
  sim5 <- sim5[order(sim5$mu, match(sim5$method, sim_methods)), ]
  paired <- ifelse(
    sim5$method == "asymptotic",
    "",
    paste0(
      with_se(sim5$diff_root_sig, sim5$diff_se_root_sig, 1),
      "; ",
      sim5$n10_root_sig,
      "/",
      sim5$n01_root_sig
    )
  )
  data.frame(
    mu = formatC(sim5$mu, format = "f", digits = 2),
    range = ifelse(sim5$mu <= 1, "Hothorn", "extended"),
    method = method_labels[as.character(sim5$method)],
    R = sim5$replications,
    power = with_se(sim5$root_sig, sim5$root_sig_se, 1),
    given = with_se(sim5$given_sig, sim5$given_sig_se, 1),
    n_split = blank_na(sim5$given_sig_n),
    forced = with_se(sim5$informative_root, sim5$informative_root_se, 1),
    paired = paired
  ) |>
    stats::setNames(c(
      "mu",
      "Range",
      "Method",
      "R",
      "Power (percent)",
      "P(X6 | root split) (percent)",
      "Root splits",
      "Forced split on X6 (percent)",
      "Power, permutation minus asymptotic; n10/n01"
    )) |>
    tt(
      caption = paste0(
        "Simulation V (Hothorn et al. 2006, Figure 4, with the LGCM): the ",
        "cases with X6 = 1 have the slope mean shifted by mu SDs of the ",
        "latent slope factor (0.967 mu raw points per year). Power: ",
        "Bonferroni p of the root at most .05 (Monte Carlo SE); at mu = 0 ",
        "this is the type I error. P(X6 | root split): the split is on X6, ",
        "among the replications with a root split (MCSE sqrt(p (1 - p) / ",
        "root splits)). Forced split on X6: the alpha = 1 tree selects X6. ",
        "Paired differences in percentage points against the asymptotic ",
        "test on the same data. Range: Hothorn's mu <= 1, or the extension ",
        "to 2."
      )
    )
}

# ---- helpers -----------------------------------------------------------------

# Rows: design columns; columns: `columns` once per method, in method order.
# summary_long() stacks the methods in the same condition order, so the
# methods' rows line up by position.
method_wide <- function(long, rows, columns) {
  parts <- split(long, long$method)
  wide <- parts[["asymptotic"]][rows]
  for (method in sim_methods) {
    values <- parts[[method]][columns]
    names(values) <- if (length(columns) == 1) {
      method_labels[[method]]
    } else {
      paste0(columns, " (", method, ")")
    }
    wide <- cbind(wide, values)
  }
  wide[order_rows(wide[rows]), , drop = FALSE] |>
    (\(x) {
      rownames(x) <- NULL
      x
    })()
}

# order of the Design (first appearance of each level), not alphabetical;
# numeric keys (N, mu) sort numerically, so N = 96 comes first
order_rows <- function(keys) {
  keys |>
    lapply(\(key) if (is.numeric(key)) key else match(key, unique(key))) |>
    unname() |>
    do.call(what = order)
}

# one row of Table 9: rates averaged over the conditions of a study (equal
# replications per condition, so this is the pooled percentage), counts
# summed; formatted for the table
pool_diagnostics <- function(cells) {
  percent <- function(x) {
    value <- mean_or_na(x)
    if (is.na(value)) "" else formatC(value, format = "f", digits = 1)
  }
  size <- mean_or_na(cells$ties_root_size)
  data.frame(
    study = cells$study[1],
    N = cells$N[1],
    method = method_labels[[as.character(cells$method[1])]],
    ties_root = percent(cells$ties_root),
    ties_root_sig = percent(cells$ties_root_sig),
    ties_any = percent(cells$ties_any),
    ties_any_sig = percent(cells$ties_any_sig),
    ties_root_size = if (is.na(size)) {
      ""
    } else {
      formatC(size, format = "f", digits = 2)
    },
    ties_changed = sum(cells$ties_changed),
    p_floor = percent(cells$p_floor),
    asy_lr = percent(cells$asy_lr),
    asy_lr_nodes = sum_or_blank(cells$asy_lr_nodes),
    failed_nodes = sum(cells$failed_nodes),
    failed_any = percent(cells$failed_any),
    failed_split = sum(cells$failed_split),
    failed_root = sum_or_blank(cells$failed_root),
    errors = sum(cells$errors %||% 0, na.rm = TRUE)
  )
}

# counts for tables, NA blank
blank_na <- function(x) ifelse(is.na(x), "", trimws(format(x)))

# NA (an outcome only the asymptotic test has) stays blank in Table 9
sum_or_blank <- function(x) {
  if (all(is.na(x))) "" else format(sum(x, na.rm = TRUE))
}

# "N = 504, n_noise = 1, ..." from the non-missing design columns
condition_label <- function(design) {
  design$study <- NULL
  apply(design, 1, \(row) {
    row <- row[!is.na(row)]
    paste(paste0(names(row), " = ", trimws(row)), collapse = ", ")
  })
}

# bold the method cells whose rate lies inside [lower, upper]; `values` is
# the numeric twin of the table (method_wide() of the rate), same row order
bold_inside <- function(table, values, interval, n_rows) {
  for (k in seq_along(sim_methods)) {
    rate <- values[[n_rows + k]]
    inside <- which(rate >= interval[1] & rate <= interval[2])
    if (length(inside) > 0) {
      table <- style_tt(table, i = inside, j = n_rows + k, bold = TRUE)
    }
  }
  table
}

# one spanning header per method over its `n_columns` columns
group_methods <- function(table, n_rows, n_columns) {
  spans <- seq_along(sim_methods) |>
    lapply(\(k) n_rows + (k - 1) * n_columns + seq_len(n_columns)) |>
    stats::setNames(method_labels[sim_methods])
  group_tt(table, j = spans)
}

# escape = TRUE escapes LaTeX (e.g. "_" in design names, warning texts) and
# HTML special characters in headers, cells and the caption
save_both <- function(table, dir, name) {
  table <- format_tt(table, escape = TRUE)
  save_tt(table, file.path(dir, paste0(name, ".html")), overwrite = TRUE)
  save_tt(table, file.path(dir, paste0(name, ".tex")), overwrite = TRUE)
  invisible(table)
}

# ---- run ---------------------------------------------------------------------

readRDS(input) |> make_tables(out_dir)
