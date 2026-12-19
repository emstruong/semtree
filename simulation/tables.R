# Tables of the replication, as HTML and LaTeX (tinytable), numbered after
# the paper's tables. Run from the repository root:
#   Rscript simulation/tables.R [results.rds] [output directory]
# Defaults: the pilot (simulation/results/pilot-summary.rds) and
# simulation/results/tables. For the HPC run use
# simulation/results/sim-results.rds.

library(tinytable)
source("simulation/sim-results.R")

args <- commandArgs(trailingOnly = TRUE)
input <- if (is.na(args[1])) "simulation/results/pilot-summary.rds" else args[1]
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
      (sub$study %in% c("III", "IV") & sub$outcome == "split"),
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
          "(I, III, IV) or informative covariate split at any node (II)."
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
    wide[["MG (known groups)"]] <- with_se(mg$mg_power, mg$mg_power_se, 1)[
      order_rows(mg[sim2_rows])
    ]
    wide |>
      tt(
        caption = paste0(
          "Simulation II: power in percent (Monte Carlo SE), informative ",
          "covariate split at any node. MG: likelihood-ratio test of the ",
          "two-group model with the true groups."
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
    method_wide(sub, "focus", "cell") |>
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
    method_wide(sub, c("difference", "constraint"), "cell") |>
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
    pooled <- split(long, list(long$study, long$method), drop = TRUE) |>
      lapply(pool_diagnostics) |>
      do.call(what = rbind)
    pooled <- pooled[order(pooled$study), ]
    pooled[c(
      "study",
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
      "failed_split",
      "errors"
    )] |>
      stats::setNames(c(
        "Study",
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
        "Failed node fits that split",
        "Redrawn replications"
      )) |>
      tt(
        caption = paste0(
          "Diagnostics per study and method, pooled over conditions. Ties: ",
          "covariates tied at the best permutation p, broken by the larger ",
          "statistic; significant: Bonferroni p at most alpha. Changed: the ",
          "larger-statistic rule chose another covariate than the first tied ",
          "one in column order. Asymptotic LR refit: the score p was 0, so ",
          "semtree refitted the children and used a likelihood-ratio p. ",
          "Failed node fits: node models that are missing, did not converge ",
          "or are inadmissible; semtree's score path does not check ",
          "convergence or admissibility, so such nodes are still tested and ",
          "can split. Redrawn replications: template fits that failed ",
          "(SimDesign errors; shared by the methods)."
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
  for (type in c("errors", "warnings")) {
    sub <- SimDesign::SimExtract(raw, type) |> as.data.frame()
    messages <- setdiff(names(sub), design_columns)
    if (nrow(sub) > 0 && length(messages) > 0) {
      sub[c(intersect(design_columns, names(sub)), messages)] |>
        tt(
          caption = paste0(
            "SimDesign ",
            type,
            " per condition (counts); errors are replications that were ",
            "redrawn."
          )
        ) |>
        save_both(out_dir, paste0("table11-", type))
    }
  }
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

# order of the Design (first appearance of each level), not alphabetical
order_rows <- function(keys) {
  keys |>
    lapply(\(key) match(key, unique(key))) |>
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
    failed_split = sum(cells$failed_split),
    errors = sum(cells$errors %||% 0, na.rm = TRUE)
  )
}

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
