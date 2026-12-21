# Figures of the replication (ggplot2), saved as PDF and PNG. Run from the
# repository root:
#   Rscript simulation/figures.R [results.rds] [output directory]
# Defaults: the pilot (simulation/results/pilot-all-summary.rds if stage
# pilot_added has run, else pilot-summary.rds) and
# simulation/results/figures.

library(ggplot2)
source("simulation/sim-results.R")

args <- commandArgs(trailingOnly = TRUE)
input <- if (is.na(args[1])) default_input() else args[1]
out_dir <- if (is.na(args[2])) "simulation/results/figures" else args[2]
theme_set(theme_bw() + theme(legend.position = "bottom"))

make_figures <- function(raw, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  long <- summary_long(raw) |> design_factors()
  dodge <- position_dodge(width = 0.5)

  # ---- Simulation I: type I error with the nominal Monte Carlo band ----------
  sub <- long[long$study == "I", ]
  if (nrow(sub) > 0) {
    interval <- nominal_interval(max(sub$replications))
    (ggplot(sub, aes(n_noise, split, colour = method)) +
      annotate(
        "rect",
        xmin = -Inf,
        xmax = Inf,
        ymin = interval[1],
        ymax = interval[2],
        alpha = 0.15
      ) +
      geom_hline(yintercept = 5, linetype = "dashed") +
      geom_pointrange(
        aes(
          ymin = pmax(split - 1.96 * split_se, 0),
          ymax = pmin(split + 1.96 * split_se, 100)
        ),
        position = dodge
      ) +
      facet_grid(noise_level ~ N, labeller = label_both) +
      scale_x_continuous(breaks = c(1, 3, 5)) +
      method_colours() +
      labs(
        x = "Number of noise variables",
        y = "Type I error rate (percent)",
        caption = "Grey band: 95 percent Monte Carlo interval around 5 percent"
      )) |>
      save_both(out_dir, "fig1-type1", height = 7, width = 10)
  }

  # ---- Simulation II: power against N, by cut-point location -----------------
  sub <- long[long$study == "II", ]
  if (nrow(sub) > 0) {
    mg <- sub[sub$method == "asymptotic", ]
    mg$method <- "mg"
    mg$informative_any <- mg$mg_power
    mg$informative_any_se <- mg$mg_power_se
    columns <- c(
      "N",
      "cut_location",
      "covariate_level",
      "effect",
      "noise",
      "method",
      "informative_any",
      "informative_any_se"
    )
    power <- rbind(
      transform(sub[columns], method = as.character(method)),
      mg[columns]
    )
    power$method <- factor(power$method, levels = c(sim_methods, "mg"))
    power$noise <- ifelse(power$noise, "with noise", "no noise")
    (ggplot(
      power,
      aes(
        N,
        informative_any,
        colour = method,
        linetype = noise,
        group = interaction(method, noise)
      )
    ) +
      # dodged and translucent, so coinciding methods (and MG, drawn last)
      # stay visible
      geom_line(position = position_dodge(width = 80), alpha = 0.8) +
      geom_point(position = position_dodge(width = 80), alpha = 0.8) +
      facet_grid(
        covariate_level + effect ~ cut_location,
        labeller = labeller(cut_location = label_both)
      ) +
      scale_x_continuous(breaks = c(96, 504, 1008)) +
      method_colours(with_mg = TRUE) +
      labs(x = "N", y = "Power (percent)", linetype = NULL)) |>
      save_both(out_dir, "fig2-power", height = 10, width = 9)
  }

  # ---- Simulation II: cut-point RMSE (continuous and ordinal, no noise) ------
  sub <- long[
    long$study %in%
      "II" &
      long$covariate_level %in% c("continuous", "ordinal") &
      long$noise %in% FALSE &
      !is.na(long$cut_rmse),
  ]
  if (nrow(sub) > 0) {
    (ggplot(sub, aes(cut_location, cut_rmse, colour = method)) +
      geom_pointrange(
        aes(
          ymin = cut_rmse - 1.96 * cut_rmse_se,
          ymax = cut_rmse + 1.96 * cut_rmse_se
        ),
        position = dodge,
        na.rm = TRUE
      ) +
      facet_grid(
        covariate_level ~ effect + N,
        scales = "free_y",
        labeller = labeller(N = label_both)
      ) +
      method_colours() +
      labs(
        x = "Cut-point location",
        y = "RMSE of the cut point (covariate units or levels)"
      )) |>
      save_both(out_dir, "fig3-cutpoints", width = 12)
  }

  # ---- Simulation II: adjusted Rand index ------------------------------------
  sub <- long[long$study == "II", ]
  if (nrow(sub) > 0) {
    sub$noise <- ifelse(sub$noise, "with noise", "no noise")
    (ggplot(sub, aes(cut_location, ari, colour = method)) +
      geom_pointrange(
        aes(ymin = ari - 1.96 * ari_se, ymax = ari + 1.96 * ari_se),
        position = dodge,
        na.rm = TRUE
      ) +
      facet_grid(
        covariate_level + effect ~ N + noise,
        labeller = labeller(N = label_both)
      ) +
      method_colours() +
      labs(x = "Cut-point location", y = "Mean adjusted Rand index")) |>
      save_both(out_dir, "fig4-ari", height = 10, width = 12)
  }

  # ---- runtime per tree, all studies (stored replications) -------------------
  sub <- replications_long(raw)
  if (NROW(sub) > 0) {
    (ggplot(sub, aes(method, seconds, fill = method)) +
      geom_boxplot(outlier.size = 0.5) +
      scale_y_log10() +
      facet_wrap(~ study + N, labeller = label_both, nrow = 2) +
      method_colours(aesthetic = "fill") +
      labs(x = NULL, y = "Seconds per semtree() call (log scale)") +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())) |>
      save_both(out_dir, "fig5-runtime", height = 6, width = 11)
  }

  # ---- Simulation V: selection probabilities under the null ------------------
  null <- long[long$study %in% "V" & long$mu %in% 0, ]
  if (nrow(null) > 0) {
    selection <- seq_len(6) |>
      lapply(\(j) {
        data.frame(
          covariate = paste0("X", j),
          method = null$method,
          estimate = null[[paste0("select_X", j)]] / 100,
          lower = null[[paste0("select_X", j, "_lower")]] / 100,
          upper = null[[paste0("select_X", j, "_upper")]] / 100
        )
      }) |>
      do.call(what = rbind)
    (ggplot(selection, aes(covariate, estimate, colour = method)) +
      geom_hline(yintercept = 1 / 6, linetype = "dashed") +
      geom_pointrange(aes(ymin = lower, ymax = upper), position = dodge) +
      method_colours() +
      labs(
        x = NULL,
        y = "P(select covariate), forced root split",
        caption = paste0(
          "mu = 0, n = 100, R = ",
          max(null$replications),
          ". Bars: simultaneous 95 percent Goodman intervals; dashed: 1/6.\n",
          "X1-X4 continuous, X5 one digit (ties), X6 binary."
        )
      )) |>
      save_both(out_dir, "fig6-selection", height = 5)
  }

  # ---- Simulation V: power and P(X6 | root split) against mu -----------------
  sim5 <- long[long$study %in% "V", ]
  if (nrow(sim5) > 0) {
    panels <- c("Power (root split at .05)", "P(X6 | root split)")
    curves <- rbind(
      data.frame(
        panel = panels[1],
        mu = sim5$mu,
        method = sim5$method,
        estimate = sim5$root_sig / 100,
        se = sim5$root_sig_se / 100
      ),
      data.frame(
        panel = panels[2],
        mu = sim5$mu,
        method = sim5$method,
        estimate = sim5$given_sig / 100,
        se = sim5$given_sig_se / 100
      )
    )
    curves$panel <- factor(curves$panel, levels = panels)
    nominal <- data.frame(panel = factor(panels[1], levels = panels), y = 0.05)
    step <- position_dodge(width = 0.04)
    (ggplot(curves, aes(mu, estimate, colour = method)) +
      annotate(
        "rect",
        xmin = -Inf,
        xmax = 1,
        ymin = -Inf,
        ymax = Inf,
        alpha = 0.08
      ) +
      geom_hline(data = nominal, aes(yintercept = y), linetype = "dotted") +
      geom_line(position = step, na.rm = TRUE) +
      geom_point(position = step, na.rm = TRUE) +
      geom_errorbar(
        aes(
          ymin = pmax(estimate - 1.96 * se, 0),
          ymax = pmin(estimate + 1.96 * se, 1)
        ),
        width = 0,
        position = step,
        na.rm = TRUE
      ) +
      facet_wrap(~panel, nrow = 1) +
      coord_cartesian(ylim = c(0, 1)) +
      method_colours() +
      labs(
        x = "mu (SD of slope factor; 0.967 mu raw points/year)",
        y = "Probability",
        caption = paste0(
          "Shaded: Hothorn's range mu <= 1. Bars: 1.96 Monte Carlo SE. ",
          "Dotted: alpha = .05."
        )
      )) |>
      save_both(out_dir, "fig7-hothorn-power", height = 5, width = 10)
  }

  # ---- Simulation V: calibration of the single-covariate null p-values -------
  stored <- replications_long(raw)
  stored <- stored[stored$study %in% "V" & stored$mu %in% 0, ]
  if (NROW(stored) > 0) {
    types <- c(rep("X1-X4 (continuous)", 4), "X5 (ties)", "X6 (binary)")
    grid <- seq(0, 1, by = 0.005)
    deviation <- seq_len(6) |>
      lapply(\(j) {
        data.frame(
          type = types[j],
          method = stored$method,
          p = stored[[paste0("p_cov", j)]]
        )
      }) |>
      do.call(what = rbind)
    deviation <- deviation[!is.na(deviation$p), ]
    deviation <- split(deviation, list(deviation$type, deviation$method)) |>
      lapply(\(cell) {
        if (nrow(cell) == 0) {
          return(NULL)
        }
        data.frame(
          type = cell$type[1],
          method = cell$method[1],
          p = grid,
          deviation = stats::ecdf(cell$p)(grid) - grid
        )
      }) |>
      do.call(what = rbind)
    if (NROW(deviation) > 0) {
      (ggplot(deviation, aes(p, deviation, colour = method)) +
        geom_hline(yintercept = 0, linetype = "dashed") +
        geom_line() +
        facet_grid(method ~ type, labeller = labeller(method = method_labels)) +
        method_colours() +
        labs(
          x = "p",
          y = "ECDF(p) - p",
          caption = paste0(
            "Single-covariate trees, mu = 0, n = 100; above 0: liberal ",
            "(too many small p), below 0: conservative."
          )
        )) |>
        save_both(out_dir, "fig8-pvalues", height = 7, width = 10)
    }
  }
}

# ---- helpers -----------------------------------------------------------------

method_colours <- function(aesthetic = "colour", with_mg = FALSE) {
  values <- c(
    asymptotic = "#1b9e77",
    quadratic = "#d95f02",
    maximum = "#7570b3"
  )
  labels <- method_labels
  if (with_mg) {
    values <- c(values, mg = "grey40")
    labels <- c(labels, mg = "MG (known groups)")
  }
  scale_discrete_manual(
    aesthetics = aesthetic,
    values = values,
    labels = labels,
    name = NULL
  )
}

save_both <- function(plot, dir, name, width = 8, height = 6) {
  for (ext in c(".pdf", ".png")) {
    ggsave(
      file.path(dir, paste0(name, ext)),
      plot,
      width = width,
      height = height,
      dpi = 150
    )
  }
  invisible(plot)
}

# ---- run ---------------------------------------------------------------------

readRDS(input) |> make_figures(out_dir)
