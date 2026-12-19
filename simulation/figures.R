# Figures of the replication (ggplot2), saved as PDF and PNG. Run from the
# repository root:
#   Rscript simulation/figures.R [results.rds] [output directory]
# Defaults: the pilot (simulation/results/pilot-summary.rds) and
# simulation/results/figures.

library(ggplot2)
source("simulation/sim-results.R")

args <- commandArgs(trailingOnly = TRUE)
input <- if (is.na(args[1])) "simulation/results/pilot-summary.rds" else args[1]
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
        aes(ymin = split - 1.96 * split_se, ymax = split + 1.96 * split_se),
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
      save_both(out_dir, "fig1-type1", height = 7)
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
      scale_x_continuous(breaks = c(504, 1008)) +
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
      save_both(out_dir, "fig3-cutpoints", width = 9)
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
      save_both(out_dir, "fig4-ari", height = 10, width = 10)
  }

  # ---- runtime per tree, all studies (stored replications) -------------------
  sub <- replications_long(raw)
  if (NROW(sub) > 0) {
    (ggplot(sub, aes(method, seconds, fill = method)) +
      geom_boxplot(outlier.size = 0.5) +
      scale_y_log10() +
      facet_wrap(~study, labeller = label_both, nrow = 1) +
      method_colours(aesthetic = "fill") +
      labs(x = NULL, y = "Seconds per semtree() call (log scale)") +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())) |>
      save_both(out_dir, "fig5-runtime", height = 5)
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
