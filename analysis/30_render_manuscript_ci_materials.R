#!/usr/bin/env Rscript

# Render the uncertainty material used in the private manuscript.  This script
# only reads the retained point summaries and the completed bootstrap ledger;
# it never fits or re-simulates a model.  Its two figures show the point
# correlation above the diagonal and the matching conditional percentile
# interval below it.  The table fragments use the same ledger.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L || !identical(args[[1L]], "--output-dir")) {
  stop("Usage: Rscript analysis/30_render_manuscript_ci_materials.R --output-dir DIRECTORY", call. = FALSE)
}

root <- normalizePath(getwd(), mustWork = TRUE)
output_dir <- args[[2L]]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(ggplot2))

red_intervals <- utils::read.csv(
  file.path(root, "analysis", "results", "bootstrap", "campaign-available-response-20260921-final",
            "interval_summary.csv"), stringsAsFactors = FALSE
)
dog_intervals <- utils::read.csv(
  file.path(root, "analysis", "results", "dogs_interval_summary.csv"), stringsAsFactors = FALSE
)
dog_intervals <- dog_intervals[dog_intervals$dataset == "dogs", , drop = FALSE]
interval_columns <- c("dataset", "metric", "tier", "trait_row", "trait_col", "lower_95", "median", "upper_95", "stable")
intervals <- rbind(red_intervals[, interval_columns], dog_intervals[, interval_columns])

specifications <- list(
  red_knots = list(
    traits = c("mass", "gizzard", "BMR_W", "exploration"),
    labels = c(mass = "Body mass", gizzard = "Gizzard mass",
               BMR_W = "Basal metabolic rate", exploration = "Exploration"),
    table_file = "knots-ci-rows.tex",
    figure_file = "figure2-redknots.pdf"
  ),
  dogs = list(
    traits = c("score_trainability", "score_chasing", "score_excitability",
               "score_attachment_attention_seeking"),
    labels = c(score_trainability = "Trainability", score_chasing = "Chasing",
               score_excitability = "Excitability",
               score_attachment_attention_seeking = "Attachment/attention seeking"),
    table_file = "dogs-ci-rows.tex",
    figure_file = "figure3-dogs.pdf"
  )
)

palette <- c(low = "#0072B2", mid = "#F7F7F7", high = "#D55E00")

contrast_colour <- function(estimate) {
  rgb <- grDevices::colorRamp(unname(palette), space = "Lab")(
    pmin(1, pmax(0, (estimate + 1) / 2))
  ) / 255
  linear <- ifelse(rgb <= 0.04045, rgb / 12.92,
                   ((rgb + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * linear[, 1] + 0.7152 * linear[, 2] + 0.0722 * linear[, 3]
  ifelse(1.05 / (lum + .05) > (lum + .05) / .05, "light", "dark")
}

interval_row <- function(dataset, metric, tier, trait) {
  x <- intervals[
    intervals$dataset == dataset & intervals$metric == metric & intervals$tier == tier &
      intervals$trait_row == trait & intervals$trait_col == trait,
    , drop = FALSE
  ]
  if (nrow(x) != 1L) stop("Missing or duplicated diagonal interval: ", dataset, "/", metric, "/", trait, call. = FALSE)
  x
}

round_display <- function(x, digits = 2L) {
  x[abs(x) < 0.5 * 10^(-digits)] <- 0
  sprintf(paste0("%.", digits, "f"), x)
}
latex_cell <- function(point, interval) {
  sprintf("\\shortstack[r]{%.3f\\\\[-0.25ex]{\\scriptsize [%s, %s]}}",
          point, round_display(interval$lower_95[[1L]]), round_display(interval$upper_95[[1L]]))
}

write_table_rows <- function(dataset, spec) {
  points <- utils::read.csv(file.path(root, "analysis", "results", paste0(dataset, "_repeatability.csv")),
                            stringsAsFactors = FALSE)
  points <- points[points$engine == "glmmTMB", , drop = FALSE]
  out <- vapply(spec$traits, function(trait) {
    z <- points[points$trait == trait, , drop = FALSE]
    if (nrow(z) != 1L) stop("Missing point summary for ", dataset, "/", trait, call. = FALSE)
    cells <- c(
      latex_cell(z$between_variance, interval_row(dataset, "covariance", "B", trait)),
      latex_cell(z$within_variance, interval_row(dataset, "covariance", "W", trait)),
      latex_cell(z$repeatability, interval_row(dataset, "repeatability", "B_over_B_plus_W", trait))
    )
    c_points <- utils::read.csv(file.path(root, "analysis", "results", paste0(dataset, "_communalities.csv")),
                                stringsAsFactors = FALSE)
    c_points <- c_points[c_points$engine == "glmmTMB" & c_points$trait == trait, , drop = FALSE]
    for (tier in c("B", "W")) {
      value <- c_points$communality[c_points$tier == tier]
      if (length(value) != 1L) stop("Missing communality point summary for ", dataset, "/", trait, "/", tier, call. = FALSE)
      cells <- c(cells, latex_cell(value, interval_row(dataset, paste0("c2", tier), tier, trait)))
    }
    paste(c(spec$labels[[trait]], cells), collapse = " & ")
  }, character(1))
  macro <- if (identical(dataset, "red_knots")) "knotsCIRows" else "dogsCIRows"
  writeLines(c(
    sprintf("\\newcommand{\\%s}{%%", macro),
    paste0(out, " \\tabularnewline"),
    "}"
  ), file.path(output_dir, spec$table_file))
}

make_correlation_figure <- function(dataset, spec) {
  correlation <- utils::read.csv(file.path(root, "analysis", "results", paste0(dataset, "_correlation.csv")),
                                 stringsAsFactors = FALSE)
  correlation <- correlation[correlation$engine == "glmmTMB" & correlation$tier %in% c("B", "W"), , drop = FALSE]
  correlation$row_index <- match(correlation$trait_row, spec$traits)
  correlation$col_index <- match(correlation$trait_col, spec$traits)
  if (anyNA(correlation$row_index) || anyNA(correlation$col_index)) stop("Unexpected correlation trait", call. = FALSE)

  ix <- intervals[intervals$dataset == dataset & intervals$metric == "correlation" &
                    intervals$tier %in% c("B", "W"),
                  c("tier", "trait_row", "trait_col", "lower_95", "upper_95", "stable")]
  correlation <- merge(correlation, ix, by = c("tier", "trait_row", "trait_col"), all.x = TRUE, sort = FALSE)
  if (anyNA(correlation$lower_95)) stop("Missing correlation interval", call. = FALSE)

  correlation$panel <- ifelse(correlation$tier == "B", "Between individuals", "Within individuals")
  correlation$trait_row <- factor(correlation$trait_row, levels = rev(spec$traits))
  correlation$trait_col <- factor(correlation$trait_col, levels = spec$traits)
  correlation$label <- ifelse(
    correlation$row_index == correlation$col_index, "1.00",
    ifelse(correlation$row_index < correlation$col_index,
           round_display(correlation$estimate),
           paste0("[", round_display(correlation$lower_95), ",\n", round_display(correlation$upper_95), "]"))
  )
  # Diagonal correlation cells are the saturated visual anchors; white labels
  # keep them legible and consistent across the two panels.
  correlation$label_colour <- ifelse(correlation$row_index == correlation$col_index, "light", contrast_colour(correlation$estimate))

  p <- ggplot(correlation, aes(trait_col, trait_row, fill = estimate)) +
    geom_tile(colour = "white", linewidth = .8) +
    geom_text(aes(label = label, colour = label_colour), size = 2.8, lineheight = .88) +
    facet_wrap(~panel, nrow = 1) +
    scale_fill_gradient2(limits = c(-1, 1), low = palette[["low"]], mid = palette[["mid"]],
                         high = palette[["high"]], name = "Correlation") +
    scale_colour_manual(values = c(dark = "#1A1A1A", light = "white"), guide = "none") +
    scale_x_discrete(labels = spec$labels) +
    scale_y_discrete(labels = spec$labels) +
    coord_equal() +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(
      strip.text = element_text(face = "bold", size = 11),
      axis.text.x = element_text(angle = 34, hjust = 1, size = 8.5),
      axis.text.y = element_text(size = 8.5),
      panel.grid = element_blank(),
      panel.spacing = grid::unit(0.65, "lines"),
      legend.position = "bottom",
      legend.key.width = grid::unit(2.0, "lines")
    )
  ggsave(file.path(output_dir, spec$figure_file), p, width = 7.3, height = 4.55)
  ggsave(file.path(output_dir, sub("\\.pdf$", ".png", spec$figure_file)), p, width = 7.3, height = 4.55, dpi = 240)
}

for (dataset in names(specifications)) {
  write_table_rows(dataset, specifications[[dataset]])
  make_correlation_figure(dataset, specifications[[dataset]])
}

cat("MANUSCRIPT_CI_MATERIALS_PASS\n")
