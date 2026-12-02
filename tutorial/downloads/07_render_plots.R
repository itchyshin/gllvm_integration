#!/usr/bin/env Rscript

# Render reader-facing point-summary figures from the finalized CSVs. The
# tutorial uses glmmTMB as its primary empirical display because the retained
# bootstrap workflow refits that implementation; gllvmTMB remains a matched
# implementation check in the exported agreement table.

root <- normalizePath(getwd(), mustWork = TRUE)
suppressPackageStartupMessages(library(ggplot2))

covariance <- utils::read.csv(file.path(root, "analysis", "results", "covariance.csv"),
                              stringsAsFactors = FALSE)
repeatability <- utils::read.csv(file.path(root, "analysis", "results", "repeatability.csv"),
                                 stringsAsFactors = FALSE)

trait_labels <- c(
  mass = "body mass",
  gizzard = "gizzard mass",
  BMR_W = "basal metabolic rate",
  exploration = "exploration",
  log1p_Velocity = "velocity (log1p)",
  Exit.time = "exit time",
  log_Ang.vel = "angular velocity (log)",
  score_trainability = "trainability",
  score_chasing = "chasing",
  score_excitability = "excitability",
  score_attachment_attention_seeking = "attachment and attention seeking"
)
display_trait <- function(x) {
  x <- sub("^trait", "", x)
  unname(ifelse(x %in% names(trait_labels), trait_labels[x], x))
}
orders <- list(
  red_knots = c("mass", "gizzard", "BMR_W", "exploration"),
  dogs = c("score_trainability", "score_chasing", "score_excitability",
           "score_attachment_attention_seeking")
)
dataset_labels <- c(red_knots = "red knots", dogs = "dogs")
primary_engine <- "glmmTMB"
correlation_palette <- c(low = "#0072B2", mid = "#F7F7F7", high = "#D55E00")

label_colour_from_fill <- function(estimate) {
  # Match scale_fill_gradient2(): values -1, 0 and 1 map to low, mid and high.
  rgb <- grDevices::colorRamp(unname(correlation_palette), space = "Lab")(
    pmin(1, pmax(0, (estimate + 1) / 2))
  ) / 255
  linear_rgb <- ifelse(
    rgb <= 0.04045,
    rgb / 12.92,
    ((rgb + 0.055) / 1.055)^2.4
  )
  luminance <- 0.2126 * linear_rgb[, 1] +
    0.7152 * linear_rgb[, 2] +
    0.0722 * linear_rgb[, 3]
  dark_ratio <- (luminance + 0.05) / 0.05
  light_ratio <- 1.05 / (luminance + 0.05)
  stopifnot(all(pmax(dark_ratio, light_ratio) >= 4.5))
  ifelse(light_ratio > dark_ratio, "light", "dark")
}

write_figure <- function(plot, stem, width, height) {
  png <- file.path(root, "analysis", "results", paste0(stem, ".png"))
  pdf <- file.path(root, "analysis", "results", paste0(stem, ".pdf"))
  ggsave(png, plot, width = width, height = height, dpi = 220)
  ggsave(pdf, plot, width = width, height = height)
}

make_correlation_rows <- function(one, dataset, trait_order) {
  rows <- list()
  for (engine in unique(one$engine)) for (tier in c("B", "W")) {
    x <- one[one$engine == engine & one$tier == tier, , drop = FALSE]
    if (!nrow(x)) next
    covariance_matrix <- xtabs(estimate ~ trait_row + trait_col, x)
    correlation_matrix <- stats::cov2cor(covariance_matrix)
    z <- as.data.frame(as.table(correlation_matrix), stringsAsFactors = FALSE)
    names(z) <- c("trait_row", "trait_col", "estimate")
    z$dataset <- dataset
    z$engine <- engine
    z$tier <- tier
    rows[[paste(engine, tier)]] <- z
  }
  out <- do.call(rbind, rows)
  out$trait_row <- sub("^trait", "", out$trait_row)
  out$trait_col <- sub("^trait", "", out$trait_col)
  out$row_index <- match(out$trait_row, trait_order)
  out$col_index <- match(out$trait_col, trait_order)
  if (anyNA(out$row_index) || anyNA(out$col_index)) {
    stop("Correlation rows do not match the declared trait order.", call. = FALSE)
  }
  out
}

write_engine_agreement <- function(corr, dataset) {
  paired <- corr[corr$engine %in% c("glmmTMB", "gllvmTMB") &
                   corr$row_index < corr$col_index, , drop = FALSE]
  glmm <- paired[paired$engine == "glmmTMB",
                 c("tier", "trait_row", "trait_col", "estimate")]
  gllvm <- paired[paired$engine == "gllvmTMB",
                  c("tier", "trait_row", "trait_col", "estimate")]
  names(glmm)[[4]] <- "glmmTMB_correlation"
  names(gllvm)[[4]] <- "gllvmTMB_correlation"
  agreement <- merge(glmm, gllvm, by = c("tier", "trait_row", "trait_col"), all = TRUE,
                     sort = FALSE)
  agreement$dataset <- dataset
  agreement$trait_1 <- display_trait(agreement$trait_row)
  agreement$trait_2 <- display_trait(agreement$trait_col)
  agreement$absolute_difference <- abs(agreement$glmmTMB_correlation -
                                        agreement$gllvmTMB_correlation)
  agreement <- agreement[, c("dataset", "tier", "trait_1", "trait_2",
                             "glmmTMB_correlation", "gllvmTMB_correlation",
                             "absolute_difference")]
  utils::write.csv(agreement,
                   file.path(root, "analysis", "results", paste0(dataset, "_engine_agreement.csv")),
                   row.names = FALSE)
}

for (dataset in names(orders)) {
  trait_order <- orders[[dataset]]
  one <- covariance[covariance$dataset == dataset & covariance$part == "total", , drop = FALSE]
  corr <- make_correlation_rows(one, dataset, trait_order)
  corr_export <- corr[, c("trait_row", "trait_col", "estimate", "dataset", "engine", "tier")]
  utils::write.csv(corr_export,
                   file.path(root, "analysis", "results", paste0(dataset, "_correlation.csv")),
                   row.names = FALSE)
  write_engine_agreement(corr, dataset)

  # One matrix carries the reader's comparison: B above its diagonal and W below.
  primary <- corr[corr$engine == primary_engine, , drop = FALSE]
  upper_between <- primary[primary$tier == "B" & primary$row_index <= primary$col_index, , drop = FALSE]
  lower_within <- primary[primary$tier == "W" & primary$row_index > primary$col_index, , drop = FALSE]
  compact <- rbind(upper_between, lower_within)
  compact$trait_row <- factor(compact$trait_row, levels = rev(trait_order))
  compact$trait_col <- factor(compact$trait_col, levels = trait_order)
  compact$label_colour <- label_colour_from_fill(compact$estimate)

  p <- ggplot(compact, aes(trait_col, trait_row, fill = estimate)) +
    geom_tile(colour = "white", linewidth = .7) +
    geom_text(aes(label = sprintf("%.2f", estimate), colour = label_colour), size = 3.5) +
    scale_fill_gradient2(limits = c(-1, 1), low = correlation_palette[["low"]],
                         mid = correlation_palette[["mid"]], high = correlation_palette[["high"]],
                         name = "correlation") +
    scale_colour_manual(values = c(dark = "#1A1A1A", light = "white"), guide = "none") +
    scale_x_discrete(labels = display_trait) +
    scale_y_discrete(labels = display_trait) +
    coord_equal() +
    labs(title = paste0(tools::toTitleCase(dataset_labels[[dataset]]), ": correlations at two levels"),
         subtitle = "Upper triangle: between-individual (B) | lower triangle: within-individual (W)",
         x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          axis.text.x = element_text(angle = 32, hjust = 1),
          panel.grid = element_blank())
  canonical_stem <- paste0(dataset, "_correlation_matrix_B_upper_W_lower")
  write_figure(p, canonical_stem, width = 7.3, height = 6.2)
  # Kept for existing web links; this is the same compact figure, not the former 2-by-2 grid.
  write_figure(p, paste0(dataset, "_correlation_heatmap"), width = 7.3, height = 6.2)

  rep <- repeatability[repeatability$dataset == dataset, , drop = FALSE]
  rep$trait <- factor(sub("^trait", "", rep$trait), levels = trait_order)
  rep$engine <- factor(rep$engine, levels = c("glmmTMB", "gllvmTMB"))
  dodge <- position_dodge(width = 0.82)
  p <- ggplot(rep, aes(trait, repeatability, fill = engine)) +
    geom_col(position = dodge, width = 0.76) +
    geom_point(aes(shape = engine), position = dodge, colour = "black",
               size = 2.2, stroke = 0.65) +
    coord_cartesian(ylim = c(0, 1)) +
    scale_fill_manual(values = c(glmmTMB = "#0072B2", gllvmTMB = "#D55E00"),
                      guide = "none") +
    scale_shape_manual(values = c(glmmTMB = 15, gllvmTMB = 17), name = "implementation") +
    scale_x_discrete(labels = display_trait) +
    labs(x = NULL, y = "point repeatability", fill = "implementation") +
    theme_minimal(base_size = 10) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
  write_figure(p, paste0(dataset, "_repeatability"), width = 7, height = 4)
}
