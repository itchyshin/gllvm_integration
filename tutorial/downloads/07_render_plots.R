#!/usr/bin/env Rscript

# Render figures from the finalized CSVs, normalizing engine-specific long-form
# trait prefixes only at the presentation layer.

root <- normalizePath(getwd(), mustWork = TRUE)
suppressPackageStartupMessages(library(ggplot2))
covariance <- utils::read.csv(file.path(root, "analysis", "results", "covariance.csv"), stringsAsFactors = FALSE)
repeatability <- utils::read.csv(file.path(root, "analysis", "results", "repeatability.csv"), stringsAsFactors = FALSE)
display_trait <- function(x) {
  x <- sub("^trait", "", x)
  unname(c(
    mass = "body mass", gizzard = "gizzard mass", BMR_W = "BMR", exploration = "exploration",
    log1p_Velocity = "log1p velocity", Exit.time = "exit time", log_Ang.vel = "log angular velocity",
    score_trainability = "trainability", score_chasing = "chasing", score_excitability = "excitability",
    score_attachment_attention_seeking = "attachment/attention"
  )[x] %||% x)
}
`%||%` <- function(x, y) ifelse(is.na(x), y, x)
orders <- list(
  red_knots = c("mass", "gizzard", "BMR_W", "exploration"),
  dogs = c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"),
  charr = c("log1p_Velocity", "Exit.time", "log_Ang.vel")
)

for (dataset in names(orders)) {
  level_order <- orders[[dataset]]
  one <- covariance[covariance$dataset == dataset & covariance$part == "total", ]
  corr_rows <- list()
  for (engine in unique(one$engine)) for (tier in c("B", "W")) {
    x <- one[one$engine == engine & one$tier == tier, ]
    if (!nrow(x)) next
    m <- xtabs(estimate ~ trait_row + trait_col, x)
    cm <- stats::cov2cor(m)
    z <- as.data.frame(as.table(cm), stringsAsFactors = FALSE); names(z) <- c("trait_row", "trait_col", "estimate")
    z$dataset <- dataset; z$engine <- engine; z$tier <- tier; corr_rows[[paste(engine, tier)]] <- z
  }
  corr <- do.call(rbind, corr_rows)
  corr$trait_row <- sub("^trait", "", corr$trait_row); corr$trait_col <- sub("^trait", "", corr$trait_col)
  corr$trait_row <- factor(corr$trait_row, levels = level_order); corr$trait_col <- factor(corr$trait_col, levels = rev(level_order))
  utils::write.csv(corr, file.path(root, "analysis", "results", paste0(dataset, "_correlation.csv")), row.names = FALSE)
  p <- ggplot(corr, aes(trait_row, trait_col, fill = estimate)) +
    geom_tile(color = "white") + geom_text(aes(label = sprintf("%.2f", estimate)), size = 3) +
    scale_fill_gradient2(limits = c(-1, 1), low = "#2166ac", mid = "white", high = "#b2182b") +
    scale_x_discrete(labels = display_trait) + scale_y_discrete(labels = display_trait) +
    coord_equal() + facet_grid(engine ~ tier) + labs(x = NULL, y = NULL, fill = "correlation") +
    theme_minimal(base_size = 10) + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  ggsave(file.path(root, "analysis", "results", paste0(dataset, "_correlation_heatmap.png")), p, width = 8, height = 6, dpi = 180)
  ggsave(file.path(root, "analysis", "results", paste0(dataset, "_correlation_heatmap.pdf")), p, width = 8, height = 6)

  rep <- repeatability[repeatability$dataset == dataset, ]
  rep$trait <- factor(sub("^trait", "", rep$trait), levels = level_order)
  p <- ggplot(rep, aes(trait, repeatability, fill = engine)) + geom_col(position = "dodge") +
    coord_cartesian(ylim = c(0, 1)) + scale_x_discrete(labels = display_trait) +
    labs(x = NULL, y = "point repeatability") + theme_minimal(base_size = 10) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
  ggsave(file.path(root, "analysis", "results", paste0(dataset, "_repeatability.png")), p, width = 7, height = 4, dpi = 180)
  ggsave(file.path(root, "analysis", "results", paste0(dataset, "_repeatability.pdf")), p, width = 7, height = 4)
}
