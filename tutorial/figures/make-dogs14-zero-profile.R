#!/usr/bin/env Rscript

# Plot only aggregate zero counts; never read or publish annual dog records.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript tutorial/figures/make-dogs14-zero-profile.R score_audit.csv output_stem")
}
suppressPackageStartupMessages(library(ggplot2))
x <- utils::read.csv(args[[1L]], stringsAsFactors = FALSE)
needed <- c("score", "observations", "zero", "zero_fraction")
if (nrow(x) != 14L || !all(needed %in% names(x)) ||
    anyNA(x[needed]) || any(x$observations != 900L) ||
    any(abs(x$zero / x$observations - x$zero_fraction) > 1e-9)) {
  stop("Expected a complete fourteen-score aggregate audit.")
}
x$label <- sub("^score_", "", x$score)
x$label <- gsub("_", " ", x$label)
x$label <- tools::toTitleCase(x$label)
x$label <- factor(x$label, levels = rev(x$label[order(x$zero_fraction)]))
p <- ggplot(x, aes(label, zero_fraction)) +
  geom_col(fill = "#346e89", width = .72) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * zero_fraction)),
            hjust = -.13, size = 3.7, colour = "#19374a") +
  coord_flip(ylim = c(0, 1.05)) +
  scale_y_continuous(labels = function(y) sprintf("%.0f%%", 100 * y),
                     breaks = seq(0, 1, .25), expand = c(0, 0)) +
  labs(x = NULL, y = "Annual records with score exactly zero") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(size = 10.5),
        axis.title.x = element_text(face = "bold"),
        plot.margin = margin(10, 24, 10, 10))
stem <- args[[2L]]
dir.create(dirname(stem), recursive = TRUE, showWarnings = FALSE)
ggsave(paste0(stem, ".pdf"), p, width = 8.5, height = 6.6, units = "in", device = cairo_pdf)
ggsave(paste0(stem, ".png"), p, width = 8.5, height = 6.6, units = "in", dpi = 220)
cat("DOGS14_ZERO_PROFILE_PASS\n")
