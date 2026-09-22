#!/usr/bin/env Rscript

# Draw a reader-scale rank comparison from the public aggregate candidate ledger.
# This script does not read or expose the restricted annual dog records.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript tutorial/figures/make-dogs14-rank.R candidate_summary.csv output_stem")
}
suppressPackageStartupMessages(library(ggplot2))
grid <- utils::read.csv(args[[1L]], stringsAsFactors = FALSE)
required <- c("candidate", "d_B", "d_W", "AIC", "BIC", "fit_healthy")
if (!all(required %in% names(grid)) || nrow(grid) != 16L ||
    anyDuplicated(grid[c("d_B", "d_W")]) ||
    !setequal(grid$d_B, 0:3) || !setequal(grid$d_W, 0:3)) {
  stop("Expected one candidate for each of the sixteen declared rank pairs.")
}
grid$fit_healthy <- as.logical(grid$fit_healthy)
if (anyNA(grid$fit_healthy) || !any(grid$fit_healthy)) {
  stop("Rank-health verdicts are incomplete.")
}
rows <- do.call(rbind, lapply(c("AIC", "BIC"), function(criterion) {
  x <- grid
  x$criterion <- criterion
  x$delta <- x[[criterion]] - min(x[[criterion]][x$fit_healthy])
  x$shown <- ifelse(x$fit_healthy, sprintf("%.0f", x$delta), "check")
  x$delta[!x$fit_healthy] <- NA_real_
  x
}))
rows$d_B <- factor(rows$d_B, levels = 0:3)
rows$d_W <- factor(rows$d_W, levels = 3:0)
stem <- args[[2L]]
dir.create(dirname(stem), recursive = TRUE, showWarnings = FALSE)
for (criterion in c("AIC", "BIC")) {
  one <- rows[rows$criterion == criterion, ]
  plot <- ggplot(one, aes(d_B, d_W)) +
    geom_tile(aes(fill = delta), colour = "white", linewidth = 1.1) +
    geom_text(aes(label = shown), size = 5.2, colour = "#152a38") +
    scale_fill_gradient(low = "#eef5f8", high = "#2c6a91", na.value = "#e1e4e6",
                        name = paste0(criterion, " difference from\nlowest healthy fit")) +
    labs(title = criterion, x = "Between-dog rank", y = "Within-dog rank") +
    coord_equal() +
    theme_minimal(base_size = 14) +
    theme(panel.grid = element_blank(), plot.title = element_text(face = "bold", size = 17),
          axis.title = element_text(face = "bold"), axis.text = element_text(size = 12),
          legend.position = "bottom", legend.key.width = grid::unit(2.5, "cm"))
  output <- paste0(stem, "-", tolower(criterion))
  ggsave(paste0(output, ".pdf"), plot, width = 6.5, height = 5.7, units = "in", device = cairo_pdf)
  ggsave(paste0(output, ".png"), plot, width = 6.5, height = 5.7, units = "in", dpi = 220)
}
cat("DOGS14_RANK_FIGURE_PASS\n")
