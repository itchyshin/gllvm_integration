#!/usr/bin/env Rscript

# Release model-conditional percentile summaries from a completed campaign.
# This is read-only post-processing: it never simulates or refits a model.
# It deliberately preserves target-level endpoint stability flags rather than
# applying the source-locked campaign aggregator's all-endpoint withholding rule.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 6L || !identical(args[c(1L, 3L, 5L)], c("--targets", "--stability", "--output-dir"))) {
  stop("Usage: Rscript analysis/29_release_interval_tables.R --targets ACCEPTED_TARGETS.csv --stability ENDPOINT_STABILITY.csv --output-dir DIRECTORY", call. = FALSE)
}
target_path <- normalizePath(args[[2L]], mustWork = TRUE)
stability_path <- normalizePath(args[[4L]], mustWork = TRUE)
output_dir <- args[[6L]]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
root <- normalizePath(getwd(), mustWork = TRUE)

key <- c("dataset", "metric", "tier", "trait_row", "trait_col")
targets <- utils::read.csv(target_path, check.names = FALSE, stringsAsFactors = FALSE)
stability <- utils::read.csv(stability_path, check.names = FALSE, stringsAsFactors = FALSE)
if (!all(c(key, "estimate") %in% names(targets)) || !all(c(key, "stable") %in% names(stability))) {
  stop("Target or stability ledger lacks required columns.", call. = FALSE)
}

summary_one <- function(x) {
  q <- stats::quantile(x$estimate, c(.025, .5, .975), names = FALSE, type = 7)
  c(lower_95 = q[[1L]], median = q[[2L]], upper_95 = q[[3L]], accepted_draws = nrow(x))
}
by_key <- interaction(targets[key], drop = TRUE, lex.order = TRUE)
intervals <- do.call(rbind, lapply(split(targets, by_key), function(x) {
  data.frame(x[1L, key], as.list(summary_one(x)), row.names = NULL)
}))
intervals <- merge(
  intervals,
  stability[c(key, "stable", "lower_abs_change", "upper_abs_change", "tolerance")],
  by = key, all.x = TRUE, sort = FALSE
)
utils::write.csv(intervals, file.path(output_dir, "interval_summary.csv"), row.names = FALSE)

point_table <- function(dataset, suffix) {
  x <- utils::read.csv(file.path(root, "analysis", "results", paste0(dataset, "_", suffix, ".csv")), check.names = FALSE)
  x[x$engine == "glmmTMB", , drop = FALSE]
}
make_trait_table <- function(dataset) {
  point_r <- point_table(dataset, "repeatability")
  point_c <- point_table(dataset, "communalities")
  out <- point_r[, c("trait", "between_variance", "within_variance", "repeatability")]
  for (metric in c("repeatability", "c2B", "c2W")) {
    tier <- if (metric == "repeatability") "B_over_B_plus_W" else if (metric == "c2B") "B" else "W"
    z <- intervals[intervals$dataset == dataset & intervals$metric == metric & intervals$tier == tier &
      intervals$trait_row == intervals$trait_col,
      c("trait_row", "lower_95", "median", "upper_95", "stable")]
    names(z) <- c("trait", paste0(metric, c("_lower_95", "_median", "_upper_95", "_stable")))
    out <- merge(out, z, by = "trait", all.x = TRUE, sort = FALSE)
  }
  for (tier in c("B", "W")) {
    z <- point_c[point_c$tier == tier, c("trait", "communality")]
    names(z)[[2L]] <- if (tier == "B") "c2B_point" else "c2W_point"
    out <- merge(out, z, by = "trait", all.x = TRUE, sort = FALSE)
  }
  out
}
make_correlation_table <- function(dataset) {
  intervals[intervals$dataset == dataset & intervals$metric == "correlation" &
    intervals$trait_row < intervals$trait_col,
    c("tier", "trait_row", "trait_col", "lower_95", "median", "upper_95", "stable")]
}
utils::write.csv(make_trait_table("red_knots"), file.path(output_dir, "red_knots_trait_intervals.csv"), row.names = FALSE)
utils::write.csv(make_trait_table("dogs"), file.path(output_dir, "dogs_trait_intervals.csv"), row.names = FALSE)
utils::write.csv(make_correlation_table("red_knots"), file.path(output_dir, "red_knots_correlation_intervals.csv"), row.names = FALSE)
utils::write.csv(make_correlation_table("dogs"), file.path(output_dir, "dogs_correlation_intervals.csv"), row.names = FALSE)

primary_metrics <- c("correlation", "correlation_contrast_B_minus_W", "repeatability", "c2B")
primary <- intervals[intervals$metric %in% primary_metrics, , drop = FALSE]
if (!all(primary$stable)) stop("A headline endpoint is unstable; do not release its interval as a primary result.", call. = FALSE)
writeLines(c(
  "Model-conditional percentile intervals released from the completed campaign's retained target ledger.",
  "The source-locked campaign aggregator used an all-endpoint withholding rule; this read-only release summary instead flags instability per endpoint.",
  sprintf("Rows marked stable = FALSE: %d.", sum(!intervals$stable)),
  "They remain visible for audit and are not used for decisive interpretation."
), file.path(output_dir, "README.txt"))
cat(sprintf("INTERVAL_RELEASE_PASS targets=%d unstable=%d\n", nrow(intervals), sum(!intervals$stable)))
