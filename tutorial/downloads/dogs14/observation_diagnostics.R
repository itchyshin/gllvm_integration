#!/usr/bin/env Rscript

# Aggregate-only Gaussian observation-model diagnostics for the 14-score fit.
# These screens do not replace posterior predictive checks or leave-one-dog-out
# influence refits; they identify where the working observation model is weak.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: observation_diagnostics.R selected-fit output_dir")
input <- args[[1L]]
out <- args[[2L]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(glmmTMB))
fit <- readRDS(input)$fit
if (!inherits(fit, "glmmTMB")) stop("Expected glmmTMB fit.")
frame <- fit$frame
if (nrow(frame) != 12600L) stop("Expected 12,600 response values.")
frame$trait <- as.character(frame$trait)
frame$pearson_residual <- as.numeric(stats::residuals(fit, type = "pearson"))
if (length(frame$pearson_residual) != nrow(frame)) stop("Residuals do not align with data.")
fixed <- as.numeric(stats::predict(fit, newdata = frame, re.form = NA, type = "response"))
if (length(fixed) != nrow(frame)) stop("Fixed predictions do not align with data.")
frame$fixed_residual <- frame$value - fixed
trait <- do.call(rbind, lapply(unique(frame$trait), function(nm) {
  z <- frame[frame$trait == nm, ]
  r <- z$pearson_residual
  data.frame(trait = nm, n = nrow(z), response_zero_count = NA_integer_,
             residual_mean = mean(r), residual_sd = stats::sd(r),
             residual_q01 = unname(stats::quantile(r, .01)),
             residual_q50 = unname(stats::quantile(r, .50)),
             residual_q99 = unname(stats::quantile(r, .99)),
             residual_abs_gt_3_fraction = mean(abs(r) > 3),
             residual_skewness = mean((r - mean(r))^3)/stats::sd(r)^3,
             residual_excess_kurtosis = mean((r - mean(r))^4)/stats::sd(r)^4 - 3,
             stringsAsFactors = FALSE)
}))
# Original exact-zero support is already frozen in audit_data.R, where source
# scores are available before standardisation.
raw_audit <- utils::read.csv(file.path(dirname(dirname(input)), "audit", "score_audit.csv"))
trait$response_zero_count <- raw_audit$zero[match(trait$trait, raw_audit$score)]
trait$response_zero_fraction <- trait$response_zero_count / trait$n

# Dog-level norm of annual-mean deviations from the fixed year trends.  This
# screens for unusually influential dog trajectories without disclosing IDs.
avg <- stats::aggregate(frame$fixed_residual,
                        by = list(individual = frame$individual, trait = frame$trait),
                        FUN = mean)
names(avg)[[3L]] <- "mean_deviation"
dog <- split(avg, avg$individual)
norms <- vapply(dog, function(z) {
  if (nrow(z) != 14L) stop("Dog-level score vector is incomplete.")
  sqrt(sum(z$mean_deviation^2))
}, numeric(1))
ranked <- sort(norms, decreasing = TRUE)
influence <- data.frame(rank = seq_along(ranked),
                        mean_deviation_norm = unname(ranked),
                        ratio_to_median = unname(ranked)/stats::median(norms))
summary <- data.frame(
  n_dogs = length(norms), median_dog_norm = stats::median(norms),
  max_dog_norm = max(norms), max_to_median = max(norms)/stats::median(norms),
  n_above_twice_median = sum(norms > 2 * stats::median(norms)),
  fraction_absolute_pearson_residual_over_3 = mean(abs(frame$pearson_residual) > 3),
  stringsAsFactors = FALSE
)
utils::write.csv(trait, file.path(out, "trait_residual_screen.csv"), row.names = FALSE)
utils::write.csv(influence, file.path(out, "dog_norm_ranks_no_identifiers.csv"), row.names = FALSE)
utils::write.csv(summary, file.path(out, "observation_screen_summary.csv"), row.names = FALSE)
cat("Aggregate observation diagnostics written; no dog identifiers exported.\n")
print(summary, row.names = FALSE)
