#!/usr/bin/env Rscript

# Rebuild and validate the aggregate temporal screen.  The test deliberately
# checks provenance, the declared dog-year grid, finite summaries and the
# non-interval lag summary rather than treating a descriptive plot as a model
# adequacy test.

root <- normalizePath(getwd(), mustWork = TRUE)
status <- system2("Rscript", c("analysis/28_dogs_temporal_diagnostic.R", "--write"))
if (!identical(status, 0L)) stop("Could not build the dog temporal diagnostic.", call. = FALSE)
status <- system2("Rscript", c("analysis/28_dogs_temporal_diagnostic.R", "--verify"))
if (!identical(status, 0L)) stop("Dog temporal diagnostic verification failed.", call. = FALSE)

results <- file.path(root, "analysis", "results")
annual <- utils::read.csv(file.path(results, "dogs_temporal_residual_by_year.csv"), check.names = FALSE)
lag_one <- utils::read.csv(file.path(results, "dogs_temporal_residual_lag1.csv"), check.names = FALSE)
stopifnot(
  nrow(annual) == 36L,
  identical(sort(unique(annual$year_in_study)), 0:8),
  all(annual$n_records == 100L),
  all(is.finite(as.matrix(annual[c("mean_residual", "sd_residual", "minimum_residual", "maximum_residual")]))),
  nrow(lag_one) == 4L,
  all(lag_one$n_lag_pairs == 800L),
  all(is.finite(lag_one$lag1_correlation)),
  all(abs(lag_one$lag1_correlation) <= 1)
)
cat("DOGS_TEMPORAL_DIAGNOSTIC_TEST_PASS\n")
