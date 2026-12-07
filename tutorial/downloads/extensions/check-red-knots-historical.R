#!/usr/bin/env Rscript
# Run from a separately prepared historical checkout, before the archived runner.
if (!requireNamespace("digest", quietly = TRUE) || !requireNamespace("gllvmTMB", quietly = TRUE))
  stop("Install digest and the recorded gllvmTMB version first")
base <- "tutorial/downloads/extensions"
receipt <- file.path(base, "red-knots-intercept-bootstrap-reference.csv")
if (digest::digest(file = receipt, algo = "sha256") !=
    "8c7b6259a5581eeaf3457b6a06d5451d95ca3f0da772e5a1c37a8826b612a12f")
  stop("Archived reference receipt does not match the published receipt")
id <- read.csv(receipt, stringsAsFactors = FALSE)
if (nrow(id) != 1L) stop("Invalid archived receipt")
paths <- c(source_sha256 = "tutorial/data/red-knots-original.csv",
           preparation_sha256 = "tutorial/data/prepare-red-knots.R",
           point_recipe_sha256 = file.path(base, "fit_red_knots_intercept_only.R"),
           bootstrap_sha256 = file.path(base, "bootstrap-red-knots-intercept.R"))
for (field in names(paths)) {
  actual <- digest::digest(file = paths[[field]], algo = "sha256")
  if (!identical(actual, id[[field]])) stop("Archived provenance mismatch: ", field)
}
if (as.character(getRversion()) != id$r_version ||
    as.character(packageVersion("gllvmTMB")) != id$engine_version)
  stop("R or gllvmTMB version does not match archived receipt")
cat("PASS archived input hashes and recorded R and gllvmTMB versions; now run init and require its fit checks.\n")
