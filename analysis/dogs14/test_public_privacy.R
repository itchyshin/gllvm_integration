#!/usr/bin/env Rscript

# Public dog-analysis outputs may contain trait/year aggregates and model
# summaries, but no per-dog rows or annual source records.
out <- file.path(getwd(), "analysis", "dogs14", "results")
files <- list.files(out, pattern = "[.]csv$", full.names = TRUE)
if (!length(files)) stop("No public aggregate outputs to inspect.")
if (any(grepl("dog_norm|subject|record", basename(files), ignore.case = TRUE))) {
  stop("A dog-level or record-level file was placed in public results.")
}
for (path in files) {
  x <- utils::read.csv(path, nrows = 1L, check.names = FALSE)
  forbidden <- c("subject_id", "individual", "occasion", "record_date",
                 "fixed_residual", "pearson_residual", "mean_deviation_norm")
  if (any(forbidden %in% names(x))) {
    stop("Public CSV contains an individual or record field: ", basename(path))
  }
}
if (file.exists(file.path(out, "dog_norm_ranks_no_identifiers.csv"))) {
  stop("Ranked dog-level diagnostics must remain private in cache.")
}
cat("PASS: ", length(files), " public CSVs expose only aggregate/model fields; dog-level ranks remain in ignored cache.\n", sep = "")
