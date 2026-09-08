#!/usr/bin/env Rscript

# Small provenance manifest for a clean rerun and downstream readers.
root <- normalizePath(getwd(), mustWork = TRUE)
result_dir <- file.path(root, "analysis", "results")
hash <- function(path) unname(tools::md5sum(path))
rel <- function(path) sub(paste0("^", root, "/"), "", path)
files <- c(
  file.path(root, "analysis", "data", "dogs.csv"),
  file.path(root, "data", "bird", "knot_data.csv"),
  file.path(root, "data", "fish", "Data.xlsx"),
  file.path(root, "data", "Prospective Datasets", "House Sparrows 2023",
    "1-s2.0-S0376635723000955-mmc1.xlsx"),
  file.path(root, "analysis", c("SPEC.md", "run_all.R", "fit_provenance.R", "01_freeze_data.R", "02_fit_paired_models.R",
    "03_repair_charr.R", "04_house_sparrow_descriptive_audit.R", "08_charr_gllvm_multistart.R", "10_freeze_dogs.R", "11_fit_dogs_paired.R",
    "12_repair_dogs.R", "13_dogs_glmm_from_gllvm.R", "16_dogs_glmm_dispersion.R",
    "17_dogs_glmm_dispersion_bfgs.R", "19_charr_glmm_dispersion.R", "20_charr_glmm_dispersion_bfgs.R",
    "28_dogs_temporal_diagnostic.R",
    "05_finalize_results.R", "07_render_plots.R", "06_write_results.R", "18_write_manifest.R")),
  list.files(result_dir, pattern = "^(acceptance|covariance|repeatability|communalities|engine_comparison|summary|dogs_temporal_residual_by_year|dogs_temporal_residual_lag1|dogs_temporal_diagnostic_manifest)\\.", full.names = TRUE)
)
files <- files[file.exists(files)]
out <- data.frame(
  path = vapply(files, rel, character(1)),
  md5 = vapply(files, hash, character(1)),
  bytes = as.numeric(file.info(files)$size),
  stringsAsFactors = FALSE
)
utils::write.csv(out, file.path(result_dir, "manifest.csv"), row.names = FALSE)
session <- c(
  R.version.string,
  paste("glmmTMB", as.character(utils::packageVersion("glmmTMB"))),
  paste("gllvmTMB", as.character(utils::packageVersion("gllvmTMB")))
)
writeLines(session, file.path(result_dir, "software_versions.txt"))
