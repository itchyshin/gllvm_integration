#!/usr/bin/env Rscript

# Deterministic, cache-independent reconstruction of all public empirical
# artifacts.  It retains, rather than overwrites, selected and failed repair
# receipts under analysis/cache and analysis/results.
root <- normalizePath(getwd(), mustWork = TRUE)
scripts <- c(
  "01_freeze_data.R",
  "02_fit_paired_models.R",
  "03_repair_charr.R",
  "08_charr_gllvm_multistart.R",
  "04_house_sparrow_descriptive_audit.R",
  "10_freeze_dogs.R",
  "11_fit_dogs_paired.R",
  "12_repair_dogs.R",
  "13_dogs_glmm_from_gllvm.R",
  "16_dogs_glmm_dispersion.R",
  "17_dogs_glmm_dispersion_bfgs.R",
  "19_charr_glmm_dispersion.R",
  "20_charr_glmm_dispersion_bfgs.R",
  "05_finalize_results.R",
  "07_render_plots.R",
  "06_write_results.R",
  "18_write_manifest.R"
)
for (script in scripts) {
  message("Running analysis/", script)
  status <- system2("Rscript", shQuote(file.path(root, "analysis", script)))
  if (!identical(status, 0L)) stop("Failed: ", script, call. = FALSE)
}
