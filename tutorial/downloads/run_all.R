#!/usr/bin/env Rscript

# Deterministic, cache-independent reconstruction of all public empirical
# artifacts.  It retains, rather than overwrites, selected and failed repair
# receipts under analysis/cache and analysis/results.
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
run_id <- candidate_run_id()
Sys.setenv(GLLVM_ANALYSIS_RUN_ID = run_id)
atomic_save_rds(list(schema_version = 1L, run_id = run_id,
                     started_at = format(Sys.time(), tz = "UTC", usetz = TRUE)),
                file.path(root, "analysis", "cache", "current_run.rds"))

# Invalidate every candidate before the first fit.  If this run stops early,
# finalization sees a missing/currently-running receipt instead of prior-run RDS.
all_candidates <- list(
  red_knots = c("glmmTMB_ml", "gllvmTMB_ml"),
  charr = c("glmmTMB_ml", "gllvmTMB_ml", "gllvmTMB_BFGS", "glmmTMB_residual_start",
            "glmmTMB_nlminb_from_bfgs", "gllvmTMB_nlminb_multistart3",
            "glmmTMB_W_dispersion", "glmmTMB_W_dispersion_BFGS"),
  dogs = c("glmmTMB_ml", "gllvmTMB_ml", "glmmTMB_residual_start", "gllvmTMB_BFGS",
           "glmmTMB_from_gllvm_theta", "glmmTMB_W_dispersion", "glmmTMB_W_dispersion_BFGS")
)
for (dataset in names(all_candidates)) for (candidate in all_candidates[[dataset]])
  begin_candidate(root, dataset, candidate)
scripts <- c(
  "01_freeze_data.R",
  "02_fit_paired_models.R",
  "03_repair_charr.R",
  "08_charr_gllvm_multistart.R",
  "10_freeze_dogs.R",
  "11_fit_dogs_paired.R",
  "12_repair_dogs.R",
  "13_dogs_glmm_from_gllvm.R",
  "16_dogs_glmm_dispersion.R",
  "17_dogs_glmm_dispersion_bfgs.R",
  "30_export_dogs_fixed_effects.R",
  "31_export_red_knots_fixed_effects.R",
  "19_charr_glmm_dispersion.R",
  "20_charr_glmm_dispersion_bfgs.R",
  "05_finalize_results.R",
  "28_dogs_temporal_diagnostic.R",
  "07_render_plots.R",
  "06_write_results.R",
  "18_write_manifest.R"
)
for (script in scripts) {
  message("Running analysis/", script)
  status <- system2("Rscript", shQuote(file.path(root, "analysis", script)))
  if (!identical(status, 0L)) stop("Failed: ", script, call. = FALSE)
}
