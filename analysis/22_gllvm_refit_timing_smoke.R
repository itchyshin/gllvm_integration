#!/usr/bin/env Rscript

# Bounded timing evidence for a later paired-engine concordance proposal.
# This is deliberately five generated datasets per frozen example, not 100.
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB); library(jsonlite) })
out_root <- file.path(root, "analysis", "results", "bootstrap")
dir.create(out_root, recursive = TRUE, showWarnings = FALSE)
out <- file.path(out_root, paste0("gllvm_timing_smoke-", format(Sys.time(), "%Y%m%dT%H%M%OS6"), "-", Sys.getpid()))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
spec <- list(
  red_knots = list(traits = c("mass", "gizzard", "BMR_W", "exploration"), fit = file.path(root, "analysis", "cache", "red_knots_glmmTMB_ml.rds"), fixed = "0 + trait + trait:year + trait:diet"),
  dogs = list(traits = c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"), fit = file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds"), fixed = "0 + trait + trait:year_in_study")
)
refs <- lapply(names(spec), function(dataset) { f <- unwrap_glmm_fit(readRDS(spec[[dataset]]$fit)); list(fit = f, mats = declared_glmm_matrices(f, dataset, spec[[dataset]]$traits)) }); names(refs) <- names(spec)
seeds <- frozen_dataset_seed_table(names(spec), 2000L); utils::write.csv(seeds, file.path(out, "frozen_dataset_replicate_seeds.csv"), row.names = FALSE)
rows <- list(); k <- 1L
for (dataset in names(spec)) for (replicate in 1:5) {
  state <- as.integer(strsplit(seeds$seed[seeds$dataset == dataset & seeds$replicate == replicate], ";", fixed = TRUE)[[1L]]); .Random.seed <- state
  sim <- simulate_explicit_gaussian(refs[[dataset]]$fit, refs[[dataset]]$mats, spec[[dataset]]$traits)
  form <- stats::as.formula(paste0("value ~ ", spec[[dataset]]$fixed, " + latent(0 + trait | individual, d = 1, unique = TRUE) + latent(0 + trait | occasion, d = 1, unique = TRUE)"))
  warnings <- character(); t0 <- Sys.time()
  fit <- withCallingHandlers(tryCatch(gllvmTMB::gllvmTMB(form, data = sim$data, trait = "trait", unit = "individual", unit_obs = "occasion", family = gaussian(), REML = FALSE,
    control = gllvmTMB::gllvmTMBcontrol(optimizer = "nlminb", n_init = 1L, init_jitter = 0, start_method = list(method = "indep"), optArgs = list(control = list(iter.max = 1500, eval.max = 2000)))), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(fit, "error")) rows[[k]] <- data.frame(dataset, replicate, status = "FAILED", elapsed_seconds = elapsed, converged = FALSE, pd_hessian = FALSE, max_gradient = NA_real_, failure_reason = conditionMessage(fit), warnings = paste(unique(warnings), collapse = " | ")) else {
    h <- fit$fit_health; rows[[k]] <- data.frame(dataset, replicate, status = "FITTED", elapsed_seconds = elapsed, converged = isTRUE(h$converged), pd_hessian = isTRUE(h$pd_hessian), max_gradient = h$max_gradient, failure_reason = "", warnings = paste(unique(warnings), collapse = " | "))
  }; k <- k + 1L
}
attempts <- do.call(rbind, rows); names(attempts)[1:2] <- c("dataset", "replicate")
utils::write.csv(attempts, file.path(out, "attempts.csv"), row.names = FALSE)
means <- aggregate(elapsed_seconds ~ dataset, attempts, mean); means$forecast_100_refits_seconds <- 100 * means$elapsed_seconds
utils::write.csv(means, file.path(out, "forecast_100_refits.csv"), row.names = FALSE)
jsonlite::write_json(list(mode = "five_per_dataset_gllvmTMB_timing_smoke", attempted = nrow(attempts), completed = sum(attempts$status == "FITTED"), failed = sum(attempts$status != "FITTED"), note = "Timing evidence only; no 100-refit concordance campaign executed."), file.path(out, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
cat("GLLVM_TIMING_SMOKE_PASS\n")
