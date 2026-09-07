#!/usr/bin/env Rscript

# Equivalent Gaussian parameterization: within-occasion rr covariance plus
# trait-specific dispersion supplies the diagonal Psi_W, avoiding a saturated
# observation-level diagonal random effect.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "dogs", "glmmTMB_W_dispersion")
set.seed(20260906)
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages(library(glmmTMB))
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds"))
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  rr(0 + trait | occasion, d = 1)
t0 <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 120, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0 + trait,
  control = glmmTMBControl(optCtrl = list(iter.max = 5000, eval.max = 6000))), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) {
  mark_candidate_failed(candidate, conditionMessage(fit))
  writeLines(c(paste("ERROR:", conditionMessage(fit)), warnings), file.path(root, "analysis", "cache", "dogs_glmmTMB_dispersion_failure.txt"))
  out <- data.frame(candidate = "glmmTMB_W_dispersion", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit))
} else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "glmmTMB_W_dispersion", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence,
    pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(warnings, collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_glmm_dispersion_attempt.csv"), row.names = FALSE)
cat("Dogs dispersion parameterization attempt complete.\n")
