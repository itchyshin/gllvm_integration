#!/usr/bin/env Rscript

# Tight BFGS polish of the objective-matched dispersion parameterization.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "dogs", "glmmTMB_W_dispersion_BFGS")
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages(library(glmmTMB))
base <- readRDS(file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion.rds"))
pl <- base$obj$env$parList(base$fit$par); start <- pl[c("beta", "betadisp", "theta")]
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds")); traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:year_in_study + (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) + rr(0 + trait | occasion, d = 1)
t0 <- Sys.time(); warnings <- character()
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0 + trait, start = start,
  control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 5000, reltol = 1e-13))), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) { mark_candidate_failed(candidate, conditionMessage(fit)); out <- data.frame(candidate = "glmmTMB_W_dispersion_BFGS", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit)) } else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "glmmTMB_W_dispersion_BFGS", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(warnings, collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_glmm_dispersion_bfgs_attempt.csv"), row.names = FALSE)
cat("Dogs dispersion BFGS polish complete.\n")
