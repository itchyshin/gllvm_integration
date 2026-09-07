#!/usr/bin/env Rscript

# BFGS polish from the retained equivalent-dispersion charr candidate.
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "charr", "glmmTMB_W_dispersion_BFGS")
source(file.path(root, "analysis", "01_freeze_data.R"))
suppressPackageStartupMessages(library(glmmTMB))
base <- readRDS(file.path(root, "analysis", "cache", "charr_glmmTMB_W_dispersion.rds"))
pl <- base$obj$env$parList(base$fit$par); start <- pl[c("beta", "betadisp", "theta")]
charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds")); traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
long <- do.call(rbind, lapply(traits, function(x) { z <- charr; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean + (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) + rr(0 + trait | occasion, d = 1)
started <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 120, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0 + trait, start = start,
  control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 5000, reltol = 1e-13))), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
if (inherits(fit, "error")) { mark_candidate_failed(candidate, conditionMessage(fit)); out <- data.frame(candidate = "glmmTMB_W_dispersion_BFGS", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit)) } else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "glmmTMB_W_dispersion_BFGS", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(unique(warnings), collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "charr_glmm_dispersion_bfgs_attempt.csv"), row.names = FALSE)
cat("Charr dispersion BFGS polish complete.\n")
