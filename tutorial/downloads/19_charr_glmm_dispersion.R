#!/usr/bin/env Rscript

# Equivalent W parameterization for charr: rr covariance plus trait-specific
# Gaussian dispersion replaces the observation-level diagonal random effect.
# It leaves the frozen rank-one-plus-diagonal marginal Sigma_W unchanged.
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "charr", "glmmTMB_W_dispersion")
set.seed(20260906)
source(file.path(root, "analysis", "01_freeze_data.R"))
suppressPackageStartupMessages(library(glmmTMB))
charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds"))
traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
long <- do.call(rbind, lapply(traits, function(x) { z <- charr; z$value <- z[[x]]; z$trait <- x; z }))
long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  rr(0 + trait | occasion, d = 1)
started <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 120, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(
  form, data = long, family = gaussian(), dispformula = ~ 0 + trait,
  control = glmmTMBControl(optCtrl = list(iter.max = 5000, eval.max = 6000))
), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
if (inherits(fit, "error")) {
  mark_candidate_failed(candidate, conditionMessage(fit))
  writeLines(c(paste("ERROR:", conditionMessage(fit)), warnings), file.path(root, "analysis", "cache", "charr_glmmTMB_W_dispersion_failure.txt"))
  out <- data.frame(candidate = "glmmTMB_W_dispersion", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit))
} else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "glmmTMB_W_dispersion", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(unique(warnings), collapse = " | "))
}
latest <- file.path(root, "analysis", "results", "charr_glmm_dispersion_attempt.csv")
history <- file.path(root, "analysis", "results", "charr_glmm_dispersion_attempts.csv")
utils::write.csv(out, latest, row.names = FALSE)
utils::write.table(out, history, sep = ",", row.names = FALSE,
  col.names = !file.exists(history), append = file.exists(history))
cat("Charr dispersion parameterization attempt complete.\n")
