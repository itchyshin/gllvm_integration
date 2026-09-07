#!/usr/bin/env Rscript

# Tight nlminb restart from the objective-matched glmmTMB point.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages(library(glmmTMB))
base <- readRDS(file.path(root, "analysis", "cache", "dogs_glmmTMB_from_gllvm_theta.rds"))
pl <- base$obj$env$parList(base$fit$par); start <- pl[c("beta", "betadisp", "theta")]
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds")); traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
t0 <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 180, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0, start = start,
  control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000, rel.tol = 1e-12, x.tol = 1e-12))), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) out <- data.frame(candidate = "glmmTMB_tight_nlminb", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit)) else {
  saveRDS(fit, file.path(root, "analysis", "cache", "dogs_glmmTMB_tight_nlminb.rds"))
  out <- data.frame(candidate = "glmmTMB_tight_nlminb", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(warnings, collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_glmm_tight_restart.csv"), row.names = FALSE)
cat("Dogs tight glmmTMB restart complete.\n")
