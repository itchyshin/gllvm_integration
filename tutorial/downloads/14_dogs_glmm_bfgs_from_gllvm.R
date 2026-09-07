#!/usr/bin/env Rscript

# A second optimizer on the same gllvmTMB-derived theta start.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "13_dogs_glmm_from_gllvm.R"))
# `13` has materialized the theta object and long data; repeat only the BFGS fit.
t0 <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 180, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0,
  start = list(theta = theta), control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 3000, reltol = 1e-12))), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) {
  out <- data.frame(candidate = "glmmTMB_BFGS_from_gllvm_theta", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit))
} else {
  saveRDS(fit, file.path(root, "analysis", "cache", "dogs_glmmTMB_BFGS_from_gllvm_theta.rds"))
  out <- data.frame(candidate = "glmmTMB_BFGS_from_gllvm_theta", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(warnings, collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_glmm_bfgs_from_gllvm_attempt.csv"), row.names = FALSE)
cat("Dogs BFGS cross-engine refinement complete.\n")
