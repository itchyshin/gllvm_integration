#!/usr/bin/env Rscript

# Cross-engine warm start: map gllvmTMB's rotation-invariant rank-one shared
# covariance and diagonal unique covariance to glmmTMB's d=1 rr + diag theta.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "01_freeze_data.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB) })
gfit <- readRDS(file.path(root, "analysis", "cache", "charr_gllvmTMB_nlminb_multistart3.rds"))
rank_one_loading <- function(S) {
  ev <- eigen((S + t(S)) / 2, symmetric = TRUE)
  if (ev$values[1] < -1e-8 || sum(ev$values > 1e-7) > 1L) stop("Shared covariance is not rank one.")
  out <- sqrt(max(ev$values[1], 0)) * ev$vectors[, 1]
  names(out) <- rownames(S); out
}
B_shared <- extract_Sigma(gfit, level = "unit", part = "shared", link_residual = "none")$Sigma
B_unique <- extract_Sigma(gfit, level = "unit", part = "unique", link_residual = "none")$Sigma
W_shared <- extract_Sigma(gfit, level = "unit_obs", part = "shared", link_residual = "none")$Sigma
W_unique <- extract_Sigma(gfit, level = "unit_obs", part = "unique", link_residual = "none")$Sigma
theta <- c(rank_one_loading(B_shared), log(sqrt(diag(B_unique))), rank_one_loading(W_shared), log(sqrt(diag(W_unique))))
if (length(theta) != 12L || any(!is.finite(theta))) stop("Bad cross-engine theta start.")
charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds")); traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
long <- do.call(rbind, lapply(traits, function(x) { z <- charr; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
warnings <- character(); t0 <- Sys.time(); setTimeLimit(elapsed = 180, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0,
  start = list(theta = theta), control = glmmTMBControl(optCtrl = list(iter.max = 3000, eval.max = 4000))), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) {
  writeLines(c(paste("ERROR:", conditionMessage(fit)), unique(warnings)), file.path(root, "analysis", "cache", "charr_glmmTMB_from_gllvm_failure.txt"))
  out <- data.frame(candidate = "glmmTMB_from_gllvm_theta", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit))
} else {
  saveRDS(fit, file.path(root, "analysis", "cache", "charr_glmmTMB_from_gllvm_theta.rds"))
  grad <- max(abs(fit$obj$gr(fit$fit$par)))
  out <- data.frame(candidate = "glmmTMB_from_gllvm_theta", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence,
    pd_hessian = isTRUE(fit$sdr$pdHess), gradient = grad, objective = fit$fit$objective, note = paste(unique(warnings), collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "charr_glmm_from_gllvm_attempt.csv"), row.names = FALSE)
cat("Cross-engine glmmTMB warm-start attempt complete.\n")
