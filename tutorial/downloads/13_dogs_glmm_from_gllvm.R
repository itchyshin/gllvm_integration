#!/usr/bin/env Rscript

# Map the accepted gllvmTMB rank-one covariance decomposition to a glmmTMB
# theta warm start, retaining the repeated dog records and fixed design.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "dogs", "glmmTMB_from_gllvm_theta")
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB) })
gfit <- readRDS(file.path(root, "analysis", "cache", "dogs_gllvmTMB_BFGS.rds"))
loading <- function(S) { e <- eigen((S + t(S)) / 2, symmetric = TRUE); sqrt(max(e$values[1], 0)) * e$vectors[, 1] }
parts <- function(level) {
  total <- extract_Sigma(gfit, level = level, part = "total", link_residual = "none")$Sigma
  shared <- extract_Sigma(gfit, level = level, part = "shared", link_residual = "none")$Sigma
  unique <- extract_Sigma(gfit, level = level, part = "unique", link_residual = "none")$Sigma
  if (is.null(unique)) unique <- total - shared
  list(shared = shared, unique = unique)
}
B <- parts("unit"); W <- parts("unit_obs")
theta <- c(loading(B$shared), log(sqrt(pmax(diag(B$unique), 1e-10))), loading(W$shared), log(sqrt(pmax(diag(W$unique), 1e-10))))
if (length(theta) != 16L || any(!is.finite(theta))) stop("Invalid gllvmTMB-derived theta start.")
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds")); traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
t0 <- Sys.time(); warnings <- character(); setTimeLimit(elapsed = 180, transient = TRUE)
fit <- withCallingHandlers(tryCatch(glmmTMB(form, data = long, family = gaussian(), dispformula = ~ 0,
  start = list(theta = theta), control = glmmTMBControl(optCtrl = list(iter.max = 3000, eval.max = 4000))), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
if (inherits(fit, "error")) {
  mark_candidate_failed(candidate, conditionMessage(fit))
  writeLines(c(paste("ERROR:", conditionMessage(fit)), warnings), file.path(root, "analysis", "cache", "dogs_glmmTMB_from_gllvm_failure.txt"))
  out <- data.frame(candidate = "glmmTMB_from_gllvm_theta", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(fit))
} else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "glmmTMB_from_gllvm_theta", status = "FITTED", seconds = elapsed, convergence = fit$fit$convergence, pd_hessian = isTRUE(fit$sdr$pdHess), gradient = max(abs(fit$obj$gr(fit$fit$par))), objective = fit$fit$objective, note = paste(warnings, collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_glmm_from_gllvm_attempt.csv"), row.names = FALSE)
cat("Dogs cross-engine glmmTMB refinement complete.\n")
