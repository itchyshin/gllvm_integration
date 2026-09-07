#!/usr/bin/env Rscript

# One bounded three-start gllvmTMB repair after the single-start and BFGS paths.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
candidate <- begin_candidate(root, "charr", "gllvmTMB_nlminb_multistart3")
set.seed(20260906)
source(file.path(root, "analysis", "01_freeze_data.R"))
suppressPackageStartupMessages(library(gllvmTMB))
charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds"))
traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
long <- do.call(rbind, lapply(traits, function(x) { z <- charr; z$value <- z[[x]]; z$trait <- x; z }))
long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
form <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean +
  latent(0 + trait | individual, d = 1, unique = TRUE) +
  latent(0 + trait | occasion, d = 1, unique = TRUE)
started <- Sys.time(); warnings <- character()
setTimeLimit(elapsed = 180, transient = TRUE)
on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE), add = TRUE)
fit <- withCallingHandlers(tryCatch(gllvmTMB(
  form, data = long, trait = "trait", unit = "individual", unit_obs = "occasion",
  family = gaussian(), REML = FALSE,
  control = gllvmTMBcontrol(optimizer = "nlminb", n_init = 3L, init_jitter = 0.02,
    start_method = list(method = "indep"), optArgs = list(control = list(iter.max = 3000, eval.max = 4000))
)), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
if (inherits(fit, "error")) {
  mark_candidate_failed(candidate, conditionMessage(fit))
  writeLines(c(paste("ERROR:", conditionMessage(fit)), unique(warnings)), file.path(root, "analysis", "cache", "charr_gllvmTMB_multistart_failure.txt"))
  out <- data.frame(candidate = "gllvmTMB_nlminb_multistart3", status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, note = conditionMessage(fit))
} else {
  mark_candidate_succeeded(candidate, fit)
  out <- data.frame(candidate = "gllvmTMB_nlminb_multistart3", status = "FITTED", seconds = elapsed,
    convergence = as.integer(isTRUE(fit$fit_health$converged)), pd_hessian = isTRUE(fit$fit_health$pd_hessian), gradient = fit$fit_health$max_gradient,
    note = paste(unique(warnings), collapse = " | "))
}
utils::write.csv(out, file.path(root, "analysis", "results", "charr_gllvm_multistart_attempt.csv"), row.names = FALSE)
cat("gllvmTMB multistart repair complete.\n")
