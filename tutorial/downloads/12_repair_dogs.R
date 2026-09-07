#!/usr/bin/env Rscript

# Bounded convergence refinements for the matched dogs fit.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB) })
set.seed(20260906)
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds"))
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z })); long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
fg <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
fx <- value ~ 0 + trait + trait:year_in_study +
  latent(0 + trait | individual, d = 1, unique = TRUE) + latent(0 + trait | occasion, d = 1, unique = TRUE)
record <- function(label, engine, expr) {
  candidate <- begin_candidate(root, "dogs", label)
  warnings <- character(); t0 <- Sys.time(); setTimeLimit(elapsed = 180, transient = TRUE)
  obj <- withCallingHandlers(tryCatch(force(expr), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  sec <- as.numeric(difftime(Sys.time(), t0, units = "secs")); setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE)
  if (inherits(obj, "error")) {
    mark_candidate_failed(candidate, conditionMessage(obj))
    return(data.frame(candidate = label, engine = engine, status = "FAILED", seconds = sec, convergence = NA, pd_hessian = NA, gradient = NA, objective = NA, note = conditionMessage(obj)))
  }
  mark_candidate_succeeded(candidate, obj)
  if (engine == "glmmTMB") data.frame(candidate = label, engine = engine, status = "FITTED", seconds = sec, convergence = obj$fit$convergence, pd_hessian = isTRUE(obj$sdr$pdHess), gradient = max(abs(obj$obj$gr(obj$fit$par))), objective = obj$fit$objective, note = paste(warnings, collapse = " | ")) else
    data.frame(candidate = label, engine = engine, status = "FITTED", seconds = sec, convergence = as.integer(isTRUE(obj$fit_health$converged)), pd_hessian = isTRUE(obj$fit_health$pd_hessian), gradient = obj$fit_health$max_gradient, objective = obj$fit_health$objective, note = paste(warnings, collapse = " | "))
}
out <- rbind(
  record("glmmTMB_residual_start", "glmmTMB", glmmTMB(fg, data = long, family = gaussian(), dispformula = ~ 0,
    control = glmmTMBControl(start_method = list(method = "res", jitter.sd = 0.05), optCtrl = list(iter.max = 3000, eval.max = 4000)))),
  record("gllvmTMB_BFGS", "gllvmTMB", gllvmTMB(fx, data = long, trait = "trait", unit = "individual", unit_obs = "occasion", family = gaussian(), REML = FALSE,
    control = gllvmTMBcontrol(start_method = list(method = "indep"), optimizer = "optim", optArgs = list(method = "BFGS", control = list(maxit = 3000, reltol = 1e-12)))))
)
utils::write.csv(out, file.path(root, "analysis", "results", "dogs_repair_attempts.csv"), row.names = FALSE)
cat("Dogs repair attempts complete.\n")
