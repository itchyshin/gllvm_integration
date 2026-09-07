#!/usr/bin/env Rscript

# Bounded numerical-repair ladder for the charr paired fit.  It never overwrites
# the primary result: only a candidate meeting all declared health checks is
# eligible for promotion by the caller.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
set.seed(20260906)
source(file.path(root, "analysis", "01_freeze_data.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB) })

charr <- readRDS(file.path(root, "analysis", "cache", "charr_analysis.rds"))
traits <- c("log1p_Velocity", "Exit.time", "log_Ang.vel")
long <- do.call(rbind, lapply(traits, function(x) { z <- charr; z$value <- z[[x]]; z$trait <- x; z }))
long$trait <- factor(long$trait, levels = traits)
rownames(long) <- NULL
form_glmm <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
form_gllvm <- value ~ 0 + trait + trait:Treatment + trait:Morph + trait:Tmean +
  latent(0 + trait | individual, d = 1, unique = TRUE) +
  latent(0 + trait | occasion, d = 1, unique = TRUE)

capture <- function(label, expr) {
  candidate <- begin_candidate(root, "charr", label)
  warns <- character(); t0 <- Sys.time()
  setTimeLimit(elapsed = 180, transient = TRUE)
  on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE), add = TRUE)
  obj <- withCallingHandlers(tryCatch(force(expr), error = function(e) e),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(obj, "error")) {
    mark_candidate_failed(candidate, conditionMessage(obj))
    writeLines(c(paste("ERROR:", conditionMessage(obj)), unique(warns)), file.path(root, "analysis", "cache", paste0("charr_", label, "_failure.txt")))
    ans <- data.frame(candidate = label, status = "FAILED", seconds = elapsed, convergence = NA, pd_hessian = NA, gradient = NA, note = conditionMessage(obj))
    utils::write.table(ans, file.path(root, "analysis", "results", "charr_repair_progress.csv"), sep = ",", row.names = FALSE,
                       col.names = !file.exists(file.path(root, "analysis", "results", "charr_repair_progress.csv")), append = file.exists(file.path(root, "analysis", "results", "charr_repair_progress.csv")))
    return(ans)
  }
  mark_candidate_succeeded(candidate, obj)
  if (inherits(obj, "glmmTMB")) {
    grad <- tryCatch(max(abs(obj$obj$gr(obj$fit$par))), error = function(e) NA_real_)
    ans <- data.frame(candidate = label, status = "FITTED", seconds = elapsed,
      convergence = obj$fit$convergence, pd_hessian = isTRUE(obj$sdr$pdHess), gradient = grad,
      note = paste(c(obj$fit$message, unique(warns)), collapse = " | "))
  } else {
    ans <- data.frame(candidate = label, status = "FITTED", seconds = elapsed,
      convergence = as.integer(isTRUE(obj$fit_health$converged)), pd_hessian = isTRUE(obj$fit_health$pd_hessian),
      gradient = obj$fit_health$max_gradient, note = paste(unique(warns), collapse = " | "))
  }
  utils::write.table(ans, file.path(root, "analysis", "results", "charr_repair_progress.csv"), sep = ",", row.names = FALSE,
                     col.names = !file.exists(file.path(root, "analysis", "results", "charr_repair_progress.csv")), append = file.exists(file.path(root, "analysis", "results", "charr_repair_progress.csv")))
  ans
}

bfgs <- readRDS(file.path(root, "analysis", "cache", "charr_glmmTMB_ml.rds"))$fit
pl <- bfgs$obj$env$parList(bfgs$fit$par)
warm_start <- pl[c("beta", "betadisp", "theta")]

unlink(file.path(root, "analysis", "results", "charr_repair_progress.csv"))
out <- list(
  capture("gllvmTMB_BFGS", gllvmTMB(
    form_gllvm, data = long, trait = "trait", unit = "individual", unit_obs = "occasion",
    family = gaussian(), REML = FALSE,
    control = gllvmTMBcontrol(start_method = list(method = "indep"), optimizer = "optim",
      optArgs = list(method = "BFGS", control = list(maxit = 3000, reltol = 1e-12))))),
  capture("glmmTMB_residual_start", glmmTMB(
    form_glmm, data = long, family = gaussian(), dispformula = ~ 0,
    control = glmmTMBControl(start_method = list(method = "res", jitter.sd = 0.05),
      optCtrl = list(iter.max = 3000, eval.max = 4000)))),
  capture("glmmTMB_nlminb_from_bfgs", glmmTMB(
    form_glmm, data = long, family = gaussian(), dispformula = ~ 0, start = warm_start,
    control = glmmTMBControl(optCtrl = list(iter.max = 3000, eval.max = 4000))))
)
out <- do.call(rbind, out)
utils::write.csv(out, file.path(root, "analysis", "results", "charr_repair_attempts.csv"), row.names = FALSE)
cat("Repair attempts complete.\n")
