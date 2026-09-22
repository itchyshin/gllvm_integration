#!/usr/bin/env Rscript

# Independent optimizer and optional jittered start for one grid candidate.
# The original fitted frame preserves its response order, scaling, and keys.
args <- commandArgs(trailingOnly = TRUE)
if (!(length(args) %in% c(5L, 6L))) stop("Usage: refine_candidate.R input_fit output_dir label seed theta_jitter_sd [BFGS|nlminb]")
input <- args[[1L]]
out <- args[[2L]]
label <- args[[3L]]
seed <- as.integer(args[[4L]])
jitter_sd <- as.numeric(args[[5L]])
optimizer <- if (length(args) == 6L) args[[6L]] else "BFGS"
if (is.na(seed) || !is.finite(jitter_sd) || jitter_sd < 0) stop("Invalid seed or jitter.")
if (!optimizer %in% c("BFGS", "nlminb")) stop("Unknown optimizer.")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(glmmTMB))
input_object <- readRDS(input)
base <- if (inherits(input_object, "glmmTMB")) input_object else input_object$fit
if (!inherits(base, "glmmTMB")) stop("Input must contain a glmmTMB fit.")
original_frame <- base$frame
if (!(nrow(original_frame) %in% c(9900L, 12600L)) || anyNA(original_frame$value)) {
  stop("The expected 9,900- or 12,600-response design was not recovered.")
}
parameters <- base$obj$env$parList(base$fit$par)
start <- parameters[c("beta", "betadisp", "theta")]
set.seed(seed)
if (jitter_sd > 0) start$theta <- start$theta + stats::rnorm(length(start$theta), sd = jitter_sd)
warnings <- character()
t0 <- Sys.time()
fit <- withCallingHandlers(
  tryCatch(glmmTMB::glmmTMB(
    stats::formula(base), data = original_frame, family = stats::gaussian(),
    dispformula = ~ 0 + trait, start = start,
    control = if (optimizer == "BFGS") glmmTMB::glmmTMBControl(
      optimizer = stats::optim, optArgs = list(method = "BFGS"),
      optCtrl = list(maxit = 4000L, reltol = 1e-13)) else
      glmmTMB::glmmTMBControl(optimizer = stats::nlminb,
                              optCtrl = list(iter.max = 5000L, eval.max = 6000L,
                                             rel.tol = 1e-12))
  ), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }
)
seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
receipt <- list(label = label, seed = seed, jitter_sd = jitter_sd,
                optimizer = optimizer,
                input_fit_md5 = unname(tools::md5sum(input)),
                seconds = seconds, warnings = unique(warnings),
                baseline_objective = base$fit$objective,
                baseline_max_gradient = max(abs(base$obj$gr(base$fit$par))))
if (inherits(fit, "error")) {
  receipt$status <- "error"
  receipt$error <- conditionMessage(fit)
  saveRDS(receipt, file.path(out, paste0(label, ".receipt.rds")))
  stop(receipt$error)
}
receipt$status <- "fitted"
receipt$objective <- fit$fit$objective
receipt$AIC <- stats::AIC(fit)
receipt$BIC <- stats::BIC(fit)
receipt$convergence <- fit$fit$convergence
receipt$pd_hessian <- isTRUE(fit$sdr$pdHess)
receipt$max_gradient <- tryCatch(max(abs(fit$obj$gr(fit$fit$par))), error = function(e) NA_real_)
vc0 <- glmmTMB::VarCorr(base)$cond
vc1 <- glmmTMB::VarCorr(fit)$cond
if (!identical(names(vc0), names(vc1))) stop("Covariance block names changed.")
receipt$covariance_max_abs_change <- max(vapply(names(vc0), function(nm) {
  max(abs(as.matrix(vc0[[nm]]) - as.matrix(vc1[[nm]])))
}, numeric(1)))
receipt$objective_improvement <- receipt$baseline_objective - receipt$objective
saveRDS(fit, file.path(out, paste0(label, ".fit.rds")))
saveRDS(receipt, file.path(out, paste0(label, ".receipt.rds")))
cat(sprintf("%s: %.2f sec, objective %.6f (improvement %.6g), convergence %s, PD Hessian %s, gradient %.6g, covariance delta %.6g\n",
            label, seconds, receipt$objective, receipt$objective_improvement,
            receipt$convergence, receipt$pd_hessian, receipt$max_gradient,
            receipt$covariance_max_abs_change))
