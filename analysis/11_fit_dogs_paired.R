#!/usr/bin/env Rscript

# Matched ML Gaussian dog-score covariance fits on the frozen repeated records.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
source(file.path(root, "analysis", "10_freeze_dogs.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB) })
set.seed(20260906)
dogs <- readRDS(file.path(root, "analysis", "cache", "dogs_analysis.rds"))
traits <- c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking")
long <- do.call(rbind, lapply(traits, function(x) { z <- dogs; z$value <- z[[x]]; z$trait <- x; z }))
long$trait <- factor(long$trait, levels = traits); rownames(long) <- NULL
glmm_formula <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) +
  (rr(0 + trait | occasion, d = 1) + diag(0 + trait | occasion))
gllvm_formula <- value ~ 0 + trait + trait:year_in_study +
  latent(0 + trait | individual, d = 1, unique = TRUE) +
  latent(0 + trait | occasion, d = 1, unique = TRUE)
capture <- function(engine, candidate_label, expr) {
  candidate <- begin_candidate(root, "dogs", candidate_label)
  warnings <- character(); t0 <- Sys.time()
  fit <- withCallingHandlers(tryCatch(force(expr), error = function(e) e),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(fit, "error")) {
    mark_candidate_failed(candidate, conditionMessage(fit))
    writeLines(c(paste("ERROR:", conditionMessage(fit)), unique(warnings)), file.path(root, "analysis", "cache", paste0("dogs_", engine, "_failure.txt")))
    return(list(fit = NULL, candidate = candidate, record = data.frame(dataset = "dogs", engine = engine, status = "FAILED", seconds = sec, warnings = paste(warnings, collapse = " | "), error = conditionMessage(fit))))
  }
  list(fit = fit, candidate = candidate, record = data.frame(dataset = "dogs", engine = engine, status = "FITTED", seconds = sec, warnings = paste(warnings, collapse = " | "), error = ""))
}
g <- capture("glmmTMB", "glmmTMB_ml", glmmTMB(glmm_formula, data = long, family = gaussian(), dispformula = ~ 0,
  control = glmmTMBControl(optCtrl = list(iter.max = 3000, eval.max = 4000))))
x <- capture("gllvmTMB", "gllvmTMB_ml", gllvmTMB(gllvm_formula, data = long, trait = "trait", unit = "individual", unit_obs = "occasion",
  family = gaussian(), REML = FALSE,
  control = gllvmTMBcontrol(optimizer = "nlminb", n_init = 3L, init_jitter = 0.02, start_method = list(method = "indep"),
    optArgs = list(control = list(iter.max = 3000, eval.max = 4000)))))
if (!is.null(g$fit)) mark_candidate_succeeded(g$candidate, list(data = long, formula = glmm_formula, fit = g$fit))
if (!is.null(x$fit)) mark_candidate_succeeded(x$candidate, list(data = long, formula = gllvm_formula, fit = x$fit))
utils::write.csv(do.call(rbind, list(g$record, x$record)), file.path(root, "analysis", "results", "dogs_fit_attempts.csv"), row.names = FALSE)
cat("Dogs paired fitting complete.\n")
