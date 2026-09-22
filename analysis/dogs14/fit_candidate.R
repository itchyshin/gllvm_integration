#!/usr/bin/env Rscript

# One candidate in the repeated 14-score dog rank grid.  Run this script in a
# separate, time-limited process so a stalled TMB optimisation cannot outlive
# the declared smoke or grid budget.  Fit objects and raw data stay in cache.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: fit_candidate.R d_B d_W output_dir")
d_B <- as.integer(args[[1L]])
d_W <- as.integer(args[[2L]])
if (is.na(d_B) || is.na(d_W) || !(d_B %in% 0:3) || !(d_W %in% 0:3)) {
  stop("Ranks must be integers from zero through three.")
}
output_dir <- args[[3L]]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
root <- normalizePath(getwd(), mustWork = TRUE)
source_path <- file.path(root, "analysis", "data", "dogs.csv")
if (!file.exists(source_path)) stop("Private source data are unavailable.")
suppressPackageStartupMessages(library(glmmTMB))

score_names <- c(
  "score_stranger_directed_aggression", "score_owner_directed_aggression",
  "score_dog_directed_aggression", "score_dog_directed_fear", "score_dog_rivalry",
  "score_trainability", "score_chasing", "score_stranger_directed_fear",
  "score_nonsocial_fear", "score_separation_related_problems",
  "score_touch_sensitivity", "score_excitability",
  "score_attachment_attention_seeking", "score_energy"
)
raw <- utils::read.csv(source_path, check.names = FALSE)
trimmed <- trimws(names(raw))
if (anyDuplicated(trimmed)) stop("Trimming source column names creates duplicates.")
names(raw) <- trimmed
required <- c("subject_id", "year_in_study", score_names)
if (!all(required %in% names(raw))) stop("Expected source fields are missing.")
raw <- raw[order(raw$subject_id, raw$year_in_study), required]
if (nrow(raw) != 900L || length(unique(raw$subject_id)) != 100L ||
    any(table(raw$subject_id) != 9L) ||
    !identical(sort(unique(raw$year_in_study)), 0:8) ||
    anyNA(raw) || anyDuplicated(raw[c("subject_id", "year_in_study")])) {
  stop("The declared 100-dog, nine-year complete panel was not recovered.")
}
if (!all(vapply(raw[score_names], is.numeric, logical(1)))) stop("All scores must be numeric.")
score_means <- vapply(raw[score_names], mean, numeric(1))
score_sds <- vapply(raw[score_names], stats::sd, numeric(1))
if (any(!is.finite(score_sds)) || any(score_sds <= 0)) stop("Invalid score scaling.")
wide <- raw
wide[score_names] <- Map(function(x, m, s) (x - m) / s,
                         raw[score_names], score_means, score_sds)
wide$individual <- factor(wide$subject_id)
wide$occasion <- interaction(wide$individual, wide$year_in_study,
                             drop = TRUE, sep = "__")
long <- do.call(rbind, lapply(score_names, function(nm) {
  data.frame(individual = wide$individual, occasion = wide$occasion,
             year_in_study = wide$year_in_study, trait = nm,
             value = wide[[nm]])
}))
long$trait <- factor(long$trait, levels = score_names)
rownames(long) <- NULL
if (nrow(long) != 12600L || anyNA(long$value)) stop("The stacked design changed.")

fixed <- "value ~ 0 + trait + trait:year_in_study"
b_term <- if (d_B == 0L) "diag(0 + trait | individual)" else
  sprintf("(rr(0 + trait | individual, d = %d) + diag(0 + trait | individual))", d_B)
w_term <- if (d_W == 0L) "" else sprintf(" + rr(0 + trait | occasion, d = %d)", d_W)
form <- stats::as.formula(paste0(fixed, " + ", b_term, w_term))
label <- sprintf("B%d_W%d", d_B, d_W)
warnings <- character()
start <- Sys.time()
fit <- withCallingHandlers(
  tryCatch(glmmTMB::glmmTMB(
    form, data = long, family = stats::gaussian(),
    dispformula = ~ 0 + trait,
    control = glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 5000L, eval.max = 6000L))
  ), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }
)
seconds <- as.numeric(difftime(Sys.time(), start, units = "secs"))
input_hash <- unname(tools::md5sum(source_path))
base <- list(label = label, d_B = d_B, d_W = d_W, seconds = seconds,
             input_md5 = input_hash, n_dogs = 100L, n_years = 9L,
             n_records = 900L, n_responses = nrow(long),
             formula = deparse(form), dispersion_formula = "~ 0 + trait",
             score_names = score_names, means = score_means, sds = score_sds,
             zero_counts = vapply(raw[score_names], function(x) sum(x == 0), integer(1)),
             warnings = unique(warnings),
             R = R.version.string, glmmTMB = as.character(utils::packageVersion("glmmTMB")))
if (inherits(fit, "error")) {
  base$status <- "fit_error"
  base$error <- conditionMessage(fit)
  saveRDS(base, file.path(output_dir, paste0(label, ".receipt.rds")))
  stop(base$error)
}

# Each declared covariance component is reconstructed independently.  W's
# trait-specific dispersion is Psi_W and must not be added a second time.
vc <- glmmTMB::VarCorr(fit)$cond
block_names <- names(vc)
code <- function(x) names(attr(x, "blockCode"))[1L]
normalise <- function(x) {
  x <- as.matrix(x)
  nm <- sub("^trait", "", rownames(x))
  if (!setequal(nm, score_names)) stop("Covariance trait labels do not match.")
  x <- x[match(score_names, nm), match(score_names, nm), drop = FALSE]
  dimnames(x) <- list(score_names, score_names)
  x
}
blocks <- function(group, kind) {
  nm <- block_names[sub("\\.[0-9]+$", "", block_names) == group]
  nm[vapply(vc[nm], code, character(1)) == kind]
}
zero <- matrix(0, length(score_names), length(score_names),
               dimnames = list(score_names, score_names))
b_rr <- blocks("individual", "rr")
b_diag <- blocks("individual", "diag")
w_rr <- blocks("occasion", "rr")
if (length(b_rr) != as.integer(d_B > 0L) || length(b_diag) != 1L ||
    length(w_rr) != as.integer(d_W > 0L) || length(blocks("occasion", "diag"))) {
  stop("Fitted covariance blocks do not match the declared design.")
}
log_sd <- glmmTMB::fixef(fit)$disp
wanted <- paste0("trait", score_names)
if (length(log_sd) != 14L || !setequal(names(log_sd), wanted)) {
  stop("Trait-specific dispersion does not identify all 14 scores.")
}
psi_W <- diag(exp(log_sd[match(wanted, names(log_sd))])^2, nrow = 14L)
dimnames(psi_W) <- list(score_names, score_names)
mats <- list(B_shared = if (d_B) normalise(vc[[b_rr]]) else zero,
             B_unique = normalise(vc[[b_diag]]),
             W_shared = if (d_W) normalise(vc[[w_rr]]) else zero,
             W_unique = psi_W)
mats$B <- mats$B_shared + mats$B_unique
mats$W <- mats$W_shared + mats$W_unique
check <- lapply(names(mats), function(nm) {
  x <- mats[[nm]]
  eig <- eigen((x + t(x)) / 2, symmetric = TRUE, only.values = TRUE)$values
  data.frame(matrix = nm, symmetric_error = max(abs(x - t(x))),
             min_eigenvalue = min(eig), effective_rank = sum(eig > 1e-8),
             finite = all(is.finite(x)))
})
check <- do.call(rbind, check)
reconstructed <- all(check$finite) && all(check$symmetric_error <= 1e-8) &&
  all(check$min_eigenvalue >= -1e-8) &&
  check$effective_rank[check$matrix == "B_shared"] <= d_B &&
  check$effective_rank[check$matrix == "W_shared"] <= d_W &&
  max(abs(mats$B - mats$B_shared - mats$B_unique)) <= 1e-8 &&
  max(abs(mats$W - mats$W_shared - mats$W_unique)) <= 1e-8
gradient <- tryCatch(max(abs(fit$obj$gr(fit$fit$par))), error = function(e) NA_real_)
base$status <- "fitted"
base$objective <- fit$fit$objective
base$logLik <- as.numeric(stats::logLik(fit))
base$npar <- attr(stats::logLik(fit), "df")
base$AIC <- stats::AIC(fit)
base$BIC <- stats::BIC(fit)
base$BIC_nobs <- stats::nobs(fit)
base$convergence <- fit$fit$convergence
base$convergence_message <- fit$fit$message
base$pd_hessian <- isTRUE(fit$sdr$pdHess)
base$max_gradient <- gradient
base$covariance_valid <- reconstructed
base$near_zero_unique_B <- min(diag(mats$B_unique)) < 1e-6
base$near_zero_unique_W <- min(diag(mats$W_unique)) < 1e-6
base$fit_healthy <- is.finite(base$objective) && identical(base$convergence, 0L) &&
  base$pd_hessian && is.finite(gradient) && gradient <= 0.01 && reconstructed
saveRDS(list(fit = fit, matrices = mats), file.path(output_dir, paste0(label, ".fit.rds")))
saveRDS(base, file.path(output_dir, paste0(label, ".receipt.rds")))
utils::write.csv(check, file.path(output_dir, paste0(label, ".matrix-check.csv")), row.names = FALSE)
cat(sprintf("%s: fit in %.2f s; AIC %.2f, BIC %.2f, convergence %s, PD Hessian %s, max gradient %.6g, covariance valid %s\n",
            label, seconds, base$AIC, base$BIC, base$convergence,
            base$pd_hessian, gradient, reconstructed))
