#!/usr/bin/env Rscript

# Matched-rank sensitivity after excluding three sparsest scores.  This is not
# another rank selection.  Both analyses retain the 900 annual records.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: sensitivity_11.R 14-score-B3_W3-fit output_dir")
input <- args[[1L]]
out <- args[[2L]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(glmmTMB))
baseline <- readRDS(input)
if (!inherits(baseline$fit, "glmmTMB")) stop("Expected fitted 14-score model.")
removed <- c("score_owner_directed_aggression", "score_stranger_directed_fear",
             "score_dog_rivalry")
all_traits <- levels(baseline$fit$frame$trait)
keep <- all_traits[!all_traits %in% removed]
if (length(all_traits) != 14L || length(keep) != 11L) stop("Unexpected trait suite.")
long <- droplevels(baseline$fit$frame[as.character(baseline$fit$frame$trait) %in% keep, ])
if (nrow(long) != 9900L || anyNA(long$value) ||
    length(unique(long$individual)) != 100L ||
    length(unique(long$occasion)) != 900L) stop("Sensitivity changed the annual design.")
form <- value ~ 0 + trait + trait:year_in_study +
  (rr(0 + trait | individual, d = 3) + diag(0 + trait | individual)) +
  rr(0 + trait | occasion, d = 3)
warnings <- character()
start <- Sys.time()
fit <- withCallingHandlers(
  tryCatch(glmmTMB::glmmTMB(
    form, data = long, family = stats::gaussian(), dispformula = ~ 0 + trait,
    control = glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 5000L, eval.max = 6000L))
  ), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }
)
seconds <- as.numeric(difftime(Sys.time(), start, units = "secs"))
receipt <- list(input_md5 = unname(tools::md5sum(input)), baseline_rank = c(3L, 3L),
                sensitivity_rank = c(3L, 3L), kept_traits = keep,
                removed_traits = removed, annual_records = 900L,
                responses = 9900L, seconds = seconds, warnings = unique(warnings))
if (inherits(fit, "error")) {
  receipt$status <- "fit_error"
  receipt$error <- conditionMessage(fit)
  saveRDS(receipt, file.path(out, "receipt.rds"))
  stop(receipt$error)
}
receipt$status <- "fitted"
receipt$objective <- fit$fit$objective
receipt$convergence <- fit$fit$convergence
receipt$pd_hessian <- isTRUE(fit$sdr$pdHess)
receipt$max_gradient <- max(abs(fit$obj$gr(fit$fit$par)))
receipt$healthy <- is.finite(receipt$objective) && receipt$convergence == 0L &&
  receipt$pd_hessian && is.finite(receipt$max_gradient) && receipt$max_gradient <= 0.01
vc <- glmmTMB::VarCorr(fit)$cond
blocks <- function(group, code) {
  nm <- names(vc)[sub("\\.[0-9]+$", "", names(vc)) == group]
  nm[vapply(vc[nm], function(x) names(attr(x, "blockCode"))[[1L]], character(1)) == code]
}
normalise <- function(x) {
  x <- as.matrix(x)
  names_x <- sub("^trait", "", rownames(x))
  if (!setequal(names_x, keep)) stop("Covariance labels changed.")
  x <- x[match(keep, names_x), match(keep, names_x), drop = FALSE]
  dimnames(x) <- list(keep, keep)
  x
}
bb <- normalise(vc[[blocks("individual", "rr")]])
bu <- normalise(vc[[blocks("individual", "diag")]])
ww <- normalise(vc[[blocks("occasion", "rr")]])
disp <- glmmTMB::fixef(fit)$disp
wanted <- paste0("trait", keep)
if (!setequal(names(disp), wanted)) stop("Dispersion labels changed.")
wu <- diag(exp(disp[match(wanted, names(disp))])^2, nrow = length(keep))
dimnames(wu) <- list(keep, keep)
mats <- list(B_shared = bb, B_unique = bu, W_shared = ww, W_unique = wu,
             B = bb + bu, W = ww + wu)
if (any(vapply(mats, function(x) min(eigen((x+t(x))/2, symmetric=TRUE,
                                            only.values=TRUE)$values) < -1e-8,
               logical(1)))) stop("Sensitivity covariance is not positive semidefinite.")
base <- baseline$matrices
index <- function(m) {
  data.frame(trait = rownames(m$B), repeatability = diag(m$B)/(diag(m$B)+diag(m$W)),
             c_B2 = diag(m$B_shared)/diag(m$B),
             c_W2 = diag(m$W_shared)/diag(m$W))
}
i0 <- index(lapply(base, function(x) x[keep, keep, drop = FALSE]))
i1 <- index(mats)
indices <- merge(i0, i1, by = "trait", suffixes = c("_14", "_11"), sort = FALSE)
for (nm in c("repeatability", "c_B2", "c_W2")) {
  indices[[paste0("delta_", nm)]] <- indices[[paste0(nm, "_11")]] - indices[[paste0(nm, "_14")]]
}
pair <- which(upper.tri(mats$B), arr.ind = TRUE)
pairwise <- data.frame(trait_1 = keep[pair[, 1]], trait_2 = keep[pair[, 2]])
for (lev in c("B", "W")) {
  pairwise[[paste0("rho_", lev, "_14")]] <- stats::cov2cor(base[[lev]][keep, keep])[pair]
  pairwise[[paste0("rho_", lev, "_11")]] <- stats::cov2cor(mats[[lev]])[pair]
  pairwise[[paste0("delta_rho_", lev)]] <-
    pairwise[[paste0("rho_", lev, "_11")]] - pairwise[[paste0("rho_", lev, "_14")]]
}
pairwise$contrast_14 <- pairwise$rho_B_14 - pairwise$rho_W_14
pairwise$contrast_11 <- pairwise$rho_B_11 - pairwise$rho_W_11
pairwise$delta_contrast <- pairwise$contrast_11 - pairwise$contrast_14
pairwise$contrast_sign_changed <- sign(pairwise$contrast_14) != sign(pairwise$contrast_11)
summarise <- function(x) c(max = max(abs(x)), median = stats::median(abs(x)))
summary <- rbind(
  data.frame(target = "B_correlation", t(summarise(pairwise$delta_rho_B))),
  data.frame(target = "W_correlation", t(summarise(pairwise$delta_rho_W))),
  data.frame(target = "B_minus_W_correlation", t(summarise(pairwise$delta_contrast))),
  data.frame(target = "repeatability", t(summarise(indices$delta_repeatability))),
  data.frame(target = "between_communality", t(summarise(indices$delta_c_B2))),
  data.frame(target = "within_communality", t(summarise(indices$delta_c_W2)))
)
summary$contrast_sign_changes <- ifelse(summary$target == "B_minus_W_correlation",
                                        sum(pairwise$contrast_sign_changed), NA_integer_)
utils::write.csv(summary, file.path(out, "change_summary.csv"), row.names = FALSE)
utils::write.csv(indices, file.path(out, "trait_indices.csv"), row.names = FALSE)
utils::write.csv(pairwise, file.path(out, "pairwise_comparison.csv"), row.names = FALSE)
saveRDS(fit, file.path(out, "fit.rds"))
saveRDS(receipt, file.path(out, "receipt.rds"))
cat(sprintf("11-score matched B3/W3 fit %.2f sec; healthy %s; max gradient %.6g.\n",
            seconds, receipt$healthy, receipt$max_gradient))
print(summary, row.names = FALSE)
