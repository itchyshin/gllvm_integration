#!/usr/bin/env Rscript

# Publish only aggregate rank/data/diagnostic tables.  Fitted objects and the
# private dog records remain under ignored analysis/cache/ and analysis/data/.
args <- commandArgs(trailingOnly = TRUE)
if (!(length(args) %in% c(1L, 2L)))
  stop("Usage: export_aggregate_results.R grid-directory [sensitivity11-directory]")
root <- normalizePath(getwd(), mustWork = TRUE)
grid <- normalizePath(args[[1L]], mustWork = TRUE)
cache_root <- dirname(grid)
out <- file.path(root, "analysis", "dogs14", "results")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

initial <- utils::read.csv(file.path(grid, "candidate_summary.csv"))
if (nrow(initial) != 16L || anyDuplicated(initial$candidate)) stop("Incomplete first-pass grid.")
refine_dirs <- list.dirs(cache_root, recursive = FALSE, full.names = TRUE)
refine_dirs <- refine_dirs[grepl("^refine-", basename(refine_dirs))]
refinements <- do.call(rbind, lapply(refine_dirs, function(d) {
  process_path <- file.path(d, "process.txt")
  if (!file.exists(process_path)) return(NULL)
  p <- strsplit(readLines(process_path), "=", fixed = TRUE)
  p <- stats::setNames(vapply(p, function(x) paste(x[-1L], collapse = "="), character(1)),
                       vapply(p, `[[`, character(1), 1L))
  files <- list.files(d, pattern = "[.]receipt[.]rds$", full.names = TRUE)
  x <- if (length(files) == 1L) tryCatch(readRDS(files[[1L]]), error = function(e) NULL) else NULL
  route <- if (!is.null(x) && !is.null(x$optimizer)) x$optimizer else
    if ("optimizer" %in% names(p)) p[["optimizer"]] else "BFGS"
  data.frame(
    receipt_dir = d,
    candidate = p[["candidate"]],
    route = route,
    seed = suppressWarnings(as.integer(p[["seed"]])),
    jitter_sd = suppressWarnings(as.numeric(p[["jitter_sd"]])),
    input_fit_md5 = if (is.null(x) || is.null(x$input_fit_md5)) NA_character_ else x$input_fit_md5,
    process_status = p[["status"]],
    seconds = as.numeric(p[["elapsed_seconds"]]),
    fit_status = if (is.null(x)) "no_fit_receipt" else x$status,
    convergence = if (is.null(x) || is.null(x$convergence)) NA_integer_ else x$convergence,
    pd_hessian = if (is.null(x) || is.null(x$pd_hessian)) NA else x$pd_hessian,
    max_gradient = if (is.null(x) || is.null(x$max_gradient)) NA_real_ else x$max_gradient,
    AIC = if (is.null(x) || is.null(x$AIC)) NA_real_ else x$AIC,
    BIC = if (is.null(x) || is.null(x$BIC)) NA_real_ else x$BIC,
    objective_improvement = if (is.null(x) || is.null(x$objective_improvement)) NA_real_ else x$objective_improvement,
    covariance_max_abs_change = if (is.null(x) || is.null(x$covariance_max_abs_change)) NA_real_ else x$covariance_max_abs_change,
    stringsAsFactors = FALSE
  )
}))
if (!is.null(refinements)) {
  grid_fit_hash <- stats::setNames(
    unname(tools::md5sum(file.path(grid, paste0(initial$candidate, ".fit.rds")))),
    initial$candidate)
  refinements$source_match <- !is.na(refinements$input_fit_md5) &
    refinements$candidate %in% names(grid_fit_hash) &
    refinements$input_fit_md5 == unname(grid_fit_hash[refinements$candidate])
  refinements$fit_healthy <- with(refinements,
    source_match & process_status == "exited" & fit_status == "fitted" &
      !is.na(convergence) & convergence == 0L & !is.na(pd_hessian) & pd_hessian &
      is.finite(max_gradient) & max_gradient <= .01 &
      is.finite(covariance_max_abs_change) & covariance_max_abs_change < .001)
  utils::write.csv(refinements[setdiff(names(refinements), "receipt_dir")],
                   file.path(out, "refinement_attempts.csv"), row.names = FALSE)
}

final <- initial
final$selected_route <- ifelse(final$fit_healthy, "first_pass", "unqualified")
selected_fits <- stats::setNames(file.path(grid, paste0(initial$candidate, ".fit.rds")),
                                  initial$candidate)
if (!is.null(refinements)) for (i in seq_len(nrow(final))) {
  cand <- final$candidate[[i]]
  eligible <- refinements[refinements$candidate == cand & refinements$fit_healthy, ]
  if (!nrow(eligible)) next
  r <- eligible[which.min(eligible$AIC), ]
  if (!isTRUE(final$fit_healthy[[i]]) || r$AIC <= final$AIC[[i]]) {
    final$fit_healthy[[i]] <- TRUE
    final$selected_route[[i]] <- paste0(r$route, "_seed", r$seed,
                                        "_jitter", r$jitter_sd)
    fit_files <- list.files(r$receipt_dir, pattern = "[.]fit[.]rds$", full.names = TRUE)
    if (length(fit_files) != 1L) stop("Expected one selected refinement fit for ", cand)
    selected_fits[[cand]] <- fit_files[[1L]]
    final$AIC[[i]] <- r$AIC
    final$BIC[[i]] <- r$BIC
    final$max_gradient[[i]] <- r$max_gradient
    final$convergence[[i]] <- r$convergence
    final$pd_hessian[[i]] <- r$pd_hessian
  }
}
eligible <- final$fit_healthy & is.finite(final$AIC) & is.finite(final$BIC)
if (!any(eligible)) stop("No healthy rank candidate after refinements.")
final$delta_AIC <- final$AIC - min(final$AIC[eligible])
final$delta_BIC <- final$BIC - min(final$BIC[eligible])
final$BIC_nobs <- 12600L
utils::write.csv(final, file.path(out, "rank_grid_refined.csv"), row.names = FALSE)

# The two criterion leaders' mean-model coefficients are exploratory point
# estimates on the standardised score scale.  No individual records or fitted
# objects are exported.  These come from the same numerically selected routes
# used by rank_grid_refined.csv, including a qualifying refinement if needed.
fixed_effects <- do.call(rbind, lapply(c("B1_W1", "B3_W3"), function(cand) {
  row <- final[final$candidate == cand, ]
  if (nrow(row) != 1L || !isTRUE(row$fit_healthy))
    stop("Criterion leader lacks a healthy fit: ", cand)
  stored <- readRDS(selected_fits[[cand]])
  model <- if (inherits(stored, "glmmTMB")) stored else stored$fit
  if (!inherits(model, "glmmTMB")) stop("Selected fit has the wrong object type: ", cand)
  coefs <- glmmTMB::fixef(model)$cond
  if (length(coefs) != 28L || any(!is.finite(coefs)))
    stop("Unexpected fixed-effect coefficients for ", cand)
  names0 <- names(coefs)
  intercept <- !grepl(":year_in_study$", names0)
  if (sum(intercept) != 14L ||
      !setequal(sub("^traitscore_", "", names0[intercept]),
                sub(":year_in_study$", "", sub("^traitscore_", "", names0[!intercept]))))
    stop("Fixed-effect names differ from the declared fourteen-score formula.")
  data.frame(candidate = cand,
             score = sub(":year_in_study$", "", sub("^traitscore_", "", names0)),
             term = ifelse(intercept, "intercept_at_year_0", "linear_year_slope"),
             estimate_standardised = unname(as.numeric(coefs)),
             selected_route = row$selected_route,
             stringsAsFactors = FALSE)
}))
utils::write.csv(fixed_effects, file.path(out, "selected_fixed_effects.csv"), row.names = FALSE)

copy_aggregate <- function(path, name) {
  if (!file.exists(path)) stop("Aggregate input missing: ", path)
  if (!file.copy(path, file.path(out, name), overwrite = TRUE)) stop("Cannot export ", name)
}
for (name in c("source_manifest.csv", "score_audit.csv", "score_by_year.csv"))
  copy_aggregate(file.path(cache_root, "audit", name), name)
rank_dir <- file.path(cache_root, "rank-sensitivity")
for (name in c("change_summary.csv", "trait_indices.csv", "pairwise_comparison.csv"))
  copy_aggregate(file.path(rank_dir, name), paste0("rank_", name))
screen_dir <- file.path(cache_root, "observation-screen")
for (name in c("observation_screen_summary.csv", "trait_residual_screen.csv"))
  copy_aggregate(file.path(screen_dir, name), name)
s11 <- if (length(args) == 2L) normalizePath(args[[2L]], mustWork = TRUE) else {
  candidates <- list.dirs(cache_root, recursive = FALSE, full.names = TRUE)
  candidates <- candidates[grepl("^sensitivity11-", basename(candidates))]
  baseline_fit_md5 <- unname(tools::md5sum(file.path(grid, "B3_W3.fit.rds")))
  baseline_receipt <- readRDS(file.path(grid, "B3_W3.receipt.rds"))
  source_md5 <- unname(tools::md5sum(file.path(root, "tutorial", "data", "dogs-modified.csv")))
  if (!identical(baseline_receipt$input_md5, source_md5))
    stop("Rank-three baseline was fitted to a different source file.")
  required <- c("change_summary.csv", "trait_indices.csv", "pairwise_comparison.csv")
  valid <- vapply(candidates, function(d) {
    receipt <- tryCatch(readRDS(file.path(d, "receipt.rds")), error = function(e) NULL)
    !is.null(receipt) && identical(receipt$input_md5, baseline_fit_md5) &&
      identical(receipt$baseline_rank, c(3L, 3L)) &&
      identical(receipt$sensitivity_rank, c(3L, 3L)) &&
      identical(receipt$annual_records, 900L) &&
      identical(receipt$responses, 9900L) &&
      all(file.exists(file.path(d, required)))
  }, logical(1))
  candidates <- candidates[valid]
  if (!length(candidates)) stop("No complete, source-matched 11-score sensitivity directory.")
  candidates[[order(file.info(candidates)$mtime, candidates, decreasing = TRUE)[[1L]]]]
}
for (name in c("change_summary.csv", "trait_indices.csv", "pairwise_comparison.csv"))
  copy_aggregate(file.path(s11, name), paste0("suite11_", name))
cat("Exported aggregate-only dog data, rank, sensitivity and diagnostic tables to ", out, ".\n", sep = "")
print(final[c("candidate", "fit_healthy", "selected_route", "AIC", "delta_AIC", "BIC", "delta_BIC")], row.names = FALSE)
