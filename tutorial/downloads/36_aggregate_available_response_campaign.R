#!/usr/bin/env Rscript

# Combine the retained available-response red-knot campaign shards. This never
# refits a model: it verifies selection against the recorded attempts, retains
# every failure, and writes only model-conditional percentile summaries.

root <- normalizePath(getwd(), mustWork = TRUE)
suppressPackageStartupMessages(library(jsonlite))
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(name) sub(paste0("^", name, "="), "", args[startsWith(args, paste0(name, "="))])
campaign_arg <- get_arg("--campaign-dirs")
output_arg <- get_arg("--output-dir")
if (length(campaign_arg) != 1L || length(output_arg) != 1L || !nzchar(campaign_arg) || !nzchar(output_arg)) {
  stop("Usage: Rscript analysis/36_aggregate_available_response_campaign.R --campaign-dirs=DIR[,DIR] --output-dir=DIR", call. = FALSE)
}
campaign_dirs <- strsplit(campaign_arg, ",", fixed = TRUE)[[1L]]
if (length(campaign_dirs) < 1L || any(!dir.exists(campaign_dirs)) || anyDuplicated(normalizePath(campaign_dirs))) stop("Campaign directories must be distinct existing directories.", call. = FALSE)
out <- normalizePath(output_arg, mustWork = FALSE)
if (dir.exists(out) && length(list.files(out, all.files = FALSE, no.. = TRUE))) stop("Refusing to overwrite a non-empty aggregation directory.", call. = FALSE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)

sha256 <- function(path) {
  z <- suppressWarnings(system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
  if (length(z) != 1L) stop("Cannot hash ", path, call. = FALSE)
  sub("\\s+.*$", "", z)
}
read_csv_nonempty <- function(path, empty) if (file.info(path)$size <= 3L) empty else utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
empty_targets <- data.frame(dataset = character(), replicate = integer(), attempt_id = character(), seed = character(), metric = character(), tier = character(), trait_row = character(), trait_col = character(), estimate = numeric(), stringsAsFactors = FALSE)
eligible <- function(x) with(x, status == "FITTED" & optimizer_convergence == 0L & objective_finite & gradient_finite & max_gradient <= .01 & hessian_computed & pd_hessian & matrix_checks_pass)

all_attempts <- list(); all_targets <- list(); manifest_rows <- list(); n <- 1L
for (campaign in normalizePath(campaign_dirs)) {
  shard_dirs <- list.dirs(file.path(campaign, "shards"), recursive = FALSE, full.names = TRUE)
  if (!length(shard_dirs)) stop("No shard directories in ", campaign, call. = FALSE)
  for (shard in shard_dirs) {
    files <- file.path(shard, c("manifest.json", "attempts.csv", "targets.csv", "frozen_dataset_replicate_seeds.csv"))
    if (any(!file.exists(files))) stop("Incomplete shard receipt: ", shard, call. = FALSE)
    manifest <- read_json(files[[1L]], simplifyVector = TRUE)
    if (!identical(as.integer(manifest$schema_version), 5L) || !identical(as.character(manifest$mode), "campaign-shard") || !identical(as.character(manifest$datasets), "red_knots")) stop("Unexpected shard manifest: ", shard, call. = FALSE)
    attempts <- utils::read.csv(files[[2L]], check.names = FALSE, stringsAsFactors = FALSE)
    targets <- read_csv_nonempty(files[[3L]], empty_targets)
    seeds <- utils::read.csv(files[[4L]], check.names = FALSE, stringsAsFactors = FALSE)
    expected_seed <- seeds$seed[match(attempts$replicate, seeds$replicate)]
    if (anyNA(expected_seed) || any(attempts$seed != expected_seed) || anyDuplicated(attempts$attempt_id)) stop("Seed or attempt identity failure: ", shard, call. = FALSE)
    keep <- eligible(attempts)
    if (!identical(as.logical(attempts$accepted), as.logical(keep)) && identical(as.integer(manifest$rng$master_seed), 20260921L)) stop("Extension shard acceptance does not follow the Hessian-qualified rule: ", shard, call. = FALSE)
    # The earlier campaign predates the repaired predicate. Its recorded target
    # rows are filtered here by the identical new predicate rather than reused.
    selected <- attempts[keep, c("attempt_id", "replicate", "seed"), drop = FALSE]
    if (nrow(selected) && anyDuplicated(selected$replicate)) stop("More than one Hessian-qualified draw for a nominal replicate: ", shard, call. = FALSE)
    if (nrow(targets)) {
      targets <- merge(targets, selected, by = c("attempt_id", "replicate", "seed"), all = FALSE, sort = FALSE)
      if (any(!is.finite(targets$estimate))) stop("Nonfinite selected target: ", shard, call. = FALSE)
    }
    campaign_id <- basename(campaign)
    attempts$campaign_id <- campaign_id; attempts$shard <- basename(shard)
    targets$campaign_id <- campaign_id; targets$shard <- basename(shard)
    all_attempts[[n]] <- attempts; all_targets[[n]] <- targets
    manifest_rows[[n]] <- data.frame(campaign_id = campaign_id, shard = basename(shard), master_seed = as.integer(manifest$rng$master_seed),
      mask_sha256 = as.character(manifest$frozen$red_knots_response_mask_sha256), data_sha256 = as.character(manifest$frozen$red_knot_data_sha256),
      traits = paste(manifest$design$traits$red_knots, collapse = ","), mean_model = as.character(manifest$design$fixed_effects$red_knots),
      covariance = as.character(manifest$design$covariance), manifest_sha256 = sha256(files[[1L]]), stringsAsFactors = FALSE)
    n <- n + 1L
  }
}
attempts <- do.call(rbind, all_attempts); targets <- do.call(rbind, all_targets); manifests <- do.call(rbind, manifest_rows)
invariants <- c("mask_sha256", "data_sha256", "traits", "mean_model", "covariance")
if (any(vapply(invariants, function(x) length(unique(manifests[[x]])) != 1L, logical(1)))) stop("Campaigns disagree on the frozen data, response mask, traits, mean model, or covariance target.", call. = FALSE)
selected <- attempts[eligible(attempts), , drop = FALSE]
if (anyDuplicated(selected[c("campaign_id", "replicate")])) stop("Selected draws are not unique within campaign.", call. = FALSE)
if (!nrow(selected)) stop("No Hessian-qualified refits were retained.", call. = FALSE)
expected_grid <- 5L * 4L^2L + 3L * 4L
grid <- table(targets$attempt_id)
if (any(grid != expected_grid) || !setequal(names(grid), selected$attempt_id)) stop("A selected draw lacks a complete declared target grid.", call. = FALSE)
selected$order <- match(selected$attempt_id, attempts$attempt_id)
selected <- selected[order(match(selected$campaign_id, unique(attempts$campaign_id)), selected$replicate, selected$order), , drop = FALSE]
targets$order <- match(targets$attempt_id, selected$attempt_id)
targets <- targets[order(targets$order), , drop = FALSE]

summary_by <- split(targets, interaction(targets$metric, targets$tier, targets$trait_row, targets$trait_col, drop = TRUE))
intervals <- do.call(rbind, lapply(summary_by, function(x) {
  q <- stats::quantile(x$estimate, c(.025, .5, .975), names = FALSE, type = 7)
  first_ids <- selected$attempt_id[seq_len(min(1500L, nrow(selected)))]
  q_first <- stats::quantile(x$estimate[x$attempt_id %in% first_ids], c(.025, .975), names = FALSE, type = 7)
  tol <- if (x$metric[[1L]] == "covariance") .05 else .025
  data.frame(dataset = "red_knots", metric = x$metric[[1L]], tier = x$tier[[1L]], trait_row = x$trait_row[[1L]], trait_col = x$trait_col[[1L]],
    draws = length(unique(x$attempt_id)), lower_95 = q[[1L]], median = q[[2L]], upper_95 = q[[3L]],
    lower_95_first1500 = q_first[[1L]], upper_95_first1500 = q_first[[2L]], endpoint_max_abs_change = max(abs(q[c(1L, 3L)] - q_first)), endpoint_tolerance = tol,
    stable = max(abs(q[c(1L, 3L)] - q_first)) <= tol, stringsAsFactors = FALSE)
}))
if (nrow(selected) < 1500L) stop("Evidence gate failed: fewer than 1,500 Hessian-qualified refits.", call. = FALSE)
utils::write.csv(intervals, file.path(out, "interval_summary.csv"), row.names = FALSE)
utils::write.csv(manifests, file.path(out, "shard_manifest_receipt.csv"), row.names = FALSE)
utils::write.csv(attempts, file.path(out, "attempt_ledger.csv"), row.names = FALSE)
utils::write.csv(selected, file.path(out, "selected_hessian_qualified_draws.csv"), row.names = FALSE)
# Keep complete target-level draws public without a single oversized GitHub file.
# The two parts preserve this order; the manifest records their row ranges.
part_id <- rep(seq_len(2L), each = ceiling(nrow(targets) / 2L), length.out = nrow(targets))
parts <- split(targets, part_id)
part_manifest <- do.call(rbind, lapply(seq_along(parts), function(i) {
  part <- parts[[i]]
  name <- sprintf("target_draws_part_%02d.csv", i)
  utils::write.csv(part, file.path(out, name), row.names = FALSE)
  data.frame(part = i, file = name, data_rows = nrow(part),
             first_attempt_id = part$attempt_id[[1L]], last_attempt_id = part$attempt_id[[nrow(part)]],
             stringsAsFactors = FALSE)
}))
utils::write.csv(part_manifest, file.path(out, "target_draws_manifest.csv"), row.names = FALSE)
failure <- aggregate(attempt_id ~ campaign_id + failure_reason, attempts[!eligible(attempts), , drop = FALSE], length)
names(failure)[[3L]] <- "attempts"
utils::write.csv(failure[order(-failure$attempts), ], file.path(out, "failure_ledger.csv"), row.names = FALSE)
receipt <- data.frame(attempted_calls = nrow(attempts), fitted_calls = sum(attempts$status == "FITTED"), hessian_qualified_refits = nrow(selected),
  target_rows = nrow(targets), mask_sha256 = manifests$mask_sha256[[1L]], data_sha256 = manifests$data_sha256[[1L]], endpoint_stable_all = all(intervals$stable), stringsAsFactors = FALSE)
utils::write.csv(receipt, file.path(out, "campaign_receipt.csv"), row.names = FALSE)
cat(sprintf("AVAILABLE_RESPONSE_AGGREGATION_PASS qualified=%d stable=%s\n", nrow(selected), all(intervals$stable)))
