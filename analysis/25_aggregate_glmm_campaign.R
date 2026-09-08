#!/usr/bin/env Rscript

# Aggregate only after all glmmTMB shards have finished.  It independently
# reconstructs eligibility from retained ledgers; stored `accepted` labels are
# treated as an audit field, never as evidence.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))
parsed <- campaign_parse_args(commandArgs(trailingOnly = TRUE), required = c("--input-dir", "--output-dir"), allowed = c("--dry-run"))
input_dir <- parsed$values[["--input-dir"]]; output_dir <- parsed$values[["--output-dir"]]
if (!dir.exists(input_dir)) stop("Input shard directory does not exist.", call. = FALSE)
shards <- list.dirs(input_dir, recursive = FALSE, full.names = TRUE)
shards <- shards[file.exists(file.path(shards, "nominal_status.csv"))]
if (!length(shards)) stop("No completed glmmTMB shard ledgers found.", call. = FALSE)
if ("--dry-run" %in% parsed$flags) {
  cat(sprintf("GLMM_AGGREGATOR_NOOP shards=%d; add no --dry-run flag to write receipts.\n", length(shards)))
  quit(save = "no", status = 0L)
}
campaign_require_fresh_output_dir(output_dir, "primary aggregation")
frozen <- campaign_load_frozen(root)
runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB"))
source_lock <- campaign_source_lock(root, frozen)
campaign_check_shard_runtimes(shards, runtime)
campaign_check_shard_source_locks(shards, source_lock)
read_required <- function(name) {
  paths <- file.path(shards, name)
  if (any(!file.exists(paths))) stop("Every shard must contain ", name, call. = FALSE)
  do.call(rbind, lapply(paths, utils::read.csv, stringsAsFactors = FALSE, check.names = FALSE))
}
attempts <- read_required("attempts.csv"); targets <- read_required("targets.csv"); checks <- read_required("matrix_checks.csv")
nominal <- read_required("nominal_status.csv"); simulator_receipts <- read_required("simulator_receipts.csv")
campaign_validate_glmm_attempt_ledger(attempts)
if (anyDuplicated(nominal[c("dataset", "replicate")])) stop("Overlapping shard coverage in nominal status ledger.", call. = FALSE)
expected <- frozen$seeds[c("dataset", "replicate", "seed")]
if (nrow(nominal) != 4000L) stop("Nominal coverage does not contain 4,000 rows.", call. = FALSE)
campaign_validate_nominal_coverage(nominal, expected)
sim_nominal <- transform(simulator_receipts[c("dataset", "replicate", "seed")], completed = TRUE)
if (nrow(simulator_receipts) != 4000L || anyDuplicated(simulator_receipts[c("dataset", "replicate")])) {
  stop("Simulator receipts do not contain one row per nominal generated data set.", call. = FALSE)
}
campaign_validate_nominal_coverage(sim_nominal, expected)
if (anyNA(simulator_receipts$generated) || any(simulator_receipts$generated & !nzchar(simulator_receipts$response_sha256))) {
  stop("Simulator receipts lack a generated-data fingerprint.", call. = FALSE)
}
campaign_validate_unique_attempt_ids(attempts)
if (any(!attempts$dataset %in% c("red_knots", "dogs")) || any(!attempts$replicate %in% 1:2000)) stop("Attempt ledger is outside the frozen design.", call. = FALSE)
expected_attempt_seed <- frozen$seeds$seed[match(paste(attempts$dataset, attempts$replicate), paste(frozen$seeds$dataset, frozen$seeds$replicate))]
if (anyNA(expected_attempt_seed) || any(attempts$seed != expected_attempt_seed)) stop("Attempt ledger does not retain the frozen seed for every raw attempt.", call. = FALSE)
if (any(!checks$attempt_id %in% attempts$attempt_id) || any(!targets$attempt_id %in% attempts$attempt_id)) stop("Matrix or target receipts reference unknown attempts.", call. = FALSE)

traits <- lapply(campaign_spec(root), `[[`, "traits")
grid_size <- function(dataset) campaign_target_grid_size(length(traits[[dataset]]))
target_is_complete <- function(attempt_id, dataset, seed) {
  x <- targets[targets$attempt_id == attempt_id, , drop = FALSE]
  campaign_target_grid_complete(x, dataset, seed, traits[[dataset]], attempt_id = attempt_id)
}
matrix_receipt_passes <- function(attempt_id) {
  x <- checks[checks$attempt_id == attempt_id, , drop = FALSE]
  nrow(x) == 6L && all(x$ok) && !anyDuplicated(x$matrix)
}
row_eligible <- function(row) {
  identical(as.character(row$status), "FITTED") && !is.na(row$optimizer_convergence) && as.integer(row$optimizer_convergence) == 0L &&
    identical(as.character(row$engine), "glmmTMB") && isTRUE(as.logical(row$objective_finite)) && isTRUE(as.logical(row$gradient_finite)) &&
    is.finite(row$objective) && is.finite(row$max_gradient) && row$max_gradient <= 0.01 && isTRUE(row$matrix_checks_pass) &&
    matrix_receipt_passes(row$attempt_id) && target_is_complete(row$attempt_id, row$dataset, row$seed)
}
eligible_raw <- vapply(seq_len(nrow(attempts)), function(i) row_eligible(attempts[i, , drop = FALSE]), logical(1))
selection <- campaign_reconstruct_selected(nominal, attempts, eligible_raw)
selected_valid <- selection$selected_valid
sim_index <- match(paste(nominal$dataset, nominal$replicate), paste(simulator_receipts$dataset, simulator_receipts$replicate))
if (any(selected_valid & (!as.logical(simulator_receipts$generated[sim_index]) | !nzchar(simulator_receipts$response_sha256[sim_index])))) {
  stop("An accepted fit lacks a successful, fingerprinted generated data set.", call. = FALSE)
}

selected_ok <- nominal[selected_valid, c("dataset", "replicate", "selected_attempt_id"), drop = FALSE]
names(selected_ok)[[3L]] <- "attempt_id"
accepted_targets <- merge(selected_ok, targets, by = c("dataset", "replicate", "attempt_id"), all.x = TRUE, sort = FALSE)
if (any(is.na(accepted_targets$estimate))) stop("An accepted nominal replicate lacks its target grid.", call. = FALSE)
if (anyDuplicated(selected_ok[c("dataset", "replicate")])) stop("More than one selected acceptable refit per nominal replicate.", call. = FALSE)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
campaign_atomic_csv(attempts, file.path(output_dir, "all_attempts.csv")); campaign_atomic_csv(checks, file.path(output_dir, "all_matrix_checks.csv"))
campaign_atomic_csv(nominal, file.path(output_dir, "all_nominal_status.csv")); campaign_atomic_csv(simulator_receipts, file.path(output_dir, "simulator_receipts.csv")); campaign_atomic_csv(accepted_targets, file.path(output_dir, "accepted_targets.csv"))
denominators <- do.call(rbind, lapply(c("red_knots", "dogs"), function(dataset) {
  nom <- nominal[nominal$dataset == dataset, , drop = FALSE]; raw <- attempts[attempts$dataset == dataset, , drop = FALSE]
  data.frame(dataset = dataset, nominal_replicates = nrow(nom), accepted_nominal_replicates = sum(selected_valid[nominal$dataset == dataset]),
    raw_attempts = nrow(raw), raw_fit_failures = sum(raw$status != "FITTED"), raw_ineligible_fits = sum(!eligible_raw[attempts$dataset == dataset]),
    required_accepted = 1500L, stringsAsFactors = FALSE)
}))
coverage_pass <- nrow(nominal) == 4000L && all(denominators$nominal_replicates == 2000L)
draw_pass <- all(denominators$accepted_nominal_replicates >= denominators$required_accepted)

key_columns <- c("dataset", "metric", "tier", "trait_row", "trait_col")
key <- do.call(paste, c(accepted_targets[key_columns], sep = "\r"))
split_targets <- split(accepted_targets, key)
summary_rows <- list(); stability_rows <- list(); k <- 1L
for (x in split_targets) {
  x <- x[order(x$replicate), , drop = FALSE]
  # The approved endpoint comparison uses the first 1,500 accepted refits and
  # all accepted refits from the fixed 2,000-nominal-data-set design. Exactly
  # 1,500 accepted refits meet the usable-draw gate but cannot establish
  # stability because the two endpoint calculations would be identical.
  endpoint <- campaign_endpoint_stability(x$estimate, x$metric[[1L]])
  common <- x[1L, key_columns, drop = FALSE]
  if (isTRUE(endpoint$evaluable)) {
    allq <- stats::quantile(x$estimate, probs = c(0.025, 0.5, 0.975), names = FALSE, type = 7)
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(common, accepted_draws = endpoint$final_accepted_draws,
      lower_95 = allq[[1L]], median = allq[[2L]], upper_95 = allq[[3L]], tolerance = endpoint$tolerance, stringsAsFactors = FALSE)
  }
  stability_rows[[k]] <- data.frame(common, accepted_draws = endpoint$final_accepted_draws,
    checkpoint_accepted_draws = endpoint$checkpoint_accepted_draws, evaluable = endpoint$evaluable,
    withholding_reason = endpoint$withholding_reason, lower_first1500 = endpoint$lower_first1500,
    lower_all = endpoint$lower_all, upper_first1500 = endpoint$upper_first1500, upper_all = endpoint$upper_all,
    tolerance = endpoint$tolerance, lower_abs_change = endpoint$lower_abs_change,
    upper_abs_change = endpoint$upper_abs_change, stable = endpoint$stable, stringsAsFactors = FALSE)
  k <- k + 1L
}
stability <- if (length(stability_rows)) do.call(rbind, stability_rows) else data.frame()
summaries <- if (length(summary_rows)) do.call(rbind, summary_rows) else data.frame()
stability_pass <- nrow(stability) > 0L && all(stability$evaluable) && all(stability$stable) && nrow(stability) == length(split_targets)
eligibility <- transform(denominators, coverage_pass = coverage_pass, accepted_draw_gate_pass = draw_pass, endpoint_stability_pass = stability_pass,
  interval_success = coverage_pass && draw_pass && stability_pass,
  interval_boundary = "Conditional percentile intervals only; this campaign does not establish coverage.")
campaign_atomic_csv(eligibility, file.path(output_dir, "eligibility.csv")); campaign_atomic_csv(stability, file.path(output_dir, "endpoint_stability.csv"))
provenance <- data.frame(
  frozen_seed_table_sha256 = campaign_sha256(file.path(campaign_pilot_dir(root), "frozen_dataset_replicate_seeds.csv")),
  accepted_targets_sha256 = campaign_sha256(file.path(output_dir, "accepted_targets.csv")),
  simulator_receipts_sha256 = campaign_sha256(file.path(output_dir, "simulator_receipts.csv")),
  executor_source_lock_sha256 = campaign_executor_lock_sha256(root),
  runtime_R = unname(runtime[["R"]]),
  runtime_glmmTMB = unname(runtime[["glmmTMB"]]),
  stringsAsFactors = FALSE
)
campaign_atomic_csv(provenance, file.path(output_dir, "glmm_provenance.csv"))
if (coverage_pass && draw_pass && stability_pass) {
  campaign_atomic_csv(summaries, file.path(output_dir, "interval_summary.csv"))
  cat("GLMM_INTERVAL_EVIDENCE_PASS\n")
} else {
  writeLines(c("Intervals withheld.", "At least one declared coverage, usable-draw, or endpoint-stability gate failed.", "See eligibility.csv and endpoint_stability.csv."), file.path(output_dir, "INTERVALS_WITHHELD.txt"))
  cat("GLMM_INTERVAL_EVIDENCE_WITHHELD\n")
}
