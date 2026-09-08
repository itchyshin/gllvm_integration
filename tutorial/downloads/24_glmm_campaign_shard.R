#!/usr/bin/env Rscript

# One deterministic, resumable glmmTMB campaign shard.  It is intentionally
# incapable of fitting unless --execute is supplied.  A scheduler wrapper, not
# this file, decides when user approval has been granted.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))
suppressPackageStartupMessages(library(glmmTMB))

parsed <- campaign_parse_args(commandArgs(trailingOnly = TRUE),
  required = c("--dataset", "--start", "--end", "--output-dir"), allowed = c("--execute", "--resume", "--dry-run"))
dataset <- parsed$values[["--dataset"]]
start <- suppressWarnings(as.integer(parsed$values[["--start"]])); end <- suppressWarnings(as.integer(parsed$values[["--end"]]))
out_dir <- parsed$values[["--output-dir"]]
if (!dataset %in% names(campaign_spec(root)) || !is.finite(start) || !is.finite(end) || start < 1L || end > 2000L || start > end) {
  stop("Require a known dataset and an inclusive interval within 1:2000.", call. = FALSE)
}
if ("--dry-run" %in% parsed$flags || !"--execute" %in% parsed$flags) {
  cat(sprintf("GLMM_SHARD_NOOP dataset=%s replicates=%d:%d; add --execute to fit.\n", dataset, start, end))
  quit(save = "no", status = 0L)
}

frozen <- campaign_load_frozen(root)
runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB"))
source_lock <- campaign_source_lock(root, frozen)
reference <- campaign_reference(dataset, root)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
paths <- list(
  attempts = file.path(out_dir, "attempts.csv"), targets = file.path(out_dir, "targets.csv"),
  checks = file.path(out_dir, "matrix_checks.csv"), status = file.path(out_dir, "nominal_status.csv"),
  simulator = file.path(out_dir, "simulator_receipts.csv"), seeds = file.path(out_dir, "frozen_seed_slice.csv"),
  checkpoint = file.path(out_dir, "checkpoint.rds")
)
if (file.exists(paths$checkpoint) && !"--resume" %in% parsed$flags) {
  stop("Output exists. Use --resume only to continue the same deterministic shard.", call. = FALSE)
}
seed_slice <- frozen$seeds[frozen$seeds$dataset == dataset & frozen$seeds$replicate >= start & frozen$seeds$replicate <= end, ]
if (nrow(seed_slice) != end - start + 1L) stop("Frozen seed slice is incomplete.", call. = FALSE)
receipt_paths <- unlist(paths[c("attempts", "targets", "checks", "status", "simulator")], use.names = FALSE)
if (!file.exists(paths$checkpoint) && any(file.exists(receipt_paths))) {
  stop("Found uncommitted shard receipts without checkpoint.rds; refuse an ambiguous resume.", call. = FALSE)
}
state <- if (file.exists(paths$checkpoint)) readRDS(paths$checkpoint) else list(
  attempts = data.frame(), targets = campaign_empty_targets(), checks = campaign_empty_matrix_checks(),
  status = data.frame(dataset = character(), replicate = integer(), seed = character(), completed = logical(), accepted = logical(), selected_attempt_id = character(), stringsAsFactors = FALSE),
  simulator_receipts = campaign_empty_simulator_receipts(), seed_slice = seed_slice, runtime = runtime, source_lock = source_lock
)
if (!all(c("attempts", "targets", "checks", "status", "simulator_receipts", "seed_slice", "runtime") %in% names(state)) || !identical(state$seed_slice, seed_slice)) {
  stop("Checkpoint is not an exact continuation of this frozen runtime and shard.", call. = FALSE)
}
if (!identical(state$runtime, runtime)) {
  stop("Checkpoint runtime receipt does not match the current frozen campaign runtime.", call. = FALSE)
}
if (is.null(state$source_lock)) stop("Checkpoint source-lock receipt is missing.", call. = FALSE)
campaign_validate_source_lock(source_lock, state$source_lock)
attempts <- state$attempts; targets <- state$targets; checks <- state$checks; status <- state$status; simulator_receipts <- state$simulator_receipts
if (nrow(status) && (anyDuplicated(status[c("dataset", "replicate")]) || any(status$dataset != dataset) || any(status$replicate < start | status$replicate > end))) {
  stop("Existing nominal status is inconsistent with this shard.", call. = FALSE)
}

persist <- function() {
  state <- list(attempts = attempts, targets = targets, checks = checks, status = status,
    simulator_receipts = simulator_receipts, seed_slice = seed_slice, runtime = runtime, source_lock = source_lock)
  # The checkpoint is canonical and atomic. CSVs are regenerated cache files,
  # so an interruption between their writes cannot duplicate a replicate.
  campaign_atomic_rds(state, paths$checkpoint)
  campaign_atomic_csv(attempts, paths$attempts); campaign_atomic_csv(targets, paths$targets)
  campaign_atomic_csv(checks, paths$checks); campaign_atomic_csv(status, paths$status)
  campaign_atomic_csv(simulator_receipts, paths$simulator); campaign_atomic_csv(seed_slice, paths$seeds)
}
append_result <- function(result, seed) {
  result$row$seed <- seed
  if (!is.null(result$targets)) result$targets$seed <- seed
  attempts <<- rbind(attempts, result$row)
  if (!is.null(result$targets)) targets <<- rbind(targets, result$targets)
  if (!is.null(result$checks)) checks <<- rbind(checks, result$checks)
}

for (replicate in seq.int(start, end)) {
  if (replicate %in% status$replicate) next
  seed <- seed_slice$seed[seed_slice$replicate == replicate]
  sim <- tryCatch(campaign_generate_from_frozen(reference, frozen, dataset, replicate), error = function(e) e)
  selected <- ""; accepted <- FALSE
  if (inherits(sim, "error")) {
    simulator_receipts <- rbind(simulator_receipts, campaign_failed_simulator_receipt(dataset, replicate, seed, conditionMessage(sim)))
    bad <- data.frame(attempt_id = campaign_attempt_id(dataset, replicate, "simulation"), dataset = dataset, replicate = replicate, route = "simulation",
      elapsed_seconds = 0, warnings = "", status = "FAILED", optimizer_convergence = NA_integer_, objective = NA_real_, max_gradient = NA_real_,
      hessian_computed = FALSE, pd_hessian = FALSE, matrix_checks_pass = FALSE, accepted = FALSE, failure_reason = conditionMessage(sim), seed = seed, stringsAsFactors = FALSE)
    attempts <- rbind(attempts, bad)
  } else {
    simulator_receipts <- rbind(simulator_receipts, campaign_simulator_receipt(sim, dataset, replicate, seed))
    primary <- campaign_glmm_fit(dataset, replicate, "primary", sim, reference)
    append_result(primary, seed)
    accepted <- isTRUE(primary$row$accepted); selected <- if (accepted) primary$row$attempt_id else ""
    if (identical(dataset, "red_knots") && !accepted && !is.null(primary$fit)) {
      restart <- primary$fit$obj$env$parList(primary$fit$fit$par)
      retry_control <- glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"),
        optCtrl = list(maxit = 5000L, reltol = 1e-13))
      retry <- campaign_glmm_fit(dataset, replicate, "retry_BFGS_from_primary", sim, reference, control = retry_control, start = restart)
      append_result(retry, seed)
      accepted <- isTRUE(retry$row$accepted); selected <- if (accepted) retry$row$attempt_id else ""
    }
  }
  status <- rbind(status, data.frame(dataset = dataset, replicate = replicate, seed = seed, completed = TRUE,
    accepted = accepted, selected_attempt_id = selected, stringsAsFactors = FALSE))
  persist()
}
# A checkpoint is canonical.  Re-materialise every CSV after the loop even
# when --resume found all nominal replicates complete: an interruption after
# the atomic checkpoint rename but during a CSV write must not leave stale
# receipts for the aggregator to consume.
persist()
if (nrow(status) != nrow(seed_slice)) stop("Shard did not record every nominal replicate.", call. = FALSE)
if (anyDuplicated(status[c("dataset", "replicate")]) || any(table(attempts$replicate) < 1L)) stop("Shard ledger contains duplicate or missing attempts.", call. = FALSE)
if (nrow(simulator_receipts) != nrow(seed_slice) || anyDuplicated(simulator_receipts[c("dataset", "replicate")])) stop("Shard simulator ledger does not retain one receipt per nominal replicate.", call. = FALSE)
cat(sprintf("GLMM_SHARD_PASS dataset=%s interval=%d:%d completed=%d accepted=%d\n", dataset, start, end, nrow(status), sum(status$accepted)))
