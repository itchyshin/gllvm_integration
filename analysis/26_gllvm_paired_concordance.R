#!/usr/bin/env Rscript

# Bounded, paired gllvmTMB check for the first 100 frozen generated data sets.
# It is an implementation concordance check, never a second interval analysis.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))
suppressPackageStartupMessages(library(gllvmTMB))

gllvm_mats_campaign <- function(fit, traits) {
  out <- list(); levels <- c(B = "unit", W = "unit_obs")
  for (tier in names(levels)) {
    total <- gllvmTMB::extract_Sigma(fit, level = levels[[tier]], part = "total", link_residual = "none")$Sigma
    shared <- gllvmTMB::extract_Sigma(fit, level = levels[[tier]], part = "shared", link_residual = "none")$Sigma
    unique <- gllvmTMB::extract_Sigma(fit, level = levels[[tier]], part = "unique", link_residual = "none")$Sigma
    if (is.null(unique)) unique <- total - shared
    out[[paste0(tier, "__total")]] <- normalise_trait_matrix(total, traits)
    out[[paste0(tier, "__shared")]] <- normalise_trait_matrix(shared, traits)
    out[[paste0(tier, "__unique")]] <- normalise_trait_matrix(unique, traits)
  }
  out
}

empty_pair_differences <- function() data.frame(
  dataset = character(), replicate = integer(), metric = character(), tier = character(), trait_row = character(), trait_col = character(),
  attempt_id_gllvm = character(), seed_gllvm = character(), estimate_gllvm = numeric(), attempt_id_glmm = character(), seed_glmm = character(),
  estimate_glmm = numeric(), estimate_difference_gllvm_minus_glmm = numeric(), stringsAsFactors = FALSE
)

empty_pair_status <- function() data.frame(
  dataset = character(), replicate = integer(), seed = character(), gllvm_accepted = logical(), glmm_target_available = logical(),
  paired_target_grid_complete = logical(), glmm_response_sha256 = character(), gllvm_response_sha256 = character(),
  response_digest_matches_glmm = logical(), paired_status = character(), stringsAsFactors = FALSE
)

campaign_empty_gllvm_attempts <- function() data.frame(
  attempt_id = character(), dataset = character(), replicate = integer(), seed = character(), engine = character(), route = character(),
  elapsed_seconds = numeric(), warnings = character(), status = character(), optimizer_convergence = integer(),
  optimizer_converged = logical(), converged = logical(), objective = numeric(), objective_finite = logical(),
  max_gradient = numeric(), gradient_finite = logical(), sdreport_ok = logical(), hessian_computed = logical(),
  pd_hessian = logical(), hessian_status = character(), boundary_status = character(), matrix_checks_pass = logical(),
  accepted = logical(), failure_reason = character(), stringsAsFactors = FALSE
)

campaign_gllvm_attempt_row <- function(
  attempt_id, dataset, replicate, seed, route, elapsed_seconds = 0, warnings = "", status = "FAILED",
  optimizer_convergence = NA_integer_, optimizer_converged = FALSE, converged = FALSE,
  objective = NA_real_, objective_finite = is.finite(objective), max_gradient = NA_real_, gradient_finite = is.finite(max_gradient),
  sdreport_ok = NA, hessian_computed = FALSE, pd_hessian = NA, hessian_status = "not_reported",
  boundary_status = "not_evaluated", matrix_checks_pass = FALSE, accepted = FALSE, failure_reason = "", engine = "gllvmTMB"
) data.frame(
  attempt_id = attempt_id, dataset = dataset, replicate = as.integer(replicate), seed = as.character(seed), engine = engine, route = route,
  elapsed_seconds = elapsed_seconds, warnings = warnings, status = status, optimizer_convergence = as.integer(optimizer_convergence),
  optimizer_converged = optimizer_converged, converged = converged, objective = objective, objective_finite = objective_finite,
  max_gradient = max_gradient, gradient_finite = gradient_finite, sdreport_ok = sdreport_ok, hessian_computed = hessian_computed,
  pd_hessian = pd_hessian, hessian_status = hessian_status, boundary_status = boundary_status,
  matrix_checks_pass = matrix_checks_pass, accepted = accepted, failure_reason = failure_reason, stringsAsFactors = FALSE
)

campaign_validate_gllvm_attempt_ledger <- function(attempts) {
  required <- names(campaign_empty_gllvm_attempts())
  if (!identical(names(attempts), required)) stop("gllvmTMB attempt ledger has an unexpected schema.", call. = FALSE)
  if (!nrow(attempts)) return(invisible(attempts))
  campaign_validate_unique_attempt_ids(attempts)
  if (any(!attempts$engine %in% "gllvmTMB") || anyNA(attempts$objective_finite) || anyNA(attempts$gradient_finite) ||
      anyNA(attempts$boundary_status) || any(!nzchar(attempts$boundary_status))) {
    stop("gllvmTMB attempt ledger lacks engine, finite-status, or boundary evidence.", call. = FALSE)
  }
  if (any(as.logical(attempts$objective_finite) != is.finite(attempts$objective)) ||
      any(as.logical(attempts$gradient_finite) != is.finite(attempts$max_gradient))) {
    stop("gllvmTMB recorded finite-status fields disagree with retained numerical values.", call. = FALSE)
  }
  permitted_boundary <- c("none", "near_zero_unique_component", "not_evaluated")
  if (any(!attempts$boundary_status %in% permitted_boundary) ||
      any(attempts$status != "FITTED" & attempts$boundary_status != "not_evaluated")) {
    stop("gllvmTMB attempt ledger has an invalid boundary status.", call. = FALSE)
  }
  invisible(attempts)
}

# `fit_health$pd_hessian` is NA when no sdreport/Hessian result is available.
# Keep the raw health evidence rather than turning that missing result into a
# failed or, worse, a passed Hessian check.
campaign_scalar_numeric <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NA_real_)
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != 1L) NA_real_ else value
}

campaign_scalar_integer <- function(x) {
  value <- campaign_scalar_numeric(x)
  if (is.na(value)) NA_integer_ else as.integer(value)
}

campaign_scalar_logical <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NA)
  as.logical(x)
}

campaign_gllvm_health_receipt <- function(health) {
  objective <- campaign_scalar_numeric(health$objective)
  gradient <- campaign_scalar_numeric(health$max_gradient)
  sdreport_ok <- campaign_scalar_logical(health$sdreport_ok)
  raw_pd_hessian <- campaign_scalar_logical(health$pd_hessian)
  hessian_computed <- isTRUE(sdreport_ok) && !is.na(raw_pd_hessian)
  list(
    optimizer_convergence = campaign_scalar_integer(health$convergence),
    optimizer_converged = isTRUE(health$optimizer_converged),
    converged = isTRUE(health$converged),
    objective = objective,
    objective_finite = is.finite(objective),
    max_gradient = gradient,
    gradient_finite = is.finite(gradient),
    sdreport_ok = sdreport_ok,
    hessian_computed = hessian_computed,
    pd_hessian = if (hessian_computed) raw_pd_hessian else NA,
    hessian_status = if (hessian_computed) "computed" else if (identical(sdreport_ok, FALSE)) "sdreport_failed_or_unavailable" else "not_reported"
  )
}

campaign_gllvm_boundary_status <- function(checks) {
  if (is.null(checks)) return("not_evaluated")
  near_zero <- as.logical(checks$rows$near_zero_unique_component)
  if (anyNA(near_zero)) return("not_evaluated")
  if (any(near_zero)) "near_zero_unique_component" else "none"
}

read_paired_glmm_sources <- function(target_path, simulator_path, provenance_path, frozen, dataset, start, end) {
  required_paths <- c(targets = target_path, simulator_receipts = simulator_path, provenance = provenance_path)
  if (any(!file.exists(required_paths))) stop("Missing glmmTMB provenance input: ", paste(names(required_paths)[!file.exists(required_paths)], collapse = ", "), call. = FALSE)
  provenance <- utils::read.csv(provenance_path, stringsAsFactors = FALSE, check.names = FALSE)
  required_provenance <- c("frozen_seed_table_sha256", "accepted_targets_sha256", "simulator_receipts_sha256", "executor_source_lock_sha256", "runtime_R", "runtime_glmmTMB")
  if (nrow(provenance) != 1L || !all(required_provenance %in% names(provenance))) stop("glmmTMB provenance receipt is malformed.", call. = FALSE)
  expected_seed_hash <- campaign_sha256(file.path(campaign_pilot_dir(root), "frozen_dataset_replicate_seeds.csv"))
  if (!identical(as.character(provenance$frozen_seed_table_sha256[[1L]]), expected_seed_hash) ||
      !identical(as.character(provenance$accepted_targets_sha256[[1L]]), campaign_sha256(target_path)) ||
      !identical(as.character(provenance$simulator_receipts_sha256[[1L]]), campaign_sha256(simulator_path)) ||
      !identical(as.character(provenance$executor_source_lock_sha256[[1L]]), campaign_executor_lock_sha256(root))) {
    stop("glmmTMB target provenance hashes do not match their declared sources.", call. = FALSE)
  }
  primary_runtime <- c(R = as.character(provenance$runtime_R[[1L]]), glmmTMB = as.character(provenance$runtime_glmmTMB[[1L]]))
  campaign_validate_runtime(campaign_runtime_contract(root, frozen)[c("R", "glmmTMB")], primary_runtime)
  targets <- utils::read.csv(target_path, stringsAsFactors = FALSE, check.names = FALSE)
  simulator_receipts <- utils::read.csv(simulator_path, stringsAsFactors = FALSE, check.names = FALSE)
  expected <- frozen$seeds[frozen$seeds$dataset == dataset & frozen$seeds$replicate %in% start:end, c("dataset", "replicate", "seed")]
  receipts <- simulator_receipts[simulator_receipts$dataset == dataset & simulator_receipts$replicate %in% start:end, , drop = FALSE]
  if (nrow(receipts) != nrow(expected) || anyDuplicated(receipts[c("dataset", "replicate")])) stop("glmmTMB simulator receipts do not cover this exact paired shard.", call. = FALSE)
  campaign_validate_nominal_coverage(transform(receipts[c("dataset", "replicate", "seed")], completed = TRUE), expected)
  if (anyNA(receipts$generated) || any(receipts$generated & !nzchar(receipts$response_sha256))) stop("glmmTMB simulator receipt lacks a response digest.", call. = FALSE)
  targets <- targets[targets$dataset == dataset & targets$replicate %in% start:end, , drop = FALSE]
  if (nrow(targets)) {
    target_seed <- expected$seed[match(paste(targets$dataset, targets$replicate), paste(expected$dataset, expected$replicate))]
    if (anyNA(target_seed) || any(targets$seed != target_seed)) stop("glmmTMB target rows do not retain frozen seed identity.", call. = FALSE)
  }
  list(targets = targets, simulator_receipts = receipts, provenance = provenance)
}

gllvm_campaign_fit <- function(dataset, replicate, sim, reference, seed) {
  form <- stats::as.formula(paste0("value ~ ", reference$spec$fixed_rhs,
    " + latent(0 + trait | individual, d = 1, unique = TRUE)",
    " + latent(0 + trait | occasion, d = 1, unique = TRUE)"))
  warnings <- character(); started <- Sys.time(); id <- campaign_attempt_id(dataset, replicate, "gllvm_primary")
  fit <- withCallingHandlers(tryCatch(gllvmTMB::gllvmTMB(form, data = sim$data, trait = "trait", unit = "individual", unit_obs = "occasion",
    family = gaussian(), REML = FALSE, control = gllvmTMB::gllvmTMBcontrol(optimizer = "nlminb", n_init = 1L, init_jitter = 0,
      start_method = list(method = "indep"), optArgs = list(control = list(iter.max = 1500L, eval.max = 2000L)))), error = function(e) e),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  common <- list(attempt_id = id, dataset = dataset, replicate = replicate, seed = seed, route = "gllvm_primary", elapsed_seconds = elapsed,
    warnings = paste(unique(warnings), collapse = " | "))
  if (inherits(fit, "error")) return(list(row = do.call(campaign_gllvm_attempt_row, c(common, list(
    status = "FAILED", failure_reason = conditionMessage(fit)
  ))), targets = NULL, checks = NULL))
  mats <- tryCatch(gllvm_mats_campaign(fit, reference$spec$traits), error = function(e) e)
  checks <- if (inherits(mats, "error")) NULL else matrix_validation(mats, declared_rank = 1L)
  health <- campaign_gllvm_health_receipt(fit$fit_health)
  targets <- if (!is.null(checks) && checks$ok) target_rows(mats, dataset, replicate, id, seed) else NULL
  accepted <- !is.null(checks) && checks$ok && isTRUE(health$converged) &&
    identical(health$optimizer_convergence, 0L) && health$objective_finite && health$gradient_finite &&
    health$max_gradient <= 0.01 && campaign_target_grid_complete(targets, dataset, seed, reference$spec$traits, attempt_id = id)
  reasons <- c(if (inherits(mats, "error")) conditionMessage(mats), if (!is.null(checks) && !checks$ok) "matrix_validation_failed",
    if (!isTRUE(health$converged)) "fit_health_not_converged", if (!identical(health$optimizer_convergence, 0L)) "optimizer_convergence_nonzero",
    if (!health$objective_finite) "nonfinite_objective", if (!health$gradient_finite) "nonfinite_gradient",
    if (health$gradient_finite && health$max_gradient > 0.01) "gradient_gt_0.01",
    if (!is.null(targets) && !campaign_target_grid_complete(targets, dataset, seed, reference$spec$traits, attempt_id = id)) "target_grid_failed")
  list(row = do.call(campaign_gllvm_attempt_row, c(common, list(
    status = "FITTED", optimizer_convergence = health$optimizer_convergence,
    optimizer_converged = health$optimizer_converged, converged = health$converged, objective = health$objective,
    objective_finite = health$objective_finite, max_gradient = health$max_gradient, gradient_finite = health$gradient_finite,
    sdreport_ok = health$sdreport_ok, hessian_computed = health$hessian_computed, pd_hessian = health$pd_hessian,
    hessian_status = health$hessian_status, boundary_status = campaign_gllvm_boundary_status(checks),
    matrix_checks_pass = !is.null(checks) && checks$ok, accepted = accepted,
    failure_reason = paste(reasons[nzchar(reasons)], collapse = " | ")
  ))),
    targets = if (accepted) targets else NULL, checks = if (is.null(checks)) NULL else transform(checks$rows, attempt_id = id, dataset = dataset, replicate = replicate, route = "gllvm_primary"))
}

run_shard <- function(args) {
  parsed <- campaign_parse_args(args, required = c("--dataset", "--start", "--end", "--output-dir", "--glmm-targets", "--glmm-simulator-receipts", "--glmm-provenance"), allowed = c("--execute", "--resume", "--dry-run"))
  dataset <- parsed$values[["--dataset"]]; start <- as.integer(parsed$values[["--start"]]); end <- as.integer(parsed$values[["--end"]])
  out_dir <- parsed$values[["--output-dir"]]; glmm_target_path <- parsed$values[["--glmm-targets"]]
  glmm_simulator_path <- parsed$values[["--glmm-simulator-receipts"]]; glmm_provenance_path <- parsed$values[["--glmm-provenance"]]
  if (!dataset %in% names(campaign_spec(root)) || !is.finite(start) || !is.finite(end) || start < 1L || end > 100L || start > end) stop("gllvmTMB shards must cover an interval in 1:100.", call. = FALSE)
  if ("--dry-run" %in% parsed$flags || !"--execute" %in% parsed$flags) { cat(sprintf("GLLVM_SHARD_NOOP dataset=%s replicates=%d:%d; add --execute to fit.\n", dataset, start, end)); return(invisible()) }
  frozen <- campaign_load_frozen(root)
  runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB"))
  source_lock <- campaign_source_lock(root, frozen); ref <- campaign_reference(dataset, root)
  glmm_sources <- read_paired_glmm_sources(glmm_target_path, glmm_simulator_path, glmm_provenance_path, frozen, dataset, start, end)
  glmm_targets <- glmm_sources$targets; glmm_simulator_receipts <- glmm_sources$simulator_receipts
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- list(attempts = file.path(out_dir, "attempts.csv"), targets = file.path(out_dir, "targets.csv"), checks = file.path(out_dir, "matrix_checks.csv"),
    differences = file.path(out_dir, "paired_target_differences.csv"), pair_status = file.path(out_dir, "paired_status.csv"), status = file.path(out_dir, "nominal_status.csv"),
    simulator = file.path(out_dir, "simulator_receipts.csv"), glmm_targets = file.path(out_dir, "glmm_targets.csv"),
    glmm_simulator = file.path(out_dir, "glmm_simulator_receipts.csv"), glmm_provenance = file.path(out_dir, "glmm_provenance.csv"),
    seeds = file.path(out_dir, "frozen_seed_slice.csv"), checkpoint = file.path(out_dir, "checkpoint.rds"))
  if (file.exists(paths$checkpoint) && !"--resume" %in% parsed$flags) stop("Output exists; use --resume only for this same shard.", call. = FALSE)
  receipt_paths <- unlist(paths[c("attempts", "targets", "checks", "differences", "pair_status", "status", "simulator", "glmm_targets", "glmm_simulator", "glmm_provenance")], use.names = FALSE)
  if (!file.exists(paths$checkpoint) && any(file.exists(receipt_paths))) stop("Found uncommitted shard receipts without checkpoint.rds; refuse an ambiguous resume.", call. = FALSE)
  seeds <- frozen$seeds[frozen$seeds$dataset == dataset & frozen$seeds$replicate %in% start:end, ]
  state <- if (file.exists(paths$checkpoint)) readRDS(paths$checkpoint) else list(
    attempts = campaign_empty_gllvm_attempts(), targets = campaign_empty_targets(), checks = campaign_empty_matrix_checks(), differences = empty_pair_differences(),
    pair_status = empty_pair_status(), status = data.frame(dataset = character(), replicate = integer(), seed = character(), completed = logical(), accepted = logical(), selected_attempt_id = character(), stringsAsFactors = FALSE),
    simulator_receipts = campaign_empty_simulator_receipts(), seed_slice = seeds, runtime = runtime, source_lock = source_lock
  )
  if (!all(c("attempts", "targets", "checks", "differences", "pair_status", "status", "simulator_receipts", "seed_slice", "runtime") %in% names(state)) || !identical(state$seed_slice, seeds)) stop("Checkpoint is not an exact continuation of this frozen runtime and paired shard.", call. = FALSE)
  if (!identical(state$runtime, runtime)) stop("Checkpoint runtime receipt does not match the current frozen campaign runtime.", call. = FALSE)
  if (is.null(state$source_lock)) stop("Checkpoint source-lock receipt is missing.", call. = FALSE)
  campaign_validate_source_lock(source_lock, state$source_lock)
  attempts <- state$attempts; targets <- state$targets; checks <- state$checks; differences <- state$differences; pair_status <- state$pair_status; status <- state$status; simulator_receipts <- state$simulator_receipts
  campaign_validate_gllvm_attempt_ledger(attempts)
  save_state <- function() {
    state <- list(attempts = attempts, targets = targets, checks = checks, differences = differences, pair_status = pair_status,
      status = status, simulator_receipts = simulator_receipts, seed_slice = seeds, runtime = runtime, source_lock = source_lock)
    campaign_atomic_rds(state, paths$checkpoint)
    campaign_atomic_csv(attempts, paths$attempts); campaign_atomic_csv(targets, paths$targets); campaign_atomic_csv(checks, paths$checks)
    campaign_atomic_csv(differences, paths$differences); campaign_atomic_csv(pair_status, paths$pair_status); campaign_atomic_csv(status, paths$status)
    campaign_atomic_csv(simulator_receipts, paths$simulator); campaign_atomic_csv(glmm_targets, paths$glmm_targets)
    campaign_atomic_csv(glmm_simulator_receipts, paths$glmm_simulator); campaign_atomic_csv(glmm_sources$provenance, paths$glmm_provenance)
    campaign_atomic_csv(seeds, paths$seeds)
  }
  for (replicate in start:end) {
    if (replicate %in% status$replicate) next
    seed <- seeds$seed[seeds$replicate == replicate]
    sim <- tryCatch(campaign_generate_from_frozen(ref, frozen, dataset, replicate), error = function(e) e)
    if (inherits(sim, "error")) {
      simulator_receipts <- rbind(simulator_receipts, campaign_failed_simulator_receipt(dataset, replicate, seed, conditionMessage(sim)))
      result <- list(row = campaign_gllvm_attempt_row(
        attempt_id = campaign_attempt_id(dataset, replicate, "gllvm_simulation"), dataset = dataset, replicate = replicate,
        seed = seed, route = "gllvm_simulation", failure_reason = conditionMessage(sim)
      ), targets = NULL, checks = NULL)
    } else {
      simulator_receipts <- rbind(simulator_receipts, campaign_simulator_receipt(sim, dataset, replicate, seed))
      result <- gllvm_campaign_fit(dataset, replicate, sim, ref, seed)
    }
    attempts <- rbind(attempts, result$row); if (!is.null(result$targets)) targets <- rbind(targets, result$targets); if (!is.null(result$checks)) checks <- rbind(checks, result$checks)
    accepted <- isTRUE(result$row$accepted); selected <- if (accepted) result$row$attempt_id else ""
    glmm_receipt <- glmm_simulator_receipts[glmm_simulator_receipts$replicate == replicate, , drop = FALSE]
    gllvm_receipt <- simulator_receipts[simulator_receipts$replicate == replicate, , drop = FALSE]
    if (nrow(glmm_receipt) != 1L || nrow(gllvm_receipt) != 1L) stop("Paired simulator receipt is not unique for nominal replicate ", replicate, call. = FALSE)
    same_response <- isTRUE(glmm_receipt$generated) && isTRUE(gllvm_receipt$generated) &&
      identical(as.character(glmm_receipt$response_sha256), as.character(gllvm_receipt$response_sha256))
    pair_row <- data.frame(dataset = dataset, replicate = replicate, seed = seed, gllvm_accepted = accepted, glmm_target_available = FALSE,
      paired_target_grid_complete = FALSE, glmm_response_sha256 = as.character(glmm_receipt$response_sha256),
      gllvm_response_sha256 = as.character(gllvm_receipt$response_sha256), response_digest_matches_glmm = same_response,
      paired_status = if (!same_response) "GLMM_RESPONSE_MISMATCH" else if (accepted) "GLMM_UNAVAILABLE" else "GLLVM_UNACCEPTED", stringsAsFactors = FALSE)
    if (accepted) {
      g <- result$targets; x <- glmm_targets[glmm_targets$replicate == replicate, , drop = FALSE]
      pair <- merge(g, x, by = c("dataset", "replicate", "metric", "tier", "trait_row", "trait_col"), suffixes = c("_gllvm", "_glmm"), all = TRUE)
      expected_grid <- campaign_target_grid_size(length(ref$spec$traits))
      pair_row$glmm_target_available <- nrow(x) > 0L
      pair_row$paired_target_grid_complete <- same_response && nrow(pair) == expected_grid && !any(is.na(pair$estimate_gllvm)) && !any(is.na(pair$estimate_glmm)) &&
        all(pair$seed_gllvm == seed) && all(pair$seed_glmm == seed)
      if (same_response) pair_row$paired_status <- if (pair_row$paired_target_grid_complete) "PAIRED" else if (pair_row$glmm_target_available) "GLMM_TARGET_GRID_INVALID" else "GLMM_UNAVAILABLE"
      if (isTRUE(pair_row$paired_target_grid_complete)) {
        pair$estimate_difference_gllvm_minus_glmm <- pair$estimate_gllvm - pair$estimate_glmm
        differences <- rbind(differences, pair)
      }
    }
    pair_status <- rbind(pair_status, pair_row)
    status <- rbind(status, data.frame(dataset = dataset, replicate = replicate, seed = seed, completed = TRUE, accepted = accepted, selected_attempt_id = selected, stringsAsFactors = FALSE)); save_state()
  }
  # Recreate all CSV cache receipts even when every nominal replicate was
  # already complete in a --resume invocation.  The checkpoint remains the
  # canonical state if an earlier process stopped during CSV materialisation.
  save_state()
  if (nrow(status) != nrow(seeds) || anyDuplicated(status[c("dataset", "replicate")])) stop("gllvmTMB shard did not retain exact nominal coverage.", call. = FALSE)
  if (nrow(simulator_receipts) != nrow(seeds) || anyDuplicated(simulator_receipts[c("dataset", "replicate")])) stop("gllvmTMB shard does not retain one simulator receipt per nominal replicate.", call. = FALSE)
  cat(sprintf("GLLVM_SHARD_PASS dataset=%s interval=%d:%d completed=%d accepted=%d\n", dataset, start, end, nrow(status), sum(status$accepted)))
}

aggregate_concordance <- function(args) {
  parsed <- campaign_parse_args(args, required = c("--input-dir", "--output-dir"), allowed = c("--dry-run"))
  input_dir <- parsed$values[["--input-dir"]]; output_dir <- parsed$values[["--output-dir"]]
  shards <- list.dirs(input_dir, recursive = FALSE, full.names = TRUE); shards <- shards[file.exists(file.path(shards, "nominal_status.csv"))]
  if (!length(shards)) stop("No gllvmTMB shard ledgers found.", call. = FALSE)
  if ("--dry-run" %in% parsed$flags) { cat(sprintf("GLLVM_AGGREGATOR_NOOP shards=%d.\n", length(shards))); return(invisible()) }
  campaign_require_fresh_output_dir(output_dir, "concordance aggregation")
  required_ledgers <- c("attempts.csv", "targets.csv", "matrix_checks.csv", "paired_target_differences.csv", "paired_status.csv",
    "nominal_status.csv", "simulator_receipts.csv", "glmm_targets.csv", "glmm_simulator_receipts.csv", "glmm_provenance.csv")
  missing_ledgers <- required_ledgers[!vapply(required_ledgers, function(name) all(file.exists(file.path(shards, name))), logical(1))]
  if (length(missing_ledgers)) stop("Every paired shard must retain: ", paste(missing_ledgers, collapse = ", "), call. = FALSE)
  read_all <- function(name) do.call(rbind, lapply(file.path(shards, name), utils::read.csv, stringsAsFactors = FALSE, check.names = FALSE))
  attempts <- read_all("attempts.csv"); targets <- read_all("targets.csv"); checks <- read_all("matrix_checks.csv")
  diffs <- read_all("paired_target_differences.csv"); pairs <- read_all("paired_status.csv"); status <- read_all("nominal_status.csv")
  simulator_receipts <- read_all("simulator_receipts.csv"); glmm_targets <- read_all("glmm_targets.csv")
  glmm_simulator_receipts <- read_all("glmm_simulator_receipts.csv"); glmm_provenance <- read_all("glmm_provenance.csv")
  campaign_validate_gllvm_attempt_ledger(attempts)
  frozen <- campaign_load_frozen(root)
  runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB"))
  source_lock <- campaign_source_lock(root, frozen)
  campaign_check_shard_runtimes(shards, runtime)
  campaign_check_shard_source_locks(shards, source_lock)
  expected <- frozen$seeds[frozen$seeds$replicate <= 100L, c("dataset", "replicate", "seed")]
  validate_exact_coverage <- function(x, label, require_completed = FALSE) {
    if (nrow(x) != nrow(expected) || anyDuplicated(x[c("dataset", "replicate")])) stop(label, " does not contain exactly one row for every paired nominal replicate.", call. = FALSE)
    if (require_completed) {
      if (!"completed" %in% names(x) || anyNA(x$completed) || !all(as.logical(x$completed))) stop(label, " contains an incomplete nominal replicate.", call. = FALSE)
      campaign_validate_nominal_coverage(x, expected)
    } else {
      campaign_validate_nominal_coverage(transform(x[c("dataset", "replicate", "seed")], completed = TRUE), expected)
    }
  }
  validate_exact_coverage(status, "gllvmTMB nominal status", require_completed = TRUE)
  validate_exact_coverage(simulator_receipts, "gllvmTMB simulator receipts")
  validate_exact_coverage(glmm_simulator_receipts, "glmmTMB simulator receipts")
  validate_exact_coverage(pairs, "paired status")
  required_provenance <- c("frozen_seed_table_sha256", "accepted_targets_sha256", "simulator_receipts_sha256", "executor_source_lock_sha256", "runtime_R", "runtime_glmmTMB")
  if (!all(required_provenance %in% names(glmm_provenance)) || nrow(glmm_provenance) != length(shards)) stop("Each paired shard must retain one complete glmmTMB provenance receipt.", call. = FALSE)
  provenance_keys <- unique(do.call(paste, c(glmm_provenance[required_provenance], sep = "\r")))
  if (length(provenance_keys) != 1L || !identical(as.character(glmm_provenance$frozen_seed_table_sha256[[1L]]), campaign_sha256(file.path(campaign_pilot_dir(root), "frozen_dataset_replicate_seeds.csv")))) {
    stop("Paired shards do not agree on the verified glmmTMB source provenance.", call. = FALSE)
  }
  primary_runtime <- c(R = as.character(glmm_provenance$runtime_R[[1L]]), glmmTMB = as.character(glmm_provenance$runtime_glmmTMB[[1L]]))
  campaign_validate_runtime(campaign_runtime_contract(root, frozen)[c("R", "glmmTMB")], primary_runtime)
  campaign_validate_unique_attempt_ids(attempts)
  validate_exact_coverage(transform(attempts[c("dataset", "replicate", "seed")], completed = TRUE), "gllvmTMB raw attempt ledger")
  expected_attempt_seed <- frozen$seeds$seed[match(paste(attempts$dataset, attempts$replicate), paste(frozen$seeds$dataset, frozen$seeds$replicate))]
  if (anyNA(expected_attempt_seed) || any(as.character(attempts$seed) != as.character(expected_attempt_seed))) stop("gllvmTMB attempt ledger does not retain frozen seed identity.", call. = FALSE)
  if (any(!checks$attempt_id %in% attempts$attempt_id) || any(!targets$attempt_id %in% attempts$attempt_id)) stop("Paired target or matrix-check ledgers reference an unknown gllvmTMB attempt.", call. = FALSE)

  traits <- lapply(campaign_spec(root), `[[`, "traits")
  target_is_complete <- function(attempt_id, dataset, seed) {
    campaign_target_grid_complete(targets[targets$attempt_id == attempt_id, , drop = FALSE], dataset, seed, traits[[dataset]], attempt_id = attempt_id)
  }
  matrix_receipt_passes <- function(attempt_id) {
    x <- checks[checks$attempt_id == attempt_id, , drop = FALSE]
    nrow(x) == 6L && !anyDuplicated(x$matrix) && isTRUE(all(as.logical(x$ok)))
  }
  required_attempt_fields <- c("attempt_id", "dataset", "replicate", "seed", "engine", "status", "optimizer_convergence", "converged", "objective", "objective_finite", "max_gradient", "gradient_finite", "boundary_status", "matrix_checks_pass")
  if (!all(required_attempt_fields %in% names(attempts))) stop("gllvmTMB attempt ledger lacks numerical-health fields.", call. = FALSE)
  row_eligible <- function(row) {
    identical(as.character(row$status), "FITTED") && identical(as.character(row$engine), "gllvmTMB") && identical(as.integer(row$optimizer_convergence), 0L) &&
      isTRUE(as.logical(row$converged)) && isTRUE(as.logical(row$objective_finite)) && isTRUE(as.logical(row$gradient_finite)) &&
      is.finite(row$objective) && is.finite(row$max_gradient) && row$max_gradient <= 0.01 &&
      isTRUE(as.logical(row$matrix_checks_pass)) && matrix_receipt_passes(row$attempt_id) && target_is_complete(row$attempt_id, row$dataset, row$seed)
  }
  eligible_raw <- vapply(seq_len(nrow(attempts)), function(i) row_eligible(attempts[i, , drop = FALSE]), logical(1))
  selection <- campaign_reconstruct_selected(status, attempts, eligible_raw)
  selected_valid <- selection$selected_valid
  pair_index <- match(paste(status$dataset, status$replicate), paste(pairs$dataset, pairs$replicate))
  sim_index <- match(paste(status$dataset, status$replicate), paste(simulator_receipts$dataset, simulator_receipts$replicate))
  glmm_sim_index <- match(paste(status$dataset, status$replicate), paste(glmm_simulator_receipts$dataset, glmm_simulator_receipts$replicate))
  if (anyNA(pair_index) || anyNA(sim_index) || anyNA(glmm_sim_index)) stop("A paired receipt cannot be aligned with its frozen nominal replicate.", call. = FALSE)
  if (any(as.logical(pairs$gllvm_accepted[pair_index]) != selected_valid)) stop("Paired-status accepted labels disagree with independently reconstructed gllvmTMB eligibility.", call. = FALSE)
  if (any(selected_valid & (!as.logical(simulator_receipts$generated[sim_index]) | !nzchar(as.character(simulator_receipts$response_sha256[sim_index]))))) {
    stop("An accepted gllvmTMB refit lacks a fingerprinted generated response.", call. = FALSE)
  }
  if (anyNA(glmm_simulator_receipts$generated) || any(glmm_simulator_receipts$generated & !nzchar(as.character(glmm_simulator_receipts$response_sha256)))) {
    stop("glmmTMB paired simulator receipts lack generated-response fingerprints.", call. = FALSE)
  }
  normalise_digest <- function(x) {
    out <- as.character(x)
    out[is.na(out)] <- ""
    out
  }
  pair_glmm_digest <- normalise_digest(pairs$glmm_response_sha256)
  pair_gllvm_digest <- normalise_digest(pairs$gllvm_response_sha256)
  digest_equal <- nzchar(pair_glmm_digest) & nzchar(pair_gllvm_digest) & pair_glmm_digest == pair_gllvm_digest
  reported_match <- as.logical(pairs$response_digest_matches_glmm)
  if (anyNA(reported_match) || any(reported_match != digest_equal)) stop("Paired-status response-digest labels do not equal the retained digest strings.", call. = FALSE)
  receipt_gllvm_digest <- normalise_digest(simulator_receipts$response_sha256[match(paste(pairs$dataset, pairs$replicate), paste(simulator_receipts$dataset, simulator_receipts$replicate))])
  receipt_glmm_digest <- normalise_digest(glmm_simulator_receipts$response_sha256[match(paste(pairs$dataset, pairs$replicate), paste(glmm_simulator_receipts$dataset, glmm_simulator_receipts$replicate))])
  if (any(pair_gllvm_digest != receipt_gllvm_digest) || any(pair_glmm_digest != receipt_glmm_digest)) {
    stop("Paired-status digest strings disagree with the retained simulator receipts.", call. = FALSE)
  }
  if (any(pairs$paired_status == "PAIRED" & (!digest_equal | !as.logical(pairs$paired_target_grid_complete)))) {
    stop("A claimed paired concordance row lacks an exact response match or complete target grid.", call. = FALSE)
  }
  paired_keys <- pairs[pairs$paired_status == "PAIRED", c("dataset", "replicate"), drop = FALSE]
  if (nrow(diffs) && any(!paste(diffs$dataset, diffs$replicate) %in% paste(paired_keys$dataset, paired_keys$replicate))) stop("Difference ledger contains a non-paired response comparison.", call. = FALSE)
  if (nrow(glmm_targets)) {
    glmm_groups <- split(glmm_targets, paste(glmm_targets$dataset, glmm_targets$replicate, sep = "\r"))
    for (x in glmm_groups) {
      expected_seed <- frozen$seeds$seed[match(paste(x$dataset[[1L]], x$replicate[[1L]]), paste(frozen$seeds$dataset, frozen$seeds$replicate))]
      if (is.na(expected_seed) || !campaign_target_grid_complete(x, x$dataset[[1L]], expected_seed, traits[[x$dataset[[1L]]]])) stop("Retained glmmTMB paired target grid is incomplete or malformed.", call. = FALSE)
    }
  }
  if (nrow(targets)) {
    gllvm_groups <- split(targets, targets$attempt_id)
    for (x in gllvm_groups) {
      if (!campaign_target_grid_complete(x, x$dataset[[1L]], x$seed[[1L]], traits[[x$dataset[[1L]]]], attempt_id = x$attempt_id[[1L]])) stop("Retained gllvmTMB target grid is incomplete or malformed.", call. = FALSE)
    }
  }
  target_key <- c("dataset", "replicate", "metric", "tier", "trait_row", "trait_col")
  ordered_grid <- function(x) {
    x <- x[do.call(order, x[target_key]), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  for (i in which(pairs$paired_status == "PAIRED")) {
    dataset <- as.character(pairs$dataset[[i]]); replicate <- as.integer(pairs$replicate[[i]]); seed <- as.character(pairs$seed[[i]])
    status_row <- status[status$dataset == dataset & status$replicate == replicate, , drop = FALSE]
    if (nrow(status_row) != 1L || !isTRUE(status_row$accepted)) stop("A claimed paired row lacks an accepted selected gllvmTMB attempt.", call. = FALSE)
    gllvm_attempt <- as.character(status_row$selected_attempt_id[[1L]])
    gllvm_grid <- targets[targets$attempt_id == gllvm_attempt, , drop = FALSE]
    glmm_grid <- glmm_targets[glmm_targets$dataset == dataset & glmm_targets$replicate == replicate, , drop = FALSE]
    if (!campaign_target_grid_complete(gllvm_grid, dataset, seed, traits[[dataset]], attempt_id = gllvm_attempt) ||
        !campaign_target_grid_complete(glmm_grid, dataset, seed, traits[[dataset]])) stop("A claimed paired row lacks complete retained target grids.", call. = FALSE)
    expected_diff <- merge(gllvm_grid, glmm_grid, by = target_key, suffixes = c("_gllvm", "_glmm"), all = TRUE)
    observed_diff <- diffs[diffs$dataset == dataset & diffs$replicate == replicate, , drop = FALSE]
    if (nrow(expected_diff) != campaign_target_grid_size(length(traits[[dataset]])) || nrow(observed_diff) != nrow(expected_diff) ||
        anyDuplicated(observed_diff[target_key])) stop("Paired target differences do not retain one complete, unique grid.", call. = FALSE)
    expected_diff$estimate_difference_gllvm_minus_glmm <- expected_diff$estimate_gllvm - expected_diff$estimate_glmm
    expected_diff <- ordered_grid(expected_diff); observed_diff <- ordered_grid(observed_diff)
    required_diff_fields <- c("attempt_id_gllvm", "seed_gllvm", "estimate_gllvm", "attempt_id_glmm", "seed_glmm", "estimate_glmm", "estimate_difference_gllvm_minus_glmm")
    if (!all(required_diff_fields %in% names(observed_diff)) ||
        !identical(as.character(observed_diff$attempt_id_gllvm), as.character(expected_diff$attempt_id_gllvm)) ||
        !identical(as.character(observed_diff$attempt_id_glmm), as.character(expected_diff$attempt_id_glmm)) ||
        !identical(as.character(observed_diff$seed_gllvm), as.character(expected_diff$seed_gllvm)) ||
        !identical(as.character(observed_diff$seed_glmm), as.character(expected_diff$seed_glmm)) ||
        !isTRUE(all.equal(observed_diff$estimate_gllvm, expected_diff$estimate_gllvm, tolerance = 1e-12)) ||
        !isTRUE(all.equal(observed_diff$estimate_glmm, expected_diff$estimate_glmm, tolerance = 1e-12)) ||
        !isTRUE(all.equal(observed_diff$estimate_difference_gllvm_minus_glmm, expected_diff$estimate_difference_gllvm_minus_glmm, tolerance = 1e-12))) {
      stop("Paired differences do not reconstruct from retained gllvmTMB and glmmTMB target grids.", call. = FALSE)
    }
  }
  summary <- campaign_expand_concordance_summary(diffs)
  denominators <- aggregate(accepted ~ dataset, status, sum); names(denominators)[2L] <- "accepted_nominal_replicates"; denominators$attempted_nominal_replicates <- 100L
  denominators$paired_nominal_replicates <- vapply(denominators$dataset, function(dataset) sum(pairs$dataset == dataset & pairs$paired_status == "PAIRED"), integer(1))
  pair_counts <- as.data.frame(table(pairs$dataset, pairs$paired_status), stringsAsFactors = FALSE); names(pair_counts) <- c("dataset", "paired_status", "nominal_replicates")
  expected_datasets <- names(traits)
  if (!setequal(as.character(denominators$dataset), expected_datasets)) stop("Concordance denominators do not retain every frozen example.", call. = FALSE)
  evidence_receipt <- data.frame(
    dataset = as.character(denominators$dataset),
    paired_target_grids = as.integer(denominators$paired_nominal_replicates),
    required_paired_target_grids = 1L,
    evidence_status = ifelse(denominators$paired_nominal_replicates > 0L, "PASS", "WITHHELD"),
    withholding_reason = ifelse(denominators$paired_nominal_replicates > 0L, "", "zero_paired_target_grids"),
    stringsAsFactors = FALSE
  )
  evidence_passes <- all(evidence_receipt$evidence_status == "PASS")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE); campaign_atomic_csv(attempts, file.path(output_dir, "all_attempts.csv")); campaign_atomic_csv(checks, file.path(output_dir, "all_matrix_checks.csv")); campaign_atomic_csv(targets, file.path(output_dir, "all_targets.csv")); campaign_atomic_csv(status, file.path(output_dir, "all_nominal_status.csv")); campaign_atomic_csv(simulator_receipts, file.path(output_dir, "simulator_receipts.csv")); campaign_atomic_csv(glmm_simulator_receipts, file.path(output_dir, "glmm_simulator_receipts.csv")); campaign_atomic_csv(glmm_targets, file.path(output_dir, "glmm_targets.csv")); campaign_atomic_csv(glmm_provenance, file.path(output_dir, "glmm_provenance.csv")); campaign_atomic_csv(pairs, file.path(output_dir, "all_paired_status.csv")); campaign_atomic_csv(diffs, file.path(output_dir, "paired_target_differences.csv")); campaign_atomic_csv(summary, file.path(output_dir, "concordance_summary.csv")); campaign_atomic_csv(denominators, file.path(output_dir, "concordance_denominators.csv")); campaign_atomic_csv(pair_counts, file.path(output_dir, "paired_status_denominators.csv")); campaign_atomic_csv(evidence_receipt, file.path(output_dir, "concordance_evidence_receipt.csv"))
  writeLines("Paired gllvmTMB concordance only. These differences are not a second bootstrap interval.", file.path(output_dir, "SCOPE.txt"))
  if (evidence_passes) {
    cat("GLLVM_CONCORDANCE_PASS\n")
  } else {
    withheld_datasets <- evidence_receipt$dataset[evidence_receipt$evidence_status == "WITHHELD"]
    writeLines(c(
      "Paired gllvmTMB concordance withheld.",
      paste0("No paired target grid was retained for: ", paste(withheld_datasets, collapse = ", "), "."),
      "See concordance_evidence_receipt.csv for the per-example evidence status."
    ), file.path(output_dir, "CONCORDANCE_WITHHELD.txt"))
    cat(sprintf("GLLVM_CONCORDANCE_WITHHELD missing_paired_target_grids=%s\n", paste(withheld_datasets, collapse = ",")))
  }
}

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  mode <- sub("^--mode=", "", args[grepl("^--mode=", args)])
  if (length(mode) != 1L || !mode %in% c("shard", "aggregate")) stop("Use exactly --mode=shard or --mode=aggregate.", call. = FALSE)
  args <- args[!grepl("^--mode=", args)]
  if (identical(mode, "shard")) run_shard(args) else aggregate_concordance(args)
}

# Allows the no-fit regression test to inspect source-provenance validation
# without making a script invocation capable of doing work.
if (!identical(Sys.getenv("GLLVM_CAMPAIGN_LIBRARY_ONLY"), "1")) main()
