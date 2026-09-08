#!/usr/bin/env Rscript

# Shared, deliberately inert infrastructure for the approved bootstrap campaign.
# This file never starts a fit: execution is available only through the shard
# scripts and only with their explicit --execute switches.

campaign_root <- function() normalizePath(getwd(), mustWork = TRUE)

campaign_pilot_dir <- function(root = campaign_root()) {
  file.path(root, "analysis", "results", "bootstrap", "pilot-20260908T075441.734589-3910176")
}

campaign_sha256 <- function(path) {
  value <- suppressWarnings(system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
  if (length(value) != 1L || !grepl("^[0-9a-f]{64}\\s", value)) {
    stop("Could not calculate SHA-256 for ", path, call. = FALSE)
  }
  sub("\\s+.*$", "", value)
}

campaign_spec <- function(root = campaign_root()) list(
  red_knots = list(
    traits = c("mass", "gizzard", "BMR_W", "exploration"),
    fit_path = file.path(root, "analysis", "cache", "red_knots_glmmTMB_ml.rds"),
    fixed_rhs = "0 + trait + trait:year + trait:diet",
    control = glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 1500L, eval.max = 2000L))
  ),
  dogs = list(
    traits = c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"),
    fit_path = file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds"),
    fixed_rhs = "0 + trait + trait:year_in_study",
    control = glmmTMB::glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"),
      optCtrl = list(maxit = 5000L, reltol = 1e-13))
  )
)

campaign_load_frozen <- function(root = campaign_root(), pilot_dir = campaign_pilot_dir(root)) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite is required.", call. = FALSE)
  if (!dir.exists(pilot_dir)) stop("Missing repaired pilot evidence: ", pilot_dir, call. = FALSE)
  manifest <- jsonlite::read_json(file.path(pilot_dir, "manifest.json"), simplifyVector = TRUE)
  seeds <- utils::read.csv(file.path(pilot_dir, "frozen_dataset_replicate_seeds.csv"), stringsAsFactors = FALSE)
  expected <- do.call(rbind, lapply(c("red_knots", "dogs"), function(dataset) data.frame(dataset = dataset, replicate = seq_len(2000L), stringsAsFactors = FALSE)))
  rownames(expected) <- NULL
  if (nrow(seeds) != 4000L || anyDuplicated(seeds[c("dataset", "replicate")]) ||
      !identical(seeds[c("dataset", "replicate")], expected)) {
    stop("Frozen seed table is not exactly the declared 2 x 2,000 design.", call. = FALSE)
  }
  # The pilot seed table is part of the frozen design, not merely a convenient
  # label.  Reconstruct it independently so a changed or malformed seed
  # string cannot silently change a generated data set during a campaign.
  reconstructed <- campaign_with_preserved_rng(
    frozen_dataset_seed_table(c("red_knots", "dogs"), replicates_per_dataset = 2000L)
  )
  if (!identical(seeds, reconstructed)) {
    stop("Frozen seed table does not match the declared L'Ecuyer design.", call. = FALSE)
  }
  list(manifest = manifest, seeds = seeds)
}

# The primary pilot fixes the R and glmmTMB versions that define the Gaussian
# dispersion convention used for the dog W diagonal. The bounded gllvmTMB
# timing receipt has its own manifest, but it remains timing evidence only;
# an adjacent retained campaign lock binds the separately recorded version file
# without misrepresenting timing as paired-concordance evidence.
campaign_validate_gllvm_runtime_record <- function(record_path, lock) {
  required <- c("gllvmTMB", "software_versions_sha256")
  if (!is.list(lock) || !all(required %in% names(lock))) {
    stop("Paired-engine runtime lock is malformed.", call. = FALSE)
  }
  expected_hash <- as.character(lock$software_versions_sha256)
  expected_version <- as.character(lock$gllvmTMB)
  if (length(expected_hash) != 1L || !grepl("^[0-9a-f]{64}$", expected_hash) ||
      length(expected_version) != 1L || !grepl("^[0-9]+(\\.[0-9]+)+$", expected_version)) {
    stop("Paired-engine runtime lock has malformed values.", call. = FALSE)
  }
  if (!file.exists(record_path)) stop("Missing paired-engine version record: ", record_path, call. = FALSE)
  if (!identical(campaign_sha256(record_path), expected_hash)) {
    stop("Paired-engine version record checksum does not match the retained runtime lock.", call. = FALSE)
  }
  lines <- readLines(record_path, warn = FALSE)
  gllvm_line <- grep("^gllvmTMB[[:space:]]+", lines, value = TRUE)
  if (length(gllvm_line) != 1L) stop("Paired-engine version record lacks one gllvmTMB entry.", call. = FALSE)
  observed_version <- sub("^gllvmTMB[[:space:]]+([^[:space:]]+)[[:space:]]*$", "\\1", gllvm_line)
  if (!identical(observed_version, expected_version)) {
    stop("Paired-engine version record disagrees with the retained runtime lock.", call. = FALSE)
  }
  observed_version
}

campaign_paired_runtime_lock <- function(root = campaign_root()) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite is required.", call. = FALSE)
  lock_path <- file.path(root, "analysis", "results", "bootstrap", "campaign-runtime-contract-20260907.json")
  if (!file.exists(lock_path)) stop("Missing retained paired-engine runtime lock: ", lock_path, call. = FALSE)
  lock <- jsonlite::read_json(lock_path, simplifyVector = TRUE)
  required <- c("record_type", "gllvmTMB", "software_versions_path", "software_versions_sha256")
  if (!all(required %in% names(lock)) || !identical(as.character(lock$record_type), "paired_concordance_runtime")) {
    stop("Retained paired-engine runtime lock is malformed.", call. = FALSE)
  }
  record_path <- file.path(root, as.character(lock$software_versions_path))
  lock$gllvmTMB <- campaign_validate_gllvm_runtime_record(record_path, lock)
  lock
}

campaign_runtime_contract <- function(root = campaign_root(), frozen = campaign_load_frozen(root)) {
  software <- frozen$manifest$software
  required <- c("R", "glmmTMB")
  if (!all(required %in% names(software))) {
    stop("Frozen pilot manifest lacks required software fields: ", paste(setdiff(required, names(software)), collapse = ", "), call. = FALSE)
  }
  r_version <- sub("^R version ([0-9.]+).*$", "\\1", as.character(software$R))
  glmm_version <- as.character(software$glmmTMB)
  if (!grepl("^[0-9]+(\\.[0-9]+)+$", r_version) || !grepl("^[0-9]+(\\.[0-9]+)+$", glmm_version)) {
    stop("Frozen pilot software versions are malformed.", call. = FALSE)
  }
  gllvm_version <- campaign_paired_runtime_lock(root)$gllvmTMB
  c(R = r_version, glmmTMB = glmm_version, gllvmTMB = gllvm_version)
}

campaign_observed_runtime <- function(components = c("R", "glmmTMB", "gllvmTMB")) {
  allowed <- c("R", "glmmTMB", "gllvmTMB")
  if (!length(components) || any(!components %in% allowed)) stop("Unknown campaign runtime component.", call. = FALSE)
  values <- c(R = as.character(getRversion()))
  for (package in setdiff(components, "R")) {
    if (!requireNamespace(package, quietly = TRUE)) stop("Required campaign package is unavailable: ", package, call. = FALSE)
    values[[package]] <- as.character(utils::packageVersion(package))
  }
  values[components]
}

campaign_validate_runtime <- function(contract, observed) {
  contract_names <- names(contract); observed_names <- names(observed)
  contract <- stats::setNames(as.character(contract), contract_names)
  observed <- stats::setNames(as.character(observed), observed_names)
  if (is.null(names(contract)) || is.null(names(observed)) || any(!nzchar(names(contract))) || any(!nzchar(names(observed))) ||
      anyDuplicated(names(contract)) || anyDuplicated(names(observed))) {
    stop("Campaign runtime contract must be a uniquely named vector.", call. = FALSE)
  }
  missing <- setdiff(names(contract), names(observed))
  if (length(missing)) stop("Campaign runtime observation lacks: ", paste(missing, collapse = ", "), call. = FALSE)
  observed <- observed[names(contract)]
  mismatches <- names(contract)[observed != contract]
  if (length(mismatches)) {
    detail <- paste0(mismatches, " expected ", contract[mismatches], " observed ", observed[mismatches])
    stop("Campaign runtime mismatch: ", paste(detail, collapse = "; "), ". Refuse to run against a different fitted-model convention.", call. = FALSE)
  }
  observed
}

campaign_check_runtime <- function(root = campaign_root(), frozen = campaign_load_frozen(root), components = c("R", "glmmTMB")) {
  contract <- campaign_runtime_contract(root, frozen)[components]
  campaign_validate_runtime(contract, campaign_observed_runtime(components))
}

# Each canonical checkpoint binds its retained ledgers to the software runtime
# that generated them. Aggregation independently checks these receipts, so a
# later matching aggregator cannot conceal a shard produced under a different
# covariance parameterisation.
campaign_check_shard_runtimes <- function(shards, contract) {
  if (!is.character(shards) || !length(shards) || anyNA(shards) || any(!nzchar(shards))) {
    stop("Campaign aggregation needs one or more shard directories.", call. = FALSE)
  }
  contract_names <- names(contract)
  contract <- stats::setNames(as.character(contract), contract_names)
  if (is.null(names(contract)) || any(!nzchar(names(contract))) || anyDuplicated(names(contract))) {
    stop("Campaign runtime contract must be a uniquely named vector.", call. = FALSE)
  }
  for (shard in shards) {
    checkpoint <- file.path(shard, "checkpoint.rds")
    if (!file.exists(checkpoint)) stop("Shard checkpoint runtime receipt is missing: ", checkpoint, call. = FALSE)
    state <- tryCatch(readRDS(checkpoint), error = function(e) {
      stop("Could not read shard checkpoint runtime receipt: ", checkpoint, call. = FALSE)
    })
    receipt <- if (is.list(state)) state$runtime else NULL
    if (is.null(receipt)) stop("Shard checkpoint lacks a runtime receipt: ", checkpoint, call. = FALSE)
    receipt_names <- names(receipt)
    receipt <- stats::setNames(as.character(receipt), receipt_names)
    if (is.null(names(receipt)) || !identical(names(receipt), names(contract))) {
      stop("Shard checkpoint runtime receipt has a different contract: ", checkpoint, call. = FALSE)
    }
    campaign_validate_runtime(contract, receipt)
  }
  contract
}

campaign_check_frozen_hashes <- function(root = campaign_root(), frozen = campaign_load_frozen(root)) {
  paths <- c(
    SPEC.md = file.path(root, "analysis", "SPEC.md"),
    `21_bootstrap_uncertainty.R` = file.path(root, "analysis", "21_bootstrap_uncertainty.R"),
    bootstrap_helpers.R = file.path(root, "analysis", "bootstrap_helpers.R"),
    red_knots_glmmTMB_ml.rds = file.path(root, "analysis", "cache", "red_knots_glmmTMB_ml.rds"),
    dogs_glmmTMB_W_dispersion_BFGS.rds = file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds"),
    knot_data.csv = file.path(root, "data", "bird", "knot_data.csv"),
    dogs.csv = file.path(root, "analysis", "data", "dogs.csv")
  )
  actual <- vapply(paths, campaign_sha256, character(1))
  expected <- stats::setNames(as.character(unlist(frozen$manifest$frozen$files_sha256)), names(unlist(frozen$manifest$frozen$files_sha256)))
  if (length(expected) != length(paths) || !setequal(names(expected), names(paths))) {
    stop("Frozen hash contract has an unexpected file set. Refuse to fit.", call. = FALSE)
  }
  expected <- expected[names(paths)]
  if (!identical(unname(actual), unname(expected))) {
    bad <- names(expected)[actual != expected]
    stop("Frozen hash mismatch: ", paste(bad, collapse = ", "), ". Refuse to fit.", call. = FALSE)
  }
  invisible(actual)
}

# The retained pilot locks the empirical model, its inputs and the bounded
# pilot driver.  The full campaign has additional executors, so it carries a
# separate, reviewed source lock for those scripts.  It deliberately does not
# replace the pilot lock: both contracts must pass before a refit begins.
campaign_executor_lock_path <- function(root = campaign_root()) {
  file.path(root, "analysis", "results", "bootstrap", "campaign-executor-lock-20260908.sha256")
}

campaign_executor_paths <- function(root = campaign_root()) c(
  `analysis/23_campaign_common.R` = file.path(root, "analysis", "23_campaign_common.R"),
  `analysis/24_glmm_campaign_shard.R` = file.path(root, "analysis", "24_glmm_campaign_shard.R"),
  `analysis/25_aggregate_glmm_campaign.R` = file.path(root, "analysis", "25_aggregate_glmm_campaign.R"),
  `analysis/26_gllvm_paired_concordance.R` = file.path(root, "analysis", "26_gllvm_paired_concordance.R"),
  `analysis/campaign_capacity_common.sh` = file.path(root, "analysis", "campaign_capacity_common.sh"),
  `analysis/27_totoro_campaign.sh` = file.path(root, "analysis", "27_totoro_campaign.sh")
)

campaign_validate_hash_contract <- function(actual, expected, label) {
  actual <- stats::setNames(as.character(actual), names(actual))
  expected <- stats::setNames(as.character(expected), names(expected))
  if (is.null(names(actual)) || is.null(names(expected)) || any(!nzchar(names(actual))) || any(!nzchar(names(expected))) ||
      anyDuplicated(names(actual)) || anyDuplicated(names(expected)) || !identical(names(actual), names(expected))) {
    stop(label, " does not name exactly the expected files.", call. = FALSE)
  }
  if (any(!grepl("^[0-9a-f]{64}$", expected))) stop(label, " contains a malformed SHA-256 value.", call. = FALSE)
  bad <- names(expected)[actual != expected]
  if (length(bad)) stop(label, " mismatch: ", paste(bad, collapse = ", "), ". Refuse to fit.", call. = FALSE)
  invisible(actual)
}

campaign_check_executor_hashes <- function(root = campaign_root()) {
  lock_path <- campaign_executor_lock_path(root)
  if (!file.exists(lock_path)) stop("Missing campaign executor source lock: ", lock_path, call. = FALSE)
  paths <- campaign_executor_paths(root)
  lines <- readLines(lock_path, warn = FALSE)
  matched <- regexec("^([0-9a-f]{64})  (analysis/[^[:space:]]+)$", lines)
  parts <- regmatches(lines, matched)
  if (!length(lines) || any(lengths(parts) != 3L)) stop("Campaign executor source lock is malformed.", call. = FALSE)
  expected <- stats::setNames(vapply(parts, `[[`, character(1), 2L), vapply(parts, `[[`, character(1), 3L))
  if (anyDuplicated(names(expected)) || !setequal(names(expected), names(paths)) || length(expected) != length(paths)) {
    stop("Campaign executor source lock does not cover exactly the declared executors.", call. = FALSE)
  }
  expected <- expected[names(paths)]
  actual <- vapply(paths, campaign_sha256, character(1))
  campaign_validate_hash_contract(actual, expected, "Campaign executor source lock")
  invisible(actual)
}

campaign_source_lock <- function(root = campaign_root(), frozen = campaign_load_frozen(root)) {
  c(campaign_check_frozen_hashes(root, frozen), campaign_check_executor_hashes(root))
}

campaign_validate_source_lock <- function(expected, observed, label = "Checkpoint source lock") {
  campaign_validate_hash_contract(observed, expected, label)
}

campaign_check_shard_source_locks <- function(shards, source_lock) {
  if (!is.character(shards) || !length(shards) || anyNA(shards) || any(!nzchar(shards))) {
    stop("Campaign aggregation needs one or more shard directories.", call. = FALSE)
  }
  for (shard in shards) {
    checkpoint <- file.path(shard, "checkpoint.rds")
    if (!file.exists(checkpoint)) stop("Shard checkpoint source-lock receipt is missing: ", checkpoint, call. = FALSE)
    state <- tryCatch(readRDS(checkpoint), error = function(e) {
      stop("Could not read shard checkpoint source-lock receipt: ", checkpoint, call. = FALSE)
    })
    receipt <- if (is.list(state)) state$source_lock else NULL
    if (is.null(receipt)) stop("Shard checkpoint lacks a source-lock receipt: ", checkpoint, call. = FALSE)
    campaign_validate_source_lock(source_lock, receipt, paste0("Shard checkpoint source lock (", checkpoint, ")"))
  }
  invisible(source_lock)
}

campaign_executor_lock_sha256 <- function(root = campaign_root()) {
  campaign_sha256(campaign_executor_lock_path(root))
}

campaign_parse_args <- function(args, required = character(), allowed = character()) {
  keys <- sub("=.*$", "", args[grepl("^--[^=]+=", args)])
  flags <- args[grepl("^--[^=]+$", args)]
  values <- stats::setNames(sub("^[^=]+=", "", args[grepl("^--[^=]+=", args)]), keys)
  unknown <- setdiff(c(keys, flags), c(required, allowed))
  if (length(unknown)) stop("Unknown argument(s): ", paste(unknown, collapse = ", "), call. = FALSE)
  missing <- setdiff(required, c(keys, flags))
  if (length(missing)) stop("Missing required argument(s): ", paste(missing, collapse = ", "), call. = FALSE)
  list(flags = flags, values = values)
}

campaign_seed_state <- function(seeds, dataset, replicate) {
  text <- seeds$seed[seeds$dataset == dataset & seeds$replicate == replicate]
  if (length(text) != 1L) stop("No unique frozen seed for ", dataset, "/", replicate, call. = FALSE)
  state <- suppressWarnings(as.integer(strsplit(text, ";", fixed = TRUE)[[1L]]))
  if (length(state) != 7L || anyNA(state) || state[[1L]] != 10407L) {
    stop("Frozen seed is not a valid L'Ecuyer-CMRG state for ", dataset, "/", replicate, call. = FALSE)
  }
  state
}

# Code that constructs frozen seed tables changes the process RNG.  The
# integrity check must leave callers' generators untouched, particularly when
# it is run immediately before a simulated data set is generated.
campaign_with_preserved_rng <- function(expr) {
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  force(expr)
}

# Assigning `.Random.seed` inside a function creates a local variable.  This
# helper is the only campaign route that installs an L'Ecuyer state and writes
# it explicitly in .GlobalEnv, where R's generators consume it.
campaign_set_rng_state <- function(state) {
  state <- as.integer(state)
  if (length(state) != 7L || anyNA(state) || state[[1L]] != 10407L) {
    stop("Refuse to install an invalid L'Ecuyer-CMRG RNG state.", call. = FALSE)
  }
  RNGkind("L'Ecuyer-CMRG")
  assign(".Random.seed", state, envir = .GlobalEnv)
  invisible(state)
}

campaign_generate_from_frozen <- function(reference, frozen, dataset, replicate) {
  campaign_set_rng_state(campaign_seed_state(frozen$seeds, dataset, replicate))
  simulate_explicit_gaussian(reference$fit, reference$mats, reference$spec$traits)
}

campaign_response_sha256 <- function(data) {
  if (!is.data.frame(data) || !"value" %in% names(data) || any(!is.finite(data$value))) {
    stop("Cannot fingerprint a simulated response without finite `value` rows.", call. = FALSE)
  }
  raw <- serialize(as.numeric(data$value), connection = NULL, version = 2L)
  path <- tempfile("campaign-response-", fileext = ".bin")
  on.exit(unlink(path), add = TRUE)
  writeBin(raw, path)
  campaign_sha256(path)
}

campaign_simulator_receipt <- function(sim, dataset, replicate, seed) {
  data.frame(
    dataset = dataset, replicate = as.integer(replicate), seed = as.character(seed), generated = TRUE,
    n_rows = nrow(sim$data), response_sha256 = campaign_response_sha256(sim$data),
    b_signal = sim$b_signal, w_signal = sim$w_signal,
    b_covariance_match = sim$b_recovery$match, w_covariance_match = sim$w_recovery$match,
    b_covariance_max_standardized_error = sim$b_recovery$max_standardized_error,
    w_covariance_max_standardized_error = sim$w_recovery$max_standardized_error,
    generator = sim$generator, failure_reason = "", stringsAsFactors = FALSE
  )
}

campaign_failed_simulator_receipt <- function(dataset, replicate, seed, reason) {
  data.frame(
    dataset = dataset, replicate = as.integer(replicate), seed = as.character(seed), generated = FALSE,
    n_rows = NA_integer_, response_sha256 = "", b_signal = NA_real_, w_signal = NA_real_,
    b_covariance_match = FALSE, w_covariance_match = FALSE,
    b_covariance_max_standardized_error = NA_real_, w_covariance_max_standardized_error = NA_real_,
    generator = "explicit_gaussian_B_plus_W", failure_reason = as.character(reason), stringsAsFactors = FALSE
  )
}

campaign_empty_simulator_receipts <- function() campaign_failed_simulator_receipt("", NA_integer_, "", "")[FALSE, , drop = FALSE]

campaign_atomic_rds <- function(x, path) {
  tmp <- paste0(path, ".tmp-", Sys.getpid(), "-", as.integer(runif(1L, 1, .Machine$integer.max)))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(x, tmp, version = 3L)
  if (!file.rename(tmp, path)) stop("Could not atomically replace checkpoint ", path, call. = FALSE)
  invisible(path)
}

campaign_require_fresh_output_dir <- function(path, label = "aggregation") {
  if (dir.exists(path) && length(list.files(path, all.files = TRUE, no.. = TRUE))) {
    stop("Refuse to reuse a ", label, " output directory; choose a fresh immutable outcome directory.", call. = FALSE)
  }
  invisible(TRUE)
}

campaign_stability_checkpoint <- function() {
  # The approved comparison is the first 1,500 accepted refits against all
  # accepted refits generated from the fixed 2,000 nominal data sets.
  1500L
}

campaign_stability_is_evaluable <- function(accepted_draws, checkpoint = campaign_stability_checkpoint()) {
  is.finite(accepted_draws) && as.integer(accepted_draws) > as.integer(checkpoint)
}

campaign_endpoint_tolerance <- function(metric, all_draws) {
  if (!is.character(metric) || length(metric) != 1L || is.na(metric) || !is.numeric(all_draws) || !length(all_draws) || any(!is.finite(all_draws))) {
    stop("Endpoint-stability inputs are malformed.", call. = FALSE)
  }
  if (identical(metric, "covariance")) max(0.05 * stats::IQR(all_draws), 1e-8) else 0.025
}

campaign_endpoint_stability <- function(estimates, metric, checkpoint = campaign_stability_checkpoint()) {
  estimates <- as.numeric(estimates)
  if (!length(estimates) || any(!is.finite(estimates))) stop("Endpoint-stability estimates must be finite.", call. = FALSE)
  n_final <- length(estimates)
  if (n_final < checkpoint) {
    return(list(evaluable = FALSE, stable = FALSE, withholding_reason = "fewer_than_1500_accepted",
      checkpoint_accepted_draws = checkpoint, final_accepted_draws = n_final,
      lower_first1500 = NA_real_, upper_first1500 = NA_real_, lower_all = NA_real_, upper_all = NA_real_,
      tolerance = NA_real_, lower_abs_change = NA_real_, upper_abs_change = NA_real_))
  }
  if (!campaign_stability_is_evaluable(n_final, checkpoint)) {
    return(list(evaluable = FALSE, stable = FALSE, withholding_reason = "no_post_checkpoint_accepted_draws",
      checkpoint_accepted_draws = checkpoint, final_accepted_draws = n_final,
      lower_first1500 = NA_real_, upper_first1500 = NA_real_, lower_all = NA_real_, upper_all = NA_real_,
      tolerance = NA_real_, lower_abs_change = NA_real_, upper_abs_change = NA_real_))
  }
  first <- estimates[seq_len(checkpoint)]
  firstq <- stats::quantile(first, probs = c(0.025, 0.975), names = FALSE, type = 7)
  allq <- stats::quantile(estimates, probs = c(0.025, 0.975), names = FALSE, type = 7)
  tolerance <- campaign_endpoint_tolerance(metric, estimates)
  lower_change <- abs(firstq[[1L]] - allq[[1L]])
  upper_change <- abs(firstq[[2L]] - allq[[2L]])
  list(evaluable = TRUE, stable = lower_change <= tolerance && upper_change <= tolerance, withholding_reason = "",
    checkpoint_accepted_draws = checkpoint, final_accepted_draws = n_final,
    lower_first1500 = firstq[[1L]], upper_first1500 = firstq[[2L]], lower_all = allq[[1L]], upper_all = allq[[2L]],
    tolerance = tolerance, lower_abs_change = lower_change, upper_abs_change = upper_change)
}

campaign_reconstruct_selected <- function(nominal, attempts, eligible_raw) {
  if (length(eligible_raw) != nrow(attempts)) stop("Eligibility vector does not align with attempts.", call. = FALSE)
  required <- c("dataset", "replicate", "accepted", "selected_attempt_id")
  if (!all(required %in% names(nominal))) stop("Nominal ledger lacks selected-attempt fields.", call. = FALSE)
  selected_id <- as.character(nominal$selected_attempt_id)
  selected_id[is.na(selected_id)] <- ""
  present <- nzchar(selected_id)
  attempt_index <- match(selected_id, attempts$attempt_id)
  selected_valid <- rep(FALSE, nrow(nominal))
  selected_valid[present] <- !is.na(attempt_index[present]) & eligible_raw[attempt_index[present]]
  out <- data.frame(
    nominal_index = seq_len(nrow(nominal)), selected_attempt_index = attempt_index,
    selected_valid = selected_valid, stringsAsFactors = FALSE
  )
  if (any(present & is.na(attempt_index))) stop("Selected attempt identifier is absent from the attempt ledger.", call. = FALSE)
  if (any(selected_valid)) {
    ix <- attempt_index[selected_valid]
    if (any(nominal$dataset[selected_valid] != attempts$dataset[ix]) || any(nominal$replicate[selected_valid] != attempts$replicate[ix])) {
      stop("Selected attempt has the wrong dataset or replicate.", call. = FALSE)
    }
  }
  if (any(as.logical(nominal$accepted) != selected_valid)) {
    stop("Stored accepted labels disagree with independently reconstructed eligibility.", call. = FALSE)
  }
  out
}

campaign_expand_concordance_summary <- function(differences) {
  if (!nrow(differences)) return(data.frame())
  summary <- stats::aggregate(abs(estimate_difference_gllvm_minus_glmm) ~ dataset + metric + tier, data = differences,
    FUN = function(x) c(n = length(x), median_abs = stats::median(x), max_abs = max(x)))
  values <- summary[["abs(estimate_difference_gllvm_minus_glmm)"]]
  if (!is.matrix(values) || nrow(values) != nrow(summary) || !identical(colnames(values), c("n", "median_abs", "max_abs"))) {
    stop("Unexpected concordance aggregate shape.", call. = FALSE)
  }
  summary[["abs(estimate_difference_gllvm_minus_glmm)"]] <- NULL
  cbind(summary, as.data.frame(values, stringsAsFactors = FALSE))
}

campaign_target_grid_size <- function(n_traits) 5L * as.integer(n_traits)^2L + 3L * as.integer(n_traits)

# Target-level bootstrap quantities have a fixed, declared grid.  Counting rows
# alone is not enough: a malformed table can have 92 rows yet omit a trait or
# substitute one metric for another.  Both aggregators use this structural
# check before treating a refit as an accepted draw.
campaign_expected_target_grid <- function(traits) {
  traits <- as.character(traits)
  pair <- expand.grid(trait_row = traits, trait_col = traits, stringsAsFactors = FALSE)
  matrix_block <- function(metric, tier) transform(pair, metric = metric, tier = tier)[c("metric", "tier", "trait_row", "trait_col")]
  diagonal_block <- function(metric, tier) data.frame(
    metric = metric, tier = tier, trait_row = traits, trait_col = traits,
    stringsAsFactors = FALSE
  )
  out <- rbind(
    matrix_block("covariance", "B"), matrix_block("covariance", "W"),
    matrix_block("correlation", "B"), matrix_block("correlation", "W"),
    diagonal_block("c2B", "B"), diagonal_block("c2W", "W"),
    diagonal_block("repeatability", "B_over_B_plus_W"),
    matrix_block("correlation_contrast_B_minus_W", "B_minus_W")
  )
  out <- out[order(out$metric, out$tier, out$trait_row, out$trait_col), , drop = FALSE]
  rownames(out) <- NULL
  out
}

campaign_target_grid_complete <- function(targets, dataset, seed, traits, attempt_id = NULL) {
  required <- c("dataset", "replicate", "attempt_id", "seed", "metric", "tier", "trait_row", "trait_col", "estimate")
  if (!is.data.frame(targets) || !all(required %in% names(targets)) || !nrow(targets)) return(FALSE)
  if (any(as.character(targets$dataset) != as.character(dataset)) ||
      any(as.character(targets$seed) != as.character(seed)) ||
      (!is.null(attempt_id) && any(as.character(targets$attempt_id) != as.character(attempt_id)))) return(FALSE)
  expected <- campaign_expected_target_grid(traits)
  observed <- targets[c("metric", "tier", "trait_row", "trait_col")]
  observed[] <- lapply(observed, as.character)
  observed <- observed[order(observed$metric, observed$tier, observed$trait_row, observed$trait_col), , drop = FALSE]
  rownames(observed) <- NULL
  identical(observed, expected) && check_target_ranges(targets)
}

campaign_validate_nominal_coverage <- function(nominal, expected) {
  need <- c("dataset", "replicate", "seed", "completed")
  if (!all(need %in% names(nominal))) stop("Nominal ledger lacks required columns.", call. = FALSE)
  if (anyDuplicated(nominal[c("dataset", "replicate")])) stop("Overlapping nominal coverage.", call. = FALSE)
  observed <- nominal[c("dataset", "replicate", "seed")]
  observed <- observed[order(match(observed$dataset, c("red_knots", "dogs")), observed$replicate), , drop = FALSE]
  expected <- expected[order(match(expected$dataset, c("red_knots", "dogs")), expected$replicate), , drop = FALSE]
  rownames(observed) <- NULL; rownames(expected) <- NULL
  if (!identical(observed, expected) || !all(nominal$completed)) stop("Incomplete nominal coverage or frozen seed mismatch.", call. = FALSE)
  invisible(TRUE)
}

campaign_validate_unique_attempt_ids <- function(attempts) {
  if (!"attempt_id" %in% names(attempts) || anyNA(attempts$attempt_id) || any(!nzchar(attempts$attempt_id)) || anyDuplicated(attempts$attempt_id)) {
    stop("Attempt ledger has missing or duplicate attempt identifiers.", call. = FALSE)
  }
  invisible(TRUE)
}

campaign_reference <- function(dataset, root = campaign_root()) {
  spec <- campaign_spec(root)[[dataset]]
  if (is.null(spec) || !file.exists(spec$fit_path)) stop("Missing frozen point fit for ", dataset, call. = FALSE)
  fit <- unwrap_glmm_fit(readRDS(spec$fit_path))
  mats <- declared_glmm_matrices(fit, dataset, spec$traits)
  check <- matrix_validation(mats, declared_rank = 1L)
  if (!check$ok) stop("Frozen covariance matrices fail validation for ", dataset, call. = FALSE)
  list(fit = fit, mats = mats, spec = spec, check = check)
}

campaign_attempt_id <- function(dataset, replicate, route) sprintf("%s-%04d-%s", dataset, as.integer(replicate), route)

campaign_write_csv <- function(x, path) utils::write.csv(x, path, row.names = FALSE)

campaign_atomic_csv <- function(x, path) {
  tmp <- paste0(path, ".tmp-", Sys.getpid())
  campaign_write_csv(x, tmp)
  if (!file.rename(tmp, path)) stop("Could not atomically replace ", path, call. = FALSE)
}

# `all.equal()` treats small values as a relative comparison by default.  That
# is unsuitable when a derived difference is checked after a CSV round trip:
# values close to zero can differ by machine-scale serialisation noise while
# their underlying targets agree to the declared absolute tolerance.
campaign_equal_numeric_abs <- function(observed, expected, tolerance = 1e-12) {
  if (!is.numeric(observed) || !is.numeric(expected) || length(observed) != length(expected) ||
      length(tolerance) != 1L || !is.finite(tolerance) || tolerance < 0) return(FALSE)
  same_missing <- is.na(observed) & is.na(expected)
  comparable <- !is.na(observed) & !is.na(expected) & is.finite(observed) & is.finite(expected)
  all(same_missing | (comparable & abs(observed - expected) <= tolerance))
}

campaign_empty_targets <- function() data.frame(
  dataset = character(), replicate = integer(), attempt_id = character(), seed = character(), metric = character(), tier = character(),
  trait_row = character(), trait_col = character(), estimate = numeric(), stringsAsFactors = FALSE
)

campaign_empty_matrix_checks <- function() data.frame(
  matrix = character(), tier = character(), part = character(), finite = logical(), max_asymmetry = numeric(), min_eigenvalue = numeric(),
  declared_rank = integer(), shared_effective_rank = integer(), shared_loading_reconstruction_max_abs = numeric(), unique_min_diagonal = numeric(),
  near_zero_unique_component = logical(), reconstruction_max_abs = numeric(), ok = logical(), attempt_id = character(), dataset = character(), replicate = integer(), route = character(),
  stringsAsFactors = FALSE
)

campaign_empty_glmm_attempts <- function() data.frame(
  attempt_id = character(), dataset = character(), replicate = integer(), seed = character(), engine = character(), route = character(),
  elapsed_seconds = numeric(), warnings = character(), status = character(), optimizer_convergence = integer(),
  objective = numeric(), objective_finite = logical(), max_gradient = numeric(), gradient_finite = logical(),
  hessian_computed = logical(), pd_hessian = logical(), boundary_status = character(), matrix_checks_pass = logical(),
  accepted = logical(), failure_reason = character(), stringsAsFactors = FALSE
)

# Every nominal data set gets one or more raw-attempt rows.  Keep the health
# fields as explicit audit evidence rather than relying on a later aggregator
# to infer them from incomplete numerical output.
campaign_glmm_attempt_row <- function(
  attempt_id, dataset, replicate, route, elapsed_seconds = 0, warnings = "", status = "FAILED",
  optimizer_convergence = NA_integer_, objective = NA_real_, objective_finite = is.finite(objective),
  max_gradient = NA_real_, gradient_finite = is.finite(max_gradient), hessian_computed = FALSE,
  pd_hessian = FALSE, boundary_status = "not_evaluated", matrix_checks_pass = FALSE,
  accepted = FALSE, failure_reason = "", seed = NA_character_, engine = "glmmTMB"
) data.frame(
  attempt_id = attempt_id, dataset = dataset, replicate = as.integer(replicate), seed = as.character(seed), engine = engine, route = route,
  elapsed_seconds = elapsed_seconds, warnings = warnings, status = status, optimizer_convergence = as.integer(optimizer_convergence),
  objective = objective, objective_finite = objective_finite, max_gradient = max_gradient, gradient_finite = gradient_finite,
  hessian_computed = hessian_computed, pd_hessian = pd_hessian, boundary_status = boundary_status,
  matrix_checks_pass = matrix_checks_pass, accepted = accepted, failure_reason = failure_reason, stringsAsFactors = FALSE
)

campaign_validate_glmm_attempt_ledger <- function(attempts) {
  required <- names(campaign_empty_glmm_attempts())
  if (!identical(names(attempts), required)) stop("glmmTMB attempt ledger has an unexpected schema.", call. = FALSE)
  if (!nrow(attempts)) return(invisible(attempts))
  campaign_validate_unique_attempt_ids(attempts)
  if (any(!attempts$engine %in% "glmmTMB") || anyNA(attempts$objective_finite) || anyNA(attempts$gradient_finite) ||
      anyNA(attempts$boundary_status) || any(!nzchar(attempts$boundary_status))) {
    stop("glmmTMB attempt ledger lacks engine, finite-status, or boundary evidence.", call. = FALSE)
  }
  if (any(as.logical(attempts$objective_finite) != is.finite(attempts$objective)) ||
      any(as.logical(attempts$gradient_finite) != is.finite(attempts$max_gradient))) {
    stop("glmmTMB recorded finite-status fields disagree with retained numerical values.", call. = FALSE)
  }
  permitted_boundary <- c("none", "near_zero_total_variance", "not_evaluated")
  if (any(!attempts$boundary_status %in% permitted_boundary) ||
      any(attempts$status != "FITTED" & attempts$boundary_status != "not_evaluated")) {
    stop("glmmTMB attempt ledger has an invalid boundary status.", call. = FALSE)
  }
  invisible(attempts)
}

campaign_health_accepts <- function(health, checks, targets) {
  isTRUE(checks$ok) && identical(as.integer(health$convergence), 0L) && isTRUE(health$objective_finite) &&
    isTRUE(health$gradient_finite) && is.finite(health$max_gradient) && health$max_gradient <= 0.01 && check_target_ranges(targets)
}

campaign_glmm_fit <- function(dataset, replicate, route, sim, reference, control = reference$spec$control, start = NULL) {
  warnings <- character(); started <- Sys.time(); attempt_id <- campaign_attempt_id(dataset, replicate, route)
  call <- list(formula = stats::formula(reference$fit), data = sim$data, family = gaussian(),
    dispformula = stats::formula(reference$fit, component = "disp"), control = control)
  if (!is.null(start)) call$start <- start
  fit <- withCallingHandlers(tryCatch(do.call(glmmTMB::glmmTMB, call), error = function(e) e),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  common <- list(attempt_id = attempt_id, dataset = dataset, replicate = replicate, route = route,
    elapsed_seconds = elapsed, warnings = paste(unique(warnings), collapse = " | "))
  if (inherits(fit, "error")) {
    return(list(row = do.call(campaign_glmm_attempt_row, c(common, list(
      status = "FAILED", failure_reason = conditionMessage(fit)
    ))),
      targets = NULL, checks = NULL, fit = NULL))
  }
  mats <- tryCatch(declared_glmm_matrices(fit, dataset, reference$spec$traits), error = function(e) e)
  checks <- if (inherits(mats, "error")) NULL else matrix_validation(mats, declared_rank = 1L)
  health <- glmm_health(fit, if (is.null(checks)) NULL else mats)
  targets <- if (!is.null(checks) && checks$ok) target_rows(mats, dataset, replicate, attempt_id, NA_character_) else NULL
  accepted <- !is.null(checks) && campaign_health_accepts(health, checks, targets)
  reasons <- c(
    if (inherits(mats, "error")) conditionMessage(mats), if (!is.null(checks) && !checks$ok) "matrix_validation_failed",
    if (!identical(as.integer(health$convergence), 0L)) "optimizer_convergence_nonzero", if (!health$objective_finite) "nonfinite_objective",
    if (!health$gradient_finite) "nonfinite_gradient", if (is.finite(health$max_gradient) && health$max_gradient > 0.01) "gradient_gt_0.01",
    if (!is.null(targets) && !check_target_ranges(targets)) "target_range_failed"
  )
  if (!is.null(targets)) targets$seed <- NA_character_
  list(row = do.call(campaign_glmm_attempt_row, c(common, list(
    status = "FITTED", optimizer_convergence = health$convergence, objective = health$objective,
    objective_finite = health$objective_finite, max_gradient = health$max_gradient, gradient_finite = health$gradient_finite,
    hessian_computed = health$hessian_computed, pd_hessian = health$pd_hessian,
    boundary_status = if (is.null(checks)) "not_evaluated" else health$boundary_status,
    matrix_checks_pass = !is.null(checks) && checks$ok, accepted = accepted,
    failure_reason = paste(reasons[nzchar(reasons)], collapse = " | ")
  ))),
    targets = if (accepted) targets else NULL, checks = if (is.null(checks)) NULL else transform(checks$rows, attempt_id = attempt_id, dataset = dataset, replicate = replicate, route = route), fit = fit)
}
