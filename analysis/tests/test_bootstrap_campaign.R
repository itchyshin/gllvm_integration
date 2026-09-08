#!/usr/bin/env Rscript

# Focused framework checks. They do not fit either model or contact Totoro.
# They do generate a paired no-fit response twice, because exact regenerated
# data—not merely an identical seed label—is an essential concordance guard.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))

set.seed(41L)
seed_before_load <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
frozen <- campaign_load_frozen(root)
stopifnot(identical(get(".Random.seed", envir = .GlobalEnv, inherits = FALSE), seed_before_load))
stopifnot(nrow(frozen$seeds) == 4000L, !anyDuplicated(frozen$seeds[c("dataset", "replicate")]))
stopifnot(identical(basename(campaign_pilot_dir(root)), "pilot-20260908T075441.734589-3910176"))

# The empirical pilot lock and the separately reviewed campaign-executor lock
# are both required. A missing or altered executor receipt must fail before a
# shard can be resumed or aggregated.
source_lock <- campaign_source_lock(root, frozen)
executor_names <- names(campaign_executor_paths(root))
stopifnot("analysis/campaign_capacity_common.sh" %in% executor_names,
          all(executor_names %in% names(source_lock)), identical(campaign_check_executor_hashes(root), source_lock[executor_names]))
bad_source_lock <- source_lock; bad_source_lock[[executor_names[[1L]]]] <- strrep("0", 64L)
stopifnot(inherits(try(campaign_validate_source_lock(source_lock, bad_source_lock), silent = TRUE), "try-error"))
source_checkpoint_dir <- tempfile("campaign-source-checkpoints-"); dir.create(source_checkpoint_dir)
source_checkpoint <- file.path(source_checkpoint_dir, "checkpoint.rds")
campaign_atomic_rds(list(source_lock = source_lock), source_checkpoint)
stopifnot(identical(campaign_check_shard_source_locks(source_checkpoint_dir, source_lock), source_lock))
campaign_atomic_rds(list(source_lock = bad_source_lock), source_checkpoint)
stopifnot(inherits(try(campaign_check_shard_source_locks(source_checkpoint_dir, source_lock), silent = TRUE), "try-error"))
campaign_atomic_rds(list(runtime = runtime_contract <- campaign_runtime_contract(root, frozen)), source_checkpoint)
stopifnot(inherits(try(campaign_check_shard_source_locks(source_checkpoint_dir, source_lock), silent = TRUE), "try-error"))

# A remote campaign must use the frozen pilot's R/glmmTMB runtime and the
# separately recorded paired-engine version. These pure checks avoid a fit:
# a mismatch must fail before a shard can generate or refit data.
runtime_observed <- runtime_contract
stopifnot(identical(campaign_validate_runtime(runtime_contract, runtime_observed), runtime_observed))
for (component in names(runtime_contract)) {
  mismatch <- runtime_observed
  mismatch[[component]] <- paste0(mismatch[[component]], ".mismatch")
  stopifnot(inherits(try(campaign_validate_runtime(runtime_contract, mismatch), silent = TRUE), "try-error"))
}
duplicate_runtime <- c(R = runtime_contract[["R"]], R = runtime_contract[["R"]], glmmTMB = runtime_contract[["glmmTMB"]])
stopifnot(inherits(try(campaign_validate_runtime(runtime_contract[c("R", "glmmTMB")], duplicate_runtime), silent = TRUE), "try-error"))
# The separate paired-engine version record is bound by a retained campaign
# lock: changing it after the pilot must stop the campaign before a fit.
gllvm_version_fixture <- tempfile("gllvm-version-record-")
writeLines(c("R version 4.6.0 (2026-04-24)", "glmmTMB 1.1.14", paste("gllvmTMB", runtime_contract[["gllvmTMB"]])), gllvm_version_fixture)
gllvm_version_lock <- list(gllvmTMB = runtime_contract[["gllvmTMB"]], software_versions_sha256 = campaign_sha256(gllvm_version_fixture))
stopifnot(identical(campaign_validate_gllvm_runtime_record(gllvm_version_fixture, gllvm_version_lock), runtime_contract[["gllvmTMB"]]))
writeLines(c("R version 4.6.0 (2026-04-24)", "glmmTMB 1.1.14", "gllvmTMB incompatible"), gllvm_version_fixture)
stopifnot(inherits(try(campaign_validate_gllvm_runtime_record(gllvm_version_fixture, gllvm_version_lock), silent = TRUE), "try-error"))
# Aggregation must independently inspect the runtime receipt retained in each
# canonical shard checkpoint. Checking only the aggregator's own runtime would
# miss a shard generated under an incompatible package convention.
runtime_checkpoint_dir <- tempfile("campaign-runtime-checkpoints-"); dir.create(runtime_checkpoint_dir)
runtime_checkpoint <- file.path(runtime_checkpoint_dir, "checkpoint.rds")
campaign_atomic_rds(list(runtime = runtime_contract[c("R", "glmmTMB")]), runtime_checkpoint)
stopifnot(identical(
  campaign_check_shard_runtimes(runtime_checkpoint_dir, runtime_contract[c("R", "glmmTMB")]),
  runtime_contract[c("R", "glmmTMB")]
))
campaign_atomic_rds(list(runtime = c(R = runtime_contract[["R"]], glmmTMB = "incompatible")), runtime_checkpoint)
stopifnot(inherits(try(campaign_check_shard_runtimes(runtime_checkpoint_dir, runtime_contract[c("R", "glmmTMB")]), silent = TRUE), "try-error"))
unlink(runtime_checkpoint)
stopifnot(inherits(try(campaign_check_shard_runtimes(runtime_checkpoint_dir, runtime_contract[c("R", "glmmTMB")]), silent = TRUE), "try-error"))
reconstructed <- campaign_with_preserved_rng(frozen_dataset_seed_table(c("red_knots", "dogs"), 2000L))
stopifnot(identical(frozen$seeds, reconstructed))
stopifnot(inherits(try(campaign_set_rng_state(1:3), silent = TRUE), "try-error"))

# The two campaign routes both call campaign_generate_from_frozen(). Reinstall
# the exact state after unrelated RNG use and require byte-identical responses.
reference <- campaign_reference("dogs", root)
glmm_route_sim <- campaign_generate_from_frozen(reference, frozen, "dogs", 1L)
invisible(stats::runif(7L))
gllvm_route_sim <- campaign_generate_from_frozen(reference, frozen, "dogs", 1L)
stopifnot(
  identical(as.numeric(glmm_route_sim$data$value), as.numeric(gllvm_route_sim$data$value)),
  identical(campaign_response_sha256(glmm_route_sim$data), campaign_response_sha256(gllvm_route_sim$data))
)

# Check the gllvm route's input chain without fitting: selected glmm targets,
# simulator receipts and their provenance checksum must travel together.
fixture_dir <- tempfile("campaign-provenance-"); dir.create(fixture_dir)
target_path <- file.path(fixture_dir, "accepted_targets.csv")
receipt_path <- file.path(fixture_dir, "simulator_receipts.csv")
provenance_path <- file.path(fixture_dir, "glmm_provenance.csv")
empty_targets <- data.frame(dataset = character(), replicate = integer(), attempt_id = character(), seed = character(), metric = character(), tier = character(), trait_row = character(), trait_col = character(), estimate = numeric())
utils::write.csv(empty_targets, target_path, row.names = FALSE)
utils::write.csv(campaign_simulator_receipt(glmm_route_sim, "dogs", 1L, frozen$seeds$seed[frozen$seeds$dataset == "dogs" & frozen$seeds$replicate == 1L]), receipt_path, row.names = FALSE)
utils::write.csv(data.frame(
  frozen_seed_table_sha256 = campaign_sha256(file.path(campaign_pilot_dir(root), "frozen_dataset_replicate_seeds.csv")),
  accepted_targets_sha256 = campaign_sha256(target_path), simulator_receipts_sha256 = campaign_sha256(receipt_path),
  executor_source_lock_sha256 = campaign_executor_lock_sha256(root),
  runtime_R = runtime_contract[["R"]], runtime_glmmTMB = runtime_contract[["glmmTMB"]]
), provenance_path, row.names = FALSE)
previous_library_flag <- Sys.getenv("GLLVM_CAMPAIGN_LIBRARY_ONLY", unset = NA_character_)
Sys.setenv(GLLVM_CAMPAIGN_LIBRARY_ONLY = "1")
source(file.path(root, "analysis", "26_gllvm_paired_concordance.R"))
if (is.na(previous_library_flag)) Sys.unsetenv("GLLVM_CAMPAIGN_LIBRARY_ONLY") else Sys.setenv(GLLVM_CAMPAIGN_LIBRARY_ONLY = previous_library_flag)
paired_sources <- read_paired_glmm_sources(target_path, receipt_path, provenance_path, frozen, "dogs", 1L, 1L)
stopifnot(nrow(paired_sources$simulator_receipts) == 1L, identical(as.character(paired_sources$simulator_receipts$response_sha256[[1L]]), campaign_response_sha256(glmm_route_sim$data)))
bad_runtime_provenance <- utils::read.csv(provenance_path, stringsAsFactors = FALSE, check.names = FALSE)
bad_runtime_provenance$runtime_glmmTMB <- "incompatible"
bad_runtime_provenance_path <- file.path(fixture_dir, "glmm_provenance_bad_runtime.csv")
utils::write.csv(bad_runtime_provenance, bad_runtime_provenance_path, row.names = FALSE)
stopifnot(inherits(try(read_paired_glmm_sources(target_path, receipt_path, bad_runtime_provenance_path, frozen, "dogs", 1L, 1L), silent = TRUE), "try-error"))
writeLines("tampered", target_path)
stopifnot(inherits(try(read_paired_glmm_sources(target_path, receipt_path, provenance_path, frozen, "dogs", 1L, 1L), silent = TRUE), "try-error"))

# A missing sdreport result must remain unknown in the retained ledger; it may
# not be quietly converted to a passed or failed Hessian result.
unknown_hessian <- campaign_gllvm_health_receipt(list(
  convergence = 0L, optimizer_converged = TRUE, converged = TRUE,
  objective = 1, max_gradient = 0.001, sdreport_ok = NA, pd_hessian = NA
))
stopifnot(!unknown_hessian$hessian_computed, is.na(unknown_hessian$pd_hessian),
          identical(unknown_hessian$hessian_status, "not_reported"), unknown_hessian$objective_finite)

# The exact target grid guards against a same-size but malformed target table.
target_grid <- target_rows(reference$mats, "dogs", 1L, "dogs-0001-test", "seed-test")
stopifnot(campaign_target_grid_complete(target_grid, "dogs", "seed-test", reference$spec$traits, "dogs-0001-test"))
stopifnot(!campaign_target_grid_complete(target_grid[-1L, ], "dogs", "seed-test", reference$spec$traits, "dogs-0001-test"))

nominal <- transform(frozen$seeds, completed = TRUE)
campaign_validate_nominal_coverage(nominal, frozen$seeds[c("dataset", "replicate", "seed")])
duplicated_nominal <- rbind(nominal, nominal[1L, ])
stopifnot(inherits(try(campaign_validate_nominal_coverage(duplicated_nominal, frozen$seeds[c("dataset", "replicate", "seed")]), silent = TRUE), "try-error"))
attempts <- data.frame(attempt_id = c("a", "b"), stringsAsFactors = FALSE)
campaign_validate_unique_attempt_ids(attempts)
stopifnot(inherits(try(campaign_validate_unique_attempt_ids(rbind(attempts, attempts[1L, ])), silent = TRUE), "try-error"))

# An interspersed rejected nominal draw must remain aligned with its original
# row: merge() would move the blank selected IDs and corrupt these denominators.
small_nominal <- data.frame(
  dataset = rep("dogs", 4L), replicate = 1:4, accepted = c(TRUE, FALSE, TRUE, FALSE),
  selected_attempt_id = c("a", "", "c", ""), stringsAsFactors = FALSE
)
small_attempts <- data.frame(attempt_id = c("a", "c"), dataset = c("dogs", "dogs"), replicate = c(1L, 3L), stringsAsFactors = FALSE)
selection <- campaign_reconstruct_selected(small_nominal, small_attempts, c(TRUE, TRUE))
stopifnot(identical(selection$selected_valid, c(TRUE, FALSE, TRUE, FALSE)))
small_nominal$accepted[[2L]] <- TRUE
stopifnot(inherits(try(campaign_reconstruct_selected(small_nominal, small_attempts, c(TRUE, TRUE)), silent = TRUE), "try-error"))

stopifnot(campaign_target_grid_size(4L) == 92L, campaign_stability_checkpoint() == 1500L,
          !campaign_stability_is_evaluable(1500L), campaign_stability_is_evaluable(1501L))
endpoint_1500 <- campaign_endpoint_stability(rep(0, 1500L), "correlation")
endpoint_1501 <- campaign_endpoint_stability(rep(0, 1501L), "correlation")
endpoint_shifted <- campaign_endpoint_stability(c(rep(0, 1500L), rep(1, 500L)), "correlation")
stopifnot(!endpoint_1500$evaluable, !endpoint_1500$stable,
          identical(endpoint_1500$withholding_reason, "no_post_checkpoint_accepted_draws"),
          endpoint_1501$evaluable, endpoint_1501$stable, endpoint_1501$final_accepted_draws == 1501L,
          endpoint_shifted$evaluable, !endpoint_shifted$stable)
differences <- data.frame(
  dataset = c("dogs", "dogs", "red_knots"), metric = c("correlation", "correlation", "covariance"), tier = c("B", "B", "W"),
  estimate_difference_gllvm_minus_glmm = c(-0.1, 0.3, 0.4), stringsAsFactors = FALSE
)
expanded <- campaign_expand_concordance_summary(differences)
stopifnot(identical(sort(names(expanded)), sort(c("dataset", "metric", "tier", "n", "median_abs", "max_abs"))), sum(expanded$n) == nrow(differences))
stopifnot(
  campaign_equal_numeric_abs(c(0, 1), c(5e-16, 1 + 5e-13)),
  !campaign_equal_numeric_abs(c(0), c(2e-12)),
  !campaign_equal_numeric_abs(c(0), c(NA_real_))
)

# The atomically written RDS is canonical; stale CSVs without it are rejected
# by shard runners, while a complete checkpoint can be read exactly on resume.
checkpoint_dir <- tempfile("campaign-checkpoint-"); dir.create(checkpoint_dir)
checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")
campaign_atomic_rds(list(version = 1L, rows = 1:3), checkpoint_path)
stopifnot(identical(readRDS(checkpoint_path), list(version = 1L, rows = 1:3)))
campaign_atomic_rds(list(version = 2L, rows = 4:6), checkpoint_path)
stopifnot(identical(readRDS(checkpoint_path), list(version = 2L, rows = 4:6)))
stale_dir <- tempfile("campaign-stale-"); dir.create(stale_dir); invisible(file.create(file.path(stale_dir, "interval_summary.csv")))
stopifnot(inherits(try(campaign_require_fresh_output_dir(stale_dir), silent = TRUE), "try-error"))

# A completed canonical checkpoint must rebuild stale or missing CSV cache
# receipts on --resume without entering any fitting loop.  This reproduces the
# interruption window after the RDS rename and before CSV materialisation.
dog_seed <- frozen$seeds$seed[frozen$seeds$dataset == "dogs" & frozen$seeds$replicate == 1L]
dog_seed_slice <- frozen$seeds[frozen$seeds$dataset == "dogs" & frozen$seeds$replicate == 1L, ]
resume_glmm_dir <- tempfile("glmm-resume-"); dir.create(resume_glmm_dir)
resume_glmm_state <- list(
  attempts = campaign_glmm_attempt_row(
    attempt_id = "dogs-0001-simulation", dataset = "dogs", replicate = 1L, route = "simulation",
    failure_reason = "fixture", seed = dog_seed
  ),
  targets = campaign_empty_targets(), checks = campaign_empty_matrix_checks(),
  status = data.frame(dataset = "dogs", replicate = 1L, seed = dog_seed, completed = TRUE, accepted = FALSE, selected_attempt_id = "", stringsAsFactors = FALSE),
  simulator_receipts = campaign_simulator_receipt(glmm_route_sim, "dogs", 1L, dog_seed), seed_slice = dog_seed_slice,
  runtime = campaign_check_runtime(root, frozen, c("R", "glmmTMB")), source_lock = source_lock
)
campaign_atomic_rds(resume_glmm_state, file.path(resume_glmm_dir, "checkpoint.rds"))
utils::write.csv(data.frame(stale = "yes"), file.path(resume_glmm_dir, "attempts.csv"), row.names = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
resume_glmm <- system2(rscript, c(shQuote(file.path(root, "analysis", "24_glmm_campaign_shard.R")), "--dataset=dogs", "--start=1", "--end=1",
  paste0("--output-dir=", shQuote(resume_glmm_dir)), "--execute", "--resume"), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLMM_SHARD_PASS", resume_glmm, fixed = TRUE)), all(file.exists(file.path(resume_glmm_dir,
  c("attempts.csv", "targets.csv", "matrix_checks.csv", "nominal_status.csv", "simulator_receipts.csv", "frozen_seed_slice.csv")))))
resume_glmm_attempts <- utils::read.csv(file.path(resume_glmm_dir, "attempts.csv"), stringsAsFactors = FALSE)
stopifnot(
  identical(names(resume_glmm_attempts), names(campaign_empty_glmm_attempts())),
  identical(as.character(resume_glmm_attempts$engine), "glmmTMB"),
  identical(as.logical(resume_glmm_attempts$objective_finite), FALSE),
  identical(as.logical(resume_glmm_attempts$gradient_finite), FALSE),
  identical(as.character(resume_glmm_attempts$boundary_status), "not_evaluated")
)
campaign_validate_glmm_attempt_ledger(resume_glmm_attempts)
bad_glmm_attempts <- resume_glmm_attempts
bad_glmm_attempts$boundary_status <- "none"
stopifnot(inherits(try(campaign_validate_glmm_attempt_ledger(bad_glmm_attempts), silent = TRUE), "try-error"))

# A historical checkpoint without the runtime receipt must be rejected before
# the shard can resume or refit. The fixture is already complete, so passing
# this test cannot be explained by a model-fitting failure.
missing_runtime_glmm_dir <- tempfile("glmm-runtime-missing-"); dir.create(missing_runtime_glmm_dir)
missing_runtime_glmm_state <- resume_glmm_state; missing_runtime_glmm_state$runtime <- NULL
campaign_atomic_rds(missing_runtime_glmm_state, file.path(missing_runtime_glmm_dir, "checkpoint.rds"))
missing_runtime_glmm <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "24_glmm_campaign_shard.R")), "--dataset=dogs", "--start=1", "--end=1",
  paste0("--output-dir=", shQuote(missing_runtime_glmm_dir)), "--execute", "--resume"), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(missing_runtime_glmm, "status")), any(grepl("runtime", missing_runtime_glmm, ignore.case = TRUE)))
missing_source_glmm_dir <- tempfile("glmm-source-lock-missing-"); dir.create(missing_source_glmm_dir)
missing_source_glmm_state <- resume_glmm_state; missing_source_glmm_state$source_lock <- NULL
campaign_atomic_rds(missing_source_glmm_state, file.path(missing_source_glmm_dir, "checkpoint.rds"))
missing_source_glmm <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "24_glmm_campaign_shard.R")), "--dataset=dogs", "--start=1", "--end=1",
  paste0("--output-dir=", shQuote(missing_source_glmm_dir)), "--execute", "--resume"), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(missing_source_glmm, "status")), any(grepl("source.lock", missing_source_glmm, ignore.case = TRUE)))

resume_source_dir <- tempfile("gllvm-resume-source-"); dir.create(resume_source_dir)
resume_target_path <- file.path(resume_source_dir, "accepted_targets.csv")
resume_receipt_path <- file.path(resume_source_dir, "simulator_receipts.csv")
resume_provenance_path <- file.path(resume_source_dir, "glmm_provenance.csv")
utils::write.csv(campaign_empty_targets(), resume_target_path, row.names = FALSE)
utils::write.csv(campaign_simulator_receipt(glmm_route_sim, "dogs", 1L, dog_seed), resume_receipt_path, row.names = FALSE)
utils::write.csv(data.frame(
  frozen_seed_table_sha256 = campaign_sha256(file.path(campaign_pilot_dir(root), "frozen_dataset_replicate_seeds.csv")),
  accepted_targets_sha256 = campaign_sha256(resume_target_path), simulator_receipts_sha256 = campaign_sha256(resume_receipt_path),
  executor_source_lock_sha256 = campaign_executor_lock_sha256(root),
  runtime_R = runtime_contract[["R"]], runtime_glmmTMB = runtime_contract[["glmmTMB"]]
), resume_provenance_path, row.names = FALSE)
resume_gllvm_dir <- tempfile("gllvm-resume-"); dir.create(resume_gllvm_dir)
receipt_hash <- campaign_response_sha256(glmm_route_sim$data)
resume_gllvm_state <- list(
  attempts = campaign_gllvm_attempt_row(
    attempt_id = "dogs-0001-gllvm-simulation", dataset = "dogs", replicate = 1L, seed = dog_seed,
    route = "gllvm_simulation", failure_reason = "fixture"
  ),
  targets = campaign_empty_targets(), checks = campaign_empty_matrix_checks(), differences = empty_pair_differences(),
  pair_status = data.frame(dataset = "dogs", replicate = 1L, seed = dog_seed, gllvm_accepted = FALSE, glmm_target_available = FALSE,
    paired_target_grid_complete = FALSE, glmm_response_sha256 = receipt_hash, gllvm_response_sha256 = receipt_hash,
    response_digest_matches_glmm = TRUE, paired_status = "GLLVM_UNACCEPTED", stringsAsFactors = FALSE),
  status = data.frame(dataset = "dogs", replicate = 1L, seed = dog_seed, completed = TRUE, accepted = FALSE, selected_attempt_id = "", stringsAsFactors = FALSE),
  simulator_receipts = campaign_simulator_receipt(glmm_route_sim, "dogs", 1L, dog_seed), seed_slice = dog_seed_slice,
  runtime = campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB")), source_lock = source_lock
)
campaign_atomic_rds(resume_gllvm_state, file.path(resume_gllvm_dir, "checkpoint.rds"))
utils::write.csv(data.frame(stale = "yes"), file.path(resume_gllvm_dir, "paired_status.csv"), row.names = FALSE)
resume_gllvm <- system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=shard", "--dataset=dogs", "--start=1", "--end=1",
  paste0("--output-dir=", shQuote(resume_gllvm_dir)), paste0("--glmm-targets=", shQuote(resume_target_path)),
  paste0("--glmm-simulator-receipts=", shQuote(resume_receipt_path)), paste0("--glmm-provenance=", shQuote(resume_provenance_path)), "--execute", "--resume"), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLLVM_SHARD_PASS", resume_gllvm, fixed = TRUE)), all(file.exists(file.path(resume_gllvm_dir,
  c("attempts.csv", "targets.csv", "matrix_checks.csv", "paired_target_differences.csv", "paired_status.csv", "nominal_status.csv",
    "simulator_receipts.csv", "glmm_targets.csv", "glmm_simulator_receipts.csv", "glmm_provenance.csv", "frozen_seed_slice.csv")))))
stopifnot(identical(names(utils::read.csv(file.path(resume_gllvm_dir, "paired_status.csv"), stringsAsFactors = FALSE)), names(resume_gllvm_state$pair_status)))
campaign_validate_gllvm_attempt_ledger(utils::read.csv(file.path(resume_gllvm_dir, "attempts.csv"), stringsAsFactors = FALSE))

# The paired engine receives the same fail-closed checkpoint guard. This
# completed fixture has no remaining nominal draw, so a rejection is solely
# attributable to the missing runtime receipt.
missing_runtime_gllvm_dir <- tempfile("gllvm-runtime-missing-"); dir.create(missing_runtime_gllvm_dir)
missing_runtime_gllvm_state <- resume_gllvm_state; missing_runtime_gllvm_state$runtime <- NULL
campaign_atomic_rds(missing_runtime_gllvm_state, file.path(missing_runtime_gllvm_dir, "checkpoint.rds"))
missing_runtime_gllvm <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=shard", "--dataset=dogs", "--start=1", "--end=1",
  paste0("--output-dir=", shQuote(missing_runtime_gllvm_dir)), paste0("--glmm-targets=", shQuote(resume_target_path)),
  paste0("--glmm-simulator-receipts=", shQuote(resume_receipt_path)), paste0("--glmm-provenance=", shQuote(resume_provenance_path)), "--execute", "--resume"), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(missing_runtime_gllvm, "status")), any(grepl("runtime", missing_runtime_gllvm, ignore.case = TRUE)))

# Concordance aggregation must reject a truncated paired-status ledger before
# it can emit a misleading PASS token.  This fixture contains no model fits.
incomplete_input <- tempfile("incomplete-concordance-"); dir.create(incomplete_input); incomplete_shard <- file.path(incomplete_input, "shard"); dir.create(incomplete_shard)
full_status <- transform(frozen$seeds[frozen$seeds$replicate <= 100L, ], completed = TRUE, accepted = FALSE, selected_attempt_id = "")
paired_runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB"))
write_paired_runtime_checkpoint <- function(shard, runtime = paired_runtime, checkpoint_source_lock = source_lock) {
  campaign_atomic_rds(list(runtime = runtime, source_lock = checkpoint_source_lock), file.path(shard, "checkpoint.rds"))
}
minimal_simulator <- transform(full_status[c("dataset", "replicate", "seed")], generated = FALSE, response_sha256 = "")
minimal_pairs <- transform(full_status[-1L, c("dataset", "replicate", "seed")], gllvm_accepted = FALSE, glmm_target_available = FALSE,
  paired_target_grid_complete = FALSE, glmm_response_sha256 = "", gllvm_response_sha256 = "", response_digest_matches_glmm = FALSE, paired_status = "GLLVM_UNACCEPTED")
minimal_attempts <- data.frame(
  attempt_id = vapply(seq_len(nrow(full_status)), function(i) campaign_attempt_id(full_status$dataset[[i]], full_status$replicate[[i]], "gllvm_simulation"), character(1)),
  dataset = full_status$dataset, replicate = full_status$replicate, seed = full_status$seed, engine = "gllvmTMB", route = "gllvm_simulation", elapsed_seconds = 0,
  warnings = "fixture", status = "FAILED", optimizer_convergence = NA_integer_, optimizer_converged = FALSE, converged = FALSE,
  objective = NA_real_, objective_finite = FALSE, max_gradient = NA_real_, gradient_finite = FALSE, sdreport_ok = NA,
  hessian_computed = FALSE, pd_hessian = NA, hessian_status = "not_reported", boundary_status = "not_evaluated", matrix_checks_pass = FALSE, accepted = FALSE,
  failure_reason = "fixture", stringsAsFactors = FALSE
)
minimal_targets <- campaign_empty_targets(); minimal_checks <- campaign_empty_matrix_checks()
incomplete_ledgers <- list(
  `attempts.csv` = minimal_attempts, `targets.csv` = minimal_targets, `matrix_checks.csv` = minimal_checks,
  `paired_target_differences.csv` = empty_pair_differences(), `paired_status.csv` = minimal_pairs, `nominal_status.csv` = full_status,
  `simulator_receipts.csv` = minimal_simulator, `glmm_targets.csv` = minimal_targets, `glmm_simulator_receipts.csv` = minimal_simulator,
  `glmm_provenance.csv` = utils::read.csv(resume_provenance_path, stringsAsFactors = FALSE)
)
for (name in names(incomplete_ledgers)) utils::write.csv(incomplete_ledgers[[name]], file.path(incomplete_shard, name), row.names = FALSE)
write_paired_runtime_checkpoint(incomplete_shard)
incomplete_out <- file.path(incomplete_input, "out")
incomplete_aggregate <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate",
  paste0("--input-dir=", shQuote(incomplete_input)), paste0("--output-dir=", shQuote(incomplete_out))), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(incomplete_aggregate, "status")), any(grepl("paired status", incomplete_aggregate, fixed = TRUE)))

# The same complete, no-fit ledger is internally coherent and exercises the
# aggregate path without claiming paired concordance.  It proves that the
# preceding rejection is due to missing pair coverage rather than a brittle
# fixture or a hidden fit dependency.
complete_input <- tempfile("complete-concordance-"); dir.create(complete_input); complete_shard <- file.path(complete_input, "shard"); dir.create(complete_shard)
complete_pairs <- transform(full_status[c("dataset", "replicate", "seed")], gllvm_accepted = FALSE, glmm_target_available = FALSE,
  paired_target_grid_complete = FALSE, glmm_response_sha256 = "", gllvm_response_sha256 = "", response_digest_matches_glmm = FALSE, paired_status = "GLLVM_UNACCEPTED")
complete_ledgers <- incomplete_ledgers; complete_ledgers[["paired_status.csv"]] <- complete_pairs

# The aggregation path itself must reject an otherwise complete ledger when a
# canonical shard omitted its runtime receipt.
missing_checkpoint_input <- tempfile("missing-runtime-checkpoint-"); dir.create(missing_checkpoint_input)
missing_checkpoint_shard <- file.path(missing_checkpoint_input, "shard"); dir.create(missing_checkpoint_shard)
for (name in names(complete_ledgers)) utils::write.csv(complete_ledgers[[name]], file.path(missing_checkpoint_shard, name), row.names = FALSE)
missing_checkpoint_aggregate <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate",
  paste0("--input-dir=", shQuote(missing_checkpoint_input)), paste0("--output-dir=", shQuote(file.path(missing_checkpoint_input, "out")))), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(missing_checkpoint_aggregate, "status")), any(grepl("checkpoint runtime", missing_checkpoint_aggregate, fixed = TRUE)))

for (name in names(complete_ledgers)) utils::write.csv(complete_ledgers[[name]], file.path(complete_shard, name), row.names = FALSE)
write_paired_runtime_checkpoint(complete_shard)
complete_aggregate <- system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate",
  paste0("--input-dir=", shQuote(complete_input)), paste0("--output-dir=", shQuote(file.path(complete_input, "out")))), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLLVM_CONCORDANCE_WITHHELD", complete_aggregate, fixed = TRUE)),
          !any(grepl("GLLVM_CONCORDANCE_PASS", complete_aggregate, fixed = TRUE)))
complete_out <- file.path(complete_input, "out")
complete_receipt <- utils::read.csv(file.path(complete_out, "concordance_evidence_receipt.csv"), stringsAsFactors = FALSE)
stopifnot(
  all(file.exists(file.path(complete_out, c("all_attempts.csv", "all_matrix_checks.csv", "all_targets.csv", "all_nominal_status.csv",
    "simulator_receipts.csv", "glmm_simulator_receipts.csv", "glmm_targets.csv", "glmm_provenance.csv", "all_paired_status.csv",
    "paired_target_differences.csv", "concordance_summary.csv", "concordance_denominators.csv", "paired_status_denominators.csv",
    "concordance_evidence_receipt.csv")))),
  identical(sort(as.character(complete_receipt$dataset)), sort(as.character(unique(full_status$dataset)))),
  all(complete_receipt$paired_target_grids == 0L),
  all(complete_receipt$evidence_status == "WITHHELD"),
  all(complete_receipt$withholding_reason == "zero_paired_target_grids")
)

# A nominal status cannot stand in for an omitted raw-attempt record.
missing_attempt_input <- tempfile("missing-attempt-concordance-"); dir.create(missing_attempt_input); missing_attempt_shard <- file.path(missing_attempt_input, "shard"); dir.create(missing_attempt_shard)
missing_attempt_ledgers <- complete_ledgers; missing_attempt_ledgers[["attempts.csv"]] <- minimal_attempts[-1L, ]
for (name in names(missing_attempt_ledgers)) utils::write.csv(missing_attempt_ledgers[[name]], file.path(missing_attempt_shard, name), row.names = FALSE)
write_paired_runtime_checkpoint(missing_attempt_shard)
missing_attempt_aggregate <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate",
  paste0("--input-dir=", shQuote(missing_attempt_input)), paste0("--output-dir=", shQuote(file.path(missing_attempt_input, "out")))), stdout = TRUE, stderr = TRUE))
stopifnot(!is.null(attr(missing_attempt_aggregate, "status")), any(grepl("raw attempt ledger", missing_attempt_aggregate, fixed = TRUE)))

# A synthetic accepted pair for each example exercises the strict
# reconstruction branch.  Its target grids use the same declared matrices, so
# every retained difference is exactly zero; this is a ledger test, not an
# empirical result.
paired_input <- tempfile("paired-concordance-"); dir.create(paired_input); paired_shard <- file.path(paired_input, "shard"); dir.create(paired_shard)
paired_ledgers <- complete_ledgers
target_key <- c("dataset", "replicate", "metric", "tier", "trait_row", "trait_col")
paired_attempts <- minimal_attempts
paired_status <- full_status
paired_pair_status <- complete_pairs
paired_checks <- campaign_empty_matrix_checks(); paired_simulator <- minimal_simulator
paired_targets <- campaign_empty_targets(); paired_glmm_targets <- campaign_empty_targets(); paired_differences <- empty_pair_differences()
paired_grid_sizes <- integer()
for (dataset in names(campaign_spec(root))) {
  pair_index <- which(full_status$dataset == dataset & full_status$replicate == 1L)
  pair_seed <- full_status$seed[[pair_index]]
  pair_reference <- campaign_reference(dataset, root)
  gllvm_attempt_id <- campaign_attempt_id(dataset, 1L, "gllvm_primary")
  glmm_attempt_id <- campaign_attempt_id(dataset, 1L, "primary")
  gllvm_grid <- target_rows(pair_reference$mats, dataset, 1L, gllvm_attempt_id, pair_seed)
  glmm_grid <- target_rows(pair_reference$mats, dataset, 1L, glmm_attempt_id, pair_seed)
  pair_differences <- merge(gllvm_grid, glmm_grid, by = target_key, suffixes = c("_gllvm", "_glmm"), all = TRUE)
  pair_differences$estimate_difference_gllvm_minus_glmm <- pair_differences$estimate_gllvm - pair_differences$estimate_glmm
  pair_simulator <- campaign_generate_from_frozen(pair_reference, frozen, dataset, 1L)
  pair_receipt <- campaign_simulator_receipt(pair_simulator, dataset, 1L, pair_seed)
  paired_attempts[pair_index, c("attempt_id", "route", "status", "optimizer_convergence", "optimizer_converged", "converged", "objective", "objective_finite", "max_gradient", "gradient_finite", "sdreport_ok", "hessian_computed", "pd_hessian", "hessian_status", "boundary_status", "matrix_checks_pass", "accepted", "failure_reason")] <- list(
    gllvm_attempt_id, "gllvm_primary", "FITTED", 0L, TRUE, TRUE, 1, TRUE, 0, TRUE, TRUE, TRUE, TRUE, "computed", "none", TRUE, TRUE, ""
  )
  paired_status$accepted[[pair_index]] <- TRUE; paired_status$selected_attempt_id[[pair_index]] <- gllvm_attempt_id
  paired_checks <- rbind(paired_checks, transform(matrix_validation(pair_reference$mats)$rows, attempt_id = gllvm_attempt_id, dataset = dataset, replicate = 1L, route = "gllvm_primary"))
  paired_simulator[pair_index, names(pair_receipt)] <- pair_receipt
  paired_pair_status[pair_index, c("gllvm_accepted", "glmm_target_available", "paired_target_grid_complete", "glmm_response_sha256", "gllvm_response_sha256", "response_digest_matches_glmm", "paired_status")] <- list(
    TRUE, TRUE, TRUE, pair_receipt$response_sha256[[1L]], pair_receipt$response_sha256[[1L]], TRUE, "PAIRED"
  )
  paired_targets <- rbind(paired_targets, gllvm_grid); paired_glmm_targets <- rbind(paired_glmm_targets, glmm_grid); paired_differences <- rbind(paired_differences, pair_differences)
  paired_grid_sizes[[dataset]] <- campaign_target_grid_size(length(pair_reference$spec$traits))
}
paired_ledgers[["attempts.csv"]] <- paired_attempts; paired_ledgers[["targets.csv"]] <- paired_targets; paired_ledgers[["matrix_checks.csv"]] <- paired_checks
paired_ledgers[["paired_target_differences.csv"]] <- paired_differences; paired_ledgers[["paired_status.csv"]] <- paired_pair_status
paired_ledgers[["nominal_status.csv"]] <- paired_status; paired_ledgers[["simulator_receipts.csv"]] <- paired_simulator
paired_ledgers[["glmm_targets.csv"]] <- paired_glmm_targets; paired_ledgers[["glmm_simulator_receipts.csv"]] <- paired_simulator
for (name in names(paired_ledgers)) utils::write.csv(paired_ledgers[[name]], file.path(paired_shard, name), row.names = FALSE)
write_paired_runtime_checkpoint(paired_shard)
paired_out <- file.path(paired_input, "out")
paired_aggregate <- system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate",
  paste0("--input-dir=", shQuote(paired_input)), paste0("--output-dir=", shQuote(paired_out))), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLLVM_CONCORDANCE_PASS", paired_aggregate, fixed = TRUE)))
paired_summary <- utils::read.csv(file.path(paired_out, "concordance_summary.csv"), stringsAsFactors = FALSE)
paired_receipt <- utils::read.csv(file.path(paired_out, "concordance_evidence_receipt.csv"), stringsAsFactors = FALSE)
stopifnot(sum(paired_summary$n) == sum(paired_grid_sizes), all(paired_summary$max_abs == 0),
          all(paired_receipt$paired_target_grids == 1L), all(paired_receipt$evidence_status == "PASS"))

script <- file.path(root, "analysis", "27_totoro_campaign.sh")
mock_ssh_dir <- tempfile("campaign-mock-ssh-"); dir.create(mock_ssh_dir)
mock_ssh <- file.path(mock_ssh_dir, "ssh"); writeLines(c("#!/usr/bin/env bash", "echo SSH_CALLED >&2", "exit 99"), mock_ssh); Sys.chmod(mock_ssh, mode = "0755")
dry <- system2("/bin/bash", c(shQuote(script), "--dry-run"), stdout = TRUE, stderr = TRUE,
  env = paste0("PATH=", mock_ssh_dir, ":", Sys.getenv("PATH")))
stopifnot(any(grepl("CAMPAIGN_PARTITION_PASS", dry, fixed = TRUE)), any(grepl("NO_REMOTE_CALL", dry, fixed = TRUE)))
capacity_self_test <- system2("/bin/bash", c(shQuote(script), "--self-test-capacity"), stdout = TRUE, stderr = TRUE,
  env = paste0("PATH=", mock_ssh_dir, ":", Sys.getenv("PATH")))
stopifnot(any(grepl("CAPACITY_GATE_SELF_TEST_PASS", capacity_self_test, fixed = TRUE)),
          !any(grepl("SSH_CALLED", capacity_self_test, fixed = TRUE)))
# Exercise the real Linux-process enumerator with a portable fake /proc tree.
# This catches a return to transient `ps` enumeration or aggregate subtraction:
# a stable PID/start-time pair yields its own tick delta, while a newly observed
# process makes the capacity sample fail closed.
fake_proc <- tempfile("campaign-fake-proc-"); dir.create(fake_proc)
fake_uid <- trimws(system2("id", "-u", stdout = TRUE))
fake_status <- paste0("Uid:\t", fake_uid, "\t", fake_uid, "\t", fake_uid, "\t", fake_uid)
fake_stat_before <- "101 (test) S 0 0 0 0 0 0 0 0 0 0 100 20 0 0 0 0 0 0 1000"
fake_stat_after <- "101 (test) S 0 0 0 0 0 0 0 0 0 0 170 50 0 0 0 0 0 0 1000"
dir.create(file.path(fake_proc, "101"))
writeLines(fake_status, file.path(fake_proc, "101", "status"))
writeLines(fake_stat_before, file.path(fake_proc, "101", "stat"))
fake_capture_script <- tempfile("campaign-proc-sampler-", fileext = ".sh")
writeLines(c(
  "#!/usr/bin/env bash", "set -euo pipefail",
  "TOTORO_CORE_CAP=150", "PRIMARY_MEMORY_GIB=40", "SYSTEM_MEMORY_RESERVE_GIB=8",
  paste0("CAMPAIGN_PROC_ROOT=", shQuote(fake_proc)),
  paste("source", shQuote(file.path(root, "analysis", "campaign_capacity_common.sh"))),
  "campaign_capture_account_cpu_snapshot", "before=$CAMPAIGN_CPU_SNAPSHOT",
  paste("printf '%s\\n'", shQuote(fake_stat_after), ">", shQuote(file.path(fake_proc, "101", "stat"))),
  "campaign_capture_account_cpu_snapshot", "after=$CAMPAIGN_CPU_SNAPSHOT",
  "[[ $(campaign_cpu_equiv_from_snapshots \"$before\" \"$after\" 100) == 1 ]]",
  paste("mkdir -p", shQuote(file.path(fake_proc, "102"))),
  paste("printf '%s\\n'", shQuote(fake_status), ">", shQuote(file.path(fake_proc, "102", "status"))),
  paste("printf '%s\\n'", shQuote("102 (new) S 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 2000"), ">", shQuote(file.path(fake_proc, "102", "stat"))),
  "campaign_capture_account_cpu_snapshot",
  "if campaign_cpu_equiv_from_snapshots \"$before\" \"$CAMPAIGN_CPU_SNAPSHOT\" 100 >/dev/null 2>&1; then exit 1; fi",
  "printf 'CPU_PROC_ENUMERATION_PASS\\n'"
), fake_capture_script)
Sys.chmod(fake_capture_script, mode = "0755")
fake_capture <- system2("/bin/bash", shQuote(fake_capture_script), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("CPU_PROC_ENUMERATION_PASS", fake_capture, fixed = TRUE)))
missing_socket_home <- tempfile("campaign-no-socket-home-"); dir.create(missing_socket_home)
capacity_without_socket <- suppressWarnings(system2("/bin/bash", c(shQuote(script), "--approve-campaign", "--capacity-check", "--remote-root=/tmp/gllvm_integration"),
  stdout = TRUE, stderr = TRUE, env = c(paste0("PATH=", mock_ssh_dir, ":", Sys.getenv("PATH")), paste0("HOME=", missing_socket_home))))
stopifnot(!is.null(attr(capacity_without_socket, "status")),
          any(grepl("no live Totoro ControlMaster socket", capacity_without_socket, fixed = TRUE)),
          !any(grepl("SSH_CALLED", capacity_without_socket, fixed = TRUE)))
launcher_lines <- readLines(script, warn = FALSE)
capacity_lines <- readLines(file.path(root, "analysis", "campaign_capacity_common.sh"), warn = FALSE)
stopifnot(!any(grepl("-v load=", capacity_lines, fixed = TRUE)),
          any(grepl("-v system_load=", capacity_lines, fixed = TRUE)))
stopifnot(!any(grepl("SSH_CALLED", dry, fixed = TRUE)), any(grepl("printf -v remote_command 'bash -s -- %q %q %q %q'", launcher_lines, fixed = TRUE)))
stopifnot(any(grepl("CAMPAIGN_RUNTIME_PASS", launcher_lines, fixed = TRUE)), any(grepl("CAMPAIGN_SOURCE_LOCK_PASS", launcher_lines, fixed = TRUE)),
          any(grepl("CAMPAIGN_CAPACITY_PASS", capacity_lines, fixed = TRUE)), any(grepl("ControlMaster=no", launcher_lines, fixed = TRUE)),
          any(grepl("TOTORO_CORE_CAP=150", launcher_lines, fixed = TRUE)), any(grepl("CAPACITY_WITHHELD", launcher_lines, fixed = TRUE)),
          any(grepl("CAMPAIGN_TOTORO_SOCKET", launcher_lines, fixed = TRUE)), any(grepl("CAMPAIGN_TOTORO_R_LIBS", launcher_lines, fixed = TRUE)),
          any(grepl("export R_LIBS", launcher_lines, fixed = TRUE)), any(grepl("resolve_script_root", launcher_lines, fixed = TRUE)),
          any(grepl("trap 'cleanup_workers; exit 130' HUP INT TERM", launcher_lines, fixed = TRUE)),
          any(grepl("campaign_capacity_common.sh", launcher_lines, fixed = TRUE)),
          any(grepl("campaign_capacity_snapshot primary", launcher_lines, fixed = TRUE)),
          any(grepl("campaign_capacity_snapshot paired", launcher_lines, fixed = TRUE)),
          any(grepl("campaign_cpu_equiv_from_snapshots", capacity_lines, fixed = TRUE)),
          any(grepl("for proc in \"$proc_root\"/[0-9]*", capacity_lines, fixed = TRUE)),
          any(grepl("changed identity", capacity_lines, fixed = TRUE)),
          !any(grepl("-o pcpu=", c(launcher_lines, capacity_lines), fixed = TRUE)),
          !any(grepl("ps -u", c(launcher_lines, capacity_lines), fixed = TRUE)),
          !any(grepl("--host", launcher_lines, fixed = TRUE)))

noop_dir <- file.path(tempdir(), "campaign-noop-check")
noop_glmm <- system2(rscript, c(shQuote(file.path(root, "analysis", "24_glmm_campaign_shard.R")), "--dataset=dogs", "--start=1", "--end=1", paste0("--output-dir=", noop_dir)), stdout = TRUE, stderr = TRUE)
noop_gllvm <- system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=shard", "--dataset=dogs", "--start=1", "--end=1", paste0("--output-dir=", noop_dir), paste0("--glmm-targets=", file.path(tempdir(), "no-targets-needed.csv")), paste0("--glmm-simulator-receipts=", file.path(tempdir(), "no-receipts-needed.csv")), paste0("--glmm-provenance=", file.path(tempdir(), "no-provenance-needed.csv"))), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLMM_SHARD_NOOP", noop_glmm, fixed = TRUE)), any(grepl("GLLVM_SHARD_NOOP", noop_gllvm, fixed = TRUE)))

tmp <- tempfile("campaign-dry-run-"); dir.create(tmp); dir.create(file.path(tmp, "shard"))
utils::write.csv(nominal[1L, ], file.path(tmp, "shard", "nominal_status.csv"), row.names = FALSE)
aggregate_glmm <- system2(rscript, c(shQuote(file.path(root, "analysis", "25_aggregate_glmm_campaign.R")), paste0("--input-dir=", shQuote(tmp)), paste0("--output-dir=", shQuote(file.path(tmp, "out"))), "--dry-run"), stdout = TRUE, stderr = TRUE)
aggregate_gllvm <- system2(rscript, c(shQuote(file.path(root, "analysis", "26_gllvm_paired_concordance.R")), "--mode=aggregate", paste0("--input-dir=", shQuote(tmp)), paste0("--output-dir=", shQuote(file.path(tmp, "out"))), "--dry-run"), stdout = TRUE, stderr = TRUE)
stopifnot(any(grepl("GLMM_AGGREGATOR_NOOP", aggregate_glmm, fixed = TRUE)), any(grepl("GLLVM_AGGREGATOR_NOOP", aggregate_gllvm, fixed = TRUE)))

cat("BOOTSTRAP_CAMPAIGN_FRAMEWORK_PASS\n")
