#!/usr/bin/env Rscript

# Bounded timing evidence for a later paired-engine concordance proposal.
# This is deliberately five generated datasets per frozen example, not 100.
# It records each call honestly, but does not claim a structural covariance
# check or a paired concordance result from a timing-only exercise.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(gllvmTMB); library(jsonlite) })

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) {
  mode <- "--run"
  run_arg <- character()
} else {
  run_arg <- sub("^--run-dir=", "", args[grepl("^--run-dir=", args)])
  valid <- all(grepl("^(--verify|--run-dir=)", args)) && sum(args == "--verify") == 1L &&
    length(run_arg) <= 1L && length(args) == 1L + length(run_arg)
  if (!valid) stop("Use no arguments to run, or --verify with at most one --run-dir=PATH.", call. = FALSE)
  mode <- "--verify"
}

out_root <- file.path(root, "analysis", "results", "bootstrap")
dir.create(out_root, recursive = TRUE, showWarnings = FALSE)
run_stamp <- function() paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6"), "-", Sys.getpid())
seed_from_text <- function(x) as.integer(strsplit(x, ";", fixed = TRUE)[[1L]])
sha256 <- function(path) {
  value <- suppressWarnings(system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
  if (length(value) != 1L || !grepl("^[0-9a-f]{64}\\s", value)) stop("Could not record SHA-256 for ", path, call. = FALSE)
  sub("\\s+.*$", "", value)
}
timing_attempt_columns <- c(
  "attempt_id", "dataset", "replicate", "seed", "engine", "route", "status", "elapsed_seconds", "optimizer",
  "optimizer_convergence", "optimizer_converged", "converged", "objective", "objective_finite", "max_gradient",
  "gradient_finite", "sdreport_ok", "hessian_computed", "pd_hessian", "hessian_status", "matrix_checks_pass",
  "matrix_checks_status", "boundary_status", "fresh_B_min_variance", "fresh_W_min_variance",
  "simulation_B_covariance_match", "simulation_W_covariance_match", "failure_reason", "warnings"
)

timing_specification <- list(
  red_knots = list(traits = c("mass", "gizzard", "BMR_W", "exploration"), fit = file.path(root, "analysis", "cache", "red_knots_glmmTMB_ml.rds"), fixed = "0 + trait + trait:year + trait:diet"),
  dogs = list(traits = c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"), fit = file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds"), fixed = "0 + trait + trait:year_in_study")
)

timing_frozen_file_paths <- function() c(
  `22_gllvm_refit_timing_smoke.R` = file.path(root, "analysis", "22_gllvm_refit_timing_smoke.R"),
  bootstrap_helpers.R = file.path(root, "analysis", "bootstrap_helpers.R"),
  red_knots_glmmTMB_ml.rds = timing_specification$red_knots$fit,
  dogs_glmmTMB_W_dispersion_BFGS.rds = timing_specification$dogs$fit,
  knot_data.csv = file.path(root, "data", "bird", "knot_data.csv"),
  dogs.csv = file.path(root, "analysis", "data", "dogs.csv")
)

verify_timing_frozen_hashes <- function(recorded, paths = timing_frozen_file_paths()) {
  recorded <- unlist(recorded, use.names = TRUE)
  recorded <- stats::setNames(as.character(recorded), names(recorded))
  if (length(recorded) != length(paths) || !setequal(names(recorded), names(paths))) {
    stop("Timing frozen source hash contract has an unexpected file set.", call. = FALSE)
  }
  recorded <- recorded[names(paths)]
  actual <- vapply(paths, sha256, character(1))
  if (!identical(unname(recorded), unname(actual))) {
    bad <- names(paths)[recorded != actual]
    stop("Timing frozen source hash mismatch: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  invisible(actual)
}

scalar_numeric <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NA_real_)
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != 1L) NA_real_ else value
}
scalar_integer <- function(x) {
  value <- scalar_numeric(x)
  if (is.na(value)) NA_integer_ else as.integer(value)
}
scalar_logical <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NA)
  as.logical(x)
}
timing_health <- function(health) {
  objective <- scalar_numeric(health$objective)
  gradient <- scalar_numeric(health$max_gradient)
  sdreport_ok <- scalar_logical(health$sdreport_ok)
  raw_pd_hessian <- scalar_logical(health$pd_hessian)
  hessian_computed <- isTRUE(sdreport_ok) && !is.na(raw_pd_hessian)
  list(
    optimizer_convergence = scalar_integer(health$convergence), optimizer_converged = isTRUE(health$optimizer_converged),
    converged = isTRUE(health$converged), objective = objective, objective_finite = is.finite(objective),
    max_gradient = gradient, gradient_finite = is.finite(gradient), sdreport_ok = sdreport_ok,
    hessian_computed = hessian_computed, pd_hessian = if (hessian_computed) raw_pd_hessian else NA,
    hessian_status = if (hessian_computed) "computed" else if (identical(sdreport_ok, FALSE)) "sdreport_failed_or_unavailable" else "not_reported"
  )
}
timing_attempt_row <- function(
  attempt_id, dataset, replicate, seed, route, status = "FAILED", elapsed_seconds = 0, optimizer = "nlminb",
  optimizer_convergence = NA_integer_, optimizer_converged = FALSE, converged = FALSE, objective = NA_real_,
  objective_finite = is.finite(objective), max_gradient = NA_real_, gradient_finite = is.finite(max_gradient),
  sdreport_ok = NA, hessian_computed = FALSE, pd_hessian = NA, hessian_status = "not_reported",
  matrix_checks_pass = NA, matrix_checks_status = "not_evaluated_timing_only", boundary_status = "not_evaluated_timing_only",
  fresh_B_min_variance = NA_real_, fresh_W_min_variance = NA_real_, simulation_B_covariance_match = FALSE,
  simulation_W_covariance_match = FALSE, failure_reason = "", warnings = "", engine = "gllvmTMB"
) data.frame(
  attempt_id = attempt_id, dataset = dataset, replicate = as.integer(replicate), seed = as.character(seed), engine = engine, route = route,
  status = status, elapsed_seconds = elapsed_seconds, optimizer = optimizer, optimizer_convergence = as.integer(optimizer_convergence),
  optimizer_converged = optimizer_converged, converged = converged, objective = objective, objective_finite = objective_finite,
  max_gradient = max_gradient, gradient_finite = gradient_finite, sdreport_ok = sdreport_ok, hessian_computed = hessian_computed,
  pd_hessian = pd_hessian, hessian_status = hessian_status, matrix_checks_pass = matrix_checks_pass,
  matrix_checks_status = matrix_checks_status, boundary_status = boundary_status, fresh_B_min_variance = fresh_B_min_variance,
  fresh_W_min_variance = fresh_W_min_variance, simulation_B_covariance_match = simulation_B_covariance_match,
  simulation_W_covariance_match = simulation_W_covariance_match, failure_reason = failure_reason, warnings = warnings,
  stringsAsFactors = FALSE
)

verify_timing_run <- function(run_dir) {
  manifest_path <- file.path(run_dir, "manifest.json")
  attempts_path <- file.path(run_dir, "attempts.csv")
  seeds_path <- file.path(run_dir, "frozen_dataset_replicate_seeds.csv")
  forecast_path <- file.path(run_dir, "forecast_100_refits.csv")
  if (!all(file.exists(c(manifest_path, attempts_path, seeds_path, forecast_path)))) stop("Timing receipt lacks retained artifacts.", call. = FALSE)
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  attempts <- utils::read.csv(attempts_path, check.names = FALSE)
  seeds <- utils::read.csv(seeds_path, check.names = FALSE)
  forecast <- utils::read.csv(forecast_path, check.names = FALSE)
  if (!identical(as.integer(manifest$schema_version), 2L) || !identical(as.character(manifest$mode), "five_per_dataset_gllvmTMB_timing_smoke")) {
    stop("Timing receipt has an unsupported schema or mode.", call. = FALSE)
  }
  if (!identical(names(attempts), timing_attempt_columns)) stop("Timing attempt ledger has an unexpected schema.", call. = FALSE)
  verify_timing_frozen_hashes(manifest$frozen$files_sha256)
  expected <- do.call(rbind, lapply(c("red_knots", "dogs"), function(dataset) data.frame(dataset = dataset, replicate = 1:5, stringsAsFactors = FALSE)))
  if (nrow(attempts) != 10L || anyDuplicated(attempts$attempt_id) || !identical(attempts[c("dataset", "replicate")], expected)) {
    stop("Timing attempt ledger does not contain the declared ten nominal calls.", call. = FALSE)
  }
  expected_seeds <- frozen_dataset_seed_table(c("red_knots", "dogs"), replicates_per_dataset = 2000L)
  if (!identical(names(seeds), names(expected_seeds)) || nrow(seeds) != nrow(expected_seeds) ||
      any(as.character(seeds$dataset) != as.character(expected_seeds$dataset)) ||
      any(as.integer(seeds$replicate) != as.integer(expected_seeds$replicate)) ||
      any(as.character(seeds$seed) != as.character(expected_seeds$seed))) {
    stop("Timing frozen seed table does not match the declared L'Ecuyer design.", call. = FALSE)
  }
  expected_seed <- expected_seeds$seed[match(paste(attempts$dataset, attempts$replicate), paste(expected_seeds$dataset, expected_seeds$replicate))]
  if (anyNA(expected_seed) || any(as.character(attempts$seed) != as.character(expected_seed)) || any(as.character(attempts$engine) != "gllvmTMB")) {
    stop("Timing attempt ledger lacks the declared seed or engine identity.", call. = FALSE)
  }
  if (any(as.logical(attempts$objective_finite) != is.finite(attempts$objective)) || any(as.logical(attempts$gradient_finite) != is.finite(attempts$max_gradient))) {
    stop("Timing finite-status fields disagree with retained numerical values.", call. = FALSE)
  }
  if (any(as.character(attempts$matrix_checks_status) != "not_evaluated_timing_only") || any(as.character(attempts$boundary_status) != "not_evaluated_timing_only") ||
      any(!is.na(attempts$matrix_checks_pass))) {
    stop("Timing receipt misrepresents unperformed structural or boundary checks.", call. = FALSE)
  }
  attempted <- as.integer(manifest$attempted); completed <- as.integer(manifest$completed); failed <- as.integer(manifest$failed)
  if (length(attempted) != 1L || length(completed) != 1L || length(failed) != 1L || anyNA(c(attempted, completed, failed)) ||
      attempted != nrow(attempts) || completed != sum(attempts$status == "FITTED") || failed != sum(attempts$status != "FITTED")) {
    stop("Timing manifest counts disagree with the retained attempt ledger.", call. = FALSE)
  }
  expected_forecast <- do.call(rbind, lapply(c("red_knots", "dogs"), function(dataset) {
    elapsed <- attempts$elapsed_seconds[attempts$dataset == dataset]
    data.frame(dataset = dataset, elapsed_seconds = mean(elapsed), forecast_100_refits_seconds = 100 * mean(elapsed), stringsAsFactors = FALSE)
  }))
  if (nrow(forecast) != nrow(expected_forecast) || !identical(names(forecast), names(expected_forecast)) ||
      !identical(as.character(forecast$dataset), as.character(expected_forecast$dataset)) ||
      any(!is.finite(forecast$forecast_100_refits_seconds)) ||
      any(abs(forecast$elapsed_seconds - expected_forecast$elapsed_seconds) > 1e-8) ||
      any(abs(forecast$forecast_100_refits_seconds - expected_forecast$forecast_100_refits_seconds) > 1e-8)) {
    stop("Timing forecast receipt is incomplete.", call. = FALSE)
  }
  cat("GLLVM_TIMING_RECEIPT_PASS\n")
  invisible(TRUE)
}

if (identical(mode, "--verify")) {
  candidates <- if (length(run_arg)) run_arg else list.dirs(out_root, recursive = FALSE, full.names = TRUE, pattern = "^gllvm_timing_smoke-")
  if (!length(candidates)) stop("No gllvmTMB timing receipt found.", call. = FALSE)
  verify_timing_run(normalizePath(tail(sort(candidates), 1L), mustWork = TRUE))
  quit(save = "no", status = 0L)
}

spec <- timing_specification
refs <- lapply(names(spec), function(dataset) {
  fit <- unwrap_glmm_fit(readRDS(spec[[dataset]]$fit))
  mats <- declared_glmm_matrices(fit, dataset, spec[[dataset]]$traits)
  checks <- matrix_validation(mats, declared_rank = 1L)
  if (!checks$ok) stop("Frozen covariance matrices failed structural validation for ", dataset, call. = FALSE)
  list(fit = fit, mats = mats)
})
names(refs) <- names(spec)
out <- file.path(out_root, paste0("gllvm_timing_smoke-", run_stamp()))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
seeds <- frozen_dataset_seed_table(names(spec), 2000L)
utils::write.csv(seeds, file.path(out, "frozen_dataset_replicate_seeds.csv"), row.names = FALSE)

rows <- list(); k <- 1L
for (dataset in names(spec)) for (replicate in 1:5) {
  seed_label <- seeds$seed[seeds$dataset == dataset & seeds$replicate == replicate]
  attempt_id <- paste(dataset, sprintf("%04d", replicate), run_stamp(), "gllvm_timing", sep = "-")
  .Random.seed <- seed_from_text(seed_label)
  sim <- tryCatch(simulate_explicit_gaussian(refs[[dataset]]$fit, refs[[dataset]]$mats, spec[[dataset]]$traits), error = function(e) e)
  if (inherits(sim, "error")) {
    rows[[k]] <- timing_attempt_row(attempt_id, dataset, replicate, seed_label, "simulation", failure_reason = conditionMessage(sim))
    k <- k + 1L
    next
  }
  form <- stats::as.formula(paste0("value ~ ", spec[[dataset]]$fixed, " + latent(0 + trait | individual, d = 1, unique = TRUE) + latent(0 + trait | occasion, d = 1, unique = TRUE)"))
  warnings <- character(); t0 <- Sys.time()
  fit <- withCallingHandlers(tryCatch(gllvmTMB::gllvmTMB(form, data = sim$data, trait = "trait", unit = "individual", unit_obs = "occasion", family = gaussian(), REML = FALSE,
    control = gllvmTMB::gllvmTMBcontrol(optimizer = "nlminb", n_init = 1L, init_jitter = 0, start_method = list(method = "indep"), optArgs = list(control = list(iter.max = 1500, eval.max = 2000)))), error = function(e) e), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  common <- list(attempt_id = attempt_id, dataset = dataset, replicate = replicate, seed = seed_label, route = "gllvm_timing_primary", elapsed_seconds = elapsed,
    fresh_B_min_variance = sim$b_signal, fresh_W_min_variance = sim$w_signal,
    simulation_B_covariance_match = sim$b_recovery$match, simulation_W_covariance_match = sim$w_recovery$match,
    warnings = paste(unique(warnings), collapse = " | "))
  if (inherits(fit, "error")) {
    rows[[k]] <- do.call(timing_attempt_row, c(common, list(failure_reason = conditionMessage(fit))))
  } else {
    health <- timing_health(fit$fit_health)
    rows[[k]] <- do.call(timing_attempt_row, c(common, list(
      status = "FITTED", optimizer_convergence = health$optimizer_convergence, optimizer_converged = health$optimizer_converged,
      converged = health$converged, objective = health$objective, objective_finite = health$objective_finite,
      max_gradient = health$max_gradient, gradient_finite = health$gradient_finite, sdreport_ok = health$sdreport_ok,
      hessian_computed = health$hessian_computed, pd_hessian = health$pd_hessian, hessian_status = health$hessian_status
    )))
  }
  k <- k + 1L
}
attempts <- do.call(rbind, rows)
if (!identical(names(attempts), timing_attempt_columns)) stop("Internal timing attempt schema drifted.", call. = FALSE)
utils::write.csv(attempts, file.path(out, "attempts.csv"), row.names = FALSE)
means <- do.call(rbind, lapply(names(spec), function(dataset) {
  values <- attempts$elapsed_seconds[attempts$dataset == dataset]
  data.frame(dataset = dataset, elapsed_seconds = mean(values), forecast_100_refits_seconds = 100 * mean(values), stringsAsFactors = FALSE)
}))
utils::write.csv(means, file.path(out, "forecast_100_refits.csv"), row.names = FALSE)
frozen_files <- timing_frozen_file_paths()
manifest <- list(
  schema_version = 2L, mode = "five_per_dataset_gllvmTMB_timing_smoke", run_directory = basename(out),
  generated_at = format(Sys.time(), tz = "UTC", usetz = TRUE), attempted = nrow(attempts), completed = sum(attempts$status == "FITTED"),
  failed = sum(attempts$status != "FITTED"), rng = list(kind = "L'Ecuyer-CMRG", master_seed = 20260907L,
    seed_table = "frozen_dataset_replicate_seeds.csv", seed_table_replicates_per_dataset = 2000L),
  generator = "explicit Gaussian draws from frozen B/W total covariance; simulate.glmmTMB not used",
  frozen = list(files_sha256 = as.list(vapply(frozen_files, sha256, character(1))),
    software = list(R = R.version.string, glmmTMB = as.character(utils::packageVersion("glmmTMB")), gllvmTMB = as.character(utils::packageVersion("gllvmTMB")))
  ),
  evidence_boundary = "Timing evidence only. Structural covariance checks, boundary assessment and paired concordance were intentionally not evaluated.",
  note = "No 100-refit concordance check or interval calculation was executed."
)
jsonlite::write_json(manifest, file.path(out, "manifest.json"), pretty = TRUE, auto_unbox = TRUE, na = "null")
verify_timing_run(out)
cat("GLLVM_TIMING_SMOKE_PASS\n")
