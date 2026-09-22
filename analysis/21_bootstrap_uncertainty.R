#!/usr/bin/env Rscript

# Parametric uncertainty pipeline for the frozen red-knot and dog examples.
# It intentionally provides only smoke/pilot execution.  A claim-bearing
# 2,000-replicate campaign remains outside this driver invocation.

root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))
source(file.path(root, "analysis", "bootstrap_helpers.R"))
suppressPackageStartupMessages({ library(glmmTMB); library(jsonlite) })

args <- commandArgs(trailingOnly = TRUE)
mode <- intersect(args, c("--smoke", "--pilot", "--verify", "--campaign-shard"))
if (length(mode) != 1L) stop("Use exactly one of --smoke, --pilot, --verify, or --campaign-shard.", call. = FALSE)
run_arg <- sub("^--run-dir=", "", args[grepl("^--run-dir=", args)])
if (length(run_arg) > 1L) stop("At most one --run-dir=PATH is allowed.", call. = FALSE)
dataset_arg <- sub("^--datasets=", "", args[grepl("^--datasets=", args)])
if (length(dataset_arg) > 1L) stop("At most one --datasets=NAME[,NAME] argument is allowed.", call. = FALSE)
start_arg <- sub("^--start=", "", args[grepl("^--start=", args)])
end_arg <- sub("^--end=", "", args[grepl("^--end=", args)])
output_arg <- sub("^--output-dir=", "", args[grepl("^--output-dir=", args)])
seed_master_arg <- sub("^--seed-master=", "", args[grepl("^--seed-master=", args)])
if (length(start_arg) > 1L || length(end_arg) > 1L || length(output_arg) > 1L || length(seed_master_arg) > 1L) stop("Campaign shard arguments may appear at most once.", call. = FALSE)
seed_master <- if (length(seed_master_arg)) suppressWarnings(as.integer(seed_master_arg)) else 20260907L
if (length(seed_master) != 1L || !is.finite(seed_master)) stop("--seed-master must be one finite integer.", call. = FALSE)

bootstrap_root <- file.path(root, "analysis", "results", "bootstrap")
dir.create(bootstrap_root, recursive = TRUE, showWarnings = FALSE)
write_csv <- function(x, path) utils::write.csv(x, path, row.names = FALSE)
process_rss_kb <- function() {
  # `/bin/ps -o rss= -p PID` is the intended macOS mechanism, but this task's
  # sandbox rejects process inspection.  Do not substitute an invented value.
  NA_real_
}
seed_from_text <- function(x) as.integer(strsplit(x, ";", fixed = TRUE)[[1L]])
sha256 <- function(path) {
  value <- suppressWarnings(system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE))
  if (length(value) != 1L || !grepl("^[0-9a-f]{64}\\s", value)) stop("Could not record SHA-256 for ", path, call. = FALSE)
  sub("\\s+.*$", "", value)
}
run_stamp <- function() paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6"), "-", Sys.getpid())
attempt_columns <- c(
  "attempt_id", "dataset", "replicate", "seed", "engine", "route", "rng_kind", "generator", "optimizer", "status",
  "elapsed_seconds", "optimizer_convergence", "convergence_message", "objective", "objective_finite", "max_gradient",
  "gradient_finite", "hessian_computed", "pd_hessian", "matrix_checks_pass", "accepted", "min_total_variance",
  "boundary_status", "fresh_B_min_variance", "fresh_W_min_variance", "simulation_B_covariance_match",
  "simulation_W_covariance_match", "simulation_B_max_standardized_error", "simulation_W_max_standardized_error",
  "rss_kb_before", "rss_kb_after", "failure_reason", "warnings"
)

specification <- list(
  red_knots = list(
    traits = c("mass", "gizzard", "BMR_W", "exploration"),
    fit_path = file.path(root, "analysis", "cache", "red_knots_glmmTMB_BFGS.rds"),
    wide_path = file.path(root, "analysis", "cache", "red_knots_analysis.rds"),
    response_mask_path = file.path(root, "analysis", "cache", "red_knots_response_mask.rds"),
    mean_formula = ~ 0 + trait + trait:year + trait:diet,
    control = list(optimizer = "nlminb", iter.max = 1500L, eval.max = 2000L),
    rank_between = 1L, rank_within = 1L
  ),
  dogs = list(
    traits = c("score_trainability", "score_chasing", "score_excitability", "score_attachment_attention_seeking"),
    fit_path = file.path(root, "analysis", "cache", "dogs_glmmTMB_W_dispersion_BFGS.rds"),
    wide_path = file.path(root, "analysis", "cache", "dogs_analysis.rds"),
    response_mask_path = NULL,
    mean_formula = ~ 0 + trait + trait:year_in_study,
    control = list(optimizer = "optim", method = "BFGS", maxit = 5000L, reltol = 1e-13),
    rank_between = 1L, rank_within = 1L
  )
)

frozen_file_paths <- function(datasets = names(specification)) {
  paths <- c(
    SPEC.md = file.path(root, "analysis", "SPEC.md"),
    `21_bootstrap_uncertainty.R` = file.path(root, "analysis", "21_bootstrap_uncertainty.R"),
    bootstrap_helpers.R = file.path(root, "analysis", "bootstrap_helpers.R")
  )
  if ("red_knots" %in% datasets) paths <- c(paths,
    red_knots_glmmTMB_BFGS.rds = specification$red_knots$fit_path,
    red_knots_response_mask.rds = specification$red_knots$response_mask_path,
    knot_data.csv = file.path(root, "data", "bird", "knot_data.csv"))
  if ("dogs" %in% datasets) paths <- c(paths,
    dogs_glmmTMB_W_dispersion_BFGS.rds = specification$dogs$fit_path,
    dogs.csv = file.path(root, "analysis", "data", "dogs.csv"))
  paths
}

verify_frozen_hashes <- function(recorded, paths = frozen_file_paths()) {
  recorded <- unlist(recorded, use.names = TRUE)
  recorded <- stats::setNames(as.character(recorded), names(recorded))
  if (length(recorded) != length(paths) || !setequal(names(recorded), names(paths))) {
    stop("Frozen source hash contract has an unexpected file set.", call. = FALSE)
  }
  recorded <- recorded[names(paths)]
  actual <- vapply(paths, sha256, character(1))
  if (!identical(unname(recorded), unname(actual))) {
    bad <- names(paths)[recorded != actual]
    stop("Frozen source hash mismatch: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  invisible(actual)
}

load_reference <- function(dataset) {
  spec <- specification[[dataset]]
  if (!file.exists(spec$fit_path)) stop("Missing frozen point fit: ", spec$fit_path, call. = FALSE)
  fit <- unwrap_glmm_fit(readRDS(spec$fit_path))
  mats <- declared_glmm_matrices(fit, dataset, spec$traits)
  check <- matrix_validation(mats, declared_rank = spec$rank_between)
  if (!check$ok) stop("Frozen covariance matrices failed structural validation for ", dataset, call. = FALSE)
  full_data <- make_full_response_long(readRDS(spec$wide_path), spec$traits)
  expected_mask_sha256 <- mask_hash_from_long(full_data)
  if (!is.null(spec$response_mask_path)) {
    mask_receipt <- readRDS(spec$response_mask_path)
    if (!identical(expected_mask_sha256, mask_receipt$mask_sha256)) stop("The cached red-knot response mask disagrees with the frozen data.", call. = FALSE)
  }
  list(fit = fit, mats = mats, checks = check, spec = spec, full_data = full_data,
       response_mask_sha256 = expected_mask_sha256)
}

refit_control <- function(dataset) {
  if (identical(dataset, "dogs")) {
    glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"),
      optCtrl = list(maxit = 5000, reltol = 1e-13))
  } else glmmTMBControl(optCtrl = list(iter.max = 1500, eval.max = 2000))
}

attempt_one <- function(dataset, replicate, seed, reference) {
  seed_label <- seed_text(seed); base_id <- paste(dataset, sprintf("%04d", replicate), run_stamp(), sep = "-")
  .Random.seed <<- seed
  t0 <- Sys.time()
  sim <- tryCatch(simulate_explicit_gaussian(reference$fit, reference$mats, reference$spec$traits, full_data = reference$full_data, expected_mask_sha256 = reference$response_mask_sha256, mean_formula = reference$spec$mean_formula), error = function(e) e)
  if (inherits(sim, "error")) {
    return(list(results = list(list(row = data.frame(attempt_id = paste0(base_id, "-simulation"), dataset = dataset, replicate = replicate, seed = seed_label, engine = "glmmTMB", route = "simulation",
      rng_kind = "L'Ecuyer-CMRG", generator = "explicit_gaussian_B_plus_W_then_restore_frozen_response_mask", optimizer = NA_character_, status = "FAILED",
      elapsed_seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")), optimizer_convergence = NA_integer_, convergence_message = "",
      objective = NA_real_, objective_finite = FALSE, max_gradient = NA_real_, gradient_finite = FALSE, hessian_computed = FALSE,
      pd_hessian = FALSE, matrix_checks_pass = FALSE, accepted = FALSE, min_total_variance = NA_real_, boundary_status = "simulation_failed",
      fresh_B_min_variance = NA_real_, fresh_W_min_variance = NA_real_, simulation_B_covariance_match = FALSE, simulation_W_covariance_match = FALSE,
      simulation_B_max_standardized_error = NA_real_, simulation_W_max_standardized_error = NA_real_, rss_kb_before = process_rss_kb(), rss_kb_after = process_rss_kb(),
      failure_reason = conditionMessage(sim), warnings = "", stringsAsFactors = FALSE), targets = NULL, checks = NULL))))
  }
  fit_route <- function(route, control, optimizer_label, start = NULL) {
    warnings <- character(); started <- Sys.time(); rss_before <- process_rss_kb()
    call <- list(formula = stats::formula(reference$fit), data = sim$data, family = gaussian(),
      dispformula = stats::formula(reference$fit, component = "disp"), control = control)
    if (!is.null(start)) call$start <- start
    fit <- withCallingHandlers(tryCatch(do.call(glmmTMB::glmmTMB, call), error = function(e) e),
      warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs")); rss_after <- process_rss_kb(); attempt_id <- paste(base_id, route, sep = "-")
    if (inherits(fit, "error")) return(list(row = data.frame(attempt_id = attempt_id, dataset = dataset, replicate = replicate, seed = seed_label, engine = "glmmTMB", route = route,
      rng_kind = "L'Ecuyer-CMRG", generator = sim$generator, optimizer = optimizer_label, status = "FAILED", elapsed_seconds = elapsed,
      optimizer_convergence = NA_integer_, convergence_message = "", objective = NA_real_, objective_finite = FALSE, max_gradient = NA_real_, gradient_finite = FALSE,
      hessian_computed = FALSE, pd_hessian = FALSE, matrix_checks_pass = FALSE, accepted = FALSE, min_total_variance = NA_real_, boundary_status = "fit_error",
      fresh_B_min_variance = sim$b_signal, fresh_W_min_variance = sim$w_signal, simulation_B_covariance_match = sim$b_recovery$match, simulation_W_covariance_match = sim$w_recovery$match,
      simulation_B_max_standardized_error = sim$b_recovery$max_standardized_error, simulation_W_max_standardized_error = sim$w_recovery$max_standardized_error,
      rss_kb_before = rss_before, rss_kb_after = rss_after, failure_reason = conditionMessage(fit), warnings = paste(unique(warnings), collapse = " | "), stringsAsFactors = FALSE), fit = NULL, mats = NULL, checks = NULL, targets = NULL))
    mats <- tryCatch(declared_glmm_matrices(fit, dataset, reference$spec$traits), error = function(e) e)
    checks <- if (inherits(mats, "error")) NULL else matrix_validation(mats, declared_rank = reference$spec$rank_between)
    health <- glmm_health(fit, if (is.null(checks)) NULL else mats)
    # A retained interval draw must have an observed, positive-definite Hessian.
    # Preserve failed fits in the ledger, rather than treating their returned
    # estimates as bootstrap evidence.
    provisional <- !is.null(checks) && checks$ok && health$convergence == 0L && health$objective_finite && health$gradient_finite && health$max_gradient <= 0.01 && health$hessian_computed && health$pd_hessian
    candidate_targets <- if (provisional) target_rows(mats, dataset, replicate, attempt_id, seed_label) else NULL
    accepted <- provisional && check_target_ranges(candidate_targets)
    reasons <- c(if (inherits(mats, "error")) conditionMessage(mats), if (!is.null(checks) && !checks$ok) "matrix_validation_failed", if (!identical(health$convergence, 0L)) "optimizer_convergence_nonzero", if (!health$objective_finite) "nonfinite_objective", if (!health$gradient_finite) "nonfinite_gradient", if (health$gradient_finite && health$max_gradient > 0.01) "gradient_gt_0.01", if (!health$hessian_computed) "hessian_not_computed", if (health$hessian_computed && !health$pd_hessian) "hessian_not_positive_definite", if (provisional && !check_target_ranges(candidate_targets)) "target_range_failed")
    reasons <- reasons[nzchar(reasons)]
    list(row = data.frame(attempt_id = attempt_id, dataset = dataset, replicate = replicate, seed = seed_label, engine = "glmmTMB", route = route,
      rng_kind = "L'Ecuyer-CMRG", generator = sim$generator, optimizer = optimizer_label, status = "FITTED", elapsed_seconds = elapsed,
      optimizer_convergence = health$convergence, convergence_message = health$convergence_message, objective = health$objective, objective_finite = health$objective_finite,
      max_gradient = health$max_gradient, gradient_finite = health$gradient_finite, hessian_computed = health$hessian_computed, pd_hessian = health$pd_hessian,
      matrix_checks_pass = !is.null(checks) && checks$ok, accepted = accepted, min_total_variance = health$min_total_variance, boundary_status = health$boundary_status,
      fresh_B_min_variance = sim$b_signal, fresh_W_min_variance = sim$w_signal, simulation_B_covariance_match = sim$b_recovery$match, simulation_W_covariance_match = sim$w_recovery$match,
      simulation_B_max_standardized_error = sim$b_recovery$max_standardized_error, simulation_W_max_standardized_error = sim$w_recovery$max_standardized_error,
      rss_kb_before = rss_before, rss_kb_after = rss_after, failure_reason = paste(reasons, collapse = " | "), warnings = paste(unique(warnings), collapse = " | "), stringsAsFactors = FALSE),
      fit = fit, mats = if (inherits(mats, "error")) NULL else mats, checks = checks, targets = if (accepted) candidate_targets else NULL)
  }
  primary_optimizer <- if (identical(dataset, "dogs")) "optim_BFGS" else "nlminb"
  primary <- fit_route("primary", refit_control(dataset), primary_optimizer); results <- list(primary)
  if (identical(dataset, "red_knots") && !isTRUE(primary$row$accepted) && !is.null(primary$fit)) {
    start <- primary$fit$obj$env$parList(primary$fit$fit$par)
    retry_control <- glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 5000, reltol = 1e-13))
    results[[2L]] <- fit_route("retry_BFGS_from_primary", retry_control, "optim_BFGS", start)
  }
  list(records = lapply(results, `[[`, "row"), results = results)
}

sensitivity_refits <- function(run_dir, references) {
  records <- list(); k <- 1L
  fit_sensitivity <- function(label, dataset, formula, data, dispformula, control) {
    t0 <- Sys.time(); warnings <- character()
    fit <- withCallingHandlers(tryCatch(glmmTMB::glmmTMB(formula, data = data, family = gaussian(), dispformula = dispformula, control = control), error = function(e) e),
      warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (inherits(fit, "error")) return(list(row = data.frame(check = label, dataset = dataset, status = "FAILED", elapsed_seconds = elapsed,
      convergence = NA_integer_, pd_hessian = FALSE, max_gradient = NA_real_, failure_reason = conditionMessage(fit), warnings = paste(unique(warnings), collapse = " | "), stringsAsFactors = FALSE), mats = NULL))
    mats <- tryCatch(declared_glmm_matrices(fit, dataset, specification[[dataset]]$traits), error = function(e) e)
    health <- glmm_health(fit, if (inherits(mats, "error")) NULL else mats)
    list(row = data.frame(check = label, dataset = dataset, status = if (inherits(mats, "error")) "FAILED" else "FITTED", elapsed_seconds = elapsed,
      convergence = health$convergence, pd_hessian = health$pd_hessian, max_gradient = health$max_gradient,
      failure_reason = if (inherits(mats, "error")) conditionMessage(mats) else "", warnings = paste(unique(warnings), collapse = " | "), stringsAsFactors = FALSE), mats = if (inherits(mats, "error")) NULL else mats)
  }
  raw <- utils::read.csv(file.path(root, "data", "bird", "knot_data.csv"), check.names = FALSE)
  if (names(raw)[1L] == "") raw <- raw[-1L]
  traits <- specification$red_knots$traits; raw <- raw[c("RNR", "year", "diet", "replicate", traits)]
  if (any(raw$BMR_W <= 0, na.rm = TRUE)) stop("log BMR_W sensitivity is undefined for an observed non-positive BMR value.", call. = FALSE)
  raw$individual <- factor(raw$RNR); raw$occasion <- interaction(raw$RNR, raw$year, raw$replicate, drop = TRUE, sep = "__")
  for (trait in setdiff(traits, "BMR_W")) raw[[trait]] <- as.numeric(scale(raw[[trait]]))
  raw$BMR_W <- as.numeric(scale(log(raw$BMR_W)))
  red_long <- do.call(rbind, lapply(traits, function(trait) { z <- raw; z$value <- z[[trait]]; z$trait <- trait; z }))
  red_long$trait <- factor(red_long$trait, levels = traits); rownames(red_long) <- NULL
  red_sensitivity <- fit_sensitivity("red_knots_log_BMR_W", "red_knots", stats::formula(references$red_knots$fit), red_long, ~ 0, refit_control("red_knots")); records[[k]] <- red_sensitivity$row; k <- k + 1L
  dog <- references$dogs$fit; dog_data <- dog$frame; dog_data$year_centered <- dog_data$year_in_study - mean(unique(dog_data$year_in_study))
  dog_formula <- value ~ 0 + trait + trait:year_centered + trait:I(year_centered^2) +
    (rr(0 + trait | individual, d = 1) + diag(0 + trait | individual)) + rr(0 + trait | occasion, d = 1)
  dogs_sensitivity <- fit_sensitivity("dogs_trait_specific_quadratic_year_centered", "dogs", dog_formula, dog_data, ~ 0 + trait, refit_control("dogs")); records[[k]] <- dogs_sensitivity$row; k <- k + 1L
  beta <- fixef(dog)$cond; x <- stats::model.matrix(dog, component = "cond")
  b_raw <- ranef(dog)$cond$individual; wanted <- paste0("trait", specification$dogs$traits)
  b_total <- sapply(wanted, function(name) rowSums(b_raw[, colnames(b_raw) == name, drop = FALSE]))
  b_effect <- b_total[cbind(match(as.character(dog$frame$individual), rownames(b_total)), match(paste0("trait", as.character(dog$frame$trait)), colnames(b_total)))]
  residual <- dog$frame$value - as.numeric(x %*% beta) - b_effect
  temporal <- do.call(rbind, lapply(specification$dogs$traits, function(trait) {
    rows <- which(as.character(dog$frame$trait) == trait); d <- data.frame(id = dog$frame$individual[rows], year = dog$frame$year_in_study[rows], residual = residual[rows])
    d <- d[order(d$id, d$year), ]; split_d <- split(d, d$id); pairs <- do.call(rbind, lapply(split_d, function(z) if (nrow(z) > 1L) data.frame(previous = z$residual[-nrow(z)], next_value = z$residual[-1L]) else NULL))
    data.frame(check = "dogs_lag1_B_conditional_W_unsubtracted", dataset = "dogs", trait = trait, n_lag_pairs = nrow(pairs), lag1_correlation = if (nrow(pairs) > 2L) stats::cor(pairs$previous, pairs$next_value) else NA_real_, stringsAsFactors = FALSE)
  }))
  write_csv(do.call(rbind, records), file.path(run_dir, "sensitivity_refits.csv"))
  write_csv(temporal, file.path(run_dir, "dogs_residual_temporal_check.csv"))
  compare <- function(label, dataset, primary, sensitivity) {
    if (is.null(sensitivity)) return(data.frame(check = label, dataset = dataset, tier = c("B", "W"), status = "NO_MATRIX", max_abs_covariance_difference = NA_real_, max_abs_correlation_difference = NA_real_, max_abs_repeatability_difference = NA_real_))
    do.call(rbind, lapply(c("B", "W"), function(tier) data.frame(check = label, dataset = dataset, tier = tier, status = "FITTED",
      max_abs_covariance_difference = max(abs(primary[[paste0(tier, "__total")]] - sensitivity[[paste0(tier, "__total")]])),
      max_abs_correlation_difference = max(abs(stats::cov2cor(primary[[paste0(tier, "__total")]]) - stats::cov2cor(sensitivity[[paste0(tier, "__total")]]))),
      max_abs_repeatability_difference = max(abs(diag(primary$B__total) / (diag(primary$B__total) + diag(primary$W__total)) - diag(sensitivity$B__total) / (diag(sensitivity$B__total) + diag(sensitivity$W__total))), stringsAsFactors = FALSE))))
  }
  write_csv(rbind(compare("red_knots_log_BMR_W", "red_knots", references$red_knots$mats, red_sensitivity$mats), compare("dogs_trait_specific_quadratic_year_centered", "dogs", references$dogs$mats, dogs_sensitivity$mats)), file.path(run_dir, "sensitivity_matrix_comparison.csv"))
}

verify_run <- function(run_dir) {
  manifest_path <- file.path(run_dir, "manifest.json"); attempts_path <- file.path(run_dir, "attempts.csv"); targets_path <- file.path(run_dir, "targets.csv")
  if (!all(file.exists(c(manifest_path, attempts_path, targets_path)))) stop("Run directory lacks retained bootstrap artifacts.", call. = FALSE)
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE); attempts <- utils::read.csv(attempts_path, check.names = FALSE)
  targets <- if (file.info(targets_path)$size <= 3L) {
    data.frame(dataset = character(), replicate = integer(), attempt_id = character(), seed = character(), metric = character(), tier = character(), trait_row = character(), trait_col = character(), estimate = numeric(), stringsAsFactors = FALSE)
  } else utils::read.csv(targets_path, check.names = FALSE)
  if (!identical(as.integer(manifest$schema_version), 5L)) stop("Bootstrap receipt has an unsupported schema version.", call. = FALSE)
  if (!identical(names(attempts), attempt_columns)) stop("Attempt ledger has an unexpected schema.", call. = FALSE)
  verify_frozen_hashes(manifest$frozen$files_sha256, frozen_file_paths(manifest$datasets))
  if (!"engine" %in% names(attempts) || anyNA(attempts$engine) || any(as.character(attempts$engine) != "glmmTMB")) {
    stop("Attempt ledger lacks valid glmmTMB engine identity.", call. = FALSE)
  }
  objective_finite <- as.logical(attempts$objective_finite)
  gradient_finite <- as.logical(attempts$gradient_finite)
  if (anyNA(objective_finite) || anyNA(gradient_finite) ||
      any(objective_finite != is.finite(attempts$objective)) ||
      any(gradient_finite != is.finite(attempts$max_gradient))) {
    stop("Finite-status fields disagree with retained numerical values.", call. = FALSE)
  }
  expected <- as.integer(manifest$replicates) * length(manifest$datasets)
  if (!is.finite(expected) || expected < 1L || anyDuplicated(attempts$attempt_id) || !all(attempts$rng_kind == "L'Ecuyer-CMRG")) {
    stop("Attempt ledger is incomplete or nondeterministic.", call. = FALSE)
  }
  allowed_routes <- c("primary", "simulation", "retry_BFGS_from_primary")
  if (any(!as.character(attempts$route) %in% allowed_routes)) {
    stop("Attempt ledger contains an undeclared refit route.", call. = FALSE)
  }
  nominal_key <- paste(attempts$dataset, attempts$replicate)
  if (length(unique(nominal_key)) != expected) {
    stop("Attempt ledger does not contain every declared nominal dataset-replicate.", call. = FALSE)
  }
  for (key in unique(nominal_key)) {
    rows <- attempts[nominal_key == key, , drop = FALSE]
    routes <- as.character(rows$route)
    if ("simulation" %in% routes) {
      if (nrow(rows) != 1L || !identical(routes, "simulation")) {
        stop("A simulation failure cannot be combined with a refit route.", call. = FALSE)
      }
      next
    }
    primary_row <- which(routes == "primary")
    retry_row <- which(routes == "retry_BFGS_from_primary")
    if (length(primary_row) != 1L || length(retry_row) > 1L || nrow(rows) != 1L + length(retry_row)) {
      stop("Attempt ledger has an invalid primary/retry route pattern.", call. = FALSE)
    }
    primary_accepted <- isTRUE(rows$accepted[[primary_row]])
    primary_fitted <- identical(as.character(rows$status[[primary_row]]), "FITTED")
    if (length(retry_row)) {
      if (!identical(as.character(rows$dataset[[retry_row]]), "red_knots") || primary_accepted) {
        stop("A BFGS retry must follow an ineligible red-knot primary fit.", call. = FALSE)
      }
    } else if (identical(as.character(rows$dataset[[primary_row]]), "red_knots") && primary_fitted && !primary_accepted) {
      stop("An ineligible fitted red-knot primary fit lacks its declared BFGS retry.", call. = FALSE)
    }
  }
  seeds <- utils::read.csv(file.path(run_dir, manifest$rng$seed_table), check.names = FALSE)
  expected_seed <- seeds$seed[match(paste(attempts$dataset, attempts$replicate), paste(seeds$dataset, seeds$replicate))]
  if (anyNA(expected_seed) || any(attempts$seed != expected_seed)) stop("Attempt seeds do not match the frozen dataset-replicate table.", call. = FALSE)
  accepted <- attempts$status == "FITTED" & attempts$optimizer_convergence == 0L & objective_finite & gradient_finite & attempts$max_gradient <= 0.01 & attempts$hessian_computed & attempts$pd_hessian & attempts$matrix_checks_pass
  if (!identical(as.logical(attempts$accepted), as.logical(accepted))) stop("Stored acceptance does not match recomputed eligibility.", call. = FALSE)
  observed_counts <- c(
    attempted_refits = nrow(attempts),
    completed_refits = sum(attempts$status == "FITTED"),
    failed_refits = sum(attempts$status != "FITTED"),
    accepted_refits = sum(accepted)
  )
  manifest_counts <- vapply(names(observed_counts), function(name) {
    value <- suppressWarnings(as.integer(manifest[[name]]))
    if (length(value) != 1L || is.na(value)) stop("Bootstrap manifest has an invalid ", name, ".", call. = FALSE)
    value
  }, integer(1))
  if (!identical(unname(manifest_counts), unname(as.integer(observed_counts)))) {
    stop("Bootstrap manifest counts disagree with the retained attempt ledger.", call. = FALSE)
  }
  forecast_path <- file.path(run_dir, "full_campaign_forecast.csv")
  if (!file.exists(forecast_path)) stop("Bootstrap receipt lacks its full-campaign forecast.", call. = FALSE)
  forecast <- utils::read.csv(forecast_path, check.names = FALSE)
  forecast_columns <- c("dataset", "nominal_replicates", "measured_raw_refit_seconds",
    "mean_seconds_per_nominal_replicate", "full_campaign_replicates_per_dataset",
    "full_campaign_forecast_seconds")
  if (!identical(names(forecast), forecast_columns) || nrow(forecast) != length(manifest$datasets)) {
    stop("Bootstrap full-campaign forecast has an unexpected schema.", call. = FALSE)
  }
  by_dataset <- aggregate(elapsed_seconds ~ dataset, attempts, sum)
  nominal <- aggregate(replicate ~ dataset, attempts, function(x) length(unique(x)))
  by_dataset$nominal_replicates <- nominal$replicate[match(by_dataset$dataset, nominal$dataset)]
  by_dataset$mean_seconds_per_nominal_replicate <- by_dataset$elapsed_seconds / by_dataset$nominal_replicates
  expected_forecast <- data.frame(
    dataset = by_dataset$dataset, nominal_replicates = by_dataset$nominal_replicates,
    measured_raw_refit_seconds = by_dataset$elapsed_seconds,
    mean_seconds_per_nominal_replicate = by_dataset$mean_seconds_per_nominal_replicate,
    full_campaign_replicates_per_dataset = 2000L,
    full_campaign_forecast_seconds = 2000 * by_dataset$mean_seconds_per_nominal_replicate,
    stringsAsFactors = FALSE
  )
  same_forecast <- identical(as.character(forecast$dataset), as.character(expected_forecast$dataset)) &&
    identical(as.integer(forecast$nominal_replicates), as.integer(expected_forecast$nominal_replicates)) &&
    identical(as.integer(forecast$full_campaign_replicates_per_dataset), as.integer(expected_forecast$full_campaign_replicates_per_dataset)) &&
    isTRUE(all.equal(as.numeric(forecast$measured_raw_refit_seconds), as.numeric(expected_forecast$measured_raw_refit_seconds), tolerance = 1e-8)) &&
    isTRUE(all.equal(as.numeric(forecast$mean_seconds_per_nominal_replicate), as.numeric(expected_forecast$mean_seconds_per_nominal_replicate), tolerance = 1e-8)) &&
    isTRUE(all.equal(as.numeric(forecast$full_campaign_forecast_seconds), as.numeric(expected_forecast$full_campaign_forecast_seconds), tolerance = 1e-8))
  expected_total_forecast <- sum(expected_forecast$full_campaign_forecast_seconds)
  manifest_total_forecast <- suppressWarnings(as.numeric(manifest$full_campaign_forecast_seconds))
  if (!same_forecast || length(manifest_total_forecast) != 1L || !is.finite(manifest_total_forecast) ||
      !isTRUE(all.equal(manifest_total_forecast, expected_total_forecast, tolerance = 1e-8))) {
    stop("Bootstrap full-campaign forecast disagrees with the retained attempt ledger.", call. = FALSE)
  }
  accepted_by_dataset <- table(factor(attempts$dataset[accepted], levels = manifest$datasets))
  # A small campaign shard may legitimately contain fewer than five eligible
  # fits. The usable-draw threshold belongs to the aggregated campaign, while
  # smoke and pilot receipts must still demonstrate repeated accepted refits.
  if ((!identical(as.character(manifest$mode), "campaign-shard") && any(accepted_by_dataset < 5L)) || any(table(attempts$dataset[accepted], attempts$replicate[accepted]) > 1L) || any(!is.finite(attempts$fresh_B_min_variance)) || any(!is.finite(attempts$fresh_W_min_variance))) stop("Eligibility or accepted-replicate gates failed.", call. = FALSE)
  traits_by_dataset <- vapply(manifest$design$traits, length, integer(1))
  expected_grid <- vapply(attempts$dataset[accepted], function(dataset) 5 * traits_by_dataset[[dataset]]^2 + 3 * traits_by_dataset[[dataset]], numeric(1))
  grid_counts <- table(factor(targets$attempt_id, levels = attempts$attempt_id[accepted]))
  key <- paste(targets$attempt_id, targets$metric, targets$tier, targets$trait_row, targets$trait_col, sep = "|")
  if (!check_target_ranges(targets) || anyDuplicated(key) || !all(targets$attempt_id %in% attempts$attempt_id[accepted]) || !all(as.integer(grid_counts) == expected_grid)) stop("Target ledger has invalid ranges, duplicate keys, an ineligible refit, or incomplete target grids.", call. = FALSE)
  cat("BOOTSTRAP_PIPELINE_PASS\n")
  invisible(TRUE)
}

if (identical(mode, "--verify")) {
  candidates <- if (length(run_arg)) run_arg else list.dirs(bootstrap_root, recursive = FALSE, full.names = TRUE)
  if (!length(candidates)) stop("No bootstrap run directory found.", call. = FALSE)
  verify_run(normalizePath(tail(sort(candidates), 1L), mustWork = TRUE))
  quit(save = "no", status = 0L)
}

is_campaign_shard <- identical(mode, "--campaign-shard")
if (is_campaign_shard) {
  start_replicate <- suppressWarnings(as.integer(start_arg)); end_replicate <- suppressWarnings(as.integer(end_arg))
  if (length(start_arg) != 1L || length(end_arg) != 1L || length(output_arg) != 1L || !nzchar(output_arg) ||
      !is.finite(start_replicate) || !is.finite(end_replicate) || start_replicate < 1L || end_replicate > 2000L || start_replicate > end_replicate) {
    stop("--campaign-shard requires --start=INT --end=INT --output-dir=PATH within 1:2000.", call. = FALSE)
  }
  replicate_ids <- seq.int(start_replicate, end_replicate)
} else {
  replicate_ids <- seq_len(if (identical(mode, "--smoke")) 5L else 20L)
}
replicates <- length(replicate_ids)
active_datasets <- if (length(dataset_arg)) strsplit(dataset_arg, ",", fixed = TRUE)[[1L]] else names(specification)
if (!length(active_datasets) || any(!active_datasets %in% names(specification)) || anyDuplicated(active_datasets)) {
  stop("--datasets must name one or more declared datasets exactly once.", call. = FALSE)
}
references <- lapply(active_datasets, load_reference); names(references) <- active_datasets
if (is_campaign_shard && !identical(names(references), "red_knots")) stop("The available-response campaign shard is red-knots only.", call. = FALSE)
run_dir <- if (is_campaign_shard) normalizePath(output_arg, mustWork = FALSE) else file.path(bootstrap_root, paste0(sub("^--", "", mode), "-", run_stamp()))
if (dir.exists(run_dir) && length(list.files(run_dir, all.files = FALSE, no.. = TRUE))) stop("Refusing to reuse a non-empty bootstrap output directory.", call. = FALSE)
dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
seed_table <- frozen_dataset_seed_table(names(references), 2000L, master_seed = seed_master); write_csv(seed_table, file.path(run_dir, "frozen_dataset_replicate_seeds.csv"))
attempts <- list(); targets <- list(); matrix_checks <- list(); a <- 1L; t <- 1L; m <- 1L
for (dataset in names(references)) for (replicate in replicate_ids) {
  result <- attempt_one(dataset, replicate, seed_from_text(seed_table$seed[seed_table$dataset == dataset & seed_table$replicate == replicate]), references[[dataset]])
  for (route_result in result$results) {
    attempts[[a]] <- route_result$row; a <- a + 1L
    if (!is.null(route_result$targets)) { targets[[t]] <- route_result$targets; t <- t + 1L }
    if (!is.null(route_result$checks)) { z <- route_result$checks$rows; z$attempt_id <- route_result$row$attempt_id; z$dataset <- dataset; z$replicate <- replicate; z$route <- route_result$row$route; matrix_checks[[m]] <- z; m <- m + 1L }
  }
}
attempts <- do.call(rbind, attempts); targets <- if (length(targets)) do.call(rbind, targets) else data.frame(); checks <- if (length(matrix_checks)) do.call(rbind, matrix_checks) else data.frame()
write_csv(attempts, file.path(run_dir, "attempts.csv")); write_csv(targets, file.path(run_dir, "targets.csv")); write_csv(checks, file.path(run_dir, "matrix_checks.csv"))
reference_checks <- do.call(rbind, lapply(names(references), function(dataset) { z <- references[[dataset]]$checks$rows; z$dataset <- dataset; z }))
write_csv(reference_checks, file.path(run_dir, "reference_matrix_checks.csv"))
if (setequal(names(references), names(specification))) sensitivity_refits(run_dir, references)
by_dataset <- aggregate(elapsed_seconds ~ dataset, attempts, sum)
nominal <- aggregate(replicate ~ dataset, attempts, function(x) length(unique(x)))
by_dataset$nominal_replicates <- nominal$replicate[match(by_dataset$dataset, nominal$dataset)]
by_dataset$mean_seconds_per_nominal_replicate <- by_dataset$elapsed_seconds / by_dataset$nominal_replicates
forecast_seconds <- 2000 * sum(by_dataset$mean_seconds_per_nominal_replicate)
write_csv(data.frame(dataset = by_dataset$dataset, nominal_replicates = by_dataset$nominal_replicates,
  measured_raw_refit_seconds = by_dataset$elapsed_seconds, mean_seconds_per_nominal_replicate = by_dataset$mean_seconds_per_nominal_replicate,
  full_campaign_replicates_per_dataset = 2000L, full_campaign_forecast_seconds = 2000 * by_dataset$mean_seconds_per_nominal_replicate,
  stringsAsFactors = FALSE), file.path(run_dir, "full_campaign_forecast.csv"))
frozen_files <- frozen_file_paths(names(references))
manifest <- list(schema_version = 5L, mode = sub("^--", "", mode), run_directory = basename(run_dir), generated_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  datasets = names(references), replicates = replicates, attempted_refits = nrow(attempts), completed_refits = sum(attempts$status == "FITTED"), failed_refits = sum(attempts$status != "FITTED"), accepted_refits = sum(attempts$accepted),
  rng = list(kind = "L'Ecuyer-CMRG", master_seed = seed_master, seed_table = "frozen_dataset_replicate_seeds.csv", seed_table_replicates_per_dataset = 2000L), generator = "explicit Gaussian B/W draws on the full response grid, followed by restoration of the frozen response mask; simulate.glmmTMB not used",
  frozen = list(git_head = git_commit_sha(root), spec_sha256 = sha256(file.path(root, "analysis", "SPEC.md")),
    red_knot_data_sha256 = if ("red_knots" %in% names(references)) sha256(file.path(root, "data", "bird", "knot_data.csv")) else NULL,
    dogs_data_sha256 = if ("dogs" %in% names(references)) sha256(file.path(root, "analysis", "data", "dogs.csv")) else NULL,
    red_knots_response_mask_sha256 = if ("red_knots" %in% names(references)) references$red_knots$response_mask_sha256 else NULL,
    response_cell_counts = lapply(references, function(x) list(full = nrow(x$full_data), observed = sum(!is.na(x$full_data$value)), mask_sha256 = x$response_mask_sha256)),
    files_sha256 = as.list(vapply(frozen_files, sha256, character(1))), rank_between = 1L, rank_within = 1L, controls = lapply(references, function(x) x$spec$control), targets = c("B/W covariance", "B/W correlation", "repeatability", "c2B", "c2W", "B-W correlation contrast")),
  software = list(R = R.version.string, glmmTMB = as.character(utils::packageVersion("glmmTMB"))),
  design = list(traits = lapply(references, function(x) x$spec$traits), fixed_effects = lapply(references, function(x) deparse(x$spec$mean_formula)), covariance = "rank-one rr() plus declared diagonal; dogs W diagonal is trait-specific dispersion exactly once"),
  assumptions = c("conditional on the frozen observation schedule", "conditional temporal independence across occasions", "B/W covariance is constant across retained occasions and conditions"),
  endpoint_eligibility = list(attempted_denominator = "all raw primary and retained retry calls", accepted_denominator = "at most one accepted call per nominal dataset-replicate; only accepted calls enter targets.csv", interval_boundary = "bootstrap intervals, if later computed, do not demonstrate nominal coverage; repeated simulation is required for coverage evidence"),
  memory_observation = list(status = "BLOCKED", mechanism = "macOS ps -o rss= -p PID", value = NULL, limitation = "The managed sandbox rejected /bin/ps with Operation not permitted; no reliable per-process RSS observation is available in this run."),
  acceptance_rule = "accepted requires convergence code 0, finite objective and gradient, gradient <= 0.01, a computed positive-definite Hessian, structural matrix checks, and target range checks.",
  retry_strategy = "For red-knot primary fits that fail acceptance, retain primary and retry once with BFGS initialized from the primary parameter list.",
  full_campaign_forecast_seconds = forecast_seconds, full_campaign_executed = FALSE,
  note = if (is_campaign_shard) "One source-locked red-knot campaign shard. Aggregate all non-overlapping shards before calculating intervals." else "No confidence intervals are reported; the full campaign requires its own approval gate.")
jsonlite::write_json(manifest, file.path(run_dir, "manifest.json"), pretty = TRUE, auto_unbox = TRUE, na = "null")
verify_run(run_dir)
cat(if (identical(mode, "--smoke")) "BOOTSTRAP_SMOKE_PASS\n" else if (identical(mode, "--pilot")) "BOOTSTRAP_PILOT_PASS\n" else "BOOTSTRAP_CAMPAIGN_SHARD_PASS\n")
